{-# LANGUAGE OverloadedStrings #-}

-- Create bidirectional links ie. backlinks for reverse-citation use.
-- See <https://gwern.net/design#backlink> for background, benefits, use, and implementation discussion.

module GenerateBacklinks (generateCaller, main) where

import Control.Exception (bracket)
import Control.Monad (filterM, forM_, unless, when)
import Data.Bifunctor (bimap)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (fromRight)
import Data.List (find, isSuffixOf, sort)
import qualified Data.Map.Strict as M (elems, empty, filter, findWithDefault, fromList, fromListWith, keys, keysSet, lookup, map, mapMaybeWithKey, null,
                                       toList, union, withoutKeys, Map)
import Data.Maybe (catMaybes, fromMaybe, isJust, mapMaybe)
import qualified Data.Set as S (difference, empty, filter, fromList, map, member, notMember, null, singleton, size, toList, union, unions, Set)
import qualified Data.Text as T (append, dropWhileEnd, head, intercalate, isInfixOf, isPrefixOf, null, pack, splitOn, stripPrefix, stripSuffix, tail, Text)
import qualified Data.Text.IO as TIO (readFile)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)
import System.FilePath ((</>))
import System.IO (openFile, IOMode(AppendMode), SeekMode(AbsoluteSeek))
import System.Posix.IO (closeFd, handleToFd, waitToSetLock, LockRequest(WriteLock))

import qualified Control.Monad.Parallel as Par (mapM)

import Text.Pandoc (nullMeta, runPure, unMeta, writeHtml5String, Block(BlockQuote, BulletList, Para), Format(Format), Inline(Link, RawInline, Str, Strong),
                    MetaValue(MetaBool, MetaInlines, MetaString), Pandoc(Pandoc))
import Text.Pandoc.Walk (walk)

import BinaryCache (cacheFile, cachePath, readCache, requireCache, saveCache, CacheFile)
import Boundary (fileT)
import qualified GenerateBacklinks.Sources as Sources (checkedSources, fullSnapshot, paths, uniqueRoutes, Mode(..), Sources)
import LinkBacklink (backlinkProblem, callerPage, fragmentFile, fragmentFiles, fragmentFor, fromBacklinkEdges, graphRows, invalidBase, readBacklinkRows,
                     writeBacklinksDB, BacklinkRows, FragmentKind(Backlink))
import LinkMetadata (hasAnnotation, hasAnnotationOrIDInline, isPagePath, readLinkMetadata)
import LinkMetadataTypes (markdownRoute, metadataRows, Metadata, MetadataItem)
import Metadata.Author (authorsLinkify, authorsLinkifyAndExtractURLs)
import Metadata.LinkKey (keyText, pageKey, pageOf, pageText, toKey, LinkKey, PageKey)
import PageMetadata (parseFlag)
import Path (pathText)
import Query (extractLinkIDsWith, extractURL, parseMarkdownOrHTML)
import RepoFile (repoFilePath, sitePathToFile)
import Typography (typographyTransformTemporary)
import URLParts (dropFragment, dropSuffix, fragmentOf, hasFragment, splitSuffix, withFragment)
import Utils (anyInfix, anyPrefixT, differenceOrd, escapeBareAmpersands, logError, logInfo, logWarning, safeHtmlWriterOptions, showT, tshow, writeUpdatedFile, Topic(Url))

import qualified Config.Misc as C (backlinkBlackList, cd)

-- stdin lists site-root-relative Markdown/HTML source filenames. The default
-- replaces the listed files, & forgets any earlier source which no longer exists. --full takes
-- a checked complete list. GTX is always a full snapshot.
-- A source page and its GTX entry can contribute the same edge. Keep only the
-- file half in the private cache; deriving it from the combined DB is lossy.
type FileEdges = M.Map FilePath [(LinkKey, LinkKey)]

-- In the file, the URLs are text; they are respelled when it is read, in case the canonical spelling has changed since.
type StoredEdges = M.Map FilePath [(T.Text, T.Text)]

storeEdges :: FileEdges -> StoredEdges
storeEdges = M.map (map (bimap keyText keyText))

loadEdges :: StoredEdges -> FileEdges
loadEdges = M.map (map (bimap toKey toKey))

stateDir :: FilePath
stateDir = ".backlinks"

fileCache :: CacheFile StoredEdges
fileCache = cacheFile $ stateDir </> "file-edges-v1"

pendingTargets :: CacheFile (S.Set T.Text)
pendingTargets = cacheFile $ stateDir </> "pending-targets"

-- Truncated filenames cannot identify which of several targets owns old HTML.
-- Retain that uncertainty across graph/cache retirement until the filename
-- protocol is migrated; never infer ownership from a remaining prefix match.
protectedFragments :: CacheFile (S.Set FilePath)
protectedFragments = cacheFile $ stateDir </> "protected-fragments"

data Mode = Build Sources.Mode | Check deriving Eq

main :: IO ()
main = do
  args <- getArgs
  mode <- case args of
    [] -> pure (Build Sources.Incremental)
    ["--full"] -> pure (Build Sources.Full)
    ["--full","--empty"] -> pure (Build Sources.Empty)
    ["--check"] -> pure Check
    _ -> die "usage: generateBacklinks [--full [--empty]|--check] < source-filenames"
  C.cd
  let lock = stateDir </> "lock"
  exists <- doesFileExist lock
  if mode == Check && not exists then generate mode else do
    createDirectoryIfMissing True stateDir
    -- Keep the file so concurrent writers lock the same inode.
    bracket (openFile lock AppendMode >>= handleToFd) closeFd $ \fd -> do
      waitToSetLock fd (WriteLock, AbsoluteSeek, 0, 0)
      generate mode

generate :: Mode -> IO ()
generate mode = do
  let full = mode `elem` [Build Sources.Full, Build Sources.Empty]
  old <- readBacklinkRows
  pending <- doesFileExist (cachePath pendingTargets)
  interrupted <- if pending then requireCache pendingTargets else pure S.empty
  -- Validate the original keys before flattening legacy groups, even with a warm cache.
  -- A full rebuild can replace bad rows, but cannot trust their file ownership.
  let badOld = M.mapMaybeWithKey (backlinkProblem (\_ _ -> "")) old
      badPending = S.filter invalidBase interrupted
      untrusted = S.union (M.keysSet badOld) badPending
      problems = map ("metadata/backlinks.hs: " <>) (M.elems badOld) ++
                 [tshow (cachePath pendingTargets) <> ": invalid base key=" <> tshow k | k <- S.toList badPending]
  forM_ problems $ \problem -> if full then logWarning Url "generate" "bad backlink row; preserving files during --full" [problem]
            else logError Url "generate" "bad backlink row" [problem]
  unless (full || null problems) $ die "Rebuild with --full and the complete source list."
  case mode of
    Check -> pure ()
    Build requested -> do
      raw <- lines <$> getContents
      cached <- doesFileExist (cachePath fileCache)
      -- A damaged cache can still be replaced by a complete rebuild.
      previous <- fmap loadEdges $ if not cached then pure M.empty else
        if full then fromRight M.empty <$> readCache fileCache else requireCache fileCache
      sources <- Sources.checkedSources requested (M.keys previous) raw
      rebuild sources (if cached && not full then Just previous else Nothing)
        old pending interrupted untrusted

rebuild :: Sources.Sources -> Maybe FileEdges -> BacklinkRows -> Bool -> S.Set T.Text -> S.Set T.Text -> IO ()
rebuild sources cache old pending interrupted untrusted = do
  let full = Sources.fullSnapshot sources
      fs = Sources.paths sources
      previous' = fromMaybe M.empty cache
  -- Callers list only the files which exist, so a deleted source is never named: look for them, or their links would be kept forever.
  gone <- filterM (fmap not . doesFileExist) (M.keys previous')
  unless (null gone) $ logInfo "rebuild" "dropping the links of deleted files" (map (showT . fileT) gone)
  let previous = M.withoutKeys previous' $ S.fromList gone
  md <- readLinkMetadata
  protectedExists <- doesFileExist (cachePath protectedFragments)
  previouslyProtected <- if protectedExists then requireCache protectedFragments else pure S.empty
  changes <- Par.mapM scan fs
  when full $ forM_ (zip fs changes) $ \(file,result) -> case result of
    Nothing -> die ("generateBacklinks: missing listed source " ++ show file)
    Just _ -> pure ()
  -- An existing file with no outgoing links still owns its public route. Only
  -- a missing file should lose its entry in the source manifest.
  let files = M.union (M.fromList $ catMaybes changes) (M.withoutKeys previous $ S.fromList fs)
      annotations = concat [parseAnnotationForLinks (pathText url) item | (url,item) <- metadataRows md]
      exact = full || isJust cache || M.null old
      touched = S.fromList [url | file <- fs, url <- [sourcePath (T.pack file), fileSourcePath file]] -- OK: a file name → its URL
      -- The old reverse DB doesn't identify whether a local page/HTML edge was
      -- contributed by a file or by its annotation. Until the first --full,
      -- retain the unlisted local file candidates and refresh the other sources.
      legacy = [(toKey target, toKey caller) | groups <- M.elems old, (target, callers) <- groups,
                        caller <- callers, let path = dropFragment caller,
                        "/" `T.isPrefixOf` path,
                        S.notMember path touched]
      edges = annotations ++ concat (M.elems files) ++ (if exact then [] else legacy)
      sourceOf target caller = case find (elem (toKey target, toKey caller) . snd) (M.toList files) of
        Just (file,_) -> " source=" <> tshow file
        Nothing -> ""
  sourcesByRoute <- Sources.uniqueRoutes fileSourcePath (M.keys files)
  let checkGraph es = case fromBacklinkEdges sourceOf es of
        Left msg -> logError Url "rebuild" "generated graph" [msg] >> exitFailure
        Right result -> pure result
  allChecked <- checkGraph edges
  -- Warn about links to or from local pages which do not exist, but do not record them: they would be published as broken links.
  let allRows = graphRows allChecked
      localFiles = M.fromList [(page, file)
                              | page <- S.toList $ S.fromList $ M.keys allRows ++ map pageOf (concatMap snd (concat $ M.elems allRows))
                              , let route = pageText page
                              , "/" `T.isPrefixOf` route, not ("//" `T.isPrefixOf` route)
                              , Just file <- [repoFilePath <$> sitePathToFile route]
                              , not (anyInfix file ["/index","/link-bibliography/"])]
      missingFile file = do
        let page = M.findWithDefault (file ++ ".md") (T.pack ('/' : file)) sourcesByRoute -- OK: a file name → its URL
            -- eg. 'static/build/newsletter-lint' is a script without an extension; 'style-guide-llms-full.md.txt' is written only to _site/
            candidates = if '.' `elem` file then [file, "_site" </> file] else [page, file]
        not . or <$> mapM doesFileExist candidates
  missing <- M.keysSet <$> filterMissing missingFile localFiles
  let isMissing key = S.member (pageOf key) missing
      spurious = M.fromListWith S.union $ concat [[(page, S.singleton caller) | page <- nubOrd [pageOf target, pageOf caller], S.member page missing]
                                                 | (target, caller) <- edges, isMissing target || isMissing caller]
  unless (M.null spurious) $
    logWarning Url "rebuild" "links to or from local files which do not exist (not recorded)"
      [showT (pageText page) <> " ← " <> T.intercalate ", " (map keyText $ take 10 $ S.toList callers) | (page, callers) <- M.toList spurious]
  checked <- if S.null missing then pure allChecked else checkGraph [e | e@(target, caller) <- edges, not (isMissing target || isMissing caller)]
  let graph = graphRows checked
      targets = S.map pageText $ M.keysSet graph
  createDirectoryIfMissing True "metadata/annotation/backlink"
  let owners = M.fromListWith S.union [(path, S.singleton key) | key <- S.toList targets, path <- backlinkNames key]
      collisions = M.filter ((> 1) . S.size) owners
      colliding = S.unions $ M.elems collisions
      protected = S.union previouslyProtected $ S.fromList [path | key <- S.toList colliding, path <- backlinkNames key]
  unless (M.null collisions) $ logError Url "rebuild" "ambiguous backlink fragment paths; preserving existing files and skipping owners" (map tshow (M.toList collisions))
  -- Save protection before writing fragments or advancing their input cache.
  -- A later run may no longer contain either owner of an ambiguous old file.
  unless (protected == previouslyProtected) $ saveCache protectedFragments protected
  unless exact $ logWarning Url "rebuild" "legacy backlinks: run generateBacklinks --full with the complete file list once to track file and GTX contributions independently" []
  -- Persist inputs before emitting derived artifacts. A retry can replay a
  -- committed input change even if a renderer failed halfway through. Keep the
  -- old public DB until cleanup succeeds, so obsolete paths are discoverable.
  let oldKeys = M.keysSet old
      newKeys = targets
      prior = S.difference (S.union oldKeys interrupted) untrusted
      started = S.union (S.difference interrupted untrusted) (S.difference newKeys oldKeys)
  unless (S.null started) $ saveCache pendingTargets started
  when exact $ saveCache fileCache (storeEdges files)
  mapM_ (uncurry $ writeOutCallers md) (M.toList $ M.withoutKeys graph (S.map (pageOf . toKey) colliding))
  -- Some existing deployments used a different truncated writer filename.
  -- Compare ownership by filename before removing either spelling.
  let names keys = S.fromList [path | key <- S.toList keys, path <- backlinkNames key]
  forM_ (S.toList $ names (S.difference prior newKeys) `S.difference` names newKeys `S.difference` protected) $ \file -> do
    exists <- doesFileExist file
    when exists $ removeFile file
  writeBacklinksDB checked
  when (pending || not (S.null started)) $ removeFile (cachePath pendingTargets)
  where
    filterMissing check files = do
      absent <- filterM (check . snd) (M.toList files)
      pure (M.fromList absent)
    scan f = do
      exists <- doesFileExist f
      if exists then do
        edges <- parseFileForLinks (".md" `isSuffixOf` f) f
        pure $ Just (f, edges)
      else pure Nothing

backlinkNames :: T.Text -> [FilePath]
backlinkNames = fragmentFiles Backlink

writeOutCallers :: Metadata -> PageKey -> [(LinkKey, [LinkKey])] -> IO ()
writeOutCallers _      _               [] = return ()
writeOutCallers _ target callerPairs | T.null (pageText target) = error $ "GenerateBacklinks.writeOutCallers: empty target! This should never happen? 'callerPairs' was: " ++ show callerPairs
writeOutCallers md target callerPairs
                                  = do let f = fragmentFile (fragmentFor Backlink (pageKey target))
                                       -- guess at the anchor ID in the calling page, so the cross-page popup will pop up at the calling site,
                                       -- rather than merely popping up the entire page (and who knows *where* in it the reverse citation is).
                                       -- (NOTE: This will fail if the default generated link ID has been overridden to disambiguate, unfortunately, and

                                       -- it'll just pop up the page as a whole. It would be difficult to rewrite the schema and preserve all
                                       -- variant overrides...)

                                       let blN = length (concatMap snd callerPairs)
                                       let preface = [Para [Link ("",["icon-special"], []) [Strong [Str (if blN > 1 then "Backlinks (" `T.append` tshow blN `T.append` ")" else "Backlink"), Str ":"]] ("/design#backlink", "")]] -- we need .icon-special to avoid arrow-up-rewrites from rewrite.js
                                       let content = BulletList $ concatMap (generateCaller md) callerPairs

                                       let pandoc = walk typographyTransformTemporary $ walk (hasAnnotation md) $ Pandoc nullMeta $ preface++[content]
                                       let html = let htmlEither = runPure $ writeHtml5String safeHtmlWriterOptions pandoc
                                                  in case htmlEither of
                                                              Left e -> error $ show target ++ show callerPairs ++ show e ++ show callerPairs
                                                              Right output -> output `T.append` "\n"

                                       let backLinksHtmlFragment = html -- if C.listLength content > 60 || length callers' < 4 then html else "<div class=\"columns\">\n" `T.append` html `T.append` "\n</div>" -- FIXME (2022-11-27): temporarily removed while the context transclusion is worked out

                                       writeUpdatedFile "backlink" f backLinksHtmlFragment

generateCaller :: Metadata -> (LinkKey, [LinkKey]) -> [[Block]]
generateCaller md (target, callers) =
 -- Use the same exact-target lookup and ID policy as the source citation.
 -- Grouping backlink rows by a base URL must not substitute the base's author,
 -- date, or ID for a separately annotated fragment. Missing metadata still gets
 -- the ordinary URL-hash fallback; targets skipped by the annotator get no ID.
 let selfIdent = case hasAnnotationOrIDInline md $ Link ("", [], []) [] (keyText target, "") of
                       Link (ident, _, _) _ _ -> ident
                       other -> error $ "GenerateBacklinks.generateCaller: link annotator returned a non-Link: " ++ show other
     callerDatesTitles = map (\key -> let url = keyText key
                                          u = keyText (callerPage key)
                                          filepathTitle = if T.head u == '/' then "<code>" `T.append` T.tail u `T.append`  "</code>" else u
                                      in
                               case M.lookup (toKey u) md of
                                Nothing                -> ("",filepathTitle,url)
                                Just ("",_,"",_,_,_,_) -> ("",filepathTitle,url)
                                Just ("",_,_,_,_,_,_)  -> ("",filepathTitle,url)
                                Just (t,_,dtc,_,_,_,_) -> (dtc,t,    url)
                             )
                    callers
     -- a backlink can be triggered by an ordinary link, or it can be triggered by an *author* metadata field which gets turned into a link; if the latter is the case, the backlink means that an annotation was written by the author, and we are creating an author bibliography.
     -- In that case, we want to handle the author links specially, and provide them first, so we check the database for each of the callers, to see if the caller has the
     callerDatesTitlesAuthored    = filterIfAuthored md target callerDatesTitles
     callerDatesTitlesAuthoredNot = callerDatesTitles `differenceOrd` callerDatesTitlesAuthored
  in generateCallerSublist md selfIdent False callerDatesTitlesAuthored ++
     generateCallerSublist md selfIdent True  callerDatesTitlesAuthoredNot

generateCallerSublist :: Metadata -> T.Text -> Bool -> [(T.Text,  -- date-created
                                                         T.Text,  -- formatted title
                                                         T.Text)] -- URL
                      -> [[Block]]
generateCallerSublist md selfIdent backlinkContextP titles =
     -- sort backlinks in descending order (most-recent first) as a simple way to prioritize within author/non-author category:
 let sortDescending = map (\(_,b,c) -> (b,c)) . reverse . sort
     callerTitles = sortDescending titles
     callerClasses = map (\(_,u) -> if isCallerPage u then ["link-page"] else ["link-annotated"]) callerTitles
     callers' = zipWith (\a (b,c) -> (c,a,b)) callerClasses callerTitles

     content =  -- WARNING: critical to insert '.backlink-not' or we might get weird recursive blowup!
       map (\(u,c,t) -> Para ([hasAnnotationOrIDInline md $ Link ("", "backlink-not":"id-not":c, [])
                               [RawInline (Format "html") (escapeBareAmpersands t)]
                               (if isCallerPage u then dropFragment u else u, "")] ++
                               -- for top-level pages, we need a second link, like 'Foo (context)', because 'Foo' will popup the scraped abstract/annotation, but it will not pop up the reverse citation context displayed right below; this leads to a UI trap: the reader might be interested in navigating to the context, but they can't! The transclusion has replaced itself, so it doesn't provide any way to navigate to the actual page, and the provided annotation link doesn't know anything about the reverse citation because it is about the entire page. So we provide a backup non-transcluding link to the actual context.
                               -- (if isCallerPage u then [Str " (", Link ("",["link-annotated-not"],[]) [Str "full context"] (if isCallerPage u && selfIdent/="" && not ("#" `T.isInfixOf` u) then u`T.append`"#"`T.append`selfIdent else u,""), Str ")"] else []) ++
                               (if isCallerPage u then [Str " (", Link ("",["link-annotated-not"],[]) [Str "full context"] (if isCallerPage u && selfIdent/="" && not (hasFragment u) then withFragment u selfIdent else u,""), Str ")"] else []) ++ -- TODO (2024-04-17): do we actually need .link-annotated-not on either of these links?
                               (if not backlinkContextP then [] else [Str ":"])) :
                        (if not backlinkContextP then [] else
                         -- use transclusion to default to display inline the context of the reverse citation, akin to how it would display if the reader popped the link up as a live cross-page transclusion, but without needing to hover over each one.
                         -- NOTE: we skip this for 'author' backlinks, because when the backlink is from the author list, there is nowhere 'inside' the annotation or page to pop up, and indeed, may not even be an annotation. For example, if I create an image file, there will usually not be a description in which my name is linked; there will simply be an 'author: Gwern' metadata field which triggers a link.
                         [BlockQuote [Para [Link ("",
                                                  ["backlink-not", "include-block-context-expanded", "collapsible"]++(if isCallerPage u then ["link-annotated-not"] else ["link-annotated"]),
                                                  let ident = if isCallerPage u then fromMaybe selfIdent (fragmentOf u) else selfIdent in if T.null ident then [] else [("target-id",ident)]
                                                )
                                                [Str "[backlink context]"] -- NOTE: matched on by `LinkBacklink.getBackLinkCount`; if this is modified or rendered not 1-per-backlink, update that too.
                                                (u, "")
                                          ]
                                    ]
                         ]
                        )

          ) callers'
       in content

-- TODO (2024-06-01): This is very clumsy. There ought to be a better way to check for authorship than compiling & extracting URLs. But I'm not confident in matching on title either... We only have the caller URL here, not the original anchor text. Do we want to allow the author DB to be *bi-directional*? That would mean we couldn't procedurally-generate author URLs.
filterIfAuthored :: Metadata -> LinkKey -> [(T.Text,T.Text,T.Text)] -> [(T.Text,T.Text,T.Text)]
filterIfAuthored md target = filter (\(_,_,url) -> f url)
   where f u = case M.lookup (callerPage (toKey u)) md of
                 Nothing -> False
                 Just (_,authors,_,_,_,_,_) -> target `elem` map (\(a,_,_) -> toKey a) (concatMap Query.extractURL $ Metadata.Author.authorsLinkify u authors)

parseAnnotationForLinks :: T.Text -> MetadataItem -> [(LinkKey,LinkKey)]
parseAnnotationForLinks caller (_,aut,_,_,_,_,abstract) =
  let source = sourcePath caller
      authorURLs = authorsLinkifyAndExtractURLs caller aut
      targets = map fst $ extractLinkIDsWith backLinksNot source (parseMarkdownOrHTML False abstract)
  in mapMaybe (backlinkEdge source) (authorURLs ++ targets)

parseFileForLinks :: Bool -> FilePath -> IO [(LinkKey,LinkKey)]
parseFileForLinks mdp file = do
  text <- TIO.readFile file
  let source = fileSourcePath file
      doc@(Pandoc metadata _) = parseMarkdownOrHTML mdp text
      edge (target, ident) = backlinkEdge
        (if mdp && not (T.null ident) then withFragment source ident else source) target
      enabled = case M.lookup "backlink" (unMeta metadata) of
        Nothing -> Just True
        Just (MetaBool b) -> Just b
        Just (MetaString t) -> parseFlag t
        Just (MetaInlines [Str t]) -> parseFlag t
        _ -> Nothing
  case enabled of
    Nothing -> fail (file ++ ": backlink requires true or false")
    Just False -> pure []
    Just True -> pure $ mapMaybe edge $ extractLinkIDsWith backLinksNot source doc

-- Query returns (target URL, optional link ID), not (target URL, caller URL).
-- A fragment-only href is a within-document link. Never feed an empty URL to
-- the blacklist, and preserve annotation source fragments such as .pdf#org.
backlinkEdge :: T.Text -> T.Text -> Maybe (LinkKey,LinkKey)
backlinkEdge caller raw
  | T.null target || T.null caller || T.null (dropFragment target) = Nothing
  | C.backlinkBlackList target || C.backlinkBlackList caller = Nothing
  | pageOf targetKey == pageOf callerKey = Nothing
  | otherwise = Just (targetKey, callerKey)
  where targetKey = toKey $ resolveRelative caller (localize raw)
        callerKey = toKey caller
        target = keyText targetKey

-- A relative link (`[x](gtx-review.md)`, `[x](../gtx-review.md)`) in a local page names a page relative to the *caller's* directory.
-- Used verbatim as a DB key it is wrong twice over: it is not a site path (so the backlink is attached to no page), & one
-- with '..' becomes a backlink file named '..%2Fgtx-review.html', which the site build cannot read back.
-- So resolve it to the absolute path: "/static/build/test/README" + "../gtx-review" → "/static/build/gtx-review".
resolveRelative :: T.Text -> T.Text -> T.Text
resolveRelative caller target
  | T.null target || not ("/" `T.isPrefixOf` caller) = target
  | anyPrefixT target ["/", "#", "$", "!", "mailto:", "irc://", "\8383"] || "://" `T.isInfixOf` target = target
  | otherwise = "/" <> T.intercalate "/" (foldl step [] (T.splitOn "/" (T.dropWhileEnd (/= '/') callerPath <> path))) <> suffix
  where callerPath     = dropSuffix caller
        (path, suffix) = splitSuffix target
        step acc ".." = if null acc then [] else init acc
        step acc "."  = acc
        step acc ""   = acc
        step acc seg  = acc ++ [seg]

fileSourcePath :: FilePath -> T.Text
fileSourcePath file
  | ".md" `isSuffixOf` file = "/" <> T.pack (markdownRoute file) -- OK: a file name → its URL
  | otherwise = sourcePath (T.pack file) -- OK: a file name → its URL

sourcePath :: T.Text -> T.Text
sourcePath raw = let path = localize raw in
  if T.null path || anyPrefixT path ["/", "https://", "http://"] then path else "/" <> path

localize :: T.Text -> T.Text
localize text =
  let path = case T.stripPrefix "https://gwern.net/" text of
               Just relative -> "/" <> relative
               Nothing -> text
      (base, suffix) = splitSuffix path
  in if "://" `T.isInfixOf` base then path else fromMaybe base (T.stripSuffix ".md" base) <> suffix

-- filter out links with the 'backlink-not' class. This is for when we want to insert a link, but not have it 'count' as a backlink for the purpose of linking the reader. eg. the 'similar links' which are put into a 'See Also' in annotations - they're not really 'backlinks' even if they are semi-automatically approved as relevant.
backLinksNot :: Inline -> Bool
backLinksNot (Link (_, classes, _) _ _) = "backlink-not" `notElem` classes
backLinksNot _ = True

-- -- for URLs like 'arxiv.org/123#google' or 'doc/reinforcement-learning/2021-foo.pdf#deepmind', we want to preserve anchors; for on-site pages like '/gpt-3#prompt-programming' we want to merge all such anchor links into just callers of '/gpt-3'
isCallerPage :: T.Text -> Bool
isCallerPage = isPagePath . dropFragment
