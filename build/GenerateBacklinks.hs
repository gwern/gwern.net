{-# LANGUAGE OverloadedStrings #-}

-- Create bidirectional links ie. backlinks for reverse-citation use.
-- See <https://gwern.net/design#backlink> for background, benefits, use, and implementation discussion.

module GenerateBacklinks where

import Text.Pandoc (nullMeta, unMeta, MetaValue(MetaBool),
                    runPure, writeHtml5String,
                    Pandoc(Pandoc), Block(BlockQuote, BulletList, Para), Inline(Link, RawInline, Strong, Str), Format(..))
import Text.Pandoc.Walk (walk)
import qualified Data.Text as T (take, break, stripPrefix, isPrefixOf, append, isInfixOf, head, pack, unpack, tail, takeWhile, drop, dropWhile, dropWhileEnd, intercalate, splitOn, null, stripSuffix, Text)
import qualified Data.Text.IO as TIO (hPutStrLn, readFile)
import Data.List (find, isSuffixOf, sort)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath (normalise, (</>))
import System.Environment (getArgs)
import System.Exit (die, exitFailure)
import System.IO (IOMode(AppendMode), SeekMode(AbsoluteSeek), openFile, hClose, openTempFile, stderr)
import System.Posix.IO (closeFd, handleToFd, waitToSetLock, LockRequest(WriteLock))
import Control.Exception (bracket, onException)
import Control.Monad (forM_, unless, when)
import qualified Data.Binary as Binary
import Data.Containers.ListUtils (nubOrd)

import qualified Control.Monad.Parallel as Par (mapM)

-- import Columns as C (listLength)
import LinkMetadata (hasAnnotation, hasAnnotationOrIDInline, isPagePath, readLinkMetadata)
import LinkMetadataTypes (Metadata, MetadataItem, markdownRoute)
import LinkBacklink (mergeBacklinkRows, getBackLink, readBacklinksDB, writeBacklinksDB)
import Query (extractLinkIDsWith, parseMarkdownOrHTML, extractURL)
import Typography (typographyTransformTemporary)
import Utils (escapeBareAmpersands, urlEncodeT, tshow, differenceOrd, writeUpdatedFile, anyPrefixT, anyPrefix, anyInfix, printRed, safeHtmlWriterOptions)
import qualified Config.Misc as C (backlinkBlackList, cd)

import Metadata.Author (authorsLinkify, authorsLinkifyAndExtractURLs)
import Boundary (fileT)

-- stdin lists site-root-relative Markdown/HTML source filenames. The default
-- replaces the listed files; a missing listed file is a deletion. --full takes
-- a complete file list (omissions are deletions). GTX is always a full snapshot.
-- A source page and its GTX entry can contribute the same edge. Keep only the
-- file half in the private cache; deriving it from the combined DB is lossy.
type FileEdges = M.Map FilePath [(T.Text, T.Text)]

stateDir, fileCache :: FilePath
stateDir = ".backlinks"
fileCache = stateDir </> "file-edges-v1"

pendingTargets :: FilePath
pendingTargets = stateDir </> "pending-targets"

-- Truncated filenames cannot identify which of several targets owns old HTML.
-- Retain that uncertainty across graph/cache retirement until the filename
-- protocol is migrated; never infer ownership from a remaining prefix match.
protectedFragments :: FilePath
protectedFragments = stateDir </> "protected-fragments"

main :: IO ()
main = do
  args <- getArgs
  full <- case args of
    [] -> pure False
    ["--full"] -> pure True
    _ -> die "usage: generateBacklinks [--full] < source-filenames"
  C.cd
  createDirectoryIfMissing True stateDir
  -- The OS releases the lock on exit. Keep the file so writers lock the same inode.
  bracket (openFile (stateDir </> "lock") AppendMode >>= handleToFd) closeFd $ \fd -> do
    waitToSetLock fd (WriteLock, AbsoluteSeek, 0, 0)
    generate full

-- A DB key (including a pending retirement) must be a nonempty base URL.
invalidBase :: T.Text -> Bool
invalidBase key = T.null key || "#" `T.isInfixOf` key

-- Report the first bad group per key, including targets with no callers.
-- The source lookup is only needed on failure, after grouping has lost filenames.
backlinkProblem :: (T.Text -> T.Text -> T.Text) -> T.Text -> [(T.Text, [T.Text])] -> Maybe T.Text
backlinkProblem source key = check
  where
    check []
      | invalidBase key = Just ("invalid base key=" <> tshow key)
      | otherwise = Nothing
    check ((target, callers):rest)
      | T.null target = bad "empty target"
      | T.null base = bad "fragment-only target"
      | invalidBase key = bad "invalid base"
      | key /= base = bad "target does not match key"
      | Just caller <- find (T.null . truncateAnchors) callers = problem "caller has no base URL" caller
      | otherwise = check rest
      where
        base = truncateAnchors target
        bad reason = problem reason (fromMaybe "" (listToMaybe callers))
        problem reason caller = Just (reason <> " key=" <> tshow key <> " target=" <> tshow target <>
                                      " caller=" <> tshow caller <> source target caller)

invalidBacklink :: T.Text -> IO ()
invalidBacklink message = TIO.hPutStrLn stderr ("generateBacklinks: " <> message) >> exitFailure

generate :: Bool -> IO ()
generate full = do
  old <- readBacklinksDB
  pending <- doesFileExist pendingTargets
  interrupted <- if pending then readCache pendingTargets else pure S.empty
  -- Validate the original keys before flattening legacy groups, even with a warm cache.
  -- A full rebuild can replace bad rows, but cannot trust their file ownership.
  let badOld = M.mapMaybeWithKey (backlinkProblem (\_ _ -> "")) old
      badPending = S.filter invalidBase interrupted
      untrusted = S.union (M.keysSet badOld) badPending
      storedProblem message
        | full = TIO.hPutStrLn stderr ("generateBacklinks: warning: " <> message <> " (preserving files during --full)")
        | otherwise = invalidBacklink (message <> ". Rebuild with --full and the complete source list.")
  forM_ badOld $ \problem -> storedProblem ("metadata/backlinks.hs: " <> problem)
  forM_ badPending $ \key -> storedProblem (tshow pendingTargets <> ": invalid base key=" <> tshow key)
  md <- readLinkMetadata
  fs <- fmap (nubOrd . filter sourceFile . map normalise . lines) getContents
  cached <- doesFileExist fileCache
  previous <- if full || not cached then pure M.empty else readCache fileCache
  protectedExists <- doesFileExist protectedFragments
  previouslyProtected <- if protectedExists then readCache protectedFragments else pure S.empty
  changes <- Par.mapM scan fs
  -- An existing file with no outgoing links still owns its public route. Only
  -- a missing listed file should lose its entry in the source manifest.
  let files = M.union (M.fromList $ catMaybes changes) (M.withoutKeys previous $ S.fromList fs)
      annotations = concat [parseAnnotationForLinks url item | (url,item) <- M.toList md]
      exact = full || cached || M.null old
      touched = S.fromList [url | file <- fs, url <- [sourcePath (T.pack file), fileSourcePath file]] -- OK: a file name → its URL
      -- The old reverse DB doesn't identify whether a local page/HTML edge was
      -- contributed by a file or by its annotation. Until the first --full,
      -- retain the unlisted local file candidates and refresh the other sources.
      legacy = [(target, caller) | groups <- M.elems old, (target, callers) <- groups,
                        caller <- callers, let path = truncateAnchors caller,
                        "/" `T.isPrefixOf` path,
                        S.notMember path touched]
      edges = annotations ++ concat (M.elems files) ++ (if exact then [] else legacy)
      graph = mergeBacklinkRows [(truncateAnchors t, [(t,[c])]) | (t,c) <- edges]
      sourceOf target caller = case find (elem (target,caller) . snd) (M.toList files) of
        Just (file,_) -> " source=" <> tshow file
        Nothing -> ""
  -- Traverse every group in IO before computing paths or writing any cache or HTML.
  forM_ (M.toList graph) $ \(key, groups) ->
    forM_ (backlinkProblem sourceOf key groups) $ \problem -> invalidBacklink ("generated graph: " <> problem)
  createDirectoryIfMissing True "metadata/annotation/backlink"
  let owners = M.fromListWith S.union [(path, S.singleton key) | key <- M.keys graph, path <- backlinkNames key]
      collisions = M.filter ((> 1) . S.size) owners
      colliding = S.unions $ M.elems collisions
      protected = S.union previouslyProtected $ S.fromList [path | key <- S.toList colliding, path <- backlinkNames key]
  unless (M.null collisions) $ printRed ("Ambiguous backlink fragment paths; preserving existing files and skipping owners: " <> tshow (M.toList collisions))
  -- Save protection before writing fragments or advancing their input cache.
  -- A later run may no longer contain either owner of an ambiguous old file.
  unless (protected == previouslyProtected) $ saveCache protectedFragments protected
  unless exact $ printRed "Legacy backlinks: run generateBacklinks --full with the complete file list once to track file and GTX contributions independently."
  -- Persist inputs before emitting derived artifacts. A retry can replay a
  -- committed input change even if a renderer failed halfway through. Keep the
  -- old public DB until cleanup succeeds, so obsolete paths are discoverable.
  let sourcesByRoute = M.fromList [(fileSourcePath file, file) | file <- M.keys files]
      localFiles = nubOrd [M.findWithDefault (if '.' `elem` file then file else file ++ ".md")
                                             route sourcesByRoute
                          | url <- M.keys graph ++ concatMap snd (concat $ M.elems graph)
                          , let route = truncateAnchors url
                          , Just relative <- [T.stripPrefix "/" route]
                          , let file = T.unpack relative -- OK: a URL → its file name
                          , not (anyInfix file ["/index","/link-bibliography/"])]
  forM_ localFiles $ \file -> do
    exists <- doesFileExist file
    unless exists $ printRed ("Backlinks: local file does not exist: " <> fileT file)
  let oldKeys = M.keysSet old
      newKeys = M.keysSet graph
      prior = S.difference (S.union oldKeys interrupted) untrusted
      started = S.union (S.difference interrupted untrusted) (S.difference newKeys oldKeys)
  unless (S.null started) $ saveCache pendingTargets started
  when exact $ saveCache fileCache (files :: FileEdges)
  mapM_ (uncurry $ writeOutCallers md) (M.toList $ M.withoutKeys graph colliding)
  -- Some existing deployments used a different truncated writer filename.
  -- Compare ownership by filename before removing either spelling.
  let names keys = S.fromList [path | key <- S.toList keys, path <- backlinkNames key]
  forM_ (S.toList $ names (S.difference prior newKeys) `S.difference` names newKeys `S.difference` protected) $ \file -> do
    exists <- doesFileExist file
    when exists $ removeFile file
  writeBacklinksDB graph
  when (pending || not (S.null started)) $ removeFile pendingTargets
  where
    sourceFile f = not (anyPrefix f ["/backlink/","#",".#"]) &&
                   (".md" `isSuffixOf` f || ".html" `isSuffixOf` f)
    scan f = do
      exists <- doesFileExist f
      if exists then do
        edges <- parseFileForLinks (".md" `isSuffixOf` f) f
        pure $ Just (f, edges)
      else pure Nothing

-- FIXME: for very long URLs, the name written here is not the name which is read. We append '.html' & *then* truncate the whole path to 274 characters,
-- which can cut off some or all of the '.html'; `LinkBacklink.getXLink` truncates the encoded URL to 246 characters & *then* appends '.html'.
-- So `getBackLinkCheck` never finds those fragments, and the page silently has no backlinks. (Symptom: files in `metadata/annotation/backlink/` named '*.htm', '*.h', or without any extension.)
-- A fix must change, together: `writeOutCallers` (below), `backlinkNames`, the expected names in `test/test_generate_backlinks_cli.py`,
-- and the `href` in `getXLink` (which is not truncated at all, and so would 404 once the fragment is found); then delete the old misnamed files.
backlinkNames :: T.Text -> [FilePath]
backlinkNames key =
  [ fst $ getBackLink key
  , T.unpack $ T.take 274 $ "metadata/annotation/backlink/" <> urlEncodeT key <> ".html" -- OK: a file name
  ]

readCache :: Binary.Binary a => FilePath -> IO a
readCache path = do
  result <- Binary.decodeFileOrFail path
  case result of
    Left (_, reason) -> die $ "Invalid " ++ path ++ ": " ++ reason
    Right value -> pure value

saveCache :: Binary.Binary a => FilePath -> a -> IO ()
saveCache path value = do
  (tmp, handle) <- openTempFile stateDir ".cache.tmp"
  hClose handle
  (Binary.encodeFile tmp value >> renameFile tmp path) `onException` removeFile tmp

writeOutCallers :: Metadata -> T.Text -> [(T.Text, [T.Text])] -> IO ()
writeOutCallers _      _               [] = return ()
writeOutCallers _      ""     callerPairs = error $ "generateBacklinks.writeOutCallers: empty target! This should never happen? 'callerPairs' was: " ++ show callerPairs
writeOutCallers md target callerPairs
                                  = do let f = T.unpack $ T.take 274 $ "metadata/annotation/backlink/" <> urlEncodeT target <> ".html" -- OK: a file name
                                       -- guess at the anchor ID in the calling page, so the cross-page popup will pop up at the calling site,
                                       -- rather than merely popping up the entire page (and who knows *where* in it the reverse citation is).
                                       -- (NOTE: This will fail if the default generated link ID has been overridden to disambiguate, unfortunately, and

                                       -- it'll just pop up the page as a whole. It would be difficult to rewrite the schema and preserve all
                                       -- variant overrides...)

                                       let blN = length (concatMap snd callerPairs)
                                       let preface = [Para [Link ("",["icon-special"], []) [Strong [Str (if blN > 1 then "Backlinks (" `T.append` tshow blN `T.append` ")" else "Backlink"), Str ":"]] ("/design#backlink", "")]] -- we need .icon-special to avoid arrow-up-rewrites from rewrite.js
                                       let content = BulletList $ concatMap (generateCaller md target) callerPairs

                                       let pandoc = walk typographyTransformTemporary $ walk (hasAnnotation md) $ Pandoc nullMeta $ preface++[content]
                                       let html = let htmlEither = runPure $ writeHtml5String safeHtmlWriterOptions pandoc
                                                  in case htmlEither of
                                                              Left e -> error $ show target ++ show callerPairs ++ show e ++ show callerPairs
                                                              Right output -> output `T.append` "\n"

                                       let backLinksHtmlFragment = html -- if C.listLength content > 60 || length callers' < 4 then html else "<div class=\"columns\">\n" `T.append` html `T.append` "\n</div>" -- FIXME: temporarily removed while the context transclusion is worked out

                                       writeUpdatedFile "backlink" f backLinksHtmlFragment

generateCaller :: Metadata -> T.Text -> (T.Text, [T.Text]) -> [[Block]]
generateCaller md _ (caller, callers) =
 -- Use the same exact-target lookup and ID policy as the source citation.
 -- Grouping backlink rows by a base URL must not substitute the base's author,
 -- date, or ID for a separately annotated fragment. Missing metadata still gets
 -- the ordinary URL-hash fallback; targets skipped by the annotator get no ID.
 let selfIdent = case hasAnnotationOrIDInline md $ Link ("", [], []) [] (caller, "") of
                       Link (ident, _, _) _ _ -> ident
                       other -> error $ "generateBacklinks: link annotator returned a non-Link: " ++ show other
     callerDatesTitles = map (\url -> let u = if isCallerPage url then T.takeWhile (/='#') url else url
                                          filepathTitle = if T.head u == '/' then "<code>" `T.append` T.tail u `T.append`  "</code>" else u
                                      in
                               case M.lookup u md of
                                Nothing                -> ("",filepathTitle,url)
                                Just ("",_,"",_,_,_,_) -> ("",filepathTitle,url)
                                Just ("",_,_,_,_,_,_)  -> ("",filepathTitle,url)
                                Just (t,_,dtc,_,_,_,_) -> (dtc,t,    url)
                             )
                    callers
     -- a backlink can be triggered by an ordinary link, or it can be triggered by an *author* metadata field which gets turned into a link; if the latter is the case, the backlink means that an annotation was written by the author, and we are creating an author bibliography.
     -- In that case, we want to handle the author links specially, and provide them first, so we check the database for each of the callers, to see if the caller has the
     callerDatesTitlesAuthored    = filterIfAuthored md caller callerDatesTitles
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
                               (if isCallerPage u then truncateAnchors u else u, "")] ++
                               -- for top-level pages, we need a second link, like 'Foo (context)', because 'Foo' will popup the scraped abstract/annotation, but it will not pop up the reverse citation context displayed right below; this leads to a UI trap: the reader might be interested in navigating to the context, but they can't! The transclusion has replaced itself, so it doesn't provide any way to navigate to the actual page, and the provided annotation link doesn't know anything about the reverse citation because it is about the entire page. So we provide a backup non-transcluding link to the actual context.
                               -- (if isCallerPage u then [Str " (", Link ("",["link-annotated-not"],[]) [Str "full context"] (if isCallerPage u && selfIdent/="" && not ("#" `T.isInfixOf` u) then u`T.append`"#"`T.append`selfIdent else u,""), Str ")"] else []) ++
                               (if isCallerPage u then [Str " (", Link ("",["link-annotated-not"],[]) [Str "full context"] (if isCallerPage u && selfIdent/="" && not ("#" `T.isInfixOf` u) then u`T.append`"#"`T.append`selfIdent else u,""), Str ")"] else []) ++ -- TODO: do we actually need .link-annotated-not on either of these links?
                               (if not backlinkContextP then [] else [Str ":"])) :
                        (if not backlinkContextP then [] else
                         -- use transclusion to default to display inline the context of the reverse citation, akin to how it would display if the reader popped the link up as a live cross-page transclusion, but without needing to hover over each one.
                         -- NOTE: we skip this for 'author' backlinks, because when the backlink is from the author list, there is nowhere 'inside' the annotation or page to pop up, and indeed, may not even be an annotation. For example, if I create an image file, there will usually not be a description in which my name is linked; there will simply be an 'author: Gwern' metadata field which triggers a link.
                         [BlockQuote [Para [Link ("",
                                                  ["backlink-not", "include-block-context-expanded", "collapsible"]++(if isCallerPage u then ["link-annotated-not"] else ["link-annotated"]),
                                                  let ident = if isCallerPage u && "#" `T.isInfixOf` u then T.drop 1 (T.dropWhile (/='#') u) else selfIdent in if T.null ident then [] else [("target-id",ident)]
                                                )
                                                [Str "[backlink context]"] -- NOTE: matched on by `LinkBacklink.getBackLinkCount`; if this is modified or rendered not 1-per-backlink, update that too.
                                                (u, "")
                                          ]
                                    ]
                         ]
                        )

          ) callers'
       in content

-- TODO: This is very clumsy. There ought to be a better way to check for authorship than compiling & extracting URLs. But I'm not confident in matching on title either... We only have the caller URL here, not the original anchor text. Do we want to allow the author DB to be *bi-directional*? That would mean we couldn't procedurally-generate author URLs.
filterIfAuthored :: Metadata -> T.Text -> [(T.Text,T.Text,T.Text)] -> [(T.Text,T.Text,T.Text)]
filterIfAuthored md caller = filter (\(_,_,url) -> f url)
   where f u = case M.lookup (if isCallerPage u then T.takeWhile (/='#') u else u) md of
                 Nothing -> False
                 Just (_,authors,_,_,_,_,_) -> caller `elem` map (\(a,_,_) -> a) (concatMap Query.extractURL $ Metadata.Author.authorsLinkify authors)

parseAnnotationForLinks :: T.Text -> MetadataItem -> [(T.Text,T.Text)]
parseAnnotationForLinks caller (_,aut,_,_,_,_,abstract) =
  let source = sourcePath caller
      authorURLs = authorsLinkifyAndExtractURLs aut
      targets = map fst $ extractLinkIDsWith backLinksNot source (parseMarkdownOrHTML False abstract)
  in mapMaybe (backlinkEdge source) (authorURLs ++ targets)

parseFileForLinks :: Bool -> FilePath -> IO [(T.Text,T.Text)]
parseFileForLinks mdp file = do
  text <- TIO.readFile file
  let source = fileSourcePath file
      doc@(Pandoc metadata _) = parseMarkdownOrHTML mdp text
      edge (target, ident) = backlinkEdge
        (if mdp && not (T.null ident) then source <> "#" <> ident else source) target
  pure $ case M.lookup "backlink" (unMeta metadata) of
    Just (MetaBool False) -> []
    _ -> mapMaybe edge $ extractLinkIDsWith backLinksNot source doc

-- Query returns (target URL, optional link ID), not (target URL, caller URL).
-- A fragment-only href is a within-document link. Never feed an empty URL to
-- the blacklist, and preserve annotation source fragments such as .pdf#org.
backlinkEdge :: T.Text -> T.Text -> Maybe (T.Text,T.Text)
backlinkEdge caller raw
  | T.null target || T.null caller || T.null (truncateAnchors target) = Nothing
  | C.backlinkBlackList target || C.backlinkBlackList caller = Nothing
  | truncateAnchors target == truncateAnchors caller = Nothing
  | otherwise = Just (target, caller)
  where target = resolveRelative caller (localize raw)

-- A relative link (`[x](gtx-review.md)`, `[x](../gtx-review.md)`) in a local page names a page relative to the *caller's* directory.
-- Used verbatim as a DB key it is wrong twice over: it is not a site path (so the backlink is attached to no page), & one
-- with '..' becomes a backlink file named '..%2Fgtx-review.html', which the site build cannot read back.
-- So resolve it to the absolute path: "/static/build/test/README" + "../gtx-review" → "/static/build/gtx-review".
resolveRelative :: T.Text -> T.Text -> T.Text
resolveRelative caller target
  | T.null target || not ("/" `T.isPrefixOf` caller) = target
  | anyPrefixT target ["/", "#", "$", "!", "mailto:", "irc://", "\8383"] || "://" `T.isInfixOf` target = target
  | otherwise = "/" <> T.intercalate "/" (foldl step [] (T.splitOn "/" (T.dropWhileEnd (/= '/') callerPath <> path))) <> suffix
  where callerPath     = T.takeWhile (\c -> c /= '#' && c /= '?') caller
        (path, suffix) = T.break (\c -> c == '#' || c == '?') target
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
      (base, suffix) = T.break (\c -> c == '#' || c == '?') path
  in if "://" `T.isInfixOf` base then path else fromMaybe base (T.stripSuffix ".md" base) <> suffix

-- filter out links with the 'backlink-not' class. This is for when we want to insert a link, but not have it 'count' as a backlink for the purpose of linking the reader. eg. the 'similar links' which are put into a 'See Also' in annotations - they're not really 'backlinks' even if they are semi-automatically approved as relevant.
backLinksNot :: Inline -> Bool
backLinksNot (Link (_, classes, _) _ _) = "backlink-not" `notElem` classes
backLinksNot _ = True

-- -- for URLs like 'arxiv.org/123#google' or 'doc/reinforcement-learning/2021-foo.pdf#deepmind', we want to preserve anchors; for on-site pages like '/gpt-3#prompt-programming' we want to merge all such anchor links into just callers of '/gpt-3'
isCallerPage :: T.Text -> Bool
isCallerPage = isPagePath . truncateAnchors

truncateAnchors :: T.Text -> T.Text
truncateAnchors = T.takeWhile (/='#')
