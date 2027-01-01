{-# LANGUAGE OverloadedStrings #-}
module GenerateDirectory (directoryArgument, directoryMarkdown, directoryPlan, enoughForAutoTags, filterDbNewest, generateReferenceToPreviousSection,
                          generateSections, generateSections', generateYAMLHeader, listTagged, main, DirectoryCounts(DirectoryCounts),
                          DirectoryHeader(directoryCounts, directoryName, directoryTag, directoryThumbnail, nextPage, DirectoryHeader),
                          DirectoryJob(DirectoryJob), DirectoryThumbnail(DirectoryThumbnail), NewestLimits(NewestLimits)) where

-- Read directories like "doc/iodine/" for its files, as well as any files/links with annotations &
-- the tag 'iodine'; generate a list item with the abstract in a blockquote where available; the
-- full list is then turned into a directory listing, which gets compiled with Hakyll and gets the
-- usual popup annotations. We can then treat directories as 'tags', unifying two
-- apparently-separate systems of organization.
--
-- Very nifty. Much nicer than simply browsing a list of filenames or even the Google search of a
-- directory (mostly showing random snippets).

import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Exception (bracket_)
import Control.Monad (filterM, unless, void, when)
import Data.Containers.ListUtils (nubOrd)
import Data.List (dropWhileEnd, find, isPrefixOf, partition, sort)
import qualified Data.Map as M (empty, filter, filterWithKey, keys, lookup)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T (any, append, drop, dropWhile, dropWhileEnd, elem, init, intercalate, isInfixOf, isPrefixOf, isSuffixOf, null, pack, replace,
                                 stripSuffix, tail, unlines, unpack, Text)
import Numeric.Natural (Natural)
import System.Directory (listDirectory)
import System.Environment (getArgs)
import System.FilePath (normalise, takeFileName)

import Control.Concurrent.Async (mapConcurrently_)

import Text.Pandoc (def, nullAttr, nullMeta, runPure, writeMarkdown, writerExtensions, Block(BulletList, Div, Header, OrderedList, Para), Format(Format),
                    Inline(Code, Emph, Image, Link, RawInline, Space, Span, Str), ListNumberDelim(DefaultDelim), ListNumberStyle(DefaultStyle), Pandoc(Pandoc),
                    PandocError)
import Text.Pandoc.Walk (walk)

import Boundary (doesFileExistT)
import Count (countValue, naturalLimit, positiveSetting, queryLimit)
import GenerateDirectory.Section (allocateSectionIDs, sectionIDFor, uniqueDirectoryEntries, SectionIDs)
import qualified GenerateSimilar as GS (prepareSeriation, readEmbeddings, readListName, readListSortedMagic, sortWithTagPrepared, Embeddings, ListName,
                                        ListSortedMagic, SeriationIndex)
import Image (isImagePath)
import LinkArchive (readArchiveMetadata, ArchiveMetadata)
import LinkAttributes (canonicalDirectoryLink)
import LinkBacklink (fragmentHref, getLinkBibLinkCheck, Fragment)
import LinkID (authorsToCite)
import LinkMetadata as LM (annotateLink, generateAnnotationTransclusionBlock, hasAnnotation, lookupFallback, readLinkMetadataSlow, sortByDateModified,
                           sortByDatePublished, sortItemDateModified, sortItemPathDateCreated)
import LinkMetadataTypes (hasAbstract, metadataMap, metadataRows, Metadata, MetadataItem)
import Metadata.Author (authorCollapse, extractTwitterUsername)
import Metadata.LinkKey (keyText, LinkKey)
import Metadata.YAML (dateScalar, plainAfter, quoted, singleQuoted)
import Path (keyPath, mapPath, pathKey, pathText, toPath, Path)
import Query (extractImages, AnnotationLink(AnnotationLink))
import Tags (abbreviateTag, listTagDirectories, listTagDirectoriesAll)
import Typography (identUniquefy, titleWrap)
import URLParts (dropFragment, hasFragment)
import Utils (anyInfixT, anySuffixT, delete, escapeBareAmpersands, inlinesToText, logError, markdownExtensions, pathDirectory, pathFileName, replace, toPandoc, tshow, writeUpdatedFile, Topic(Markup))

import qualified Config.GenerateSimilar as CGS (minTagAuto)
import qualified Config.Misc as C (cd)

main :: IO ()
main = do C.cd

          dirs <- getArgs
          -- result: '["doc/","doc/ai/","doc/ai/anime/","doc/ai/anime/danbooru/","doc/ai/dataset/", ..., "newsletter/2022/","nootropic/","note/","review/","zeo/"]'
          let (includeNewest, jobs) = directoryPlan dirs

          meta <- readLinkMetadataSlow
          am <- readArchiveMetadata

          -- Special-case directories:
          -- 'newest': the _n_ newest link annotations created
          -- Optimization: if there are only a few arguments, that means we are doing tag-directory development/debugging, and we should skip doing `/doc/newest` since we aren't going to look at it & it would increase runtime.
          when includeNewest $
            generateDirectory True am meta M.empty M.empty [] ["doc/", "doc/newest/", "/"] "doc/newest/"
          -- /blog/, for off-site writings which get generated Markdown file stubs to transclude their annotation, is unique enough that we won't try to make the regular generateDirectory cover that case too; see Blog.hs

          let directoryParallelism = positiveSetting "directoryParallelism" 10

          -- A bounded pool: at most 'directoryParallelism' directories at once, a new one starting as soon as any finishes.
          -- (Fixed batches waited on each batch's slowest directory, like doc/ai/, leaving the other slots idle.)
          unless (null jobs) $ do
            ldb <- GS.readListName
            sortDB <- GS.readListSortedMagic
            edb <- GS.readEmbeddings
            let index = GS.prepareSeriation edb
            slots <- newQSem (queryLimit directoryParallelism)
            index `seq` mapConcurrently_
              (bracket_ (waitQSem slots) (signalQSem slots) . generateDirectoryIndexed getLinkBibLinkCheck False am meta ldb sortDB index)
              jobs

-- Directory & file names are `Text` here, like the links & tags they are matched against & the page they are written into;
-- they are `FilePath`s only for the file-system calls (`listDirectory`, `doesFileExist`, the final write).

-- One writer per normalized destination. Neighbors come from the same
-- ordered list as the worker queue, including the two boundary cases.
data DirectoryJob = DirectoryJob (Maybe T.Text) T.Text (Maybe T.Text) deriving (Eq, Show)

neighbors :: [T.Text] -> [DirectoryJob]
neighbors [] = []
neighbors ds@(_:rest) = zipWith3 DirectoryJob (Nothing : map Just ds) ds (map Just rest ++ [Nothing])

directoryPlan :: [FilePath] -> (Bool, [DirectoryJob])
directoryPlan ["--fast"] = (True, [])
directoryPlan args =
  let unique = sort $ nubOrd $ map (T.pack . directoryArgument . normalise) args -- OK: CLI arguments
      ordinary = filter (\d -> d /= "doc/newest/" && d /= "blog/") unique
  in (length unique > 5 || elem "doc/newest/" unique, neighbors ordinary)

-- A tag-directory as named on the command line → 'doc/ai/': with exactly 1 trailing slash, and without a leading './'
-- or a final 'index'/'index.md' component (so the directory may be named by its index page).
-- Only the final component is examined: an interior component which happens to be called 'index.md' is left alone.
-- (The trailing slash used to be added first, so that 'doc/ai/index' became 'doc/ai/index/', which is not a directory.)
directoryArgument :: FilePath -> FilePath
directoryArgument dir = let relative = replace "//" "/" (if "./" `isPrefixOf` dir then drop 2 dir else dir)
                            bare     = dropWhileEnd (== '/') relative
                            parent   = case takeFileName bare of
                                         "index"    -> dropWhileEnd (== '/') (dropEnd 5 bare)
                                         "index.md" -> dropWhileEnd (== '/') (dropEnd 8 bare)
                                         _          -> bare
                        in parent ++ "/"
  where dropEnd n xs = take (length xs - n) xs

generateDirectory :: Bool -> ArchiveMetadata -> Metadata -> GS.ListName -> GS.ListSortedMagic -> GS.Embeddings -> [T.Text] -> T.Text -> IO ()
generateDirectory = generateDirectoryWith getLinkBibLinkCheck

-- Inject the bibliography lookup so fixtures can run outside the site's ~/wiki root.
generateDirectoryWith :: (LinkKey -> IO (Maybe Fragment)) -> Bool -> ArchiveMetadata -> Metadata -> GS.ListName -> GS.ListSortedMagic -> GS.Embeddings -> [T.Text] -> T.Text -> IO ()
generateDirectoryWith lookupBib newestp am md ldb sortDB edb dirs current =
  case find (\(DirectoryJob _ d _) -> d == current) (neighbors $ nubOrd dirs) of
    Just job -> generateDirectoryIndexed lookupBib newestp am md ldb sortDB (GS.prepareSeriation edb) job
    Nothing -> fail ("Directory absent from navigation list: " ++ show current)

generateDirectoryIndexed :: (LinkKey -> IO (Maybe Fragment)) -> Bool -> ArchiveMetadata -> Metadata -> GS.ListName -> GS.ListSortedMagic -> GS.SeriationIndex -> DirectoryJob -> IO ()
generateDirectoryIndexed linkBibLookup newestp am md ldb sortDB index (DirectoryJob before dir'' after) = do

  -- remove the tag for *this* directory; it is redundant to display 'cat/psychology/drug/catnip' on every doc/link inside '/doc/cat/psychology/drug/catnip/index.md', after all.
  let tagSelf = if dir'' == "doc/" then "" else T.init $ delete "doc/" dir'' -- "doc/cat/psychology/drug/catnip/" → 'cat/psychology/drug/catnip'

  -- for the arabesque navbar 'previous'/'next', we want to fill more useful than the default values, but also not be too redundant with the up/sideways/downwards tag-directory links; so we pass in the (lexicographically) sorted list of all tag-directories being created this run, and try to provide previous/next links to the 'previous' and the 'next' directory, which may be a parent, sibling, or nothing at all.
  -- so eg. /doc/cryonics/index will point to `previous: /doc/crime/terrorism/index \n next: /doc/cs/index`
  -- actual subdirectories:
  let parentDirectory = pathDirectory $ pathDirectory dir''
  let parentDirectory' = if parentDirectory == "." then "/index" else "/" <> parentDirectory <> "/index"
  direntries <- fmap (map T.pack . filter (/="index.md")) $ -- filter out self -- OK: directory entries
                listDirectory (T.unpack dir'') -- OK: a directory
  let direntries' = sort $ map (\entry -> "/"<>dir''<>entry) direntries

  -- subset the Metadata database down to just the relevant entries for this particular tag-directory
  -- handle the special-case of 'newest', which is a meta-tag-directory, so we need to process it down before passing it to `listTagged` (which needs to do a ton of I/O work)
  let md' = if not newestp then md else filterDbNewest NewestLimits { newestSelf = 10, newestAnnotations = 50, newestLinks = 50 } md
  tagged <- listTagged linkBibLookup newestp md' (T.init dir'')

  -- We allow tags to be cross-listed, not just children.
  -- So '/doc/exercise/index' can be tagged with 'longevity', and it'll show up in the Directory section (not the Files/me section!) of '/doc/longevity/index'.
  -- This allows cross-references without requiring deep nesting—'longevity/exercise' might seem OK enough (although it runs roughshod over a lot of the links in there...), but what about if there was a third? Or fourth?
  let isTagIndex f = "/doc/" `T.isPrefixOf` f && "/index" `T.isSuffixOf` f
  let taggedDirs = sort $ filter (\f -> isTagIndex f && f `notElem` direntries') $ map (\(f,_,_) -> pathText f) tagged -- O(n) OK: 1 directory listing

  -- we suppress what would be duplicate entries in the File/me section
  let taggedAll  = filter (\(f,_,_) -> not (isTagIndex (pathText f))) tagged

  dirsChildren   <- listTagDirectoriesAll [dir'']
  dirsSeeAlsos   <- fmap (filter (`notElem` dirsChildren)) $ listTagDirectories False taggedDirs

  triplets  <- listFiles linkBibLookup md' direntries'

  -- Classify physical files and cross-tagged entries together. Untitled own works
  -- remain in the ordinary list so they reach Miscellaneous instead of disappearing.
  let (own, others) = partition (\(_, (t,aut,_,_,_,_,_), _) -> t /= "" && aut `anyInfixT` ["Gwern", "gwern"]) $
        uniqueDirectoryEntries (triplets ++ taggedAll)
  let linksSelf = sortByDateModified own  -- newest first, to show recent additions
  let sorter = if newestp then sortByDateModified else sortByDatePublished
  let linksAll  = sorter others
  -- split into WP vs non-WP:
  let (linksWP,links) = partition (\(f,_,_) -> "wikipedia.org/wiki/" `T.isInfixOf` pathText f) linksAll

  when (not newestp && 0 == sum [length dirsChildren, length dirsSeeAlsos, length triplets, length linksAll, length linksSelf]) $ error $ "GenerateDirectory.generateDirectoryIndexed: non-'newest' tag contained no directory children, see-also tags, files, annotations, or links? This would appear to be a meaningless tag; remove or populate it! : " ++ " : " ++ show dir''

  -- walk the list of observed links and if they do not have an entry in the annotation database, try to create one now before doing any more work:
  Prelude.mapM_ (\(l,_,_) -> case M.lookup (pathKey l) md' of
                         Nothing -> void $ annotateLink md' (AnnotationLink l "")
                         _ -> return ()
        ) links

  -- a very long List can be hard to browse, and doesn't provide a useful ToC. If we have titles, we can use those as section headers.
  -- (Entries without even a title must be squashed into a list and chucked at the end.)
  let selfTitledLinks = map (\(f,a,_) -> (f,a)) $ filter (\(_,(t,_,_,_,_,_,_),_) -> t /= "") linksSelf
  let titledLinks     = map (\(f,a,_) -> (f,a)) $ filter (\(_,(t,_,_,_,_,_,_),_) -> t /= "") links
  let untitledLinks   = map (\(f,a,_) -> (f,a)) $ filter (\(_,(t,_,_,_,_,_,_),_) -> t == "") links
  titledLinksSorted <-
    if newestp || not (enoughForAutoTags titledLinks)
    then return []
    -- sort-by-magic: NOTE: we skip clustering on the /doc/newest virtual-tag because by being so heterogeneous, the clusters are garbage compared to clustering within a regular tag, and can't be handled heuristically reasonably.
    else GS.sortWithTagPrepared index ldb sortDB md' tagSelf titledLinks

  let sectionIDs = allocateSectionIDs md (selfTitledLinks ++ titledLinks)
  let selfLinksSection = generateSections' sectionIDs am 2 selfTitledLinks
  let titledLinksSections   = generateSections sectionIDs am titledLinks titledLinksSorted (map (\(f,a,_) -> (f,a)) linksWP)
  let untitledLinksSection  = generateListItems am untitledLinks

  -- take the first image as the 'thumbnail', and preserve any caption/alt text and use as 'thumbnail-text'
  let imageFirst = take 1 $ filter safeSVGNot $ -- SVGs break as page thumbnails in many previews, so we exclude them
        concatMap (\(p,(_,_,_,_,_,_,abstract),_) ->
                     if isImagePath (pathText p) then [Image nullAttr [] (pathText p,"")] else extractImages $ toPandoc abstract) $ sortByDateModified $ linksSelf ++ links

  thumbnail <- case imageFirst of
    [] -> pure Nothing
    img:_ -> do
      let path = safeImageExtractURL img
      unless ("/" `T.isPrefixOf` path) $
        fail ("Invalid directory thumbnail " ++ show path ++ " in " ++ show dir'')
      pure $ Just $ DirectoryThumbnail (toPath path) (T.replace "fig:" "" $ safeImageExtractCaption img)

  let dates = getDatesModified (linksSelf ++ linksAll)
      header = generateYAMLHeader DirectoryHeader
        { directoryName = dir'', parentPage = parentDirectory', directoryTag = tagSelf
        , previousPage = indexPath <$> before, nextPage = indexPath <$> after
        , firstDate = minimum dates, lastDate = maximum dates
        , directoryCounts = DirectoryCounts
            { relatedCount = fromIntegral (length dirsChildren) + fromIntegral (length dirsSeeAlsos)
            , annotationCount = fromIntegral (length titledLinks), linkCount = fromIntegral (length untitledLinks) }
        , directoryThumbnail = thumbnail }
  let sectionDirectoryChildren = generateDirectoryItems (Just parentDirectory') dir'' dirsChildren
  let sectionDirectorySeeAlsos = generateDirectoryItems Nothing dir'' dirsSeeAlsos
  let sectionDirectory = Div (sectionAnchor RelatedTags, ["directory-indexes", "columns"], []) [BulletList $ sectionDirectoryChildren ++ sectionDirectorySeeAlsos]

  -- A tag index may have an optional Markdown essay/page explaining it, serving as an 'abstract' or summary; if it does, that is located at `/$TAG/abstract.md`, and we transclude it at runtime. If there is no such abstract, then we fall back to checking for an entire top-level essay of the same name, `/basename($TAG)`, but that would be far too long to transclude as a whole, so we transclude only its abstract (by transcluding the annotation) in that case.
  -- (If we desire to transclude an annotation but the top-level essay file does not exactly coincide with the tag-name, then the workaround is to simply create a `/$TAG/abstract.md` which contains only a .include-annotation link in it.)
  abstract <- if not ("doc/" `T.isPrefixOf` dir'') then return [] else
                do let tagBase = pathFileName $ T.dropWhileEnd (=='/') dir'' -- 'doc/cat/psychology/catnip/' -> 'catnip'
                   let abstractf = "/" <> dir'' <> "abstract" --- construct absolute path in the final website, '/doc/cat/psychology/catnip/abstract'
                   abstractp <- doesFileExistT (T.tail abstractf <> ".md") -- check existence of (relative) file
                   essayp    <- doesFileExistT (tagBase <> ".md") -- ie. './catnip.md'
                   return $ if abstractp then [Div ("manual-annotation", ["abstract-small", "abstract-tag-directory"], []) [Para [Link ("", ["include-content-core", "include-strict", "link-page"], [])
                                                                                                                             [Str "[page summary]"] (abstractf, "Transclude link for " <> dir'' <> " tag-abstract page.")]]]
                            else if essayp then [Div ("manual-annotation", ["abstract-small", "abstract-tag-directory"], []) [Para [Link ("", ["include-annotation", "include-strict"], []) [Str "[essay on this tag topic]"] ("/" <> tagBase, "Transclude link for " <> dir'' <> " annotation of essay on this topic.")]]]
                                 else []

  let linkBibList = generateLinkBibliographyItems [(u,item,frag) | (u,item,Just frag) <- links]

  let body = abstract ++

             [Header 1 nullAttr [Str "See Also"]] ++ [sectionDirectory] ++

             (if null selfLinksSection then [] else
                [Para []] ++
                 [Header 1 ("", ["display-pop-not"], []) [Str "Gwern"]] ++
                 selfLinksSection) ++

             (if null titledLinksSections then [] else
                 -- NOTE: we need a <h1> for proper hierarchical tree, but that <h1> uses up a lot of visual space in popups/popovers, and we can't just suppress *all* first-<h1>s, we only want to suppress the ones on directory/tag pages. So we define a new class 'display-pop-not', and the CSS (in default.css's popups section) will suppress that in popups/popovers.
                 [Para []] ++
                 [Header 1 ("", ["display-pop-not"], []) [Str "Links"]] ++
                 titledLinksSections) ++

             (if null untitledLinks then [] else
                 Header 1 nullAttr [Str "Miscellaneous"] :
                 [untitledLinksSection]) ++

               (if null linkBibList then [] else
                 Para [] : Header 1 ("link-bibliography-section", [], []) [Str "Bibliography"] :
                 linkBibList)

  let document = Pandoc nullMeta body
  let p = directoryMarkdown $
           walk identUniquefy $ walk (hasAnnotation md') document  -- global rewrite to de-duplicate all of the inserted URLs

  case p of
    Left e   -> logError Markup "generateDirectoryIndexed" "could not render the directory index as Markdown" [dir'', tshow e]
    -- compare with the old version, and update if there are any differences:
    Right p' -> do let contentsNew = header `T.append` p'
                   writeUpdatedFile "directory" (T.unpack (dir'' <> "index.md")) contentsNew -- OK: a file
  -- putStrLn $ "dir'' done: " ++ dir''
  where safeSVGNot :: Inline -> Bool
        safeSVGNot (Image _ _ (f,_)) = not (".svg" `T.isInfixOf` f)
        safeSVGNot x = error $ "GenerateDirectory.generateDirectory: safeSVGNot: passed an Inline which was not an Image, which should be impossble. Original: " ++ show x

        safeImageExtractURL :: Inline -> T.Text
        safeImageExtractURL (Image _ _ (imagelink,_)) = imagelink
        safeImageExtractURL x = error $ "GenerateDirectory.generateDirectory: safeImageExtractURL: passed an Inline which was not an Image, which should be impossble. Original: " ++ show x

        safeImageExtractCaption :: Inline -> T.Text
        safeImageExtractCaption (Image _ caption (_,altText)) = let captionText = inlinesToText caption in if captionText /= "" then captionText else if altText /= "" then altText else ""
        safeImageExtractCaption x = error $ "GenerateDirectory.generateDirectory: safeImageExtractCaption: passed an Inline which was not an Image, which should be impossble. Original: " ++ show x

-- we have 3 kinds of entries for a tag-directory: entries written by me, annotations, and partials/links; for /doc/newest, we want to take the 'newest' but set different limits: I don't write new essays nearly as often as I add new annotations or links, so we can't just take _n_ of each.
-- And for new essays, but not annotations/links, we want to use a broader definition of 'new' to include *modified*: as modified >= created, we just use modification time instead
-- Own works need a title for their section heading, but not an abstract (eg. reports and comics).
-- Keep them out of the general link quota so the three limits remain independent.
data NewestLimits = NewestLimits
  { newestSelf :: Natural, newestAnnotations :: Natural, newestLinks :: Natural }

filterDbNewest :: NewestLimits -> Metadata -> Metadata
filterDbNewest limits md =
  let
      mdEligible = M.filterWithKey (\key _ -> let p = keyText key in not ("/index" `T.isSuffixOf` p || "/newsletter/" `T.isPrefixOf` p || "/lorem" `T.isPrefixOf` p || "/style-guide-" `T.isPrefixOf` p || "/changelog" `T.isPrefixOf` p)) md
      mdAnnotated = M.filter (\(_,_,_,_,_,_,abst) -> hasAbstract abst) mdEligible
      selfs      = take (naturalLimit $ newestSelf limits) $ sortItemDateModified $ filter (\(p,(t,aut,_,_,_,_,_)) -> t /= "" && aut `anyInfixT` ["Gwern", "gwern"] && not (hasFragment (pathText p))) $ metadataRows mdEligible

      annotations = take (naturalLimit $ newestAnnotations limits) $ sortItemPathDateCreated $ metadataRows $
                    M.filter (\(_,aut,_,_,_,_,_) -> not (aut `anyInfixT` ["Gwern", "gwern"])) mdAnnotated
      links       = take (naturalLimit $ newestLinks limits) $ sortItemPathDateCreated $ metadataRows $
                    M.filter (\(_,aut,_,_,_,_,abst) -> not (hasAbstract abst) && not (aut `anyInfixT` ["Gwern", "gwern"])) md
  in metadataMap $ selfs ++ annotations ++ links

generateLinkBibliographyItems :: [(Path,MetadataItem,Fragment)] -> [Block]
generateLinkBibliographyItems [] = []
generateLinkBibliographyItems items = [OrderedList (1, DefaultStyle, DefaultDelim) $ map generateLinkBibliographyItem items]
generateLinkBibliographyItem :: (Path,MetadataItem,Fragment) -> [Block]
generateLinkBibliographyItem (f,(t,aut,_,_,_,_,_),lb)  =
  let f'
        | "http" `T.isPrefixOf` pathText f = pathText f
        | "index" `T.isSuffixOf` pathText f = pathDirectory (pathText f)
        | otherwise = pathFileName (pathText f)
      authorSpan  = authorCollapse (pathText f) aut
      author = if aut=="" then []
               else
                 [Str ",", Space] ++ authorSpan -- NOTE: no ':' as usual after the author in an annotation transclusion, because the link-bibliography will be its own section header with a ':' in it so would be redundant here.
      -- I skip date because files don't usually have anything better than year, and that's already encoded in the filename which is shown
  in
    let
        link = if t=="" then Link nullAttr [Code nullAttr f'] (pathText f, "") : author
               else Code nullAttr f' : Str ":" : Space : Link nullAttr [RawInline (Format "html") (Typography.titleWrap t)] (pathText f, "") : author
    in [Para link, Para [Span ("", ["collapse", "tag-index-link-bibliography-block"], []) [Link ("",["id-not", "include-even-when-collapsed"],[]) [Str "link-bibliography"] (pathText (fragmentHref lb),"Directory-tag link-bibliography for link " `T.append` pathText f)]]]

-- Order only the final links, after annotation and ID assignment.
directoryMarkdown :: Pandoc -> Either PandocError T.Text
directoryMarkdown = runPure . writeMarkdown def{writerExtensions = markdownExtensions} . walk canonicalDirectoryLink

-- DirectoryJob supplies the normalized directory with its trailing slash.
-- The display tag can be abbreviated or empty and is never a route.
indexPath :: T.Text -> Path
indexPath d = toPath ("/" <> T.dropWhile (=='/') d <> "index")

data CountSection = RelatedTags | Annotations | Miscellaneous

sectionAnchor :: CountSection -> T.Text
sectionAnchor RelatedTags = "see-alsos"
sectionAnchor Annotations = "links"
sectionAnchor Miscellaneous = "miscellaneous"

data DirectoryCounts = DirectoryCounts
  { relatedCount, annotationCount, linkCount :: Natural }

data DirectoryThumbnail = DirectoryThumbnail Path T.Text

data DirectoryHeader = DirectoryHeader
  { directoryName, parentPage, directoryTag :: T.Text
  , previousPage, nextPage :: Maybe Path
  , firstDate, lastDate :: T.Text
  , directoryCounts :: DirectoryCounts
  , directoryThumbnail :: Maybe DirectoryThumbnail
  }

generateYAMLHeader :: DirectoryHeader -> T.Text
generateYAMLHeader h = T.unlines $
  [ "---"
  , "title: " <> singleQuoted ("‘" <> label <> "’ " <> kind)
  , "description: " <> quoted description
  ] ++ image ++
  [ "created: " <> dateScalar (firstDate h)
  , "modified: " <> dateScalar (lastDate h)
  , "status: in progress"
  ] ++ ["previous: " <> pathScalar (pathText p) | Just p <- [previousPage h]]
    ++ ["next: " <> pathScalar (pathText p) | Just p <- [nextPage h]] ++
  [ "confidence: log", "importance: 0", "css-extension: dropcaps-not"
  , "index: True", "backlink: False", "...\n" ]
  where
    d = directoryTag h
    label = if T.null d then "docs" else abbreviateTag (T.replace "doc/" "" d)
    kind = if "doc/" `T.isPrefixOf` directoryName h then "tag" else "directory"
    pathScalar = plainAfter ["/"]
    image = case directoryThumbnail h of
      Nothing -> []
      Just (DirectoryThumbnail path caption) ->
        ["thumbnail: " <> pathScalar (pathText path), "thumbnail-text: " <> singleQuoted caption, "thumbnail-css: \"outline\""]
    counts = directoryCounts h
    sections = [(n,section,noun) | (n,section,noun) <-
                 [(relatedCount counts,RelatedTags,"related tag"), (annotationCount counts,Annotations,"annotation"),
                  (linkCount counts,Miscellaneous,"link")], n /= 0]
    base = pathText (indexPath (directoryName h)) <> "#"
    item (n,section,noun) = tshow n <> " <a class='icon-not' href='" <> base <> sectionAnchor section <> "'>" <>
                            noun <> (if n == 1 then "" else "s") <> "</a>"
    -- Preserve the existing list punctuation when both the related tags
    -- and annotations are present. A lone link count needs no conjunction.
    summary = case map item sections of
      [] -> ""
      [a] -> a
      [a,b] | linkCount counts > 0 -> a <> " & " <> b
      [a,b,c] -> a <> ", " <> b <> ", & " <> c
      xs -> T.intercalate ", " xs
    description = "Bibliography for " <> kind <> " <code>" <> (if T.null d then "docs" else d) <> "</code>" <>
       (if T.null summary then "" else ", most recent first: " <> summary) <>
       " (<a href='" <> parentPage h <> "' class='link-page link-tag directory-indexes-upwards link-annotated' data-link-icon='arrow-up-left' data-link-icon-type='svg' rel='tag' title='Link to parent directory'>parent</a>)."

listFiles :: (LinkKey -> IO (Maybe Fragment)) -> Metadata -> [T.Text] -> IO [(Path,MetadataItem,Maybe Fragment)]
listFiles linkBibLookup m direntries' = do
                   files <- filterM (doesFileExistT . T.tail) direntries'
                   let files'          = (sort . filter (\f -> not $ anySuffixT f ["index", ".tar", ".webm-poster.jpg", ".mp4-poster.jpg", "-poster-large.jpg"]) . map (\f -> fromMaybe f (T.stripSuffix ".md" f)) . filter (not . T.elem '#')) files
                   let fileAnnotationsMi = map (lookupFallback m . toPath) files'
                   -- NOTE: files may be annotated only under a hash, eg. '/doc/ai/scaling/hardware/2021-norrie.pdf#google'; so we can't look for their backlinks/similar-links under '/doc/ai/scaling/hardware/2021-norrie.pdf', but we ask 'lookupFallback' for the best reference; 'lookupFallback' will tell us that '/doc/ai/scaling/hardware/2021-norrie.pdf' → `('/doc/ai/scaling/hardware/2021-norrie.pdf#google',_)`. This is also true of PDF page-anchors.
                   linkbiblios  <- mapM (linkBibLookup . pathKey . fst) fileAnnotationsMi

                   return $ zipWith (\(a,b) c -> (a,b,c)) fileAnnotationsMi linkbiblios

-- Fetch URLs/file 'tagged' with the current directory but not residing in it.
--
-- tags are only in "doc/*", so "haskell/" etc. is out. Tags drop the doc/ prefix, and we want to avoid
-- the actual files inside the current directory, because they'll be covered by the `listFiles` version, of course.
-- Only immediate files are covered there; sibling prefixes and explicitly tagged descendants must remain.
listTagged :: (LinkKey -> IO (Maybe Fragment)) -> Bool -> Metadata -> T.Text -> IO [(Path,MetadataItem,Maybe Fragment)]
listTagged linkBibLookup newestp m dir = if not ("doc/" `T.isPrefixOf` dir) then return [] else
                   let dirTag = delete "doc/" dir
                       ownDirectory = "/" <> dir in
                     -- (the tag is tested first: nearly every record fails it, and so never has its key unpacked & split into a directory)
                     let tagged = if newestp then m else M.filterWithKey (\u (_,_,_,_,_,tgs,_) -> dirTag `elem` tgs && pathDirectory (dropFragment (keyText u)) /= ownDirectory) m in -- O(n) OK: 1 item's tags
                       do let files = nubOrd $ map (truncateAnchors . keyPath) $ M.keys tagged
                          let fileAnnotationsMi = map (lookupFallback m) files
                          linkbiblios <- mapM (linkBibLookup . pathKey . fst) fileAnnotationsMi
                          return $ zipWith (\(a,b) c -> (a,b,c)) fileAnnotationsMi linkbiblios
  where
    -- for essays, not files/links, drop section anchors to look up/link:
    truncateAnchors :: Path -> Path
    truncateAnchors str = if T.any (=='.') (pathText str) then str else mapPath dropFragment str

getDatesModified :: [(Path,MetadataItem,Maybe Fragment)] -> [T.Text]
getDatesModified [] = ["N/A"]
getDatesModified items = let results = filter (not . T.null) $ map (\(_,(_,_,_,date',_,_,_),_) -> date') items
                         in if null results then getDatesModified [] else results

generateDirectoryItems :: Maybe T.Text -> T.Text -> [T.Text] -> [[Block]]
generateDirectoryItems parent current ds =
  -- all directories have a parent directory with an index (eg. /doc/index has the parent /index), so we always link it.
  -- (We pass in the parent path to write an absolute link instead of the easier '../' relative link, because relative links break inside popups.)
      -- for directories like ./doc/statistics/ where there are 9+ subdirectories, we'd like to multi-column the directory section to make it more compact (we can't for annotated files/links because there are so many annotations & they are too long to work all that nicely):
     parent'' ++ filter (not . null) (map generateDirectoryItem ds)
 where
       parent'' = case parent of
                     Nothing -> []
                     Just p -> let parentName | p == "/index" = [Str " (homepage)"]
                                              | p == "/doc/index" = [Str " (all tags)"]
                                              | otherwise = [Str " (‘", Emph [RawInline (Format "html") (abbreviateTag (T.drop 5 (pathDirectory p)))], Str "’ tag)"]
                                in
                                                  [[Para [Span nullAttr [Link ("",
                                                               ["link-tag", "directory-indexes-upwards"],
                                                               [("rel","tag")]
                                                             )
                                                               (Str "Parent":parentName) (p, "Link to parent directory '" `T.append` T.tail (pathDirectory p) `T.append` "/' (ascending)")]]]]

       generateDirectoryItem :: T.Text -> [Block]
       -- arrow symbolism: subdirectories are 'down' (prefix because it's 'inside'), while the parent directory is 'up' (handled above); cross-linked directories (due to tags) are then 'out and to the right' (suffix because it's 'across')
       generateDirectoryItem d = let downP = directoryPrefixDown current d
                                     nameShort = delete "/doc/" $ pathDirectory d
                                     (nameDisplayed,parenthetical) = if parent == Just "/index" then abbreviateTagLongForm nameShort else (abbreviateTag nameShort, [])
                                 in
                                   [Para (Link ("",
                                               ["link-tag", if downP then "directory-indexes-downwards" else "directory-indexes-sideways"],
                                               [("rel","tag")]
                                             )
                                               [Emph [RawInline (Format "html") nameDisplayed]] (d, "")
                                           : parenthetical)
                                 ]
       directoryPrefixDown :: T.Text -> T.Text -> Bool
       directoryPrefixDown currentd d' = ("/"<>currentd) `T.isPrefixOf` d'

       abbreviateTagLongForm :: T.Text -> (T.Text, [Inline])
       abbreviateTagLongForm dir = ("<code>" `T.append`   dir `T.append` "</code>",
                                    [Space, RawInline (Format "html") $ "<span class=\"doc-index-tag-short\">" `T.append` abbreviateTag dir `T.append` "</span>"])

-- for links without a full annotation:
generateListItems :: ArchiveMetadata -> [(Path, MetadataItem)] -> Block
generateListItems am p = BulletList (map (\(f,a) -> LM.generateAnnotationTransclusionBlock am (f,a)) p)

-- Apply the same minimum to titled links before clustering and to clusters before display.
enoughForAutoTags :: [a] -> Bool
enoughForAutoTags xs = fromIntegral (length xs) >= countValue CGS.minTagAuto

generateSections :: SectionIDs -> ArchiveMetadata -> [(Path, MetadataItem)] -> [(T.Text,[(Path, MetadataItem)])] -> [(Path, MetadataItem)] -> [Block]
generateSections sectionIDs am links linksSorted linkswp = (if null links then [] else annotated) ++
                                                (if enoughForAutoTags linksSorted then sorted else []) ++
                                                (if null linkswp then [] else wp)
    where annotated = generateSections' sectionIDs am 2 links
          sorted
            = [Header 2 nullAttr
                 [Str "Sort By Magic"]] ++
                 [Div ("",[],[("demo-type", "sort-by-magic-preface")])
                   [Para [Str "Annotations sorted by machine learning into ", Link nullAttr [Str "inferred 'tags'"] ("/design#future-tag-features",""), Str ". This provides an alternative way to browse: instead of by ", Emph [Str "date"], Str " order, one can browse in ", Emph [Str "topic"], Str " order. The 'sorted' list has been automatically clustered into multiple sections & auto-labeled for easier browsing."],
                    Para [Str "Beginning with the newest annotation, it uses the embedding of each annotation to attempt to create a list of nearest-neighbor annotations, creating a progression of topics. For more details, see the link."]
                   ]
                 ] ++
                 concatMap (generateReferenceToPreviousSection sectionIDs) linksSorted
          wp
            = [Header 2 ("titled-links-wikipedia", ["collapse"], []) -- even 1 WP article transclude can be gigantic (especially with all the tables/infoboxes), so we won't use a heuristic like 'collapse if >3 entries'; we will always collapse them. We will instead tell the user how many there are, similar to lb/bl/sl, so they can better decide if they want to browse tagged WP articles or not.
                 [Str ("Wikipedia (" <> tshow (length linkswp) <> ")")],
               OrderedList (1, DefaultStyle, DefaultDelim)
                 (map (LM.generateAnnotationTransclusionBlock am) linkswp)]

-- for the sorted-by-magic links, they all are by definition already generated as a section; so instead of bloating the page & ToC with even more sections, let's just generate a transclude of the original section!
generateReferenceToPreviousSection :: SectionIDs -> (T.Text, [(Path, MetadataItem)]) -> [Block]
generateReferenceToPreviousSection sectionIDs (tag,items) = Header 3 ("", ["collapse"], [("title","Machine-generated tag name for the following cluster of links.")]) [Code nullAttr (if tag == "" then "N/A" else tag)] :
                                             concatMap (\(f,_) ->
                                                      let sectionID = "#" `T.append` sectionIDFor sectionIDs f
                                                      in [Para [Link ("", ["include", "include-even-when-collapsed"], []) [Str "[see previous entry]"] (sectionID, "")]]
                                                       ) items
generateSections' :: SectionIDs -> ArchiveMetadata -> Int -> [(Path, MetadataItem)] -> [Block]
generateSections' sectionIDs am headerLevel = concatMap (\(f,a@(t,aut,dt,_,_,_,_)) ->
                                let sectionID = sectionIDFor sectionIDs f
                                    authorShort = authorsToCite f aut dt
                                    -- for tag-directory purposes (but nowhere else), we simplify tweet titles to just 'USER @ DATE' if possible.
                                    sectionTitle = if "https://x.com/" `T.isPrefixOf` pathText f then twitterTitle (pathText f) dt else
                                                     Typography.titleWrap t <>
                                                     (if authorShort=="" then "" else ", " <> authorShort)
                                in
                                 Header headerLevel (sectionID, [], []) [RawInline (Format "html") (escapeBareAmpersands sectionTitle)]
                                 : LM.generateAnnotationTransclusionBlock am (f,a))
   where twitterTitle u dte = let username = extractTwitterUsername u in username <> (if T.null dte then "" else " @ " <> dte)
