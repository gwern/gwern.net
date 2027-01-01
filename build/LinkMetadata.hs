{- LinkMetadata: module for generating Pandoc links which are annotated with metadata, which can
                    then be displayed to the user as 'popups' by /static/js/popups.js. These popups can be excerpts,
                    abstracts, article introductions etc., and make life much more pleasant for the reader—hover over
                    link, popup, read, decide whether to go to link.
                    The popups are stored as HTML snippets. (TODO: turn into JSON snippets <https://github.com/gwern/gwern.net/issues/56>)
Author: Gwern Branwen
Date: 2019-08-20
When:  Time-stamp: "2026-06-20 23:35:53 gwern"
License: CC-0
-}

{-# LANGUAGE OverloadedStrings #-}
module LinkMetadata (addCanPrefetch, addPageLinkWalk, addRecentlyChanged, annotateLink, annotationSizeDB, annotationWorthWriting, authorLooksDated,
                     authorLooksMangled, authorLooksScraped, authorsSingleWord, auxiliaryControls, checkReferenceIDs, cleanAbstractsHTML,
                     createAnnotationLinks, directoryMatch, filesizeSpan, generateAnnotationTransclusionBlock, generateFileTransclusionBlock,
                     hasAnnotation, hasAnnotationOrIDInline, hasAnnotationPage, hasAnnotationPageWith, isPagePath, localSizeFile, lookupFallback,
                     overlongURLs, readGTXFast, readLinkMetadata, readLinkMetadataAndCheck, readLinkMetadataSlow, readLinkMetadataWithAuthors,
                     readMetadataURLs, rescrapeGTX, rescrapeMediaGTX, sortByDateModified, sortByDatePublished, sortItemDateModified, sortItemPathDate,
                     sortItemPathDateCreated, sortItemPathDateModified, staleAnnotationControls, titleHasTeX, updateGwernEntries,
                     walkAndUpdateLinkMetadata, writeAnnotationFragments, writeWithControlChecks, AuxLinks(AuxLinks),
                     DirectoryMatch(AmbiguousFragments, ExactItem, MissingItem, UniqueFragment), Metadata) where

import Control.Concurrent.MVar (modifyMVar, newMVar, MVar)
import Control.Exception (onException)
import Control.Monad (foldM_, unless, void, when, (<=<))
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Char (isAlpha, isDigit, isNumber, isPunctuation)
import Data.Containers.ListUtils (nubOrd)
import Data.Function (on)
import Data.List (groupBy, sort, sortBy, (\\))
import qualified Data.Map.Strict as M (dropWhileAntitone, elems, empty, filter, filterWithKey, findWithDefault, fromList, fromListWith, keys, keysSet, lookup,
                                       map, member, toList, union, Map, (!))
import Data.Maybe (isJust, isNothing)
import Data.Ratio ((%))
import qualified Data.Set as Set (fromList, member, null)
import qualified Data.Text as T (any, append, breakOnEnd, compareLength, count, drop, dropEnd, dropWhileEnd, elem, head, intercalate, isInfixOf, isPrefixOf, isSuffixOf,
                                 last, length, map, null, replace, singleton, span, splitOn, stripPrefix, tail, take, takeEnd, toLower, uncons, unlines,
                                 unpack, unwords, words, Text)
import qualified Data.Text.IO as TIO (readFile)
import Numeric.Natural (Natural)
import System.Directory (doesDirectoryExist, doesFileExist, getFileSize, removeFile)
import System.FilePath (takeDirectory, takeFileName)
import System.IO.Error (isDoesNotExistError, tryIOError)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (deviceID, fileID, fileSize, getFileStatus, modificationTimeHiRes, statusChangeTimeHiRes)

import qualified Control.Monad.Parallel as Par (mapM, mapM_) -- monad-parallel

import Text.Show.Pretty (ppShow)

import Network.URI (isURIReference)
import Text.HTML.TagSoup (parseTags, Tag(TagOpen))

import Text.Pandoc (nullAttr, nullMeta, runPure, writeHtml5String, Attr, Block(BlockQuote, Div, Para, RawBlock), Format(Format),
                    Inline(Code, Image, Link, RawInline, Space, Span, Str, Strong), Pandoc(..), Target)
import Text.Pandoc.Walk (walk, walkM)

import Annotation (probeLink, resolveProbe, storedTarget, ProbedLink)
import Annotation.Gwernnet (mergeRefresh, refreshEssay)
import Annotation.PDF (isPDFSoftwareAuthor)
import Annotation.Probe (AnnotationOutcome(..), ProbeResult(Found))
import Annotation.Video (isMediaPath, media)
import AnnotationJSON (annotationJSON, AnnotationFacts(factDate, factFileSize, AnnotationFacts))
import Boundary (doesFileExistT, escapedNonASCII, fileT, unEscapeT)
import Count (naturalLimit)
import GTX (appendLinkMetadata, appendNegative, metadataChunkSize, parChunksDeep, readGTXFast, readGTXIn, readGTXSlow, readSnapshot, readSnapshotWithLines,
            refreshGTXIn, rewriteLinkMetadataIn, runGTXTransaction, snapshotAuthorDB, snapshotRows, snapshotSlow, untupleize, upgradeNegative, writeGTXIn,
            GTXTransaction, RecordedNegative)
import Image (addImgDimensions, applyImageInversion, applyImageInversionHTML, imageLinkHeightWidthSet, isImagePath, isVideoPath)
import Inflation (isInflationURL, nominalToRealInflationAdjuster, nominalToRealInflationAdjusterHTML)
import Interwiki (convertInterwikiLinks, isWPAPI)
import LinkArchive (calculateArchiveSizePercentiles, localizeLink, localizeLinkURL, ArchiveMetadata)
import LinkBacklink (fragmentFile, fragmentFor, fragmentHref, fragmentJSONFile, fragmentMayBeTruncated, getBackLinkCheck, getBackLinkCount,
                     getLinkBibLinkCheck, getSimilarLinkCheck, getSimilarLinkCount, Fragment, FragmentKind(Annotation))
import LinkIcon (linkIcon)
import LinkID (authorsToCite, describeReferenceProblems, generateID, generateIDWithOrigin, getDisambiguatedPairs, referenceIndex, IDOrigin(..))
import LinkID.UniqueFallback (annotateUniqueFallbackLinks, annotateUniqueFallbackLinksWith)
import LinkLive (alreadyLive, linkLive, linkLiveString)
import LinkMetadataTypes (addedOrModifiedOn, hasAbstract, hasHTMLSubstitute, isPagePath, metadataDatesValid, metadataFields, metadataMap, metadataRows,
                          publishedOn, visibleAbstract, Failure(Permanent, Temporary), Metadata, MetadataItem, MetadataList, SizeDB)
import Metadata.Author (authorCollapse, authorNeedsLink, authorProfile, AuthorDB)
import Metadata.Date (dateTruncateBad, isDate)
import Metadata.DOI (addURLDOI)
import Metadata.Format (balanced, cleanAbstractsHTML, filterMeta, preferredSource, processDOI)
import Metadata.HTMLStructure (invalidURLAttributes)
import Metadata.LinkKey (keyText, toKey, LinkKey)
import Metadata.Stores (at, enumerate, filename, Stores)
import Metadata.URLCruft (canonicalURL)
import Path (keyPath, mapPath, pathKey, pathText, toPath, Path)
import Percentile (percentileValue)
import Query (extractAnnotationLinks, AnnotationLink(AnnotationLink))
import RepoFile (appendToFile, existingFile, repoFilePath, sitePathToFile, RepoFile)
import Tags (listTagsAll, tagsToLinksSpan)
import Typography (identUniquefy, titlecase', titleWrap, typesetHtmlField)
import URLParts (dropFragment, dropSuffix, hasFragment, splitURL, URLParts(URLParts))
import Utils (addClass, anyInfixT, anyPrefixT, anySuffixT, calculateSizeToPercentileMap, delete, differenceOrd, errorT, escapeBareAmpersands, hasAny, hasClass,
              hasExtension, intersectOrd, isLocal, kvDOI, kvLookup, logError, logInfo, logWarning, newOncePerRun, oncePerRun, parseRawAllClean, pathDirectory,
              pathExtension, safeGetFileSize, safeHtmlWriterOptions, showT, tshow, urlEncodeT, wrapInlineHTMLInParagraph, writeUpdatedFile, OncePerRun, Topic(File, Markup, Metadata, Url, Web))

import qualified Config.LinkID as CLID (affiliationAnchors)
import qualified Config.LinkMetadata as C (allowedNonHttpURLPrefixes, annotationClasses, annotationURLLengthWhitelist, annotationURLPreviewLength,
                                           annotationURLWarningLength, badAuthorSubstrings, badTitleLeadingChars, badTitleTrailingChars,
                                           codePreviewableExtensions, documentPreviewableExtensions, duplicateAffiliationWhitelist, fileViewableExtensions,
                                           futureYearSlack, ignoredMalformedURLPrefixes, maxPrefetchBytes, missingTitleAbstractMinLength,
                                           partialAnnotationBacklinkThreshold, partialAnnotationIgnoredTagCount, partialAnnotationSimilarThreshold,
                                           positiveAnnotationClasses, twitterHostPrefix, twitterStatusInfix, unbalancedTitleWhitelist, uriValidationExemptInfixes,
                                           wikipediaArticleInfix, youtubeWatchPrefix)
import qualified Config.Metadata.Author as CA (authorHandleSites, authorWhitelist)
import qualified Config.Metadata.AuthorLink as CL (authorLinkDB)
import qualified Config.Misc as CM (cd, currentMonthAgo, currentYear, fileExtensionToEnglish, minFileSizeWarning, minimumAnnotationLength, root)

-- we have 3 kinds of URLs we can look up sizes for: (1) external URLs which have been locally-archived and have a known fixed on-disk size we can easily obtain; due to the subtleties of splitting HTML files, we outsource that to LinkArchive.calculateArchiveSizePercentiles; (2) local files with extensions like PDFs, which we can simply call `safeGetFileSize`; (3) local *essays* with no extensions, but also no ID/anchor fragment, where we append ".md"; (4) local essays with anchors/IDs, which logically we would parse the Markdown to infer what the 'actual' size is of the specified ID but we will punt and just treat it as if the anchor were not there, by deleting it.
-- TODO (2026-05-08): we don't seem to use the percentile information anymore. Should we remove it (and simplify the code/data considerably, and let us remove the span.filesize wrapper too)?
annotationSizeDB :: Metadata -> ArchiveMetadata -> IO SizeDB
annotationSizeDB md am = do
  archiveSizes <- calculateArchiveSizePercentiles am
  let local = [(key, f) | key <- M.keys md, let u = keyText key, isLocal u, Just f <- [localSizeFile (toPath u)]]
  fileSizes <- localSizes [(u, f) | (u, Right f) <- local]
  essaySizes <- localSizes [(u, f) | (u, Left f) <- local]
  return $ essaySizes `M.union` archiveSizes `M.union` fileSizes
 where
  -- Rank essays and files separately, retaining zero measurements in both.
  localSizes :: [(LinkKey, RepoFile)] -> IO SizeDB
  localSizes paths = do
    sizes <- Par.mapM (safeGetFileSize . repoFilePath . snd) paths
    let ranks = calculateSizeToPercentileMap sizes
    return $ M.fromList [(u, (n, ranks M.! n)) | ((u, _), n) <- zip paths sizes]

-- The file on disk whose size stands for a local URL: `Left` the Markdown source of an essay (`/gpt-3#prompts` → "gpt-3.md"),
-- `Right` a file (`/doc/ai/2020-foo.pdf#page=3` → "doc/ai/2020-foo.pdf"). An essay is a path whose *last component*, without
-- the fragment, has no extension. (This used to look for a '.' anywhere in the URL: so essays under a dotted directory, like
-- `/doc/personal/2011-gwern-yourmorals.org/index`, or with a dotted anchor, were looked up as files which do not exist, size 0.)
-- `Nothing` names no file ('/').
localSizeFile :: Path -> Maybe (Either RepoFile RepoFile)
localSizeFile u = do
  file <- sitePathToFile (pathText u)
  pure $ if '.' `elem` takeFileName (repoFilePath file) then Right file else Left (file `appendToFile` ".md")

filesizeSpan :: SizeDB -> Path -> [Inline]
filesizeSpan sdb u =
  case M.lookup (pathKey u) sdb of
    Nothing -> []
    Just (bytes, percentile) ->
      [Span ("", ["filesize"], [])
        [Span ("", ["filesize-bytes"], []) [Str (tshow bytes)],
         Space,
         Span ("", ["filesize-percentage"], []) [Str (tshow (percentileValue percentile))]]]

-- Should the current link get a 'G' icon because it's an essay or regular page of some sort?
-- we exclude several directories (doc/, static/) entirely; a Gwern.net page is then any
-- link without a file extension (ie. a '.' in the URL - we guarantee that no Markdown essay has a
-- period inside its URL).
-- Essay/page links get the 'link-page' class.
addPageLinkWalk :: Pandoc -> Pandoc
addPageLinkWalk = walk addPageLink

addPageLink :: Inline -> Inline
addPageLink y@(Link (a,b,c) e (f,g)) = if "link-page" `elem` b || "link-page-not" `elem` b || not (isPagePath f) then y
                                        else Link (a, "link-page" : b, c) e (f, g)
addPageLink x = x

-------------------------------------------------------------------------------------------------------------------------------

-- Run an arbitrary function on the 3 databases to update individual items.
-- For example, to use `processDOIArxiv` to add inferred-DOIs to all Arxiv annotations prior to Arxiv adding official DOIs, one could run a command like:
--
-- > walkAndUpdateLinkMetadata True (\x@(path,(title,author,date,dateModified,doi,tags,abstrct)) -> if not ("https://arxiv.org" `isPrefixOf` path) || (doi /= "") then return x else return (path,(title,author,date,dateModified,processDOIArxiv path,tags,abstrct)))
--
-- To rewrite a tag, eg. 'conscientiousness' → 'psychology/personality/conscientiousness':
--
-- > walkAndUpdateLinkMetadata True (\(path,(title,author,date,dateModified,kvs,tags,abst)) -> return (path,(title,author,date,dateModified,kvs,
--      map (\t -> if t/="conscientiousness" then t else "psychology/personality/conscientiousness") tags,  abst)) )
--
-- To do IO (eg. calling an API):
--
-- > walkAndUpdateLinkMetadata True (\(path,(title,author,date,dateModified,kvs,tags,abst)) ->
-- >  do { abst' <- Paragraph.processParagraphizer md abst;
-- >       return (path,(title,author,date,dateModified,kvs,tags, abst')) } )
--
-- To add 'Gwern' as an author to all local files which have no author & have "-gwern-" in the filename:
--
-- > walkAndUpdateLinkMetadata True (\x@(u, (t,aut,d,dc,misc,tags,abst)) -> if (head u == '/' && "-gwern-" `isInfixOf` u && aut == "") then return (u,(t,"Gwern",d,dc,misc,tags,abst)) else return x)
--
-- To execute a command read-only over a specific part of the DB, like checking how the title-italicizer works:
--
-- > let f = \x@(path,(title,author,date,_,_,_,_)) -> do { title' <- Annotation.processItalicizer path author date title; Control.Monad.when (title /= title')(print title >> print title'); return x; }
-- > walkAndUpdateLinkMetadataGTX f "metadata/half.gtx"
--
-- To test the date-guesser against ground truths:
--
-- > let f = \x@(path,(_,_,date,_,_,_,_)) -> if (date == "") then return x else (do { dateGuess <- Metadata.Date.guessDateFromString path; Control.Monad.when (not (dateGuess `isPrefixOf` date)) (print (path ++ " was " ++ date ++ "; but guessed: " ++ dateGuess)); return x; })
--
-- To push hardwired link-ID overrides into the respective metadata database annotation entries:
--
-- > let f = \x@(path,(a,b,c,d,e,f,g)) -> return $ case (lookup path CLID.linkIDOverrides) of { Nothing -> x; Just ident -> (path,(a,b,c,d,e++[("id",T.unpack ident)],f,g)) }
-- > walkAndUpdateLinkMetadata True f
--
-- To fix malformed dates:
--
-- > walkAndUpdateLinkMetadata True ( \x@(path,(title,author,date,dateModified,kvs,tags,abst)) -> if (date/="" && not (Metadata.Date.isDate date)) then (do { date' <- Metadata.Date.guessDateFromString date; return (path,(title,author,date',dateModified,kvs,tags,abst)) }) else return x )
-- > walkAndUpdateLinkMetadata True ( \x@(path,(title,author,date,dateModified,kvs,tags,abst)) -> if (date/="" && not (Metadata.Date.isDate date)) then (do { date' <- Metadata.Date.guessDateFromString date; return (path,(title,author,date',dateModified,kvs,tags,abst)) }) else return x )
walkAndUpdateLinkMetadata :: Bool -> ((Path, MetadataItem) -> IO (Path, MetadataItem)) -> IO ()
walkAndUpdateLinkMetadata check f = do walkAndUpdateLinkMetadataGTX f "metadata/me.gtx"
                                       walkAndUpdateLinkMetadataGTX f "metadata/full.gtx"
                                       walkAndUpdateLinkMetadataGTX f "metadata/half.gtx"
                                       walkAndUpdateLinkMetadataGTX f "metadata/auto.gtx"
                                       when check (logInfo "walkAndUpdateLinkMetadata" "checking…" [] >> readLinkMetadataAndCheck >> logInfo "walkAndUpdateLinkMetadata" "validated all GTX post-update; exiting" [])

-- Do not hold up interactive edits during a long check or title scrape.
-- Take a version snapshot before the slow read and verify it under the
-- writer lock before committing anything derived from that read.
checkVersions :: [FilePath] -> IO (GTXTransaction ())
checkVersions paths = do
    let version path = do
          st <- getFileStatus path
          pure (deviceID st, fileID st, fileSize st, modificationTimeHiRes st, statusChangeTimeHiRes st)
    original <- mapM version paths
    pure $ liftIO $ do
      current <- mapM version paths
      unless (current == original) $ ioError $ userError ("GTX changed during processing, retry: " ++ show paths)

walkAndUpdateLinkMetadataGTX :: ((Path, MetadataItem) -> IO (Path, MetadataItem)) -> FilePath -> IO ()
walkAndUpdateLinkMetadataGTX f file = do
    CM.cd
    verify <- checkVersions [file]
    db <- readGTXSlow file
    db' <- mapM f db
    runGTXTransaction (takeDirectory file) $ verify >> writeGTXIn file db'
    logInfo "walkAndUpdateLinkMetadataGTX" "updated" [showT (fileT file)]

-- This can be run every few months to update abstracts (they generally don't change much).
-- No Haskell caller: it is run monthly by the user crontab, through `ghci -e`.
-- TODO (2026-12-28): replace: read essay metadata & abstracts directly from the Markdown sources instead of scraping the live pages <https://github.com/gwern/gwern.net/issues/52>; then delete this & its crontab entry.
updateGwernEntries :: IO ()
updateGwernEntries = do -- rescrapeGTX gwernEntries "metadata/me.gtx"
                        -- rescrapeGTX gwernEntries "metadata/full.gtx" -- TODO (2025-12-29): why would we try to rescrape me/full.gtx? is there anything we really want to clobber (even assuming we are excluding /blog/?); temporarily commented out to see if anything breaks
                        rescrapeGTX gwernEntries "metadata/half.gtx"
                        rescrapeGTX gwernEntries "metadata/auto.gtx"
                        readLinkMetadataAndCheck >> logInfo "updateGwernEntries" "validated all GTX post-update; exiting" []
  where gwernEntries path = anyPrefixT (pathText path) ["/", "https://gwern.net"] && not ("." `T.isInfixOf` pathText path)

-- eg. to rescrape a specific page from the CLI:
-- `cd ~/wiki/ && ghci -istatic/build/ ./static/build/LinkMetadata.hs -e 'rescrapeGTX (\p -> p == "/fiction/christmas") "metadata/half.gtx"'`
rescrapeGTX :: (Path -> Bool) -> FilePath -> IO ()
rescrapeGTX = rescrapeGTXWith updateGwernEntry

-- `rescrapeGTX`, parameterized by how an entry is refreshed.
rescrapeGTXWith :: ((Path, MetadataItem) -> IO (Path, MetadataItem)) -> (Path -> Bool) -> FilePath -> IO ()
rescrapeGTXWith update filterF gtxpath = do
  rows <- readGTXFast gtxpath
  let targets = refreshIndex rows
      paths = filter filterF $ map fst rows
      conflicts = [p | (p,DuplicateRows) <- M.toList targets, filterF p]
  unless (null conflicts) $ ioError $ userError
    ("Duplicate refresh targets in " ++ gtxpath ++ ": " ++ show conflicts)
  foldM_ (rescrapeItem update gtxpath) targets paths

-- No Haskell caller: run by hand (see </style-guide>).
-- Refresh the title/author/date of locally-hosted audio & video files from their embedded metadata (see `Annotation.Video`), eg. after retagging them with </static/build/media-metadata.py>:
-- `cd ~/wiki/ && ghci -istatic/build/ ./static/build/LinkMetadata.hs -e 'rescrapeMediaGTX "metadata/half.gtx"' -e 'rescrapeMediaGTX "metadata/auto.gtx"'`
rescrapeMediaGTX :: FilePath -> IO ()
rescrapeMediaGTX = rescrapeGTXWith updateMediaEntry isMediaPath

-- The file is the source of truth for the fields it has; a field it lacks keeps its old value (as do the date-added, K-Vs, tags & abstract), and a missing or untagged file changes nothing.
updateMediaEntry :: (Path, MetadataItem) -> IO (Path, MetadataItem)
updateMediaEntry x@(path,(title,author,date,dc,kvs,tags,abstract)) =
  do existsP <- isJust <$> existingFile (sitePathToFile (pathText path))
     if not existsP then return x else
       do new <- media M.empty path
          case new of
            Right (_, (title',author',date',_,_,_,_)) -> return (path, (title' `orOld` title, author' `orOld` author, date' `orOld` date, dc, kvs, tags, abstract))
            Left _ -> return x
  where orOld new old = if T.null new then old else new

-- Refresh is a single-row operation even if two copies currently agree.
-- Recheck under the writer lock because the fetch runs without a lock.
data RefreshTarget = UniqueRow MetadataItem | DuplicateRows deriving Eq
type RefreshIndex = M.Map Path RefreshTarget

refreshIndex :: MetadataList -> RefreshIndex
refreshIndex rows = M.fromListWith (\_ _ -> DuplicateRows) [(p,UniqueRow v) | (p,v) <- rows]

-- NOTE: an entry which *did* change is still written out & the file re-read immediately, one at a time: that is deliberate, not an
-- oversight. A rescrape runs for a long time while the GTX file may be edited by hand, and batching the writes would silently
-- revert every edit made during the run; writing per change keeps that window down to a single scrape (& saves progress on a crash).
-- Few entries change in any one run, so the rewrites are not what costs time.
rescrapeItem :: ((Path, MetadataItem) -> IO (Path, MetadataItem)) -> FilePath -> RefreshIndex -> Path -> IO RefreshIndex
rescrapeItem update gtx index path =
  case M.lookup path index of
    Nothing -> pure index
    Just DuplicateRows -> ioError $ userError ("Duplicate refresh target in " ++ gtx ++ ": " ++ show path)
    Just target@(UniqueRow old) -> do
      -- One bad page (eg. its live thumbnail has since been moved or deleted locally) must not abort the whole run: report it & keep the old entry.
      result <- tryIOError $ update (path,old)
      new <- either (\e -> logError Web "rescrapeItem" "refresh failed; kept old entry" [showT (pathText path) <> ": " <> tshow e] >> pure (path,old)) pure result
      if untupleize "" (path,old) == untupleize "" new then pure index
      else runGTXTransaction (takeDirectory gtx) $ do
        fresh <- readGTXIn gtx
        unless (M.lookup path (refreshIndex fresh) == Just target) $
          liftIO $ ioError $ userError ("GTX entry changed or duplicated during scrape, retry: " ++ show path)
        refreshGTXIn gtx $ map (\entry -> if fst entry == path then new else entry) fresh
        refreshIndex <$> readGTXIn gtx

-- Preserve curated K-Vs/tags; refresh source fields, including page modification time (not annotation creation time).
-- The scraped publication date must remain the work's first public release date; see GTX.hs for field/merge semantics.
updateGwernEntry :: (Path, MetadataItem) -> IO (Path, MetadataItem)
updateGwernEntry old@(path,_) = do
  result <- refreshEssay M.empty path
  case result of
    Found update -> mergeRefresh old update
    _ -> pure old

-- read the annotation base (no checks, >8× faster)
readLinkMetadata :: IO Metadata
readLinkMetadata = do
  local <- doesFileExist "metadata/me.gtx"
  let dir = if local then "metadata" else CM.root ++ "metadata"
  mergeStores . snapshotRows <$> readSnapshot dir

-- | Every key as it is written in the databases, shadowed ones too, to check its spelling.
readMetadataURLs :: IO [Path]
readMetadataURLs = CM.cd >> concatMap (map fst) . snapshotRows <$> readSnapshot "metadata"

readLinkMetadataSlow :: IO Metadata
readLinkMetadataSlow = fst <$> readLinkMetadataWithAuthors

-- Page bylines must use the same evidence as annotations, including shadowed GTX rows.
readLinkMetadataWithAuthors :: IO (Metadata, AuthorDB)
readLinkMetadataWithAuthors = do
  CM.cd
  snapshot <- readSnapshot "metadata"
  stores <- snapshotSlow snapshot
  pure (mergeStores stores, snapshotAuthorDB snapshot)

-- Preserve the left-biased store precedence and last row within each store.
mergeStores :: Stores [(Path,a)] -> M.Map LinkKey a
mergeStores = foldr (M.union . M.fromList . map (first pathKey)) M.empty

-- Use the same author resolution, date inference and owner precedence
-- as Hakyll. Do not install any JSON during this preflight.
checkReferenceIDs :: IO Metadata
checkReferenceIDs = do
  CM.cd
  (snapshot, urlLines) <- readSnapshotWithLines "metadata"
  stores <- snapshotSlow snapshot
  let md = mergeStores stores
  case referenceIndex md of
    Right _ -> pure md
    Left problems -> do
      let locate (owner,rows) = zipWith (\(u,_) n -> (u,(owner,n))) rows (at owner urlLines)
          locations = mergeStores (fmap locate (enumerate stores))
          location u = let (owner,n) = locations M.! pathKey u
                       in "metadata/" <> fileT (filename owner) <> ":" <> tshow n
      fail (T.unpack (describeReferenceProblems md location problems)) -- OK: IO diagnostic

-- read the annotation database, and do extensive semantic & syntactic checks for errors/duplicates:
-- TODO (2024-02-09): split out into 3 functions at different levels of intensity: 1 full, 1 half, 1 auto and the composition; many of these functions would be better off in Metadata.Format or somewhere
-- keys whose annotation filename (the URL-encoded key) would be truncated, with their encoded lengths. ('%' is itself encoded, so non-ASCII URLs hit the limit fast.)
overlongURLs :: [T.Text] -> [(Int, T.Text)]
overlongURLs urls = [ (n, u) | u <- urls, let n = T.length (urlEncodeT u), fromIntegral n > C.annotationURLWarningLength, not (anyPrefixT u C.annotationURLLengthWhitelist) ]

readLinkMetadataAndCheck :: IO Metadata
readLinkMetadataAndCheck = do
             CM.cd
             verifyCurated <- checkVersions ["metadata/me.gtx", "metadata/full.gtx", "metadata/half.gtx"]
             -- for hand created definitions, to be saved; since it's handwritten and we need line errors, we use GTX:
             me      <- readGTXSlow "metadata/me.gtx"
             fullGTX <- readGTXSlow "metadata/full.gtx"
             let full = me ++ fullGTX

             -- Quality checks:
             -- requirements:
             -- - URLs/keys must exist, be unique, and either be a remote URL (starting with 'h') or a local filepath (starting with '/') which exists on disk (auto.gtx may have stale entries, but me/full.gtx should never! This indicates a stale annotation, possibly due to a renamed or accidentally-missing file, which means the annotation can never be used and the true URL/filepath will be missing the hard-earned annotation). The me/full duplicate check normalizes http/https; half checks exact keys. See GTX.hs for reconciliation rules.
             -- - titles must exist & be unique (overlapping annotations to pages are disambiguated by adding the section title or some other description)
             -- - authors must exist (if only as 'Anonymous' or 'N/A'), but are non-unique
             -- - dates are non-unique & optional/NA for always-updated things like Wikipedia. If they exist, they should be of the format 'YYYY[-MM[-DD]]'.
             -- - DOIs are optional since they usually don't exist, and non-unique (there might be annotations for separate pages/anchors for the same PDF and thus same DOI; DOIs don't have any equivalent of `#page=n` I am aware of unless the DOI creator chose to mint such DOIs, which they never (?) do). DOIs sometimes use hyphens and so are subject to the usual problems of em/en-dashes sneaking in by 'smart' systems screwing up.
             -- - tags are optional, but all tags should exist on-disk as a directory of the form "doc/$TAG/"
             -- - annotations must exist and be unique inside me/full.gtx (overlap in auto.gtx can be caused by the hacky appending); their HTML should pass some simple syntactic validity checks
             -- - the key-value list can be empty, but any entries must have non-empty string keys & values
             -- CHECK FULL-ONLY
             let urlsC = map (pathText . fst) full
             let normalizedUrlsC = map (delete "https://" . delete "http://") urlsC
             when (length (nubOrd (sort normalizedUrlsC)) /=  length normalizedUrlsC) $ errorT $ "LinkMetadata.readLinkMetadataAndCheck: me/full.gtx: Duplicate URLs! " <> T.unlines (normalizedUrlsC \\ nubOrd normalizedUrlsC) -- O(n) OK: error path only

             let tagsAllC = Set.fromList $ concatMap (\(_,(_,_,_,_,_,ts,_)) -> ts) full

             -- mandatory field check (includes checking for empty annotation string):
             let emptyCheck = filter (\(_,(t,a,_,_,_,_,s)) ->  "" `elem` [t,a,visibleAbstract s]) full
             unless (null emptyCheck) $ error $ "LinkMetadata.readLinkMetadataAndCheck: me/full.gtx: empty mandatory fields! [title/author/abstract] This should never happen: " ++ show emptyCheck

             duplicateAbstracts full

             -- CHECK HALF-ONLY
             -- intermediate link annotations: not finished, like 'me/full.gtx' entries, but also not fully auto-generated.
             -- This is currently intended for storing entries for links which I give tags (probably as part of creating a new tag & rounding up all hits), but which are not fully-annotated; I don't want to delete the tag metadata, because it can't be rebuilt, but such half annotations can't be put into 'me/full.gtx' without destroying all of the checks' validity.
             half <- readGTXSlow "metadata/half.gtx"
             let (fullPaths,halfPaths) = (map fst full, map fst half)
             let redundantHalfs = fullPaths `intersectOrd` halfPaths
             unless (null redundantHalfs) (logWarning Metadata "readLinkMetadataAndCheck" "redundant entries in half.gtx & me/full.gtx" (map tshow redundantHalfs))
             when (length (nubOrd halfPaths) /= length halfPaths) $ logError Url "readLinkMetadataAndCheck" "duplicate URLs in half.gtx" (map tshow (halfPaths \\ nubOrd halfPaths)) -- O(n) OK: error path only
             -- 1 page under 2 keys differing only in percent-encoding ('Foo_%28bar%29' & 'Foo_(bar)'): its tags & annotation are split
             -- between them, & a tag directory lists it twice. (Merge onto the form which pages link: for Wikipedia, `Interwiki`'s.)
             let encodingDuplicates = filter ((> 1) . length) $ map nubOrd $ M.elems $
                                        M.fromListWith (++) [(unEscapeT (pathText u), [u]) | u <- fullPaths ++ halfPaths]
             unless (null encodingDuplicates) $ logWarning Url "readLinkMetadataAndCheck" "URLs in me/full/half.gtx differing only by percent-encoding" (map tshow encodingDuplicates)
             -- (the writers & editor canonicalize Wikipedia keys, but a hand edit in a text editor does not:)
             let nonCanonical = [(u, c) | u <- fullPaths ++ halfPaths, let c = canonicalURL (pathText u), c /= pathText u]
             unless (null nonCanonical) $ logWarning Url "readLinkMetadataAndCheck" "URLs in me/full/half.gtx with tracking parameters, or Wikipedia URLs not in the canonical (`!W`) spelling; replace with" (map tshow nonCanonical)
             duplicateAbstracts (filter (\(p,_) -> not (isLocal (pathText p))) half) -- filter out local paths, because there are annoying reasons (for now) why annotations of essays/essay sections may be redundant. TODO (2025-04-01): fix that.

             let urlsCP = map (pathText . fst) (full ++ half)
             let files = map (dropSuffix . T.tail) $ filter (\u -> T.head u == '/') urlsCP

             let ensureExtension f = if T.elem '.' f then f else f <> ".md"
             let checkFile f = fmap not $ doesFileExistT $ ensureExtension f
             fileChecks <- Par.mapM checkFile files
             let missingFiles = map fst $ filter snd $ zip files fileChecks
             let printError f = logError File "readLinkMetadataAndCheck" "annotated file does not exist?" [showT f <> " (checked file name: " <> showT (ensureExtension f) <> ")"]
             mapM_ printError missingFiles

             -- auto-generated cached definitions; can be deleted if gone stale
             runGTXTransaction "metadata" $ do
               verifyCurated
               rewriteLinkMetadataIn half full "metadata/auto.gtx"
             auto <- readGTXSlow "metadata/auto.gtx"
             duplicateAbstracts (filter (\(p,_) -> not (isLocal (pathText p))) auto)

             -- merge the hand-written & auto-generated link annotations, and return:
             let final = M.union (metadataMap full) $ M.union (metadataMap half) (metadataMap auto) -- left-biased, so 'full' overrides 'half' overrides 'auto'
             let finalByURL = M.union (M.fromList full) $ M.union (M.fromList half) (M.fromList auto) -- (the URLs as written, for the checks of them below)
             let finalL = M.toList finalByURL

             -- CHECK ALL (FULL+HALF+AUTO):
             -- Metadata.Misc checks DOI syntax and placeholders on every
             -- record, even shadowed ones. Only tag collisions need the corpus.
             let tagDOIs = [(u,d) | (u,(_,_,_,_,kvs,_,_)) <- finalL,
                              let d = kvDOI kvs, d /= "", d `Set.member` tagsAllC]
             unless (null tagDOIs) $ error $ "LinkMetadata.readLinkMetadataAndCheck: tag used as DOI: " ++ show tagDOIs

             -- NOTE: titles can validly begin/end with a forward-slash if they are, say, a subreddit. Titles also often end in colons for Twitter, where it is about an implied attached screenshot or image or retweet. And '+' ends a number of technology-related titles ('Google+', 'DC++', 'C++').
             let badTitles = filter (\(_,(t,_,_,_,_,_,_)) -> t /= "" && (T.last t `elem` C.badTitleTrailingChars || T.head t `elem` C.badTitleLeadingChars)) finalL
             unless (null badTitles) $ error $ "LinkMetadata.readLinkMetadataAndCheck: mangled title? Begins/ends in a strange character that should probably never happen a well-formed title: " ++ show badTitles
             -- Titles are plain text/HTML, never TeX: math must already have been converted to Unicode/HTML (as `latex2unicode.py` does for Arxiv titles).
             let texTitles = filter (\(_,(t,_,_,_,_,_,_)) -> titleHasTeX t) finalL
             unless (null texTitles) $ error $ "LinkMetadata.readLinkMetadataAndCheck: TeX math in a title; convert it to Unicode/HTML (cf. `latex2unicode.py`): " ++ show texTitles

             let urlsFinal = map (pathText . fst) finalL
             let brokenUrlsFinal = filter (\u -> not (T.head u == 'h' || T.head u == '/' || anyPrefixT u C.allowedNonHttpURLPrefixes) ||
                                            (T.head u == '/' && "//" `T.isInfixOf` u) ||
                                            T.any (==' ') u ||
                                            T.any (=='—') u || -- EM DASH
                                             -- empty anchors are meaningless, and imply a malformed URL where an anchor was intended but got lost; similarly for other common trailing typos, unless it is a local page where we're doing fancy range includes:
                                            (T.head u /= '/' && T.last u == '#') ||
                                            T.last u `elem` ['?', '&']
                                          )
                                   urlsFinal
             unless (null brokenUrlsFinal) $ error $ "LinkMetadata.readLinkMetadataAndCheck: Broken URLs: " ++ show brokenUrlsFinal

             -- (an HTML parse of every title, author & abstract: ~1/4 of the whole check when serial; each entry is independent, so check them in parallel chunks)
             let badAttributes = concat $ parChunksDeep metadataChunkSize
                                 [ [ (url, attribute, value) | field <- [title', author', abst], (attribute, value) <- invalidURLAttributes field ]
                                 | (url,(title',author',_,_,_,_,abst)) <- finalL ]
             unless (null badAttributes) $ error $
               "GTX: Invalid HTML URL. Remove markup and percent-encode whitespace (space = %20), controls and double quotes. " ++
               "(annotation, attribute, URL): " ++ ppShow badAttributes

             let balancedQuotes = filter (\(_,(_,_,_,_,_,_,abst)) -> let count = T.count "\"" abst in
                                             count > 0 && (count `mod` 2 == 1) ) finalL
             unless (null balancedQuotes) $ error $ "LinkMetadata.readLinkMetadataAndCheck: unbalanced double quotes! " ++ show balancedQuotes

             let balancedBrackets = filter (\(_, badTitle, badAbstract) -> not (T.null badTitle && T.null badAbstract)) $
                                     map (\(p,(title',_,_,_,_,_,abst) ) -> (p, if pathText p `elem` C.unbalancedTitleWhitelist then "" else balanced title', balanced abst)) finalL
             unless (null balancedBrackets) $ logError Markup "readLinkMetadataAndCheck" "unbalanced brackets in annotation" (map tshow balancedBrackets)

             -- check validity of all external links:
             let urlsAll = filter (\(url,_) -> let { x = pathText url; u = T.head x } in
                                               if u `elem` ['/', '!'] || isInflationURL (T.singleton u) ||
                                                      anyInfixT x C.uriValidationExemptInfixes || not (anyPrefixT x C.ignoredMalformedURLPrefixes) then False
                                                 else not (isURIReference (escapedNonASCII x))) finalL -- (`Network.URI` parses a `String`; only non-ASCII text is escaped for it, unlike `isURIReferenceT`)
             unless (null urlsAll) $ logError Url "readLinkMetadataAndCheck" "invalid URIs?" (map tshow urlsAll)

             let urlsOverlong = overlongURLs urlsFinal
             unless (null urlsOverlong) $ logError Url "readLinkMetadataAndCheck" ("URLs/paths too long to be an annotation filename (>" <> tshow C.annotationURLWarningLength <> " characters once URL-encoded), which breaks their popups & backlinks. Shorten the URL, rename the file, or localize it (eg. as a PDF)")
               (map tshow urlsOverlong)

             -- look for duplicates due to missing affiliation:
             let urlsDuplicateAffiliation = findDuplicatesURLsByAffiliation final
             unless (null urlsDuplicateAffiliation) $ logWarning Url "readLinkMetadataAndCheck" "duplicated URLs by affiliation" (map tshow urlsDuplicateAffiliation)

             -- TODO (2025-03-05): there are way too many duplicate titles to deal with right now:
             -- let titlesSimilar = sort $ map (\(u,(t,_,_,_,_,_,_)) -> (u, map toLower t)) $ filter (\(u,_) -> '.' `elem` u && not ("wikipedia.org" `isInfixOf` u)) $ M.toList final
             -- let titles = filter (\title -> length title > 10) $ map snd titlesSimilar
             -- unless (length (nubOrd titles) == length titles) $ printRed  "Duplicate titles in GTXs!: " >> printGreen (show (sort (titles \\ nubOrd titles)))

             let authors = map (\(_,(_,aut,_,_,_,_,_)) -> aut) finalL
             -- A date in the author field, or a stray leading punctuation mark. (Handles may begin with a digit or an underscore: '17th-angel', '_delirium'.)
             let authorsDates = nubOrd $ filter (\a -> not (T.null a) && (authorLooksDated a || (isPunctuation (T.head a) && T.head a /= '_' && not (M.member a CL.authorLinkDB || a `elem` CA.authorWhitelist)))) authors
             unless (null authorsDates) (logError Metadata "readLinkMetadataAndCheck" "mixed up author & date?" (map tshow authorsDates))
             let authorsURLs = nubOrd $ filter authorLooksLikeURL authors
             unless (null authorsURLs) (logWarning Metadata "readLinkMetadataAndCheck" "author is a URL? (For an unsigned piece, the author is the name of the publication or organization.)" (map tshow authorsURLs))
             let authorsBadChars = nubOrd $ filter authorLooksMangled authors
             unless (null authorsBadChars) (logWarning Metadata "readLinkMetadataAndCheck" "mangled author list?" (map tshow authorsBadChars))

             let authorsScraped = [ (u, a) | (cached, db) <- [(False, full ++ half), (True, auto)], (u,(_,a,_,_,_,_,_)) <- db, authorLooksScraped cached u a ]
             unless (null authorsScraped) (logWarning Metadata "readLinkMetadataAndCheck" "PDF author is the software or account which made the file?" (map tshow authorsScraped))

             let authorsSingle = [ (u, as) | (u,(_,a,_,_,_,_,_)) <- finalL, let as = authorsSingleWord u a, not (null as) ]
             unless (null authorsSingle) (logWarning Metadata "readLinkMetadataAndCheck" "single-word author: a truncated byline, or the account which made a PDF? (If it is right, link or blacklist it.)" (map tshow authorsSingle))

             let yearLimit = toInteger CM.currentYear + toInteger C.futureYearSlack
                 datesBad = filter (not . metadataDatesValid yearLimit . snd) finalL
             unless (null datesBad) (logWarning Metadata "readLinkMetadataAndCheck" "malformed date (not 'YYYY[-MM[-DD]]')" (map tshow datesBad))

             -- 'filterMeta' may delete some titles which are good; if any annotation has a long abstract, all data sources *should* have provided a valid title. Enforce that.
             let titlesEmpty = M.filter (\(t,_,_,_,_,_,abst) -> t=="" && T.compareLength (visibleAbstract abst) (naturalLimit C.missingTitleAbstractMinLength) == GT) final
             unless (null titlesEmpty) $ error ("LinkMetadata.readLinkMetadataAndCheck: missing title despite abstract!" ++ show titlesEmpty)

             let tagIsNarrowerThanFilename = M.map (\(title,_,_,_,_,tags,_) -> (title,tags)) $ M.filterWithKey (\f (_,_,_,_,_,tags,_) -> if not ("/doc/" `T.isPrefixOf` pathText f) then False else
                                                        let fileTag = delete "/doc/" $ pathDirectory (pathText f)
                                                         in any ((fileTag <> "/") `T.isPrefixOf`) tags) finalByURL
             unless (null tagIsNarrowerThanFilename) (logWarning Metadata "readLinkMetadataAndCheck" "files whose tags are more specific than their path" [ showT t' <> " : " <> pathText f' <> " " <> T.unwords tag' | (f',(t',tag')) <- M.toList tagIsNarrowerThanFilename ])

             -- check tags (not just full but all of them, including half.gtx)
             let tagsSet = sort $ nubOrd $ concat $ M.elems $ M.map (\(_,_,_,_,_,tags,_) -> tags) $ M.filter (\(t,_,_,_,_,_,_) -> t /= "") final
             tagsAll <- listTagsAll
             let tagsBad = tagsSet `differenceOrd` tagsAll
             let annotationsWithBadTags = M.filter (\(_,_,_,_,_,ts,_) -> hasAny ts tagsBad) final
             unless (null annotationsWithBadTags) $ error ("LinkMetadata.readLinkMetadataAndCheck: tag does not match a directory! Bad annotations: " ++ show annotationsWithBadTags)

             -- 'See Also' links in annotations get put in multi-columns due to their typical length, but if I cut them down to 1–2 items, the default columns will look bad. `preprocessMarkdown.hs` can't do a length check because it has no idea how I will edit the list of similar-links down, so I can't remove the .columns class *there*; only way to do it is check finished annotations for having .columns set but also too few similar-links:
             let badSeeAlsoColumnsUse = M.keys $ M.filterWithKey (\_ (_,_,_,_,_,_,abst) -> let count = T.count "data-embeddingdistance" abst in (count == 1 || count == 2) && "<div class=\"columns\">" `T.isInfixOf` abst ) final
             unless (null badSeeAlsoColumnsUse) (logWarning Markup "readLinkMetadataAndCheck" "remove columns from skimpy See-Also annotations" (map tshow badSeeAlsoColumnsUse))

             let manualIDs = M.keys $ M.filterWithKey (\_ (_,_,_,_,misc,_,_) -> let i = kvLookup "id" misc in i/="" && T.head i == '_') final
             unless (null manualIDs) (logError Url "readLinkMetadataAndCheck" "manual IDs start with an underscore, which is forbidden: only hash-IDs are allowed to start with an underscore" (map tshow manualIDs))

             -- ensure that link IDs are unique, and report ambiguous ones for fixing:
             let disambigs = LinkID.getDisambiguatedPairs final
             unless (null disambigs) $ do
               let baseID = T.dropEnd 1 . T.dropWhileEnd isNumber -- 'smith-2013-2' → 'smith-2013'
                   describe (u,i) = "  " <> i <> "  " <> pathText u <> case M.lookup (pathKey u) final of
                                                                Just (t,_,d,_,_,_,_) -> "  (" <> (if T.length t > 70 then T.take 70 t <> "…" else t) <> (if T.null d then "" else "; " <> d) <> ")"
                                                                Nothing              -> ""
               logWarning Url "readLinkMetadataAndCheck" ("ambiguous link IDs: " <> tshow (length disambigs) <> " annotations share their auto-generated ID with another annotation. Give each a unique, meaningful ID on the key-value line of its GTX entry (field 6: either a naked ID, or `[(\"id\",\"smith-2020-replication\")]`; see <https://gwern.net/static/build/GTX.hs>); the `-n` IDs below are only provisional suggestions, not applied anywhere")
                 -- `getDisambiguatedPairs` sorts by suggested ID, so colliding annotations are already adjacent:
                 [ T.intercalate "\n" (baseID (snd (head collision)) <> ":" : map describe collision)
                 | collision <- groupBy ((==) `on` (baseID . snd)) disambigs ]

             return final

duplicateAbstracts :: MetadataList -> IO ()
duplicateAbstracts mdl = do
             let annotations = map (\(_,(_,_,_,_,_,_,s)) -> s) mdl
             -- Count occurrences of each non-empty annotation string
             -- We filter out "" because duplicate empty strings are caught by the 'emptyCheck' below
             -- and aren't the target of *this* specific check.
             let annotationCounts = (M.fromListWith (+) $ map (\s -> (s, 1)) $ filter (not . T.null) annotations) :: M.Map T.Text Int
             -- Find which non-empty annotation strings are actually duplicated (appear > 1 times)
             let duplicatedAnnotationStrings = M.keysSet $ M.filter (> 1) annotationCounts
             unless (Set.null duplicatedAnnotationStrings) $ do
                 -- Find all original entries in mdl that use one of the duplicated strings
                 let offendingEntries = filter (\(_,(_,_,_,_,_,_,s)) -> s `Set.member` duplicatedAnnotationStrings) mdl
                 -- Extract the paths (URLs/keys) of these entries
                 -- Use nubOrd to list each problematic path only once, and sort them for clarity.
                 let offendingPaths = nubOrd $ map fst offendingEntries
                 let errorMsg = "Duplicate non-empty annotations found. The following " <> tshow (length offendingPaths) <> " paths share annotation content with at least one other path:\n" <>
                                T.unlines (map (("  - " <>) . pathText) offendingPaths)
                 errorT errorMsg

-- Title/author/date alone fit in a tooltip; tags and other displayed content need an annotation fragment.
-- `hasFilesize` means that the size is known, not that it is large enough to display (>=10MB), and that is deliberate:
-- many fragments are written only because of it, and most of those have a title/author/date or a few backlinks/similars,
-- which readers see in the footer of content popups (`Extracts.injectPartialAnnotationMetadata`), in mobile popovers of
-- files which cannot be embedded (mostly PDFs), and at `/ref/ID`. Requiring a displayable size would drop ~6,000
-- fragments, of which only ~1,000 are bare URLs (checked 2026-12-28).
annotationWorthWriting :: MetadataItem -> Bool -> Natural -> Natural -> Bool
annotationWorthWriting (_,_,_,_,_,tags,abstract) hasFilesize backlinks similars =
  not (null (drop (naturalLimit C.partialAnnotationIgnoredTagCount) tags)) || hasAbstract abstract || hasFilesize ||
  backlinks > C.partialAnnotationBacklinkThreshold || similars > C.partialAnnotationSimilarThreshold

-- The first annotation pass precedes bibliography generation. The final
-- pass also reconciles controls whose dependencies appeared or went away.
data AnnotationPass = MissingOnly | CheckControls | RebuildAnnotations deriving Eq

-- Group after truncation. Never infer a former owner's identity from a
-- truncated filename. A fragment is named by its record's own key, as the
-- browser requests the one named by the link (`Annotations.targetIdentifier`
-- in annotations.js), and not that of `preferredSource`.
uniqueOwners :: Metadata -> MetadataList
uniqueOwners md = [entry | [entry] <- M.elems groups]
  where groups = M.fromListWith (++) [(fragmentFile (fragmentFor Annotation (pathKey u)), [(u,i)])
                                    | (u,i) <- metadataRows md]

readAuxLinks :: LinkKey -> IO AuxLinks
readAuxLinks key = AuxLinks <$> getBackLinkCheck key <*> getSimilarLinkCheck key <*> getLinkBibLinkCheck key

-- Inspect the generated header only. An abstract can itself contain a
-- transcluded annotation or an example of an auxiliary link.
controlsChanged :: LinkKey -> FilePath -> IO Bool
controlsChanged key file
  | fragmentMayBeTruncated (fragmentFor Annotation key) = pure False
  | otherwise = do
    AuxLinks bl sl lb <- readAuxLinks key
    let expected = [pathText (fragmentHref f) | Just f <- [bl,sl,lb]]
        header (TagOpen "blockquote" _) = False
        header _ = True
        actual html = [href | TagOpen "a" attrs <- takeWhile header (parseTags html),
                       Just classes <- [lookup "class" attrs], "aux-links" `elem` T.words classes,
                       Just href <- [lookup "href" attrs]]
    (/= expected) . actual <$> TIO.readFile file

-- Read-only audit for an existing wiki. An absent annotation belongs to
-- the normal generation pass, and unknown files have no owner here.
staleAnnotationControls :: Metadata -> IO [Path]
staleAnnotationControls md = do
  CM.cd
  let check (u,_) = do
        let key  = pathKey u
            file = fragmentFile (fragmentFor Annotation key)
        exists <- doesFileExist file
        changed <- if exists then controlsChanged key file else pure False
        pure [u | changed]
  concat <$> mapM check (uniqueOwners md)

writeAnnotationFragments :: ArchiveMetadata -> Metadata -> SizeDB -> Bool -> IO ()
writeAnnotationFragments am md sizes onlyMissing =
  writeAnnotations (if onlyMissing then MissingOnly else RebuildAnnotations) am md sizes

writeWithControlChecks :: ArchiveMetadata -> Metadata -> SizeDB -> IO ()
writeWithControlChecks = writeAnnotations CheckControls

writeAnnotations :: AnnotationPass -> ArchiveMetadata -> Metadata -> SizeDB -> IO ()
writeAnnotations pass am md sizes = do
  CM.cd
  actions <- mapM (uncurry (planAnnotation sizes pass)) (uniqueOwners md)
  let writes = [(u,i) | WriteAnnotation u i <- actions]
      writeFragment (u,i) = writeAnnotationFragment am md sizes u i
        `onException` logError File "writeAnnotations" "failed while writing annotation" [showT (pathText u)]
  -- Clear stale partials before deciding which links have popups.
  mapM_ retire [f | RetireAnnotation paths <- actions, path <- paths, f <- [path, "./_site/" ++ path]]
  mapM_ writeFragment $ filter (\(_,(_,_,_,_,_,_,abst)) -> T.compareLength (visibleAbstract abst) (naturalLimit CM.minimumAnnotationLength) /= GT) writes
  mapM_ writeFragment writes
  where
    retire path = doesFileExist path >>= \exists -> when exists (removeFile path)

data AnnotationPlan = KeepAnnotation | Ambiguous | RetireAnnotation [FilePath] | WriteAnnotation Path MetadataItem

planAnnotation :: SizeDB -> AnnotationPass -> Path -> MetadataItem -> IO AnnotationPlan
planAnnotation sizes pass u i = do
  let key  = pathKey u
      path = fragmentFile (fragmentFor Annotation key)
      json = fragmentJSONFile (fragmentFor Annotation key)
      excluded = ("/index#" `T.isInfixOf` pathText u && "/index#abstract" /= pathText u &&
                  ("#section" `T.isInfixOf` pathText u || "-section" `T.isSuffixOf` pathText u)) ||
                 anyInfixT (pathText u) ["/index#see-also", "/index#links", "/index#miscellaneous"]
      emptyItem = case i of
        ("","","",_,kvs,[],"") -> all ((=="doi") . fst) kvs && not (M.member key sizes) -- a DOI read off the URL is not worth a popup by itself
        _ -> False
      -- A truncated basename could also belong to a former owner.
      stale | pass == MissingOnly = KeepAnnotation
            | fragmentMayBeTruncated (fragmentFor Annotation key) = Ambiguous
            | otherwise = RetireAnnotation [path, json]
  exists <- (&&) <$> doesFileExist path <*> doesFileExist json -- 1 without the other is also missing
  recheck <- case pass of
    CheckControls | exists -> controlsChanged key path
    _ -> pure (pass == RebuildAnnotations)
  if exists && not recheck then pure KeepAnnotation
  else if excluded || emptyItem then pure stale
  else do
    blN <- getBackLinkCount key
    slN <- getSimilarLinkCount key
    pure $ if annotationWorthWriting i (not (null (filesizeSpan sizes u))) blN slN
           then WriteAnnotation u i else stale

writeAnnotationFragment :: ArchiveMetadata -> Metadata -> SizeDB -> Path -> MetadataItem -> IO ()
writeAnnotationFragment am md sdb u i@(a,b,c,dc,kvs,ts,abst) = do
  let key = pathKey u
      u' = keyText key
      filepath' = fragmentFile (fragmentFor Annotation key)
      jsonpath' = fragmentJSONFile (fragmentFor Annotation key)
  aux <- readAuxLinks key
  let titleHtml    = nominalToRealInflationAdjusterHTML c $ typesetHtmlField $ titlecase' a
  let authorHtml   = typesetHtmlField b
  -- obviously no point in trying to reformatting date/DOI, so skip those
  let abstractHtml = typesetHtmlField abst
  -- TODO (2021-02-02): this is fairly redundant with 'pandocTransform' in hakyll.hs; but how to fix without circular dependencies…
  let pandoc = Pandoc nullMeta $ generateAnnotationBlock md am sdb (toPath u', Just (titleHtml,authorHtml,c,dc,kvs,ts,abstractHtml)) aux
  when (hasAbstract abst) $ void $ createAnnotations md pandoc
  pandoc' <- do let p = walk (hasAnnotation md) $
                        walk (linkIcon . linkLive . nominalToRealInflationAdjuster) $
                              convertInterwikiLinks $
                              walk addPageLinkWalk $
                              parseRawAllClean pandoc
                walkM (imageLinkHeightWidthSet <=< addCanPrefetch <=< localizeLink am) $ walk (applyImageInversion md) p
  -- Repeated citations in generated fragments receive the same metadata ID.
  -- Disambiguate after all ID-producing transforms, including the header.
  let final@(Pandoc _ finalBlocks) = identUniquefy pandoc'
      finalHTMLEither = runPure $ writeHtml5String safeHtmlWriterOptions final
      -- try to add image height=/width= attributes to `<img>` elements for faster rendering for annotations
      finish = addImgDimensions . applyImageInversionHTML md
      facts = AnnotationFacts { factDate = if isDate c then dateTruncateBad c else ""
                              , factFileSize = fst <$> M.lookup key sdb }

  let uEncoded = urlEncodeT u'
  when (fromIntegral (T.length uEncoded) > C.annotationURLWarningLength) $
    logWarning File "writeAnnotationFragment" "annotation fragment path → URL truncated; check that the truncated file name is still unique, otherwise some popups will be wrong"
      [showT uEncoded <> " → " <> showT (T.take (naturalLimit C.annotationURLPreviewLength) u')]

  case finalHTMLEither of
    Left er -> error ("LinkMetadata.writeAnnotationFragment: Writing annotation fragment failed! " ++ show u ++ " : " ++ show i ++ " : " ++ show er)
    Right finalHTML -> do finalHTML' <- finish finalHTML
                          writeUpdatedFile "annotation" filepath' finalHTML'
                          -- Hakyll may already have taken its file listing.
                          writeUpdatedFile "annotation" ("./_site/"++filepath') finalHTML'
                          finalJSON <- annotationJSON finish facts finalBlocks
                          writeUpdatedFile "annotation" jsonpath' finalJSON
                          writeUpdatedFile "annotation" ("./_site/"++jsonpath') finalJSON

-- walk each page, extract the links, and create annotations as necessary for new links
createAnnotations :: Metadata -> Pandoc -> IO ()
createAnnotations md = createAnnotationLinks md . extractAnnotationLinks

createAnnotationLinks :: Metadata -> [AnnotationLink] -> IO ()
createAnnotationLinks md = Par.mapM_ (annotateLink md)

annotateLink :: Metadata -> AnnotationLink -> IO AnnotationOutcome
annotateLink md x@(AnnotationLink targetT tooltip)
  | let targetT' = T.replace "https://gwern.net/" "/" (pathText targetT) in
      anyPrefixT targetT' ["/metadata/", "/doc/www/", "/ref/", "/blog/", "#", "!", "\8383", "$"] = return Skipped -- annotation intermediate files, self-links, interwiki links, and inflation-adjusted currencies *never* have annotations. And "/blog/" links are always generated *from* annotations and thus don't need to be checked.
  | otherwise =
  do let target = targetT
     when (T.takeEnd 3 (pathText target) == "%20" || T.last (pathText target) == ' ') $ errorT $ "LinkMetadata.annotateLink: URL ends in space? " <> pathText target <> " (" <> tshow x <> ")"
     -- normalize: convert 'https://gwern.net/doc/foo.pdf' to '/doc/foo.pdf' and './doc/foo.pdf' to '/doc/foo.pdf'
     -- the leading '/' indicates this is a local Gwern.net file
     let target' = T.replace "https://gwern.net/" "/" (pathText target)
     let target'' = if T.head target' == '.' then T.drop 1 target' else target'

     -- check local link validity: every local link except tags should exist on-disk:
     missing <- if T.head target'' /= '/' || "/metadata/annotation/" `T.isPrefixOf` target'' then pure False else
       do let localPath = maybe "" repoFilePath (sitePathToFile target'') -- ("": the root, which is no file)
          isDirectory <- doesDirectoryExist localPath
          when isDirectory $ errorT ("LinkMetadata.annotateLink: Attempted to annotate a directory, which is not allowed (links must be to files or $DIRECTORY/index): " <> target' <> " : " <> pathText target <> " (" <> tshow x <> ")")
          let target''' = maybe "" (repoFilePath . either id id) (localSizeFile (toPath target''))

          if takeFileName target''' == "index" || takeFileName target''' == "index.md" then pure False else
             do exist <- (||) <$> doesFileExist target''' <*> doesFileExist localPath -- an extensionless path can be a script (`/static/build/newsletter-lint`), not an essay
                unless exist $ logError Url "annotateLink" "linked file does not exist?" [showT (fileT target''') <> " (" <> pathText target <> ") (" <> tshow x <> ")"]
                pure (not exist)

     -- (An Arxiv PDF or a mirror can have a record of its own, before that of the page which `preferredSource` chooses.)
     let known = toKey target''
         key = keyText (toKey (preferredSource target''))
     case M.lookup known md of
       Just i -> pure (Available (keyPath known) i)
       Nothing | Just i <- M.lookup (toKey key) md -> pure (Available (toPath key) i)
       -- Record nothing, as the link or file will be fixed. An entry would be listed in /doc/newest/index, whose links
       -- would then recreate it whenever it was deleted.
       Nothing | missing -> pure RetryLater
       Nothing -> do
         probe <- oncePerRun probedThisRun (toPath key) (probeLink md (toPath key))
         let stored = keyText (pathKey (storedTarget probe))
         case M.lookup (toKey stored) md of
           Just i -> pure (Available (toPath stored) i)
           Nothing -> do
             slot <- oncePerRun publishedThisRun (toPath stored) (newMVar Unpublished)
             modifyMVar slot (publish (toPath stored) probe tooltip)

-- Probing is shared by request. Distinct requests may converge on the
-- same storage key, so serialize publication separately by that key.
data Publication = Unpublished | Negative RecordedNegative | Published MetadataItem

publish :: Path -> ProbedLink -> T.Text -> Publication -> IO (Publication, AnnotationOutcome)
publish key _ _ state@(Published item) = pure (state, Available key item)
publish key _ "" state@Negative{} = pure (state, NegativeRecorded key)
publish key probe tooltip state = do
  result <- resolveProbe tooltip probe
  case (state, result) of
    (Negative _, Left _) -> pure (state, NegativeRecorded key)
    (_, Left Temporary) -> pure (state, RetryLater)
    (_, Left Permanent) -> do
      receipt <- appendNegative key
      pure (Negative receipt, NegativeRecorded key)
    (Negative receipt, Right (_,scraped)) -> do
      let item = addURLDOI key scraped -- the item as it is stored
      replaced <- upgradeNegative receipt item
      if replaced then success item else pure (state, RetryLater)
    (_, Right (_,scraped)) -> let item = addURLDOI key scraped in appendLinkMetadata key item >> success item
  where success item = pure (Published item, Available key item)

probedThisRun :: OncePerRun Path ProbedLink
probedThisRun = unsafePerformIO newOncePerRun
{-# NOINLINE probedThisRun #-}

publishedThisRun :: OncePerRun Path (MVar Publication)
publishedThisRun = unsafePerformIO newOncePerRun
{-# NOINLINE publishedThisRun #-}

-- walk the page, and modify each URL to specify if it has an annotation available or not, and add its link ID:
-- WARNING: all pseudo-URLs like interwikis ('!W') or inflation-adjustments ('$2025') must be gone at this point, and converted to proper URLs. Assigning link IDs based on a link like '!W' is useless and collides all WP links.
hasAnnotation :: Metadata -> Block -> Block
hasAnnotation md = walk (hasAnnotationOrIDInline md)

-- Ordinary essays keep readable/explicit duplicate IDs for editorial linting.
-- Only new IDs from the URL-hash fallback are allocated uniquely per document.
hasAnnotationPage :: Metadata -> Pandoc -> Pandoc
hasAnnotationPage md = annotateUniqueFallbackLinks (hasAnnotationOrIDInlineWithOrigin md)

-- Defer occurrence allocation until transforms such as heading self-linking
-- have removed their discarded links; otherwise a deleted first occurrence
-- could take the unsuffixed ID needed by a later surviving link.
hasAnnotationPageWith :: Monad m => Metadata -> (Pandoc -> m Pandoc) -> Pandoc -> m Pandoc
hasAnnotationPageWith md = annotateUniqueFallbackLinksWith (hasAnnotationOrIDInlineWithOrigin md)

hasAnnotationOrIDInline :: Metadata -> Inline -> Inline
hasAnnotationOrIDInline md = fst . hasAnnotationOrIDInlineWithOrigin md

hasAnnotationOrIDInlineWithOrigin :: Metadata -> Inline -> (Inline, Bool)
hasAnnotationOrIDInlineWithOrigin md inline = case inline of
    link@(Link  (_, classes, _) _ (url, _)) -> process classes url link
    img@(Image (_, classes, _) _ (url, _))  -> process classes url img
    _ -> (inline, False)
  where
    hasAnyAnnotatedClass :: [T.Text] -> Bool
    hasAnyAnnotatedClass = hasAny C.annotationClasses

    process :: [T.Text] -> T.Text -> Inline -> (Inline, Bool)
    process classes url x
      | hasAnyAnnotatedClass classes = (x, False)
      | otherwise = processLink md url x

    processLink :: Metadata -> T.Text -> Inline -> (Inline, Bool)
    processLink metadatadb url x =
        let canonicalUrl = keyText (toKey url)
         -- NOTE: we do not implement any blacklists or exclusion here, but defer it to the Metadata database, which will or will not have a Nothing vs Just entry; so all that logic is handled by `linkDispatcherURL` creating them in the first place.
        in if "/blog/" `T.isPrefixOf` canonicalUrl then (x, False) else
             case M.lookup (toKey canonicalUrl) metadatadb of
               Nothing                     -> addID metadatadb Nothing x
               Just ("","","","",[],[],"") -> addID metadatadb Nothing x
               Just metadataItem           -> addID metadatadb (Just metadataItem)
                                               (addRecentlyChanged metadataItem $ addHasAnnotation metadataItem x)
-- TODO (2026-12-20): figure IDs & image backlinks, as one design: *the <figure> is the anchor of a figure, not its <img>*.
-- Problem 1 (duplicate IDs): Pandoc turns a standalone captioned image `![caption](/foo.jpg){#foo-2 .bar}` into
-- `Figure ("foo-2",[],[]) … [Plain [Image ("",["bar"],[]) …]]`: the ID moves to the <figure>, the classes stay on the <img>, and so
-- `addID` gives the ID-less <img> its usual automatic ID. If the image (or a link to it) is already on the page, that is a duplicate ID
-- which the author's explicit ID was meant to prevent; hence the current rule to also write `.id-not` (</style-guide-gwerndown#link-ids>).
-- Problem 2 (image backlinks): backlinks extract only Links (`Query.extractLinkIDsWith`), so an annotated image file cannot show where it
-- is used (eg. `/doc/2022-foo-figure1.jpg`, annotated for its long caption & embedded in the annotation of `/doc/2022-foo.pdf`, should
-- point back to the PDF without hardwiring a self-referential link into the caption).
-- Design:
-- 1. Every Figure gets an ID & its Images get none: a Block-level pass, run before this Inline-level walk in both `hasAnnotation` &
--    `hasAnnotationPageWith`, which for `Figure (i,_,_) _ body` keeps an explicit `i`, else moves the body Image's automatic ID up to the
--    Figure, and marks the body Images `id-not`. An explicit ID then simply wins, and `.id-not` need never be written by hand.
-- 2. Backlink extraction emits `(image URL, Figure ID)` for a Figure, and `(image URL, Image ID)` for an inline Image outside any Figure
--    (which gets an automatic ID as now, or the author's explicit one). The figure is also the better context: it includes the caption.
-- Researched 2026-12-20:
-- - It is a Figure only if the image is alone in its paragraph & has a non-empty caption (incl. inside a blockquote or list item). With an
--   empty caption, other text in the paragraph, a trailing backslash, or inside a pipe-table cell, it stays an inline Image & keeps an
--   explicit ID itself. Raw-HTML <img>/<figure> in Markdown are RawInline/RawBlock, invisible to both passes even with an `id`.
-- - Nothing consumes an <img>'s automatic ID today: backlinks & link-bibliographies extract only Links; /ref/ IDs are resolved from the
--   global URL↔ID database, not page anchors; the JS does not appear to select images by ID (grepped, not audited); and of ~1,015 image
--   IDs on the Markdown pages, no within-page or cross-page link targets one. The ID string is unchanged by the move, so `page#id` would
--   still resolve, to the <figure>. Only 10 figures have an explicit ID (7 carry a manual `.id-not`).
-- - A Figure's caption is duplicated into its Image's alt, so caption Links are visited twice; harmless, as the alt is written as text.
-- Open questions:
-- - Repeated figures still collide (2 <figure>s with 1 automatic ID), as does a figure + a text link to the same file. That is intended:
--   it is the usual editorial decision (number it, or it is redundant) & stays visible to the duplicate-ID lint.
-- - Figures parsed from annotation HTML have no ID & would gain the image's automatic one: check that several annotations transcluded
--   into one page do not then collide.
-- - Unverified: whether `GenerateBacklinks` filters out image-file targets, & whether the context-transclusion JS handles an anchor on a
--   <figure> as well as on an inline element.
-- Afterwards: drop the `.id-not` sentence from /style-guide-gwerndown#link-ids & the 7 manual `.id-not`s (lorem-multimedia, lorem-block, silk-road, otaku).
addID :: Metadata -> Maybe MetadataItem -> Inline -> (Inline, Bool)
addID md maybeMetadataItem inline = case inline of
    (Link x@(anchor, classes, _) e (url, title)) ->
        if anchor == "" && "id-not" `notElem` classes
            then let (attr, origin) = generateLinkID x maybeMetadataItem url
                 in (Link attr e (url, title), origin == FallbackID)
            else (inline, False)
    (Image x@(anchor, classes, _) e (url, title)) ->
        if anchor == "" && "id-not" `notElem` classes
            then (Image (fst $ generateLinkID x maybeMetadataItem url) e (url, title), False)
            else (inline, False)
    _ -> handleInvalidAddIDCall maybeMetadataItem inline
 where
        generateLinkID :: Attr -> Maybe MetadataItem -> T.Text -> (Attr, IDOrigin)
        generateLinkID ("", classs, kvs) maybeMetadataItem' url =
            let (ident, origin) = case maybeMetadataItem' of
                    Nothing                            -> generateIDWithOrigin md (toPath url) "" ""
                    Just (_, author, date, _, _, _, _) -> generateIDWithOrigin md (toPath url) author date
            in ((ident, classs, kvs), origin)
        -- if it has an ID already, avoid overriding?
        generateLinkID a _ _ = (a, NonFallbackID)

        handleInvalidAddIDCall :: Maybe MetadataItem -> Inline -> a
        handleInvalidAddIDCall maybeMetadataItemBad inlineBad = error $
            "LinkMetadata.hs: addID: called with " ++
            show maybeMetadataItemBad ++
            " annotation and a non-Link Inline element:" ++
            show inlineBad ++
            "; This should never happen."

-- Unlike the size histogram, prefetch must distinguish a missing file from
-- an empty one. Handle disappearance at the stat itself, including during a build.
localFileSize :: Path -> IO (Maybe Natural)
localFileSize url = do
  result <- traverse (tryIOError . getFileSize . repoFilePath) (sitePathToFile (pathText url))
  case result of
    Just (Left err) | not (isDoesNotExistError err) -> ioError err
    Just (Right n) | n >= 0 -> return (Just (fromInteger n))
    _ -> return Nothing

-- The JS prefetches by default. Opt out for missing, large or unviewable local files.
addCanPrefetch :: Inline -> IO Inline
addCanPrefetch x@(Link (_,classes,_) _ (f,_))
 | "prefetch" `elem` classes || "prefetch-not" `elem` classes = return x
 | not (isLocal f) = return x
 | "/metadata/" `T.isPrefixOf` f = return x
 | not (isFileViewable (toPath f)) = return $ addClass "prefetch-not" x
 | otherwise = do
    size <- localFileSize (toPath f)
    case size of
      Just n | n < C.maxPrefetchBytes -> return x
      _ -> return $ addClass "prefetch-not" x
addCanPrefetch x = return x

-- addHasAnnotation :: MetadataItem -> Inline -> Inline
-- addHasAnnotation (title,aut,dt,_,miscMetadata,_,abstrct) x@(Link (a,b,c) e (f,g))
--   | wasAnnotated x = x'
--   -- WARNING: Twitter is currently handled in Config.LinkArchive, because whether a Twitter/Nitter URL is a valid 'annotation' depends on whether there is a Nitter snapshot hosted locally the JS can query. Many Nitter snapshots, sadly, fail, so it is *not* guaranteed that a Twitter URL will have a usable snapshot. TODO (<=2025-12-31): when Twitter is merged into the backend, parsing the Nitter mirrors to create proper annotations, rather than using JS to parse them at runtime, this should be removed.
--   | length abstrct > CM.minimumAnnotationLength  = addClassPopupNot miscMetadata $ addClass "link-annotated" x' -- full annotation, no problem.
--    -- may be a partial…?
--   | not $ unsafePerformIO $ doesFileExist $ fragmentFile $ fragmentFor Annotation $ toKey f = x'
--   -- | unsafePerformIO $ do
--   --                         (filepath',_) <- getAnnotationLinkCheck $ T.unpack f
--   --                         return $ filepath' == ""
--   --     = x' -- no, a viable partial would have a (short) fragment written out, see `writeAnnotationFragment` logic; WARNING: race condition here - what if we process a full annotation, which links to a partial (eg. its author) *before* the partial has been written out? we will get a spurious 'no full or partial annotation' return... The current compromise is to try to process all URLs with short/empty annotations first (which might be partials) and then when the fragments should all be written out, rerun with the regular batch
--   | otherwise = addClassPopupNot miscMetadata $ addClass "link-annotated-partial" x'
--   where
--     g'
--       | g/="" = g
--       | title=="" && aut=="" = g
--       | title/="" && aut=="" = T.pack title
--       | title=="" && aut/="" = T.pack $ authorsToCite (T.unpack f) aut dt
--       | otherwise = T.pack $ "'" ++ title ++ "', " ++ authorsToCite (T.unpack f) aut dt
--     x' = Link (a,b,c) e (f,g')
-- addHasAnnotation _ z = z

addHasAnnotation :: MetadataItem -> Inline -> Inline
addHasAnnotation meta x@(Link  attr e target) = addHasAnnotationLinkLike meta "link"  Link  attr e target x
addHasAnnotation meta x@(Image attr e target) = addHasAnnotationLinkLike meta "image" Image attr e target x
addHasAnnotation _ z = z
addHasAnnotationLinkLike :: MetadataItem
                         -> T.Text -- prefix
                         -> (Attr -> [Inline] -> Target -> Inline)  -- constructor
                         -> Attr -> [Inline] -> Target
                         -> Inline  -- original for wasAnnotated check
                         -> Inline
addHasAnnotationLinkLike (title,aut,dt,_,miscMetadata,_,abstrct) prefix mkInline (a,b,c) e (f,g) x
  | wasAnnotated x = x'
  | T.compareLength (visibleAbstract abstrct) (naturalLimit CM.minimumAnnotationLength) == GT = addClassPopupNot miscMetadata $ addClass (prefix`T.append`"-annotated") x'
  | not $ unsafePerformIO $ doesFileExist $ fragmentFile $ fragmentFor Annotation (toKey f) = x'
  | otherwise = addClassPopupNot miscMetadata $ addClass (prefix`T.append`"-annotated-partial") x'
  where
    g'
      | g/="" = g
      | title=="" && aut=="" = g
      | title/="" && aut=="" = title
      | title=="" && aut/="" = authorsToCite (toPath f) aut dt
      | otherwise = "'" <> title <> "', " <> authorsToCite (toPath f) aut dt
    x' = mkInline (a,b,c) e (f,g')

-- sometimes we want to disable a popup on a link where the popup view would be bad for whatever reason (eg. spoilers hidden by reader-mode on the main page). The property to disable a popup is '.extract-not'. So we check if the page has .extract-not set in its metadata; specifically, its 'css-extension' key.
addClassPopupNot :: [(T.Text,T.Text)] -> Inline -> Inline
addClassPopupNot []           x = x
addClassPopupNot [("","")]    x = error $ "LinkMetadata.addClassPopupNot: invalid metadata key-value dict passed in Only empty strings? Other input was: " ++ show x
addClassPopupNot miscMetadata x = case lookup "css-extension" miscMetadata of
                                    Just cssExtensions -> if not ("extract-not" `T.isInfixOf` cssExtensions) then x else addClass "extract-not" x
                                    Nothing        -> x

-- checks if a Link was recently modified & sets a '.link-modified-recently' class (with usual negation '.link-modified-recently-not') for CSS styling.
-- Exclusions: indexes/tag-directories, because they churn far too frequently (and contain intrinsically dated contents) to be worth highlighting to readers; Wikipedia links (too numerous).
-- Does an author field look like a scraping accident: a separator or markup left in it, or trailing punctuation?
-- A '&' followed by a ZERO WIDTH SPACE is not one: that is the documented way to protect a name like "Revive &​ Restore" from
-- the " & " → ", " author-cleanup rule (see `Config.Metadata.Author`), so it was put there deliberately; flagging it
-- would require whitelisting every protected name a second time. Whitelisted authors & the empty field are fine.
-- Trailing punctuation which is part of a name is fine too: the period of an initial ("Jane D.") & the underscore of a
-- handle ("m4r1k_", "_jackdk_"). A bracketed role is not part of a name, & is banned by the style guide (§ Authors), so
-- "Scott DiBerardino (translator)" is flagged, by its closing bracket.
-- Does a title contain TeX math, ie. a '$…$' span with a TeX command inside ('$\\frac{a}{b}$')? Dollar amounts ('$5 & $10') & mentions of a command outside math ('the `\\marginnote` command') do not count.
titleHasTeX :: T.Text -> Bool
titleHasTeX t = any hasCommand (odds (T.splitOn "$" t))
  where odds (_:inside:rest@(_:_)) = inside : odds (drop 1 rest) -- only spans closed by a second '$'
        odds _ = []
        hasCommand = any (maybe False (isAlpha . fst) . T.uncons) . drop 1 . T.splitOn "\\"

authorLooksMangled :: T.Text -> Bool
authorLooksMangled a = not (T.null a) && a `notElem` CA.authorWhitelist &&
                       (anyInfixT (T.replace "&\8203" "" a) C.badAuthorSubstrings || badEnding)
  where end = T.last a
        -- A final author's punctuation exception must not hide errors elsewhere in the byline.
        badEnding = isPunctuation end && end `notElem` ['.', '_'] &&
                    snd (T.breakOnEnd ", " a) `notElem` CA.authorWhitelist

-- | Is one of the authors a URL ("www.protoculture-mag.com", "https://example.com/about")? A PDF's 'Creator' field or a
-- page's byline link scraped as its author. (A bare domain can be the name an organization goes by: "15.ai", "Rotten.com".)
authorLooksLikeURL :: T.Text -> Bool
authorLooksLikeURL = any (\a -> a `notElem` CA.authorWhitelist && ("www." `T.isPrefixOf` T.toLower a || "://" `T.isInfixOf` a)) . T.splitOn ", "

-- | Is a date in the author field, as the whole field or inside it? Either an ISO date/year as 1 of the comma-separated 'authors', or
-- a month written out next to a day or year: "Mar 15, 2017", "Written on Sat, 24 Jul 2021". (`isDate` alone accepts only
-- 'YYYY[-MM[-DD]]', so it misses every written-out date.) A month by itself is a name: "April Smith", "Theresa May".
authorLooksDated :: T.Text -> Bool
authorLooksDated a = T.any isDigit a && a `notElem` CA.authorWhitelist && not (M.member a CL.authorLinkDB) &&
                     (any (\x -> x /= "" && isDate x) (T.splitOn ", " a) || or (zipWith monthAndNumber ws (drop 1 ws)))
  where ws = T.words $ T.map (\c -> if c `T.elem` ",.()" then ' ' else c) $ T.toLower a
        monthAndNumber x y = (isMonth x && isDayOrYear y) || (isDayOrYear x && isMonth y)
        isMonth w = w `elem` months || w `elem` map (T.take 3) months || w == "sept"
        months = ["january", "february", "march", "april", "may", "june", "july", "august", "september", "october", "november", "december"] :: [T.Text]
        isDayOrYear w = let (n, suffix) = T.span isDigit w in
                          (T.length n `elem` [1,2] && suffix `elem` ["", "st", "nd", "rd", "th"]) || (T.length n == 4 && suffix == "")

-- | Is the author of a PDF the software or account which made the file, rather than a person? Only for PDFs, whose embedded
-- metadata is often wrong: elsewhere, these names are usually right ("Microsoft", "Xiaodong Liu#microsoft").
-- The `filterMeta` blacklist runs when a PDF is scraped, so a name blacklisted later remains in the cache: for `auto.gtx`
-- (`cached`), check that too. (Not in the curated databases, as its substrings can match within long lists of real authors.)
authorLooksScraped :: Bool -> Path -> T.Text -> Bool
authorLooksScraped cached p a = not (T.null a) && "/" `T.isPrefixOf` pathText p && ".pdf" `T.isSuffixOf` dropSuffix (pathText p) && a `notElem` CA.authorWhitelist &&
                                (isPDFSoftwareAuthor a || (cached && T.null (filterMeta a)))

-- | Which authors are an unreviewed single word? Aside from the handles which `authorProfile` recognizes, that is usually an error: a paper's
-- byline cut down to a surname ("Konopka" of 'Konopka et al 2018'), or the account which made a PDF ("TMeyer"). The full byline should be
-- looked up, or if it really is the name (organizations, pseudonyms, classical authors), it should be given a link in
-- `Config.Metadata.AuthorLink`, or failing that, be added to `Config.Metadata.Author.authorLinkBlacklist`: any of these silences it.
-- (An account name should also be blacklisted in `Config.Metadata.Format.filterMetaBadWholes`.)
authorsSingleWord :: Path -> T.Text -> [T.Text]
authorsSingleWord p a = [x | not (anyInfixT (pathText p) CA.authorHandleSites), x <- authors, x `notElem` CA.authorWhitelist, authorNeedsLink x, isNothing (authorProfile (pathText p) (length authors == 1) x), [_] <- [T.words x]]
  where authors = T.splitOn ", " a

addRecentlyChanged :: MetadataItem -> Inline -> Inline
addRecentlyChanged (_,_,_,"",       _,_,_) x                     = x
addRecentlyChanged (_,_,_,dtChanged,_,_,_) x@(Link _ _ (url,_))  = -- (the Wikipedia test is on the link's target: the item's 1st field is its title)
  if dtChanged < CM.currentMonthAgo || hasClass "link-modified-recently-not" x || "/index" `T.isInfixOf` url || "wikipedia.org/wiki/" `T.isInfixOf` url then x
  else addClass "link-modified-recently" x
addRecentlyChanged (_,_,_,dtChanged,_,_,_) x@(Image _ _ (url,_)) =
  if dtChanged < CM.currentMonthAgo || hasClass "image-modified-recently-not" x || "/index" `T.isInfixOf` url then x
  else addClass "image-modified-recently" x
addRecentlyChanged _ x                                           = x

-- was this link given either a partial or full annotation?
wasAnnotated :: Inline -> Bool
wasAnnotated x@Link{}  = isAnnotatedInline x
wasAnnotated x@Image{} = isAnnotatedInline x
wasAnnotated x = error $ "LinkMetadata.wasAnnotated: tried to get annotation status of a non-Link/Image element, which makes no sense? " ++ show x
isAnnotatedInline :: Inline -> Bool
isAnnotatedInline x = any (`hasClass` x) C.positiveAnnotationClasses

-- Untitled links display their URL instead. This becomes a *raw* HTML inline, which Pandoc will not escape for us, so query-strings like `?v=foo&t=1s` must be escaped here.
urlAsTitleHTML :: Path -> T.Text
urlAsTitleHTML u = "<code>" <> T.replace ">" "&gt;" (T.replace "<" "&lt;" (T.replace "&" "&amp;" (pathText u))) <> "</code>"

data AuxLinks = AuxLinks
  { backlinksFragment :: Maybe Fragment
  , similarFragment :: Maybe Fragment
  , bibliographyFragment :: Maybe Fragment
  }

-- Preserve the three paragraph slots even if a control is absent.
auxiliaryControls :: Bool -> AuxLinks -> [[Inline]]
auxiliaryControls hasTags aux = go hasTags
  [control "backlinks" "backlinks" "Reverse citations for this page." <$> backlinksFragment aux,
   control "similars" "similar" "Similar links for this link (by text embedding)." <$> similarFragment aux,
   control "link-bibliography" "bibliography" "Link-bibliography for this annotation (list of references/sources/links it cites)." <$> bibliographyFragment aux]
  where
    control cls label tip frag = Span ("",[cls],[])
      [Link ("",["aux-links","id-not",cls],[]) [Str label] (pathText (fragmentHref frag),tip)]
    go _ [] = []
    go seen (Nothing:rest) = [] : go seen rest
    go seen (Just x:rest) = (if seen then [Str ";",Space,x] else [x]) : go True rest

generateAnnotationBlock :: Metadata -> ArchiveMetadata -> SizeDB -> (Path, Maybe MetadataItem) -> AuxLinks -> [Block]
generateAnnotationBlock md am sdb (f, ann) aux =
  case ann of
     Nothing                 -> nonAnnotatedLink
     -- Just ("",   _,_,_,_,_,_)  -> nonAnnotatedLink
     -- Just (_,    _,_,_,_,_,"") -> nonAnnotatedLink
     Just x@(tle,aut,dt,_,kvs,ts,abst) ->
       let tle' = if T.null tle then urlAsTitleHTML f else Typography.titleWrap tle
           lid  = generateID md f aut dt
           lid' = if lid/="" then "annotation-" `T.append` lid else
                     error ("LinkMetadata.generateAnnotationBlock: `generateID` failed to yield a non-empty ID on a link. Input was: " ++ show x)
           -- NOTE: we cannot link to an anchor fragment in ourselves, like just link in the annotation header to `#backlink-transclusion`, because it would severely complicate all the anchor-rewriting logic (how would it know if `#backlink-transclusion` refers to something *in* the annotation, or is a section or anchor inside the annotated URL?). But fortunately, by the logic of caching, it doesn't much matter if we link the same URL twice and pop it up the first time vs transclude it inside the popup/popover the second time.
           lidBacklinkFragmentID    = if lid=="" then "" else "backlink-transclusion-"    `T.append` lid
           lidSimilarLinkFragmentID = if lid=="" then "" else "similarlink-transclusion-" `T.append` lid
           lidLinkBibLinkFragmentID = if lid=="" then "" else "link-bibliography-transclusion-" `T.append` lid
           author = authorCollapse (pathText f) aut

           dt' = dateTruncateBad dt
           date = if dt'=="" || not (isDate dt) then [] else [Span ("", ["date", "cite-date"],
                                                 if T.length dt' > 4 then [("title",dt')] else []) -- don't set a redundant title
                                           [Str (T.take 4 dt')]]
           tags = if null ts then [] else [tagsToLinksSpan ts]
           append cls ident label frag =
             "<div class=\"" <> cls <> "-append aux-links-append collapse\" id=\"" <> ident <>
             "\" >\n<p><a class=\"id-not include-even-when-collapsed\" href=\"" <> pathText (fragmentHref frag) <>
             "\">" <> label <> "</a></p>\n</div>"
           appended = maybe "" (append "backlinks" lidBacklinkFragmentID "<strong>Backlinks</strong>:") (backlinksFragment aux) <>
                      maybe "" (append "similars" lidSimilarLinkFragmentID "<strong>Similar Links:</strong>") (similarFragment aux) <>
                      maybe "" (append "link-bibliography" lidLinkBibLinkFragmentID "<strong>Bibliography:</strong>") (bibliographyFragment aux)
           doi = kvDOI kvs
           values = if doi=="" then [] else [("doi",processDOI doi)]
           link = addRecentlyChanged x $ linkLive $ unsafePerformIO $ localizeLink am $ -- HACK (2024-04-13): force archiving & link-living because it is not firing reliably (particularly on Twitter partials); another Raw HTML issue? it's suspicious that we have that RawInline right there… which might disable walks?
             -- NOTE: 'data-id-ref' is no longer used to provide '/ref/$ID' URLs in popup title-bars due to confusion and bad mobile UX, and currently has no function. I do still want to expose the /ref/ functionality to the reader *somehow*, just don't yet know how...
             Link (lid', [if hasAbstract abst then "link-annotated" else "link-annotated-partial"], ("id-ref",lid):values) [RawInline (Format "html") (escapeBareAmpersands tle')] (pathText f,"")
           -- Wrap inline abstracts without nesting block HTML inside a paragraph.
           abst' = wrapInlineHTMLInParagraph abst
       in
         map Para
          ([[link]
         , author
         , date
         , tags] ++
         filesizeLines ++
          auxiliaryControls (not (null tags)) aux) ++
         (if not (hasAbstract abst) then [] else [BlockQuote [RawBlock (Format "html") (rewriteAnchors f abst' <> appended)]]) ++
         generateFileTransclusionBlock am f (if T.null tle then Nothing else Just tle)
    where
      filesize = filesizeSpan sdb f
      filesizeLines = if null filesize then [] else [filesize]

      nonAnnotatedLink :: [Block]
      nonAnnotatedLink = [Para [Link nullAttr [Str (pathText f)] (pathText f, "")]] ++
                         map Para filesizeLines ++
                         generateFileTransclusionBlock am f Nothing
-- generate an 'annotation block' except we leave the actual heavy-lifting of 'generating the annotation' to transclude.js, which will pull the popups annotation instead dynamically/lazily at runtime. As such, this is a simplified version of `generateAnnotationBlock`.
generateAnnotationTransclusionBlock :: ArchiveMetadata -> (Path, MetadataItem) -> [Block]
generateAnnotationTransclusionBlock am (f, x@(tle,_,_,_,_,_,_)) =
                                let tle' = if T.null tle then urlAsTitleHTML f else tle
                                    -- NOTE: we set this on special-case links like Twitter links anyway, even if they technically do not have 'an annotation'; the JS will handle `.include-annotation` correctly anyway
                                    link = linkIcon $ addRecentlyChanged x $ addHasAnnotation x $ Link ("", ["id-not", "include-annotation"], [])
                                      [RawInline (Format "html") (escapeBareAmpersands tle')] (pathText f,"")

                                    fileTransclude = if wasAnnotated link then [] else generateFileTransclusionBlock am f Nothing
                                    linkColon | wasAnnotated link || null fileTransclude = []
                                              | ".pdf" `T.isInfixOf` pathText f && not (wasAnnotated link) = [Span ("",["mobile-not"],[]) [Str " \8202:"]] -- if there is nothing like a bl/sl/abstract and it's a PDF, then the transcluded PDF will be invisible on mobile, and we will see a weird section like 'PDF title:\n[blank space]', because the PDF transclude will be hidden as useless on mobile but the colon will still be implying it's there
                                              | otherwise = [] -- TODO (2025-12-27): might be causing link chomping now? -- [Str " \8202:"] -- HAIR SPACE to avoid link chomping
                                in Para [Strong (link:linkColon)] : fileTransclude

-- transclude a *file* (or possibly a URL) directly, if possible. For example, an image will be displayed by `generateAnnotationTransclusionBlock` as a normal list item with its name & metadata as text, but then the image itself will be displayed immediately following it. `generateFileTransclusionBlock` handles the logic of transcluding each supported file type, as each file will require a different approach. (Image files are supported directly by Pandoc, but video files require raw HTML to be generated, while CSV files must be rendered to HTML etc.)
--
-- Collapse behavior: media types are displayed by default everywhere (the user wants to see them immediately because it's easy to see an image etc., and performance-wise they are cheap, because they are either small like images or set to their equivalents of 'lazy loading' like video/audio); document types are collapsed by default everywhere (many users will have no interest and documents like PDFs or HTML can be almost arbitrarily large, like a HTML mirror of "The Forgotten Pixel Art Masterpieces of the PlayStation 1 Era" which due to the animations is fully 183MB!).
-- We want to display media (particularly images) by default, so tag-directories can serve as informal 'galleries'; many images will never be seen in pages/annotations, nor do I want to constantly update a 'gallery' page with every single minimally-interesting image, and images are highly suitable for browsing very rapidly through, so it is fine to display all images for scrolling through.
--
-- For a list of legal Gwern.net filetypes, see </lorem-link#file-type>.
-- Supported: documents/code (most, see `isDocumentPreviewable`/`isCodePreviewable`); images (all except PSD); audio (MP3); video (avi, MP4, WebM, YouTube, except SWF); archive/binary (none).
-- Views: for the purposes of popups & prefetches, we distinguish between a document being 'viewable' and 'previewable'. A 'viewable' document is itself, the raw original literal file, 'viewable' in-browser, like a PDF; a 'previewable' document may not be viewable (because that doesn't work at all, or it looks bad, or it is too large etc.), but there is some version of it which can be 'viewable' (eg. a HTML-rendered export of a spreadsheet). A key performance difference here is that a 'viewable' file, like a PDF, can be worth prefetching, because if the reader wants to read it, that saves time; however, for a 'previewable' file, that is *not* the case---prefetching the file doesn't prefetch the preview-version and so the reader still has to wait on that.
generateFileTransclusionBlock :: ArchiveMetadata -> Path -> Maybe T.Text -> [Block]
generateFileTransclusionBlock am f suppliedTitle = if null generateFileTransclusionBlock' then [] else [Div ("", ["aux-links-transclude-file"], []) generateFileTransclusionBlock']
 where
   f'     = unsafePerformIO $ localizeLinkURL am f
   localP = isLocal (pathText f')
   liveP  = alreadyLive $ linkLiveString (pathText f') -- for web pages which are link-live capable, we wish to file-transclude them; this is handled by annotations as usual, but for annotation-less URLs we have the same problem as we do for annotation-less local-file media - #Miscellaneous tag-directories get shafted. So we check for link-live here and force a fallback for links which are live but annotation-less.
   fileSizeMBString
     | localP, Just bytes <- unsafePerformIO (localFileSize f')
     , let mb = round (toInteger bytes % 1000000)
     , mb >= CM.minFileSizeWarning = tshow mb <> "MB"
     | otherwise = ""
   fileTypeDescription | C.youtubeWatchPrefix `T.isPrefixOf` pathText f = "YouTube video"
                       | C.twitterHostPrefix `T.isPrefixOf` pathText f && C.twitterStatusInfix `T.isInfixOf` pathText f = "Tweet"
                       | otherwise = CM.fileExtensionToEnglish $ pathExtension (pathText f')
   fileTypeDescriptionString  | fileTypeDescription/="" = fileTypeDescription
                              | liveP && not localP     = "External Link"
                              | otherwise               = "page"
   fileDescription           = Str $
                                     fileTypeDescriptionString
                                  <> (if T.null fileSizeMBString then "" else " (" <> fileSizeMBString <> ")")
   title        = maybe (Code nullAttr (pathText f')) (RawInline (Format "HTML") . escapeBareAmpersands) suppliedTitle
   titleCaption = [Strong [Str "View ", fileDescription], Str ":"]
   dataArguments = if C.wikipediaArticleInfix `T.isInfixOf` pathText f' && isWPAPI (pathText f') then [("include-template", "$annotationFileIncludeTemplate")] else [] -- use special template to exclude the duplicate title when we render WP articles via the API (which is irrelevant when it's just an iframe live-link); doesn't apply to Twitter transcludes yet, but if necessary, they can get a custom one too
   generateFileTransclusionBlock'
    | isPagePath (pathText f') = [] -- for essays, we skip the transclude block: transcluding an entire essay is a bad idea!
    | C.wikipediaArticleInfix `T.isInfixOf` pathText f' || (C.twitterHostPrefix `T.isPrefixOf` pathText f && C.twitterStatusInfix `T.isInfixOf` pathText f) =
      [Para [Link ("",["id-not", "include-content"],dataArguments) [title] (pathText f, "")]] -- NOTE: Twitter/Wikipedia special-case: we link the *original* Twitter URL, to get the JS transform of the local-archive (instead of displaying the local Nitter snapshot in an iframe as a regular web page)
    -- PDFs cannot be viewed on mobile due to poor mobile browser support + a lack of good PDF → HTML converter, so we have to hide that specifically for mobile.
    | isDocumentPreviewable f' || isCodePreviewable f' = [Div ("", "collapse":(if ".pdf" `T.isInfixOf` pathText f' then ["mobile-not"] else []), [])
                                                      [Para titleCaption, Para [linkIcon $ Link ("", ["id-not", "link-annotated-not", "include-content", "include-lazy"], []) [title] (pathText f', "")]]] -- TODO (2024-04-17): do we need .link-annotated-not set on either of these links?
    -- image/video/audio:
    | isMediaViewable f' || C.youtubeWatchPrefix `T.isPrefixOf` pathText f =
      -- multimedia can be annotated; if it is (has a title & author etc.), we don't need to display additional metadata, and we just display it immediately literally:
        [Para [Link ("",["link-annotated-not", "include-content", "width-full"],[]) [title] (pathText f', "")]]
    | otherwise = if not liveP then [] else
        [Div ("",["collapse"],[])
          [Para titleCaption, Para [linkIcon $ Link ("", ["id-not", "link-annotated-not", "include-content", "include-lazy"], []) [title] (pathText f', "")]]]

-- document types excluded: ebt, epub, mdb, mht, ttf, docs.google.com; cannot be viewed easily in-browser (yet?)
isDocumentPreviewable, isCodePreviewable, isMediaViewable, isFileViewable :: Path -> Bool
isDocumentPreviewable f = isLocal (pathText f) &&
                       (hasExtension ".html" (pathText f) ||
                        anyInfixT (pathText f) C.documentPreviewableExtensions || -- Pandoc syntax-highlighted or native-browser
                        hasHTMLSubstitute f) -- these are converted by LibreOffice to clean HTML versions for preview
-- local source files have syntax-highlighted versions we can load. (NOTE: we cannot transclude remote files which match these, because many URLs are not 'cool URIs' and casually include extensions like '.php' or '.js' while being HTML outputs thereof.)
isCodePreviewable     f = isLocal (pathText f) && anySuffixT (pathText f) C.codePreviewableExtensions -- we exclude `/static/*/.html` since that's not possible

isMediaViewable f = Image.isImagePath (pathText f) || Image.isVideoPath (pathText f) || hasExtension ".mp3" (pathText f)
isFileViewable f = isLocal (pathText f) && (anySuffixT (pathText f) C.fileViewableExtensions || isMediaViewable f)

-- annotations, like </face>, often link to specific sections or anchors, like 'I clean the data with [Discriminator Ranking](#discriminator-ranking)'; when transcluded into other pages, these links are broken. But we don't want to rewrite the original abstract as `[Discriminator Ranking](/face#discriminator-ranking)` to make it absolute, because that screws with section-popups/link-icons! So instead, when we write out the body of each annotation inside the link bibliography, while we still know what the original URL was, we traverse it looking for any links starting with '#' and rewrite them to be absolute:
-- WARNING: because of the usual RawBlock/Inline(HTML) issues, reading with Pandoc doesn't help - it just results in RawInline elements which still need to be parsed somehow. I settled for a braindead string-rewrite; in annotations, there shouldn't be *too* many cases where the href=# pattern shows up without being a div link…
rewriteAnchors :: Path -> T.Text -> T.Text
rewriteAnchors f = T.replace "href=\"#" ("href=\"" <> pathText f <> "#")

-- find all instances where I link "https://arxiv.org/abs/1410.5401" when it should be "https://arxiv.org/abs/1410.5401#deepmind", where they are inconsistent and the hash matches a whitelist of orgs.
findDuplicatesURLsByAffiliation :: Metadata -> [(Path, [Path])]
findDuplicatesURLsByAffiliation md = let urls  = filter (T.any (=='.') . pathText) $ map keyPath $ M.keys md
                                         -- only a URL with 2+ variants can be reported, so drop the singletons (nearly every URL) before
                                         -- checking the fragment & query of each URL against the affiliation set:
                                         urlDB = M.filter (\v -> length v > 1) $ M.fromListWith (++) $ map (\u -> (mapPath dropFragment u, [u])) urls
                                         affiliationURLs = M.filter (any hasAffiliation) urlDB
                                     in M.toList $ M.filter (\v -> length (filter (\v' -> not (anyInfixT (pathText v') C.duplicateAffiliationWhitelist)) v) > 1) affiliationURLs
  where
    -- an exact '#org' fragment or 'org=org' query parameter: a substring match would take '#architecture' for '#arc', or
    -- '/silk-road#archives-of-sr-pages' for an affiliation variant of '/silk-road'
    affiliations = Set.fromList CLID.affiliationAnchors
    hasAffiliation u = let URLParts _ query fragment = splitURL (pathText u)
                           parameters = T.splitOn "&" (T.drop 1 query)
                       in T.drop 1 fragment `Set.member` affiliations ||
                          any (maybe False (`Set.member` affiliations) . T.stripPrefix "org=") parameters

-- Files may be annotated only under an affiliation or page fragment.
-- A sibling, query variant or arbitrary descendant is never an alias.
-- A '#page=' annotation describes an excerpt, so it does not compete with a sole whole-file annotation ('#openai' beats
-- '#openai&page=4'): otherwise the tag index links the bare file, which is then scraped into auto.gtx as a duplicate with a conflicting ID.
data DirectoryMatch = ExactItem MetadataItem | UniqueFragment Path MetadataItem
                    | MissingItem | AmbiguousFragments deriving (Eq, Show)

directoryMatch :: Metadata -> Path -> DirectoryMatch
directoryMatch m u
  | Just mi <- M.lookup (pathKey u) m, useful mi = ExactItem mi
  | hasFragment (pathText u) = MissingItem
  | otherwise = case candidates of
      [] -> MissingItem
      [(key,mi)] -> UniqueFragment key mi
      _ | [(key,mi)] <- filter (not . isExcerpt . fst) candidates -> UniqueFragment key mi
        | otherwise -> AmbiguousFragments
  where
    useful ("","","",_,_,_,"") = False
    useful _ = True
    isExcerpt key = any ("page=" `T.isPrefixOf`) $ T.splitOn "&" $ T.drop (T.length prefix) (pathText key)
    -- Only traverse the contiguous range beginning with the literal '#'.
    prefix = pathText u <> "#"
    candidates = filter (useful . snd) $ takeWhile (T.isPrefixOf prefix . pathText . fst)
                 $ metadataRows $ M.dropWhileAntitone ((< prefix) . keyText) m

lookupFallback :: Metadata -> Path -> (Path, MetadataItem)
lookupFallback m u = case directoryMatch m u of
  ExactItem mi -> (u,mi)
  UniqueFragment key mi -> (key,mi)
  MissingItem -> original
  AmbiguousFragments -> original
  where original = (u, M.findWithDefault ("","","","",[],[],"") (pathKey u) m)

sortItemPathDate :: [(Path,(MetadataItem,a))] -> [(Path,(MetadataItem,a))]
sortItemPathDate = reverse . sortBy (flip compare `on` (publicationDate . fst . snd))

publicationDate :: MetadataItem -> T.Text
publicationDate = publishedOn . metadataFields

sortItemPathDateCreated :: MetadataList -> MetadataList
sortItemPathDateCreated = sortBy (flip compare `on` (additionOrModificationDate . snd))

additionOrModificationDate :: MetadataItem -> T.Text
additionOrModificationDate = addedOrModifiedOn . metadataFields

sortItemPathDateModified :: MetadataList -> MetadataList
sortItemPathDateModified = reverse . sortBy (flip compare `on` (additionOrModificationDate . snd))

-- Modified version of `sortItemPathDateModified`: sort by date modified and then (within date) by path
sortItemDateModified :: MetadataList -> MetadataList
sortItemDateModified = sortBy (\(pathA, itemA) (pathB, itemB) ->
                                let dateCompare = compare (additionOrModificationDate itemB) (additionOrModificationDate itemA) in
                                  if dateCompare == EQ then compare pathA pathB
                                  else dateCompare)

-- sort a list of entries in ascending order using the annotation last-modified date when available (as 'YYYY[-MM[-DD]]', which string-sorts correctly), and falling back to sorting on the filenames ('YYYY-author.pdf').
-- We generally prefer to reverse this to descending order, to show newest-first.
-- For cases where only alphabetic sorting is available, we fall back to alphabetical order on the URL.
sortByDateModified :: [(Path, MetadataItem, a)] -> [(Path, MetadataItem, a)]
sortByDateModified = sortBy compareEntries
  where
    compareEntries (f, (_, _, _, d, _, _, _), _) (f', (_, _, _, d', _, _, _), _)
      | not (T.null d) || not (T.null d') = compare d' d -- Reverse order for dates, to show newest first
      | isLocal (pathText f) && isLocal (pathText f') = compare f' f -- Reverse order for file paths when both start with '/'
      | isLocal (pathText f) = LT -- '/' paths come after non '/' paths
      | isLocal (pathText f') = GT -- non '/' paths come before '/' paths
      | otherwise = compare f f' -- Alphabetical order for the rest

sortByDatePublished :: [(Path, MetadataItem, a)] -> [(Path, MetadataItem, a)]
sortByDatePublished = sortBy compareEntries
  where
    compareEntries (f, (_, _, d, _, _, _, _), _) (f', (_, _, d', _, _, _, _), _)
      | not (T.null d) || not (T.null d') = compare d' d -- Reverse order for dates, to show newest first
      | isLocal (pathText f) && isLocal (pathText f') = compare f' f -- Reverse order for file paths when both start with '/'
      | isLocal (pathText f) = LT -- '/' paths come after non '/' paths
      | isLocal (pathText f') = GT -- non '/' paths come before '/' paths
      | otherwise = compare f f' -- Alphabetical order for the rest
