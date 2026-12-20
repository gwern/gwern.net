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
module LinkMetadata (addPageLinkWalk, authorLooksDated, authorLooksMangled, authorLooksScraped, titleHasTeX, localSizeFile, isPagePath, readLinkMetadata, readLinkMetadataSlow, readLinkMetadataAndCheck, walkAndUpdateLinkMetadata, walkAndUpdateLinkMetadataGTX, updateGwernEntries, rescrapeMediaGTX, writeAnnotationFragments, annotationWorthWriting, Metadata, MetadataItem, MetadataList, readGTXFast, writeGTX, annotateLink, overlongURLs, createAnnotations, hasAnnotation, hasAnnotationPage, hasAnnotationPageWith, hasAnnotationOrIDInline, generateAnnotationTransclusionBlock, authorsToCite, cleanAbstractsHTML, sortItemDate, sortItemPathDate, sortItemPathDateModified, sortItemDateModified, sortByDateModified, sortByDatePublished, lookupFallback, sortItemPathDateCreated, addCanPrefetch, annotationSizeDB, filesizeSpan, addRecentlyChanged, generateFileTransclusionBlock) where

import Control.Monad (unless, void, when, foldM_, (<=<))
import Control.Monad.IO.Class (liftIO)
import Control.Exception (onException)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)

import Data.Char (isAlpha, isDigit, isPunctuation, isNumber)
import Data.Maybe (isNothing)
import qualified Data.Map.Strict as M (elems, empty, filter, filterWithKey, fromList, fromListWith, keys, toList, lookup, map, union, size, member, keysSet, Map, (!)) -- traverseWithKey, union, Map
import qualified Data.Set as Set (fromList, member, null)
import qualified Data.Text as T
import Data.Containers.ListUtils (nubOrd)
import Data.Function (on)
import Data.List (groupBy, sort, sortBy, (\\))
import Network.URI (isURIReference)
import Count (naturalLimit)
import Data.Ratio ((%))
import Numeric.Natural (Natural)
import System.Directory (doesFileExist, doesDirectoryExist, getFileSize)
import System.FilePath (takeDirectory, takeFileName)
import System.Posix.Files (deviceID, fileID, fileSize, getFileStatus, modificationTimeHiRes, statusChangeTimeHiRes)
import System.IO (hPutStrLn, stderr)
import System.IO.Error (isDoesNotExistError, tryIOError)
import Text.Pandoc (Inline(Link, Span),
                    writeHtml5String, runPure,
                    nullAttr, nullMeta, Attr, Target,
                    Inline(Code, Image, Str, RawInline, Space, Strong), Pandoc(..), Format(..), Block(RawBlock, Para, BlockQuote, Div))
import Text.Pandoc.Walk (walk, walkM)
import Text.Show.Pretty (ppShow)

import qualified Control.Monad.Parallel as Par (mapM_, mapM) -- monad-parallel

import System.IO.Unsafe (unsafePerformIO)

import Inflation (nominalToRealInflationAdjuster, nominalToRealInflationAdjusterHTML, isInflationURL)
import Interwiki (convertInterwikiLinks, isWPAPI)
import Typography (titlecase', typesetHtmlField, titleWrap, identUniquefy)
import Image (addImgDimensions, applyImageInversion, applyImageInversionHTML, imageLinkHeightWidthSet, isImagePath, isVideoPath)
import LinkArchive (localizeLink, ArchiveMetadata, localizeLinkURL, calculateArchiveSizePercentiles)
import LinkBacklink (fragmentHref, getSimilarLinkCheck, getSimilarLinkCount, getBackLinkCount, getBackLinkCheck, getLinkBibLinkCheck, getAnnotationLink)
import LinkID (authorsToCite, generateID, generateIDWithOrigin, IDOrigin(..), getDisambiguatedPairs)
import LinkID.UniqueFallback (annotateUniqueFallbackLinks, annotateUniqueFallbackLinksWith)
import LinkLive (linkLive, alreadyLive, linkLiveString)
import LinkMetadataTypes (metadataDatesValid, metadataFields, publishedOn, addedOrModifiedOn, Metadata, MetadataItem, Path, MetadataList, Failure(Temporary, Permanent), isPagePath, hasHTMLSubstitute, SizeDB)
import Percentile (percentileValue)
import Query (AnnotationLink(..), extractAnnotationLinks)
import Tags (listTagsAll, tagsToLinksSpan)
import Metadata.HTMLStructure (invalidURLAttributes)
import Metadata.Format (processDOI, cleanAbstractsHTML, filterMeta, linkCanonicalize, balanced)
import Metadata.Date (dateTruncateBad, isDate)
import qualified Data.Text.IO as TIO (putStrLn)
import Utils (escapeBareAmpersands, OncePerRun, newOncePerRun, oncePerRun, urlEncodeT, errorT, tshowPretty, tshow, pathDirectory, pathExtension, wrapInlineHTMLInParagraph, writeUpdatedFile, printGreen, printRed, anyInfixT, anySuffixT, anyPrefixT, hasAny, intersectOrd, differenceOrd, safeHtmlWriterOptions, addClass, hasClass, parseRawAllClean, hasExtension, isLocal, kvDOI, delete, safeGetFileSize, calculateSizeToPercentileMap, kvLookup)
import Annotation (ProbedLink, probeLink, storedTarget, resolveProbe)
import Annotation.Probe (AnnotationOutcome(..))
import Annotation.Gwernnet (gwern)
import Annotation.PDF (isPDFSoftwareAuthor)
import Annotation.Video (media, isMediaPath)
import LinkIcon (linkIcon)
import GTX (GTXTransaction, runGTXTransaction, readGTXIn, RecordedNegative, appendNegative, upgradeNegative, appendLinkMetadata, metadataChunkSize, parChunksDeep, readGTXFast, readGTXSlow, rewriteLinkMetadataIn, writeGTX, writeGTXIn, untupleize)
import Metadata.Author (authorCollapse)

import qualified Config.LinkID as CLID (affiliationAnchors)
import qualified Config.Misc as CM (cd, fileExtensionToEnglish, minFileSizeWarning, minimumAnnotationLength, currentMonthAgo, currentYear, gtxKeyValueKeyNames)
import qualified Config.Metadata.Author as CA (authorLinkDB, authorWhitelist)
import qualified Config.LinkMetadata as C (badDOISubstrings, badDOIPrefixes, badTitleLeadingChars, badTitleTrailingChars, badAuthorSubstrings, allowedNonHttpURLPrefixes, uriValidationExemptInfixes, ignoredMalformedURLPrefixes, duplicateAffiliationWhitelist, youtubeWatchPrefix, twitterHostPrefix, twitterStatusInfix, wikipediaArticleInfix, documentPreviewableExtensions, codePreviewableExtensions, fileViewableExtensions, futureYearSlack, partialAnnotationIgnoredTagCount, partialAnnotationBacklinkThreshold, partialAnnotationSimilarThreshold, annotationURLWarningLength, annotationURLPreviewLength, annotationURLLengthWhitelist, missingTitleAbstractMinLength, maxPrefetchBytes, annotationClasses, positiveAnnotationClasses)
import Boundary (fileT, doesFileExistT, unEscapeT)
import Metadata.URLCruft (canonicalURL)

-- we have 3 kinds of URLs we can look up sizes for: (1) external URLs which have been locally-archived and have a known fixed on-disk size we can easily obtain; due to the subtleties of splitting HTML files, we outsource that to LinkArchive.calculateArchiveSizePercentiles; (2) local files with extensions like PDFs, which we can simply call `safeGetFileSize`; (3) local *essays* with no extensions, but also no ID/anchor fragment, where we append ".md"; (4) local essays with anchors/IDs, which logically we would parse the Markdown to infer what the 'actual' size is of the specified ID but we will punt and just treat it as if the anchor were not there, by deleting it.
-- TODO: we don't seem to use the percentile information anymore. Should we remove it (and simplify the code/data considerably, and let us remove the span.filesize wrapper too)?
annotationSizeDB :: Metadata -> ArchiveMetadata -> IO SizeDB
annotationSizeDB md am = do
  archiveSizes <- calculateArchiveSizePercentiles am
  let local = [(u, localSizeFile u) | u <- M.keys md, isLocal u]
  fileSizes <- localSizes [(u, f) | (u, Right f) <- local]
  essaySizes <- localSizes [(u, f) | (u, Left f) <- local]
  return $ essaySizes `M.union` archiveSizes `M.union` fileSizes
 where
  -- Rank essays and files separately, retaining zero measurements in both.
  localSizes :: [(Path, FilePath)] -> IO SizeDB
  localSizes paths = do
    sizes <- Par.mapM (safeGetFileSize . snd) paths
    let ranks = calculateSizeToPercentileMap sizes
    return $ M.fromList [(u, (n, ranks M.! n)) | ((u, _), n) <- zip paths sizes]

-- The file on disk whose size stands for a local URL: `Left` the Markdown source of an essay (`/gpt-3#prompts` → "gpt-3.md"),
-- `Right` a file (`/doc/ai/2020-foo.pdf#page=3` → "doc/ai/2020-foo.pdf"). An essay is a path whose *last component*, without
-- the fragment, has no extension. (This used to look for a '.' anywhere in the URL: so essays under a dotted directory, like
-- `/doc/personal/2011-gwern-yourmorals.org/index`, or with a dotted anchor, were looked up as files which do not exist, size 0.)
localSizeFile :: Path -> Either FilePath FilePath
localSizeFile u = let path = T.takeWhile (/='#') (T.drop 1 u)
                      path' = T.unpack path -- OK: a file on disk
                  in if T.any (=='.') (T.takeWhileEnd (/='/') path) then Right path' else Left (path' ++ ".md")

filesizeSpan :: SizeDB -> Path -> [Inline]
filesizeSpan sdb u =
  case M.lookup u sdb of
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
-- >  do { abst' <- Paragraph.processParagraphizer md path abst;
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
                                       when check (printGreen "Checking…" >> readLinkMetadataAndCheck >> printGreen "Validated all GTX post-update; exiting.")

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
    printGreen $ "Updated " <> fileT file

-- This can be run every few months to update abstracts (they generally don't change much).
updateGwernEntries :: IO ()
updateGwernEntries = do -- rescrapeGTX gwernEntries "metadata/me.gtx"
                        -- rescrapeGTX gwernEntries "metadata/full.gtx" -- TODO: why would we try to rescrape me/full.gtx? is there anything we really want to clobber (even assuming we are excluding /blog/?); temporarily commented out to see if anything breaks
                        rescrapeGTX gwernEntries "metadata/half.gtx"
                        rescrapeGTX gwernEntries "metadata/auto.gtx"
                        readLinkMetadataAndCheck >> printGreen "Validated all GTX post-update; exiting…"
  where gwernEntries path = ("/" `T.isPrefixOf` path || "https://gwern.net" `T.isPrefixOf` path) && not ("." `T.isInfixOf` path)

-- eg. to rescrape a specific page from the CLI:
-- `cd ~/wiki/ && ghci -istatic/build/ ./static/build/LinkMetadata.hs -e 'rescrapeGTX (\p -> p == "/fiction/christmas") "metadata/half.gtx"'`
rescrapeGTX :: (Path -> Bool) -> FilePath -> IO ()
rescrapeGTX = rescrapeGTXWith updateGwernEntry

-- `rescrapeGTX`, parameterized by how an entry is refreshed.
rescrapeGTXWith :: ((Path, MetadataItem) -> IO (Path, MetadataItem)) -> (Path -> Bool) -> FilePath -> IO ()
rescrapeGTXWith update filterF gtxpath = do dbl <- readGTXFast gtxpath
                                            let paths = filter filterF $ map fst dbl
                                            foldM_ (rescrapeItem update gtxpath) (dbl, firstEntries dbl) paths

-- Refresh the title/author/date of locally-hosted audio & video files from their embedded metadata (see `Annotation.Video`), eg. after retagging them with </static/build/media-metadata.py>:
-- `cd ~/wiki/ && ghci -istatic/build/ ./static/build/LinkMetadata.hs -e 'rescrapeMediaGTX "metadata/half.gtx"' -e 'rescrapeMediaGTX "metadata/auto.gtx"'`
rescrapeMediaGTX :: FilePath -> IO ()
rescrapeMediaGTX = rescrapeGTXWith updateMediaEntry isMediaPath

-- The file is the source of truth for the fields it has; a field it lacks keeps its old value (as do the date-added, K-Vs, tags & abstract), and a missing or untagged file changes nothing.
updateMediaEntry :: (Path, MetadataItem) -> IO (Path, MetadataItem)
updateMediaEntry x@(path,(title,author,date,dc,kvs,tags,abstract)) =
  do existsP <- doesFileExist (T.unpack $ T.takeWhile (/='#') $ T.drop 1 path) -- OK: a file
     if not existsP then return x else
       do new <- media M.empty path
          case new of
            Right (_, (title',author',date',_,_,_,_)) -> return (path, (title' `orOld` title, author' `orOld` author, date' `orOld` date, dc, kvs, tags, abstract))
            Left _ -> return x
  where orOld new old = if T.null new then old else new

-- The index of a database: each path's *first* entry (as `lookup` on the list would find).
firstEntries :: MetadataList -> M.Map Path MetadataItem
firstEntries = M.fromListWith (\_ firstSeen -> firstSeen)

-- We carry an index alongside the list, because a `lookup` in the list for each of the (thousands of) paths to check was quadratic.
-- NOTE: an entry which *did* change is still written out & the file re-read immediately, one at a time: that is deliberate, not an
-- oversight. A rescrape runs for a long time while the GTX file may be edited by hand, and batching the writes would silently
-- revert every edit made during the run; writing per change keeps that window down to a single scrape (& saves progress on a crash).
-- Few entries change in any one run, so the rewrites are not what costs time.
rescrapeItem :: ((Path, MetadataItem) -> IO (Path, MetadataItem)) -> FilePath -> (MetadataList, M.Map Path MetadataItem) -> Path -> IO (MetadataList, M.Map Path MetadataItem)
rescrapeItem update gtx db@(_, dbindex) path =
  case M.lookup path dbindex of
   Just old -> do
     new <- update (path,old)
     if untupleize "" (path,old) == untupleize "" new then return db
     else runGTXTransaction (takeDirectory gtx) $ do
       -- The scrape ran without a lock. Keep intervening edits to other
       -- entries and refuse to replace a record that itself changed.
       fresh <- readGTXIn gtx
       unless (lookup path fresh == Just old) $ liftIO $ ioError $ userError ("GTX entry changed during scrape, retry: " ++ show path)
       writeGTXIn gtx $ map (\entry -> if fst entry == path then new else entry) fresh
       latest <- readGTXIn gtx
       return (latest, firstEntries latest)
   Nothing -> return db

-- Preserve curated K-Vs/tags; refresh source fields, including page modification time (not annotation creation time).
-- The scraped publication date must remain the work's first public release date; see GTX.hs for field/merge semantics.
updateGwernEntry :: (Path, MetadataItem) -> IO (Path, MetadataItem)
updateGwernEntry x@(path,(title,author,date,dc,kvs,tags,_)) = if False then return x -- || not ("index"`isInfixOf` path)
    else do printGreen path
            newEntry <- gwern M.empty path
            case newEntry of
              Left Temporary -> return x
              Left Permanent -> return (path,(title,author,date,dc,kvs,tags,"")) -- zero out the abstract but preserve the other metadata; if we mistakenly scraped a page before and generated a pseudo-abstract, and have fixed that mistake so now it returns an error rather than pseudo-abstract, we want to erase that pseudo-abstract until such time as it returns a 'Right' (a successful real-abstract)
              Right (path', (title',author',date',dc',_,_,abstract')) -> return (path', (title',author',date',dc',kvs,tags,abstract'))

-- read the annotation base (no checks, >8× faster)
readLinkMetadata :: IO Metadata
readLinkMetadata = do
             me   <- readGTXFast "metadata/me.gtx"
             full <- readGTXFast "metadata/full.gtx"  -- for hand created definitions, to be saved; since it's handwritten and we need line errors, we use GTX:
             half <- readGTXFast "metadata/half.gtx" -- tagged but not handwritten/cleaned-up
             auto <- readGTXFast "metadata/auto.gtx"    -- auto-generated cached definitions; can be deleted if gone stale
             -- merge the hand-written & auto-generated link annotations, and return:
             let final = M.union (M.fromList me) $ M.union (M.fromList full) $ M.union (M.fromList half) (M.fromList auto) -- left-biased, so 'me overrides ''full' overrides 'half' overrides 'auto'
             return final

readLinkMetadataSlow :: IO Metadata
readLinkMetadataSlow = do
             me   <- readGTXSlow "metadata/me.gtx"
             full <- readGTXSlow "metadata/full.gtx"  -- for hand created definitions, to be saved; since it's handwritten and we need line errors, we use GTX:
             half <- readGTXSlow "metadata/half.gtx" -- tagged but not handwritten/cleaned-up
             auto <- readGTXSlow "metadata/auto.gtx"    -- auto-generated cached definitions; can be deleted if gone stale
             -- merge the hand-written & auto-generated link annotations, and return:
             let final = M.union (M.fromList me) $ M.union (M.fromList full) $ M.union (M.fromList half) (M.fromList auto) -- left-biased, so 'me' overrides 'full' overrides 'half' overrides 'auto'
             return final

-- read the annotation database, and do extensive semantic & syntactic checks for errors/duplicates:
-- TODO: split out into 3 functions at different levels of intensity: 1 full, 1 half, 1 auto and the composition; many of these functions would be better off in Metadata.Format or somewhere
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
             let urlsC = map fst full
             let normalizedUrlsC = map (delete "https://" . delete "http://") urlsC
             when (length (nubOrd (sort normalizedUrlsC)) /=  length normalizedUrlsC) $ errorT $ "me/full.gtx: Duplicate URLs! " <> T.unlines (normalizedUrlsC \\ nubOrd normalizedUrlsC) -- O(n) OK: error path only

             let tagsAllC = Set.fromList $ concatMap (\(_,(_,_,_,_,_,ts,_)) -> ts) full

             -- mandatory field check (includes checking for empty annotation string):
             let emptyCheck = filter (\(u,(t,a,_,_,_,_,s)) ->  "" `elem` [u,t,a,s]) full
             unless (null emptyCheck) $ error $ "me/full.gtx: Link Annotation Error: empty mandatory fields! [URL/title/author/abstract] This should never happen: " ++ show emptyCheck

             duplicateAbstracts full

             -- CHECK HALF-ONLY
             -- intermediate link annotations: not finished, like 'me/full.gtx' entries, but also not fully auto-generated.
             -- This is currently intended for storing entries for links which I give tags (probably as part of creating a new tag & rounding up all hits), but which are not fully-annotated; I don't want to delete the tag metadata, because it can't be rebuilt, but such half annotations can't be put into 'me/full.gtx' without destroying all of the checks' validity.
             half <- readGTXSlow "metadata/half.gtx"
             let (fullPaths,halfPaths) = (map fst full, map fst half)
             let redundantHalfs = fullPaths `intersectOrd` halfPaths
             unless (null redundantHalfs) (printRed "Redundant entries in half.gtx & me/full.gtx: " >> printGreen (tshow redundantHalfs))
             when (length (nubOrd halfPaths) /= length halfPaths) $ printRed "Duplicate URLs in half.gtx: " >> printGreen (tshow (halfPaths \\ nubOrd halfPaths)) -- O(n) OK: error path only
             -- 1 page under 2 keys differing only in percent-encoding ('Foo_%28bar%29' & 'Foo_(bar)'): its tags & annotation are split
             -- between them, & a tag directory lists it twice. (Merge onto the form which pages link: for Wikipedia, `Interwiki`'s.)
             let encodingDuplicates = filter ((> 1) . length) $ map nubOrd $ M.elems $
                                        M.fromListWith (++) [(unEscapeT u, [u]) | u <- fullPaths ++ halfPaths]
             unless (null encodingDuplicates) $ printRed "URLs in me/full/half.gtx differing only by percent-encoding: " >> printGreen (tshow encodingDuplicates)
             -- (the writers & editor canonicalize Wikipedia keys, but a hand edit in a text editor does not:)
             let nonCanonical = [(u, c) | u <- fullPaths ++ halfPaths, let c = canonicalURL u, c /= u]
             unless (null nonCanonical) $ printRed "URLs in me/full/half.gtx with tracking parameters, or Wikipedia URLs not in the canonical (`!W`) spelling; replace with: " >> printGreen (tshow nonCanonical)
             duplicateAbstracts (filter (\(p,_) -> not (isLocal p)) half) -- filter out local paths, because there are annoying reasons (for now) why annotations of essays/essay sections may be redundant. TODO: fix that.

             let urlsCP = map fst (full ++ half)
             let files = map (T.takeWhile (/='#') . T.tail) $ filter (\u -> T.head u == '/') urlsCP

             let ensureExtension f = if T.elem '.' f then f else f <> ".md"
             let checkFile f = fmap not $ doesFileExistT $ ensureExtension f
             fileChecks <- Par.mapM checkFile files
             let missingFiles = map fst $ filter snd $ zip files fileChecks
             let printError f = printRed ("Full+half annotation error: file does not exist? " <> f <> " (checked file name: " <> ensureExtension f <> ")")
             mapM_ printError missingFiles

             -- auto-generated cached definitions; can be deleted if gone stale
             runGTXTransaction "metadata" $ do
               verifyCurated
               rewriteLinkMetadataIn half full "metadata/auto.gtx"
             auto <- readGTXSlow "metadata/auto.gtx"
             duplicateAbstracts (filter (\(p,_) -> not (isLocal p)) auto)

             -- merge the hand-written & auto-generated link annotations, and return:
             let final = M.union (M.fromList full) $ M.union (M.fromList half) (M.fromList auto) -- left-biased, so 'full' overrides 'half' overrides 'auto'
             let finalL = M.toList final

             -- CHECK ALL (FULL+HALF+AUTO):
             let badDoisDash = filter (\(_,(_,_,_,_,kvs,_,_)) -> anyInfixT (kvDOI kvs) C.badDOISubstrings) finalL
             unless (null badDoisDash) $ error $ "GTXes: Bad DOIs (invalid punctuation in DOI): " ++ show badDoisDash
             let fakeDois = filter (\(_,(_,_,_,_,kvs,_,_)) -> any (`T.isPrefixOf` kvDOI kvs) C.badDOIPrefixes) finalL
             unless (null fakeDois) $ error $ "GTXes: Fake DOIs (unregistered placeholder prefix, eg. ACM's '10.5555/', which never resolve; find the real DOI or delete it): " ++ show fakeDois
             -- about the only requirement for DOIs, aside from being made of graphical Unicode characters (which includes spaces <https://www.compart.com/en/unicode/category/Zs>!), is that they contain one '/':
             -- <https://www.doi.org/doi_handbook/2_Numbering.html#2.2.3> "The DOI syntax shall be made up of a DOI prefix and a DOI suffix separated by a forward slash. There is no defined limit on the length of the DOI name, or of the DOI prefix or DOI suffix. The DOI name is case-insensitive and can incorporate any printable characters from the legal graphic characters of Unicode." <https://www.doi.org/doi_handbook/2_Numbering.html#2.2.1>
             -- Thus far, I have not run into any real DOIs which omit numbers, so we'll include that as a check for accidental tags inserted into the DOI field.
             -- One of the most common errors with DOIs is swapping them for another metadata field like date or tag, so we can check for those. (DOIs may be confused with authors but authors never have a '/' in them and so checking for those handles that case.)
             let badDois = filter (\(_,(_,_,_,_,kvs,_,_)) -> let doi = kvDOI kvs in if doi == "" then False else doi `Set.member` tagsAllC || T.head doi `elem` ['a'..'z'] || T.all (/='/') doi || not (T.any (`elem` ("0123456789" :: String)) doi) || "https" `T.isPrefixOf` doi || isDate doi) finalL -- O(n) OK: 10-character literal
             unless (null badDois) $ error $ "GTXes: Invalid DOI (missing mandatory forward slash or a number): " ++ show badDois

             -- NOTE: titles can validly begin/end with a forward-slash if they are, say, a subreddit. Titles also often end in colons for Twitter, where it is about an implied attached screenshot or image or retweet. And '+' ends a number of technology-related titles ('Google+', 'DC++', 'C++').
             let badTitles = filter (\(_,(t,_,_,_,_,_,_)) -> t /= "" && (T.last t `elem` C.badTitleTrailingChars || T.head t `elem` C.badTitleLeadingChars)) finalL
             unless (null badTitles) $ error $ "GTXes: Link Annotation Error: mangled title? Begins/ends in a strange character that should probably never happen a well-formed title: " ++ show badTitles
             -- Titles are plain text/HTML, never TeX: math must already have been converted to Unicode/HTML (as `latex2unicode.py` does for Arxiv titles).
             let texTitles = filter (\(_,(t,_,_,_,_,_,_)) -> titleHasTeX t) finalL
             unless (null texTitles) $ error $ "GTXes: Link Annotation Error: TeX math in a title; convert it to Unicode/HTML (cf. `latex2unicode.py`): " ++ show texTitles

             let badKVs = filter (\(_,(_,_,_,_,kvs,_,_)) -> any (\(k,v) -> k `notElem` CM.gtxKeyValueKeyNames || k == "" || v == "") kvs) finalL
             unless (null badKVs) $ error $ "GTX: bad key-values in annotations, with unknown keys (not in the whitelist `Config.Misc.gtxKeyValueKeyNames`), or null keys/values: " ++ show badKVs

             let urlsFinal = M.keys final
             let brokenUrlsFinal = filter (\u -> T.null u ||
                                            not (T.head u == 'h' || T.head u == '/' || anyPrefixT u C.allowedNonHttpURLPrefixes) ||
                                            (T.head u == '/' && "//" `T.isInfixOf` u) ||
                                            T.any (==' ') u ||
                                            T.any (=='—') u || -- EM DASH
                                             -- empty anchors are meaningless, and imply a malformed URL where an anchor was intended but got lost; similarly for other common trailing typos, unless it is a local page where we're doing fancy range includes:
                                            (T.head u /= '/' && T.last u == '#') ||
                                            T.last u `elem` ['?', '&']
                                          )
                                   urlsFinal
             unless (null brokenUrlsFinal) $ error $ "GTX: Broken URLs: " ++ show brokenUrlsFinal

             -- (an HTML parse of every title, author & abstract: ~1/4 of the whole check when serial; each entry is independent, so check them in parallel chunks)
             let badAttributes = concat $ parChunksDeep metadataChunkSize
                                 [ [ (url, attribute, value) | field <- [title', author', abst], (attribute, value) <- invalidURLAttributes field ]
                                 | (url,(title',author',_,_,_,_,abst)) <- finalL ]
             unless (null badAttributes) $ error $
               "GTX: Invalid HTML URL. Remove markup and percent-encode whitespace (space = %20), controls and double quotes. " ++
               "(annotation, attribute, URL): " ++ ppShow badAttributes

             let balancedQuotes = filter (\(_,(_,_,_,_,_,_,abst)) -> let count = T.count "\"" abst in
                                             count > 0 && (count `mod` 2 == 1) ) finalL
             unless (null balancedQuotes) $ error $ "GTX: Link Annotation Error: unbalanced double quotes! " ++ show balancedQuotes

             let balancedBrackets = filter (\(_, badTitle, badAbstract) -> not (T.null badTitle && T.null badAbstract)) $
                                     map (\(p,(title',_,_,_,_,_,abst) ) -> (p, balanced title', balanced abst)) finalL
             unless (null balancedBrackets) $ do printRed "GTX: Link Annotation Error: unbalanced brackets!"
                                                 printGreen $ tshowPretty balancedBrackets

             -- check validity of all external links:
             let urlsAll = filter (\(x,_) -> if x == "" then error "LinkMetadata.urlsAll: empty URL!" else
                                               let u = T.head x in
                                               if u `elem` ['/', '!'] || isInflationURL (T.singleton u) ||
                                                      anyInfixT x C.uriValidationExemptInfixes || not (anyPrefixT x C.ignoredMalformedURLPrefixes) then False
                                                 else not (isURIReference (T.unpack x))) finalL -- OK: `Network.URI` parses a `String` (unescaped, unlike `isURIReferenceT`)
             unless (null urlsAll) $ printRed "Invalid URIs?" >> printGreen (tshowPretty urlsAll)

             let urlsOverlong = overlongURLs urlsFinal
             unless (null urlsOverlong) $ printRed ("URLs/paths too long to be an annotation filename (>" <> tshow C.annotationURLWarningLength <> " characters once URL-encoded), which breaks their popups & backlinks. Shorten the URL, rename the file, or localize it (eg. as a PDF): ") >>
               printGreen (tshowPretty urlsOverlong)

             -- look for duplicates due to missing affiliation:
             let urlsDuplicateAffiliation = findDuplicatesURLsByAffiliation final
             unless (null urlsDuplicateAffiliation) $ printRed "Duplicated URLs by affiliation:" >> printGreen (tshow urlsDuplicateAffiliation)

             -- TODO: there are way too many duplicate titles to deal with right now:
             -- let titlesSimilar = sort $ map (\(u,(t,_,_,_,_,_,_)) -> (u, map toLower t)) $ filter (\(u,_) -> '.' `elem` u && not ("wikipedia.org" `isInfixOf` u)) $ M.toList final
             -- let titles = filter (\title -> length title > 10) $ map snd titlesSimilar
             -- unless (length (nubOrd titles) == length titles) $ printRed  "Duplicate titles in GTXs!: " >> printGreen (show (sort (titles \\ nubOrd titles)))

             let authors = map (\(_,(_,aut,_,_,_,_,_)) -> aut) finalL
             -- A date in the author field, or a stray leading punctuation mark. (Handles may begin with a digit or an underscore: '17th-angel', '_delirium'.)
             let authorsDates = nubOrd $ filter (\a -> not (T.null a) && (authorLooksDated a || (isPunctuation (T.head a) && T.head a /= '_' && not (M.member a CA.authorLinkDB || a `elem` CA.authorWhitelist)))) authors
             unless (null authorsDates) (printRed "Mixed up author & date?: " >> printGreen (tshowPretty authorsDates))
             let authorsBadChars = nubOrd $ filter authorLooksMangled authors
             unless (null authorsBadChars) (printRed "Mangled author list?" >> printGreen (tshowPretty authorsBadChars))

             let authorsScraped = [ (u, a) | (cached, db) <- [(False, full ++ half), (True, auto)], (u,(_,a,_,_,_,_,_)) <- db, authorLooksScraped cached u a ]
             unless (null authorsScraped) (printRed "PDF author is the software or account which made the file?" >> printGreen (tshowPretty authorsScraped))

             let yearLimit = toInteger CM.currentYear + toInteger C.futureYearSlack
                 datesBad = filter (not . metadataDatesValid yearLimit . snd) finalL
             unless (null datesBad) (printRed "Malformed date (not 'YYYY[-MM[-DD]]'): " >> printGreen (tshow datesBad))

             -- 'filterMeta' may delete some titles which are good; if any annotation has a long abstract, all data sources *should* have provided a valid title. Enforce that.
             let titlesEmpty = M.filter (\(t,_,_,_,_,_,abst) -> t=="" && T.compareLength abst (naturalLimit C.missingTitleAbstractMinLength) == GT) final
             unless (null titlesEmpty) $ error ("Link Annotation Error: missing title despite abstract!" ++ show titlesEmpty)

             let tagIsNarrowerThanFilename = M.map (\(title,_,_,_,_,tags,_) -> (title,tags)) $ M.filterWithKey (\f (_,_,_,_,_,tags,_) -> if not ("/doc/" `T.isPrefixOf` f) then False else
                                                        let fileTag = delete "/doc/" $ pathDirectory f
                                                         in any ((fileTag <> "/") `T.isPrefixOf`) tags) final
             unless (null tagIsNarrowerThanFilename) (printRed "Files whose tags are more specific than their path: " >> printGreen (T.unlines $ map (\(f',(t',tag')) -> t' <> " : " <> f' <> " " <> T.unwords tag') $ M.toList tagIsNarrowerThanFilename))

             -- check tags (not just full but all of them, including half.gtx)
             let tagsSet = sort $ nubOrd $ concat $ M.elems $ M.map (\(_,_,_,_,_,tags,_) -> tags) $ M.filter (\(t,_,_,_,_,_,_) -> t /= "") final
             tagsAll <- listTagsAll
             let tagsBad = tagsSet `differenceOrd` tagsAll
             let annotationsWithBadTags = M.filter (\(_,_,_,_,_,ts,_) -> hasAny ts tagsBad) final
             unless (null annotationsWithBadTags) $ error ("Link Annotation Error: tag does not match a directory! Bad annotations: " ++ show annotationsWithBadTags)

             -- 'See Also' links in annotations get put in multi-columns due to their typical length, but if I cut them down to 1–2 items, the default columns will look bad. `preprocessMarkdown.hs` can't do a length check because it has no idea how I will edit the list of similar-links down, so I can't remove the .columns class *there*; only way to do it is check finished annotations for having .columns set but also too few similar-links:
             let badSeeAlsoColumnsUse = M.keys $ M.filterWithKey (\_ (_,_,_,_,_,_,abst) -> let count = T.count "data-embeddingdistance" abst in (count == 1 || count == 2) && "<div class=\"columns\">" `T.isInfixOf` abst ) final
             unless (null badSeeAlsoColumnsUse) (printRed "Remove columns from skimpy See-Also annotations: " >> printGreen (tshow badSeeAlsoColumnsUse))

             let manualIDs = M.keys $ M.filterWithKey (\_ (_,_,_,_,misc,_,_) -> let i = kvLookup "id" misc in i/="" && T.head i == '_') final
             unless (null manualIDs) (printRed $ "Manual IDs start with an underscore, which is forbidden. Only hash-IDs are allowed to start with an underscore! Bad entries: " <> tshow manualIDs)

             -- ensure that link IDs are unique, and report ambiguous ones for fixing:
             let disambigs = LinkID.getDisambiguatedPairs final
             unless (null disambigs) $ do
               printRed $ "Ambiguous link IDs: " <> tshow (length disambigs) <> " annotations share their auto-generated ID with another annotation. Give each a unique, meaningful ID on the key-value line of its GTX entry (field 6: either a naked ID, or `[(\"id\",\"smith-2020-replication\")]`; see <https://gwern.net/static/build/GTX.hs>); the `-n` IDs below are only provisional suggestions, not applied anywhere:"
               let baseID = T.dropEnd 1 . T.dropWhileEnd isNumber -- 'smith-2013-2' → 'smith-2013'
                   describe (u,i) = "    " <> i <> "  " <> u <> case M.lookup u final of
                                                                  Just (t,_,d,_,_,_,_) -> "  (" <> (if T.length t > 70 then T.take 70 t <> "…" else t) <> (if T.null d then "" else "; " <> d) <> ")"
                                                                  Nothing              -> ""
               -- `getDisambiguatedPairs` sorts by suggested ID, so colliding annotations are already adjacent:
               mapM_ (\collision -> printGreen (baseID (snd (head collision)) <> ":") >> mapM_ (TIO.putStrLn . describe) collision) $
                 groupBy ((==) `on` (baseID . snd)) disambigs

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
                                T.unlines (map ("  - " <>) offendingPaths)
                 errorT errorMsg

-- Title/author/date fit in a tooltip; tags and other displayed content need an annotation fragment.
annotationWorthWriting :: MetadataItem -> Bool -> Natural -> Natural -> Bool
annotationWorthWriting (_,_,_,_,_,tags,abstract) hasFilesize backlinks similars =
  not (null (drop (naturalLimit C.partialAnnotationIgnoredTagCount) tags)) || not (T.null abstract) || hasFilesize ||
  backlinks > C.partialAnnotationBacklinkThreshold || similars > C.partialAnnotationSimilarThreshold

-- NOTE: with `writeOnlyMissing` (every normal sync), an existing fragment is never rewritten, so a code or GTX fix reaches
-- old fragments only when they expire (`sync.sh` deletes them all on the last day of each month) or on `--annotation-rebuild`;
-- until then, the sync's HTML-validation lint would report bugs already fixed at the source, so it deletes each invalid fragment
-- for regeneration by the next build.
writeAnnotationFragments :: ArchiveMetadata -> Metadata -> SizeDB -> Bool -> IO ()
writeAnnotationFragments am md sizes writeOnlyMissing =
  do let ml = M.toList md
         writeFragment (url,item) = writeAnnotationFragment am md sizes writeOnlyMissing url item
           `onException` hPutStrLn stderr ("LinkMetadata.writeAnnotationFragment: while writing annotation for " ++ show url)
     -- first pass: process all possible partials, so they are written out & on-disk for the` getAnnotationLinkCheck` in `addHasAnnotation`
     mapM_ writeFragment $ filter (\(_,(_,_,_,_,_,_,abst)) -> T.compareLength abst (naturalLimit CM.minimumAnnotationLength) /= GT) ml
     -- second pass: process all possible annotations. (This is awkward but without building in a whole dependency system or a global database or keeping the per-annotation processing, it's hard to see how to ensure no race condition with the annotation checking.)
     mapM_ writeFragment ml
writeAnnotationFragment :: ArchiveMetadata -> Metadata -> SizeDB -> Bool -> Path -> MetadataItem -> IO ()
writeAnnotationFragment _ _ sdb _ u ("","","",_,[],[],"")
  | isNothing (M.lookup (linkCanonicalize u) sdb) = return ()
writeAnnotationFragment am md sdb onlyMissing u i@(a,b,c,dc,kvs,ts,abst) =
      if (("/index#" `T.isInfixOf` u && "/index#abstract" /= u) && ("#section" `T.isInfixOf` u || "-section" `T.isSuffixOf` u)) ||
         anyInfixT u ["/index#see-also", "/index#links", "/index#miscellaneous"] then return ()
      else do let u' = linkCanonicalize u
              let (filepath',_) = getAnnotationLink u'
              annotationExisted <- doesFileExist filepath'
              when (not onlyMissing || (onlyMissing && not annotationExisted)) $ do

                  bl <- maybe "" fragmentHref <$> getBackLinkCheck u'
                  sl <- maybe "" fragmentHref <$> getSimilarLinkCheck u'
                  lb <- maybe "" fragmentHref <$> getLinkBibLinkCheck u'
                  -- we prefer annotations which have a fully-written abstract, but we will settle for 'partial' annotations,
                  -- which serve as a sort of souped-up tooltip: partials don't get the dotted-underline indicating a full annotation, but it will still pop-up on hover.
                  -- Now, tooltips already handle title/author/date, so we only need partials in the case of things with tags, abstracts, backlinks, or similar-links, which cannot be handled by tooltips (since HTML tooltips only let you pop up some raw unstyled Unicode text, not clickable links).


                  -- if we do not have a 'full' abstract, we have a miscellaneous set of metadata, none of which are all *that* important on their own, but which together can be worth showing to the reader as a 'partial' annotation.
                  -- How do we decide how much miscellaneous metadata is enough? it is currently rather ad hoc. Currently, we treat each one as a kind of binary threshold, and if any are True, the partial status is true
                  blN    <- getBackLinkCount u'
                  slN    <- getSimilarLinkCount u'
                  let filesize = filesizeSpan sdb u'
                  when (annotationWorthWriting i (not $ null filesize) blN slN) $ do
                      let titleHtml    = nominalToRealInflationAdjusterHTML c $ typesetHtmlField $ titlecase' a
                      let authorHtml   = typesetHtmlField b
                      -- obviously no point in trying to reformatting date/DOI, so skip those
                      let abstractHtml = typesetHtmlField abst
                      -- TODO: this is fairly redundant with 'pandocTransform' in hakyll.hs; but how to fix without circular dependencies…
                      let pandoc = Pandoc nullMeta $ generateAnnotationBlock md am sdb (u', Just (titleHtml,authorHtml,c,dc,kvs,ts,abstractHtml)) bl sl lb
                      unless (T.null abst) $ void $ createAnnotations md pandoc
                      pandoc' <- do let p = walk (hasAnnotation md) $
                                            walk (linkIcon . linkLive . nominalToRealInflationAdjuster) $
                                                  convertInterwikiLinks $
                                                  walk addPageLinkWalk $
                                                  parseRawAllClean pandoc
                                    walkM (imageLinkHeightWidthSet <=< addCanPrefetch <=< localizeLink am) $ walk (applyImageInversion md) p
                      -- Repeated citations in generated fragments receive the same metadata ID.
                      -- Disambiguate after all ID-producing transforms, including the header.
                      let finalHTMLEither = runPure $ writeHtml5String safeHtmlWriterOptions $ identUniquefy pandoc'

                      let uEncoded = urlEncodeT u'
                      when (fromIntegral (T.length uEncoded) > C.annotationURLWarningLength) (printRed "Warning, annotation fragment path → URL truncated!" >>
                                                          TIO.putStrLn ("Was: " <> uEncoded <> " but truncated to: " <> T.take (naturalLimit C.annotationURLPreviewLength) u' <> "; (check that the truncated file name is still unique, otherwise some popups will be wrong)"))

                      case finalHTMLEither of
                        Left er -> error ("Writing annotation fragment failed! " ++ show u ++ " : " ++ show i ++ " : " ++ show er)
                        Right finalHTML -> do finalHTML' <- addImgDimensions $ applyImageInversionHTML md finalHTML -- try to add image height=/width= attributes to `<img>` elements for faster rendering for annotations
                                              writeUpdatedFile "annotation" filepath' finalHTML'
             -- HACK: the current hakyll.hs assumes that all annotations already exist before compilation begins, although we actually dynamically write as we go.
             -- This leads to an annoying behavior where a new annotation will not get synced in its first build, because Hakyll doesn't "know" about it and won't copy it into the _site/ compiled version, and it won't get rsynced up. This causes unnecessary errors.
             -- There is presumably some way for Hakyll to do the metadata file listing *after* compilation is finished, but it's easier to hack around here by forcing 'new' annotation writes to be manually inserted into _site/.
                                              unless annotationExisted $ writeUpdatedFile "annotation" ("./_site/"++filepath') finalHTML'

-- walk each page, extract the links, and create annotations as necessary for new links
createAnnotations :: Metadata -> Pandoc -> IO ()
createAnnotations md = Par.mapM_ (annotateLink md) . extractAnnotationLinks

annotateLink :: Metadata -> AnnotationLink -> IO AnnotationOutcome
annotateLink md x@(AnnotationLink targetT tooltip)
  | let targetT' = T.replace "https://gwern.net/" "/" targetT in
      anyPrefixT targetT' ["/metadata/", "/doc/www/", "/ref/", "/blog/", "#", "!", "\8383", "$"] = return Skipped -- annotation intermediate files, self-links, interwiki links, and inflation-adjusted currencies *never* have annotations. And "/blog/" links are always generated *from* annotations and thus don't need to be checked.
  | otherwise =
  do let target = targetT
     when (T.null target) $ error (show x)
     when (T.takeEnd 3 target == "%20" || T.last target == ' ') $ errorT $ "URL ends in space? " <> target <> " (" <> tshow x <> ")"
     -- normalize: convert 'https://gwern.net/doc/foo.pdf' to '/doc/foo.pdf' and './doc/foo.pdf' to '/doc/foo.pdf'
     -- the leading '/' indicates this is a local Gwern.net file
     let target' = T.replace "https://gwern.net/" "/" target
     let target'' = if T.head target' == '.' then T.drop 1 target' else target'

     -- check local link validity: every local link except tags should exist on-disk:
     when (T.head target'' == '/' && not ("/metadata/annotation/" `T.isPrefixOf` target'')) $
       do let localPath = T.unpack (T.tail target'') -- OK: a file
          isDirectory <- doesDirectoryExist localPath
          when isDirectory $ errorT ("Attempted to annotate a directory, which is not allowed (links must be to files or $DIRECTORY/index): " <> target' <> " : " <> target <> " (" <> tshow x <> ")")
          let target''' = (\f -> if '.' `notElem` f then f ++ ".md" else f) $ takeWhile (/='#') localPath

          unless (takeFileName target''' == "index" || takeFileName target''' == "index.md") $
             do exist <- doesFileExist target'''
                unless exist $ printRed ("Link error in 'LM.annotateLink': file does not exist? " <> fileT target''' <> " (" <> target <> ")" <> " (" <> tshow x <> ")")

     let key = canonicalURL (linkCanonicalize target'')
     case M.lookup target'' md of
       Just i -> pure (Available target'' i)
       Nothing | Just i <- M.lookup key md -> pure (Available key i)
       Nothing -> do
         probe <- oncePerRun probedThisRun key (probeLink md key)
         let stored = canonicalURL (storedTarget probe)
         case M.lookup stored md of
           Just i -> pure (Available stored i)
           Nothing -> do
             slot <- oncePerRun publishedThisRun stored (newMVar Unpublished)
             modifyMVar slot (publish stored probe tooltip)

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
    (Negative receipt, Right (_,item)) -> do
      replaced <- upgradeNegative receipt item
      if replaced then success item else pure (state, RetryLater)
    (_, Right (_,item)) -> appendLinkMetadata key item >> success item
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
        let canonicalUrl = linkCanonicalize url
         -- NOTE: we do not implement any blacklists or exclusion here, but defer it to the Metadata database, which will or will not have a Nothing vs Just entry; so all that logic is handled by `linkDispatcherURL` creating them in the first place.
        in if "/blog/" `T.isPrefixOf` canonicalUrl then (x, False) else
             case M.lookup canonicalUrl metadatadb of
               Nothing                     -> addID metadatadb Nothing x
               Just ("","","","",[],[],"") -> addID metadatadb Nothing x
               Just metadataItem           -> addID metadatadb (Just metadataItem)
                                               (addRecentlyChanged metadataItem $ addHasAnnotation metadataItem x)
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
                    Nothing                            -> generateIDWithOrigin md url "" ""
                    Just (_, author, date, _, _, _, _) -> generateIDWithOrigin md url author date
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
  let path = T.unpack $ T.takeWhile (/='#') $ T.drop 1 url -- OK: a file
  result <- tryIOError (getFileSize path)
  case result of
    Left err | not (isDoesNotExistError err) -> ioError err
    Right n | n >= 0 -> return (Just (fromInteger n))
    _ -> return Nothing

-- The JS prefetches by default. Opt out for missing, large or unviewable local files.
addCanPrefetch :: Inline -> IO Inline
addCanPrefetch x@(Link (_,classes,_) _ (f,_))
 | "prefetch" `elem` classes || "prefetch-not" `elem` classes = return x
 | not (isLocal f) = return x
 | "/metadata/" `T.isPrefixOf` f = return x
 | not (isFileViewable f) = return $ addClass "prefetch-not" x
 | otherwise = do
    size <- localFileSize f
    case size of
      Just n | n < C.maxPrefetchBytes -> return x
      _ -> return $ addClass "prefetch-not" x
addCanPrefetch x = return x

-- addHasAnnotation :: MetadataItem -> Inline -> Inline
-- addHasAnnotation (title,aut,dt,_,miscMetadata,_,abstrct) x@(Link (a,b,c) e (f,g))
--   | wasAnnotated x = x'
--   -- WARNING: Twitter is currently handled in Config.LinkArchive, because whether a Twitter/Nitter URL is a valid 'annotation' depends on whether there is a Nitter snapshot hosted locally the JS can query. Many Nitter snapshots, sadly, fail, so it is *not* guaranteed that a Twitter URL will have a usable snapshot. TODO: when Twitter is merged into the backend, parsing the Nitter mirrors to create proper annotations, rather than using JS to parse them at runtime, this should be removed.
--   | length abstrct > CM.minimumAnnotationLength  = addClassPopupNot miscMetadata $ addClass "link-annotated" x' -- full annotation, no problem.
--    -- may be a partial…?
--   | not $ unsafePerformIO $ doesFileExist $ fst $ getAnnotationLink $ T.unpack f = x'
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
  | T.compareLength abstrct (naturalLimit CM.minimumAnnotationLength) == GT = addClassPopupNot miscMetadata $ addClass (prefix`T.append`"-annotated") x'
  | not $ unsafePerformIO $ doesFileExist $ fst $ getAnnotationLink f = x'
  | otherwise = addClassPopupNot miscMetadata $ addClass (prefix`T.append`"-annotated-partial") x'
  where
    g'
      | g/="" = g
      | title=="" && aut=="" = g
      | title/="" && aut=="" = title
      | title=="" && aut/="" = authorsToCite f aut dt
      | otherwise = "'" <> title <> "', " <> authorsToCite f aut dt
    x' = mkInline (a,b,c) e (f,g')

-- sometimes we want to disable a popup on a link where the popup view would be bad for whatever reason (eg. spoilers hidden by reader-mode on the main page). The property to disable a popup is '.extract-not'. So we check if the page has .extract-not set in its metadata; specifically, its 'css-extension' key.
addClassPopupNot :: [(T.Text,T.Text)] -> Inline -> Inline
addClassPopupNot []           x = x
addClassPopupNot [("","")]    x = error $ "LM.addClassPopupNot: invalid metadata key-value dict passed in Only empty strings? Other input was: " ++ show x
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
                       (anyInfixT (T.replace "&\8203" "" a) C.badAuthorSubstrings || (isPunctuation end && end `notElem` ['.', '_']))
  where end = T.last a

-- | Is a date in the author field, as the whole field or inside it? Either an ISO date/year as 1 of the comma-separated 'authors', or
-- a month written out next to a day or year: "Mar 15, 2017", "Written on Sat, 24 Jul 2021". (`isDate` alone accepts only
-- 'YYYY[-MM[-DD]]', so it misses every written-out date.) A month by itself is a name: "April Smith", "Theresa May".
authorLooksDated :: T.Text -> Bool
authorLooksDated a = T.any isDigit a && a `notElem` CA.authorWhitelist && not (M.member a CA.authorLinkDB) &&
                     (any (\x -> x /= "" && isDate x) (T.splitOn ", " a) || or (zipWith monthAndNumber ws (drop 1 ws)))
  where ws = T.words $ T.map (\c -> if c `elem` (",.()" :: String) then ' ' else c) $ T.toLower a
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
authorLooksScraped cached p a = not (T.null a) && "/" `T.isPrefixOf` p && ".pdf" `T.isSuffixOf` T.takeWhile (/='#') p && a `notElem` CA.authorWhitelist &&
                                (isPDFSoftwareAuthor a || (cached && T.null (filterMeta a)))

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
urlAsTitleHTML u = "<code>" <> T.replace ">" "&gt;" (T.replace "<" "&lt;" (T.replace "&" "&amp;" u)) <> "</code>"

-- (`blp`, `slp` & `lb` are the URLs of the backlinks, similar-links & link-bibliography fragments; "" if there is none)
generateAnnotationBlock :: Metadata -> ArchiveMetadata -> SizeDB -> (Path, Maybe MetadataItem) -> Path -> Path -> Path -> [Block]
generateAnnotationBlock md am sdb (f, ann) blp slp lb =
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
           author = authorCollapse aut

           dt' = dateTruncateBad dt
           date = if dt'=="" || not (isDate dt) then [] else [Span ("", ["date", "cite-date"],
                                                 if T.length dt' > 4 then [("title",dt')] else []) -- don't set a redundant title
                                           [Str (T.take 4 dt')]]
           tags = if null ts then [] else [tagsToLinksSpan ts]
           backlink = if blp=="" then [] else (if null tags then [] else [Str ";", Space]) ++  [Span ("", ["backlinks"], []) [Link ("",["aux-links", "link-page", "id-not", "backlinks"],[]) [Str "backlinks"] (blp, "Reverse citations for this page.")]]
           similarlinkPadding = if (blp=="" && null tags) || lb=="" then [] else [Str ";", Space]
           similarlink =  if slp=="" then [] else
                            similarlinkPadding++[Span ("", ["similars"], []) [Link ("",["aux-links", "link-page", "id-not", "similars"],[]) [Str "similar"] (slp, "Similar links for this link (by text embedding).")]]
           linkBibliography = if lb=="" then [] else (if blp=="" && slp=="" && null tags then []
                                                       else [Str ";", Space]) ++ [Span ("", ["link-bibliography"], [])
                                                                                   [Link ("",["aux-links", "link-page", "id-not", "link-bibliography"],[]) [Str "bibliography"] (lb, "Link-bibliography for this annotation (list of references/sources/links it cites).")]]
           doi = kvDOI kvs
           values = if doi=="" then [] else [("doi",processDOI doi)]
           link = addRecentlyChanged x $ linkLive $ unsafePerformIO $ localizeLink am $ -- HACK: force archiving & link-living because it is not firing reliably (particularly on Twitter partials); another Raw HTML issue? it's suspicious that we have that RawInline right there… which might disable walks?
             -- NOTE: 'data-id-ref' is no longer used to provide '/ref/$ID' URLs in popup title-bars due to confusion and bad mobile UX, and currently has no function. I do still want to expose the /ref/ functionality to the reader *somehow*, just don't yet know how...
             Link (lid', [if T.null abst then "link-annotated-partial" else "link-annotated"], ("id-ref",lid):values) [RawInline (Format "html") (escapeBareAmpersands tle')] (f,"")
           -- Wrap inline abstracts without nesting block HTML inside a paragraph.
           abst' = wrapInlineHTMLInParagraph abst
       in
         map Para
          ([[link]
         , author
         , date
         , tags] ++
         filesizeLines ++
          [backlink
         , similarlink
         , linkBibliography]) ++
         (if T.null abst then []
                  else [BlockQuote [RawBlock (Format "html") (rewriteAnchors f abst' `T.append`
                                                   if T.null blp && T.null slp && T.null lb then ""
                                                   else
                                                        (if blp=="" then "" else "<div class=\"backlinks-append aux-links-append collapse\"" `T.append` " id=\"" `T.append` lidBacklinkFragmentID `T.append` "\" " `T.append` ">\n<p><a class=\"id-not include-even-when-collapsed\" href=\"" `T.append` blp `T.append` "\"><strong>Backlinks</strong>:</a></p>\n</div>") `T.append`
                                                         (if slp=="" then "" else "<div class=\"similars-append aux-links-append collapse\"" `T.append` " id=\"" `T.append` lidSimilarLinkFragmentID `T.append` "\" " `T.append` ">\n<p><a class=\"id-not include-even-when-collapsed\" href=\"" `T.append` slp `T.append` "\"><strong>Similar Links:</strong></a></p>\n</div>") `T.append`
                                                          (if lb=="" then "" else "<div class=\"link-bibliography-append aux-links-append collapse\"" `T.append` " id=\"" `T.append` lidLinkBibLinkFragmentID `T.append` "\" " `T.append` ">\n<p><a class=\"id-not include-even-when-collapsed\" href=\"" `T.append` lb `T.append` "\"><strong>Bibliography:</strong></a></p>\n</div>")
                                                              )]
                       ]) ++
                generateFileTransclusionBlock am (f, x)
    where
      filesize = filesizeSpan sdb f
      filesizeLines = if null filesize then [] else [filesize]

      nonAnnotatedLink :: [Block]
      nonAnnotatedLink = [Para [Link nullAttr [Str f] (f, "")]] ++
                         map Para filesizeLines ++
                         generateFileTransclusionBlock am (f, ("",undefined,undefined,undefined,undefined,undefined,undefined))
-- generate an 'annotation block' except we leave the actual heavy-lifting of 'generating the annotation' to transclude.js, which will pull the popups annotation instead dynamically/lazily at runtime. As such, this is a simplified version of `generateAnnotationBlock`.
generateAnnotationTransclusionBlock :: ArchiveMetadata -> (Path, MetadataItem) -> [Block]
generateAnnotationTransclusionBlock am (f, x@(tle,_,_,_,_,_,_)) =
                                let tle' = if T.null tle then urlAsTitleHTML f else tle
                                    -- NOTE: we set this on special-case links like Twitter links anyway, even if they technically do not have 'an annotation'; the JS will handle `.include-annotation` correctly anyway
                                    link = linkIcon $ addRecentlyChanged x $ addHasAnnotation x $ Link ("", ["id-not", "include-annotation"], [])
                                      [RawInline (Format "html") (escapeBareAmpersands tle')] (f,"")

                                    fileTransclude = if wasAnnotated link then [] else generateFileTransclusionBlock am (f, ("",undefined,undefined,undefined,undefined,undefined,undefined))
                                    linkColon | wasAnnotated link || null fileTransclude = []
                                              | ".pdf" `T.isInfixOf` f && not (wasAnnotated link) = [Span ("",["mobile-not"],[]) [Str " \8202:"]] -- if there is nothing like a bl/sl/abstract and it's a PDF, then the transcluded PDF will be invisible on mobile, and we will see a weird section like 'PDF title:\n[blank space]', because the PDF transclude will be hidden as useless on mobile but the colon will still be implying it's there
                                              | otherwise = [] -- TODO: might be causing link chomping now? -- [Str " \8202:"] -- HAIR SPACE to avoid link chomping
                                in Para [Strong (link:linkColon)] : fileTransclude

-- transclude a *file* (or possibly a URL) directly, if possible. For example, an image will be displayed by `generateAnnotationTransclusionBlock` as a normal list item with its name & metadata as text, but then the image itself will be displayed immediately following it. `generateFileTransclusionBlock` handles the logic of transcluding each supported file type, as each file will require a different approach. (Image files are supported directly by Pandoc, but video files require raw HTML to be generated, while CSV files must be rendered to HTML etc.)
--
-- Collapse behavior: media types are displayed by default everywhere (the user wants to see them immediately because it's easy to see an image etc., and performance-wise they are cheap, because they are either small like images or set to their equivalents of 'lazy loading' like video/audio); document types are collapsed by default everywhere (many users will have no interest and documents like PDFs or HTML can be almost arbitrarily large, like a HTML mirror of "The Forgotten Pixel Art Masterpieces of the PlayStation 1 Era" which due to the animations is fully 183MB!).
-- We want to display media (particularly images) by default, so tag-directories can serve as informal 'galleries'; many images will never be seen in pages/annotations, nor do I want to constantly update a 'gallery' page with every single minimally-interesting image, and images are highly suitable for browsing very rapidly through, so it is fine to display all images for scrolling through.
--
-- For a list of legal Gwern.net filetypes, see </lorem-link#file-type>.
-- Supported: documents/code (most, see `isDocumentPreviewable`/`isCodePreviewable`); images (all except PSD); audio (MP3); video (avi, MP4, WebM, YouTube, except SWF); archive/binary (none).
-- Views: for the purposes of popups & prefetches, we distinguish between a document being 'viewable' and 'previewable'. A 'viewable' document is itself, the raw original literal file, 'viewable' in-browser, like a PDF; a 'previewable' document may not be viewable (because that doesn't work at all, or it looks bad, or it is too large etc.), but there is some version of it which can be 'viewable' (eg. a HTML-rendered export of a spreadsheet). A key performance difference here is that a 'viewable' file, like a PDF, can be worth prefetching, because if the reader wants to read it, that saves time; however, for a 'previewable' file, that is *not* the case---prefetching the file doesn't prefetch the preview-version and so the reader still has to wait on that.
generateFileTransclusionBlock :: ArchiveMetadata -> (Path, MetadataItem) -> [Block]
generateFileTransclusionBlock _             x@("",                _) = error $ "LM.generateFileTransclusionBlock: called with no URL? " ++ show x
-- generateFileTransclusionBlock _ x@(_, ("","","","",[],[],"")) = error $ "LM.generateFileTransclusionBlock: called with a completely empty annotation? " ++ show x
generateFileTransclusionBlock am x@(f, (tle,_,_,_,_,_,_)) = if null generateFileTransclusionBlock' then [] else [Div ("", ["aux-links-transclude-file"], []) generateFileTransclusionBlock']
 where
   f'     = unsafePerformIO $ localizeLinkURL am f
   localP = isLocal f'
   liveP  = alreadyLive $ linkLiveString f' -- for web pages which are link-live capable, we wish to file-transclude them; this is handled by annotations as usual, but for annotation-less URLs we have the same problem as we do for annotation-less local-file media - #Miscellaneous tag-directories get shafted. So we check for link-live here and force a fallback for links which are live but annotation-less.
   fileSizeMBString
     | localP, Just bytes <- unsafePerformIO (localFileSize f')
     , let mb = round (toInteger bytes % 1000000)
     , mb >= CM.minFileSizeWarning = tshow mb <> "MB"
     | otherwise = ""
   fileTypeDescription | C.youtubeWatchPrefix `T.isPrefixOf` f = "YouTube video"
                       | C.twitterHostPrefix `T.isPrefixOf` f && C.twitterStatusInfix `T.isInfixOf` f = "Tweet"
                       | otherwise = CM.fileExtensionToEnglish $ pathExtension f'
   fileTypeDescriptionString  | fileTypeDescription/="" = fileTypeDescription
                              | liveP && not localP     = "External Link"
                              | otherwise               = "page"
   fileDescription           = Str $
                                     fileTypeDescriptionString
                                  <> (if T.null fileSizeMBString then "" else " (" <> fileSizeMBString <> ")")
   title        = if T.null tle then Code nullAttr f' else RawInline (Format "HTML") (escapeBareAmpersands tle)
   titleCaption = [Strong [Str "View ", fileDescription], Str ":"]
   dataArguments = if C.wikipediaArticleInfix `T.isInfixOf` f' && isWPAPI f' then [("include-template", "$annotationFileIncludeTemplate")] else [] -- use special template to exclude the duplicate title when we render WP articles via the API (which is irrelevant when it's just an iframe live-link); doesn't apply to Twitter transcludes yet, but if necessary, they can get a custom one too
   generateFileTransclusionBlock'
    | f' == "" = error $ "LinkMetadata.generateFileTransclusionBlock.generateFileTransclusionBlock': localized filepath (`f'`) was empty string; this should never happen! `(FilePath,MetadataItem)` input was: " ++ show x
    | isPagePath f' = [] -- for essays, we skip the transclude block: transcluding an entire essay is a bad idea!
    | C.wikipediaArticleInfix `T.isInfixOf` f' || (C.twitterHostPrefix `T.isPrefixOf` f && C.twitterStatusInfix `T.isInfixOf` f) =
      [Para [Link ("",["id-not", "include-content"],dataArguments) [title] (f, "")]] -- NOTE: Twitter/Wikipedia special-case: we link the *original* Twitter URL, to get the JS transform of the local-archive (instead of displaying the local Nitter snapshot in an iframe as a regular web page)
    -- PDFs cannot be viewed on mobile due to poor mobile browser support + a lack of good PDF → HTML converter, so we have to hide that specifically for mobile.
    | isDocumentPreviewable f' || isCodePreviewable f' = [Div ("", "collapse":(if ".pdf" `T.isInfixOf` f' then ["mobile-not"] else []), [])
                                                      [Para titleCaption, Para [linkIcon $ Link ("", ["id-not", "link-annotated-not", "include-content", "include-lazy"], []) [title] (f', "")]]] -- TODO: do we need .link-annotated-not set on either of these links?
    -- image/video/audio:
    | isMediaViewable f' || C.youtubeWatchPrefix `T.isPrefixOf` f =
      -- multimedia can be annotated; if it is (has a title & author etc.), we don't need to display additional metadata, and we just display it immediately literally:
        [Para [Link ("",["link-annotated-not", "include-content", "width-full"],[]) [title] (f', "")]]
    | otherwise = if not liveP then [] else
        [Div ("",["collapse"],[])
          [Para titleCaption, Para [linkIcon $ Link ("", ["id-not", "link-annotated-not", "include-content", "include-lazy"], []) [title] (f', "")]]]

-- document types excluded: ebt, epub, mdb, mht, ttf, docs.google.com; cannot be viewed easily in-browser (yet?)
isDocumentPreviewable, isCodePreviewable, isMediaViewable, isFileViewable :: Path -> Bool
isDocumentPreviewable f = isLocal f &&
                       (hasExtension ".html" f ||
                        anyInfixT f C.documentPreviewableExtensions || -- Pandoc syntax-highlighted or native-browser
                        hasHTMLSubstitute f) -- these are converted by LibreOffice to clean HTML versions for preview
-- local source files have syntax-highlighted versions we can load. (NOTE: we cannot transclude remote files which match these, because many URLs are not 'cool URIs' and casually include extensions like '.php' or '.js' while being HTML outputs thereof.)
isCodePreviewable     f = isLocal f && anySuffixT f C.codePreviewableExtensions -- we exclude `/static/*/.html` since that's not possible

isMediaViewable f = Image.isImagePath f || Image.isVideoPath f || hasExtension ".mp3" f
isFileViewable f = isLocal f && (anySuffixT f C.fileViewableExtensions || isMediaViewable f)

-- annotations, like </face>, often link to specific sections or anchors, like 'I clean the data with [Discriminator Ranking](#discriminator-ranking)'; when transcluded into other pages, these links are broken. But we don't want to rewrite the original abstract as `[Discriminator Ranking](/face#discriminator-ranking)` to make it absolute, because that screws with section-popups/link-icons! So instead, when we write out the body of each annotation inside the link bibliography, while we still know what the original URL was, we traverse it looking for any links starting with '#' and rewrite them to be absolute:
-- WARNING: because of the usual RawBlock/Inline(HTML) issues, reading with Pandoc doesn't help - it just results in RawInline elements which still need to be parsed somehow. I settled for a braindead string-rewrite; in annotations, there shouldn't be *too* many cases where the href=# pattern shows up without being a div link…
rewriteAnchors :: Path -> T.Text -> T.Text
rewriteAnchors f = T.replace "href=\"#" ("href=\"" <> f <> "#")

-- find all instances where I link "https://arxiv.org/abs/1410.5401" when it should be "https://arxiv.org/abs/1410.5401#deepmind", where they are inconsistent and the hash matches a whitelist of orgs.
findDuplicatesURLsByAffiliation :: Metadata -> [(Path, [Path])]
findDuplicatesURLsByAffiliation md = let urls  = filter (T.any (=='.')) $ M.keys md
                                         -- only a URL with 2+ variants can be reported, so drop the singletons (nearly every URL) before
                                         -- checking the fragment & query of each URL against the affiliation set:
                                         urlDB = M.filter (\v -> length v > 1) $ M.fromListWith (++) $ map (\u -> (T.takeWhile (/= '#') u, [u])) urls
                                         affiliationURLs = M.filter (any hasAffiliation) urlDB
                                     in M.toList $ M.filter (\v -> length (filter (\v' -> not (anyInfixT v' C.duplicateAffiliationWhitelist)) v) > 1) affiliationURLs
  where
    -- an exact '#org' fragment or 'org=org' query parameter: a substring match would take '#architecture' for '#arc', or
    -- '/silk-road#archives-of-sr-pages' for an affiliation variant of '/silk-road'
    affiliations = Set.fromList CLID.affiliationAnchors
    hasAffiliation u = let fragment = T.drop 1 $ T.dropWhile (/= '#') u
                           parameters = T.splitOn "&" $ T.takeWhile (/= '#') $ T.drop 1 $ T.dropWhile (/= '?') u
                       in fragment `Set.member` affiliations ||
                          any (maybe False (`Set.member` affiliations) . T.stripPrefix "org=") parameters

-- how do we handle files with appended data, which are linked like '/doc/reinforcement-learning/model-free/2020-bellemare.pdf#google' but exist as files as '/doc/reinforcement-learning/model-free/2020-bellemare.pdf'? We can't just look up the *filename* because it's missing the # fragment, and the annotation is usually for the full path including the fragment. If a lookup fails, we fallback to looking for any annotation with the file as a *prefix*, and accept the first match.
lookupFallback :: Metadata -> Path -> (Path, MetadataItem)
lookupFallback m u = case M.lookup u m of
                       Nothing -> tryPrefix
                       Just ("","","",_,_,_,"") -> tryPrefix
                       Just mi -> (u,mi)
                       where tryPrefix = let possibles =  M.filterWithKey (\url _ -> u `T.isPrefixOf` url && url /= u) m
                                             u' = if M.size possibles > 0 then fst $ head $ M.toList possibles else u
                                         in
                                               (if (".md" `T.isInfixOf` u') || (u == u') then (u, ("", "", "", "", [], [], "")) else
                                                  -- sometimes the fallback is useless eg, a link to a section will trigger a 'longer' hit, like
                                                  -- '/review/cat.md' will trigger a fallback to /fuzz-testing'; the
                                                  -- longer hit will also be empty, usually, and so not better. We check for that case and return
                                                  -- the original path and not the longer path.
                                                  let possibleFallback = lookupFallback m u' in
                                                    if snd possibleFallback == ("", "", "", "", [], [], "") then (u, ("", "", "", "", [], [], "")) else
                                                      (u',snd possibleFallback))


-------------------------------------------------------------------------------------------------------------------------------

sortItemDate :: [MetadataItem] -> [MetadataItem]
sortItemDate = reverse . sortBy (flip compare `on` publicationDate)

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
      | T.head f  == '/' && T.head f' == '/' = compare f' f -- Reverse order for file paths when both start with '/'
      | T.head f  == '/' = LT -- '/' paths come after non '/' paths
      | T.head f' == '/' = GT -- non '/' paths come before '/' paths
      | otherwise = compare f f' -- Alphabetical order for the rest

sortByDatePublished :: [(Path, MetadataItem, a)] -> [(Path, MetadataItem, a)]
sortByDatePublished = sortBy compareEntries
  where
    compareEntries (f, (_, _, d, _, _, _, _), _) (f', (_, _, d', _, _, _, _), _)
      | not (T.null d) || not (T.null d') = compare d' d -- Reverse order for dates, to show newest first
      | T.head f == '/' && T.head f' == '/' = compare f' f -- Reverse order for file paths when both start with '/'
      | T.head f == '/' = LT -- '/' paths come after non '/' paths
      | T.head f' == '/' = GT -- non '/' paths come before '/' paths
      | otherwise = compare f f' -- Alphabetical order for the rest
