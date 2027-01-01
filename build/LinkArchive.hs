{- LinkArchive.hs: module for generating Pandoc external links which are rewritten to a local static
                   mirror which cannot break or linkrot—if something's worth linking, it's worth hosting!
Author: Gwern Branwen
Date: 2019-11-20
When:  Time-stamp: "2026-02-06 13:16:16 gwern"
License: CC-0
Dependencies: pandoc, filestore, tld, pretty; runtime: SingleFile CLI extension, Chromium, wget, etc. (see `linkArchive.py`)
-}

{- Local Mirror design: <https://gwern.net/archiving#preemptive-local-archiving>

Because link rot has proven difficult to keep up with on `gwern.net` using [ordinary reactive link
archiving methods](https://gwern.net/archiving), I am switching to *pre-emptive archiving*:
for most external links on Gwern.net, they will now point to a local (stored on Gwern.net) mirror of
the original external link as the default. As the cost of disk/bandwidth falls while the value of
human attention increases, if something is worth linking, it is worth hosting—assuming good tooling.
The local mirror will be a self-contained static HTML copy which cannot linkrot (unless Gwern.net
itself goes down in which case the issue is largely moot). The local mirrors will, aside from being
infinitely more reliable, also be faster for the reader to load & browse, as they will be loaded
from the current domain's CDN and are the final DOMs saved using adblock etc. (benefiting the large
fraction of Gwern.net readers who do not have ad blockers installed).

At build time, `localizeLink` looks up links in the checked archive map. It records
eligible new URLs for later capture. The scheduler runs separately from page rendering.

- `metadata/archive.hs` maps the original URL, with tracking parameters removed, to
  `Left day` (first seen, or zero to recheck), `Right Nothing` (gave up), or
  `Right (Just ref)` (saved). The scheduler combines pending entries with matching
  retries from the cache. See `LinkArchive.Schedule` for the transitions.
- `Config.LinkArchive.whiteList` excludes links such as local pages. For eligible URLs,
  `archiveDelay` gives pages time to settle before capture (tweets get less, as they are often deleted). A quota limits the number
  of expensive captures in a run.
- To name the snapshot, rewrite the complete URL first. A LessWrong comment ID can
  become part of the GreaterWrong request path. Drop any remaining fragment, retain
  the query and hash the UTF-8 request URL followed by a newline.
- A saved reference such as `doc/www/example.org/HASH.pdf#page=6` is relative to the
  wiki root. Keep its own suffix when rendering. An abstract's topic tag can correspond
  to a page in a PDF. Only the part before `#` goes to the filesystem.

- mirrors are made using SingleFile, which runs Chromium to serialize a DOM

    - PDFs are just downloaded unconditionally because they are so easy to archive
    - Why SingleFile instead of Chromium's screenshot mode, which is built-in & easy to use? Because
      Chromium screenshot mode is deliberately crippled and will never support extensions or
      cookies. Why do I want mirroring to be done with extensions & cookies? I want extensions
      because if I don't use uBlock, the mirrored versions will be stuffed full of malware, tracking
      code, and ads; and if I don't use a 'kill sticky' extension, thousands of mirrored pages will
      have giant "Please click here to accept cookies / GDPR / sign up for our newsletter /
      ill-thought-through floating-headers" obscuring the entire page. (I won't use NoScript because
      in whitelist mode, NoScript breaks a large fraction of all websites currently, and going
      through and adding the necessary whitelists is infeasible; I have to rely on uBlock to get rid
      of bad JS.) And I want cookies because this allows cookies for logins (eg. subreddits marked
      NSFW like the darknet market ones) rather than archiving useless login wall pages.
- a mirror attempt can 'succeed' (HTTP 200, a non-trivial file) and still be worthless, so every
  fresh snapshot must pass [`linkArchiveCheck.py`](https://gwern.net/static/build/linkArchiveCheck.py)
  before `linkArchive.py` accepts it (a 2026-12 audit of all of `/doc/www/` found ~13% of snapshots
  broken or degraded, and cataloged how):

    - static rules (error-page titles & text, paywall phrases, redirects to a site root or login
      host), a soft-404 probe of the live site, and a render in headless Chromium (does the snapshot
      navigate away, render blank, hide its text, sit under an overlay, or have mostly-broken
      images?); then, optionally, a vision LLM is shown screenshots of the top, middle & end
    - overlays are deleted at capture time by `linkArchive-killsticky.js`
    - a snapshot's own saved JS is the largest single cause of breakage (it re-runs when the
      snapshot is opened from `/doc/www/`, and blanks or redirects the page), but some pages need
      it; so scripts are removed *per-snapshot*, only from one which is broken with them and fine
      without
    - a failed attempt is retried once more patiently, and then falls back to Internet Archive
      copies of the URL (saved under the original URL's path, and subject to the same checks)
    - the Internet Archive is overburdened, so it is asked for 1 page at a time, with pauses, & at most `internetArchiveMax` a run;
      if it refuses us, its other links stay as they were, for another day
    - the scheduler retries transient failures after one day and then seven days.
      Permanent failures go directly to `Right Nothing`.
- Saved files live under `doc/www/HOST/`. In compiled HTML the archive link has a
  leading slash and appears in `href` and `data-url-archive`. The original link is in
  `data-url-original`. On page load, `reverseArchivedLinkPolarity` in `js/rewrite.js`
  restores the original href and retains the archive link for previews.

There are approximately 30k external links on Gwern.net as of October 2019, of which perhaps 5k need
to be mirrored; I estimate this will take up somewhere on the order of ~50GB and add a few dollars
to S3 hosting costs. (After exclusions, my archive was 5,300 links (excluding optional PDFs) / 20GB
in February 2020. It has grown to 14,352 / 47G as of 2023-03-09.) But it'll be worth it to forestall
thousands of dying links, regular reader frustration, and a considerable waste of my time every month
dealing with the latest broken links.

TODO (2027-01-01), all undecided:

- fail, not warn: without the Python module `websockets`, `linkArchiveCheck.py` only warns & skips the render check, so blank or
  broken snapshots are accepted unchecked. (`apt autoremove` deleted the module once, on 2026-12-31.)
- retry old failures: ~1,210 of the `Right Nothing` entries are not Twitter, & when 60 of them were retried on 2026-12-31, 32 gave good snapshots
  (mostly LessWrong, Internet Archive, PDFs, & ordinary articles). Some were given up on only because the Internet Archive was unreachable
  (fixed since). Skip Reddit (4 of 4 blank) & known 404s. Estimate: 500--800 recovered, 2--3GB, most of a day.
  Failed tweets are not worth it: 20 of 20 retried were deleted, private, or suspended.
- raise the quota: ~13.9k links were due on 2026-12-31, which at 11 a day takes ~3.5 years. At ~4.2MB each they need ~59GB, so free disk space first. -}

{-# LANGUAGE OverloadedStrings #-}
module LinkArchive (archiveItemDue, archiveMetadataText, archiveSelections, calculateArchiveSizePercentiles, checkArchiveImport, checkArchiveMetadata,
                    getTotalSizeArchive, getTotalSizeArchiveURL, insertLinkIntoDB, localizeLink, localizeLinkURL, manualArchive,
                    parseArchiveMetadataText, readArchiveMetadata, readArchiveMetadataAndCheck, readArchiveRows, testLinkRewrites, testLinkRewritesHTML,
                    Addition(Discovered, Imported), ArchiveMetadata, ArchiveSize(Measured, MissingArchive, Unarchived)) where

import Control.Applicative ((<|>))
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Exception (bracket_)
import Control.Monad (filterM, unless, void, when)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (fromRight)
import Data.IORef (newIORef, readIORef, writeIORef, IORef)
import Data.List (partition, sort, sortOn)
import qualified Data.Map.Strict as M (delete, empty, fromList, fromListWith, insert, keys, keysSet, lookup, mapMaybe, mapMaybeWithKey, mapWithKey, restrictKeys, toAscList,
                                       toList, union, withoutKeys, Map, (!))
import Data.Maybe (fromMaybe, isNothing)
import qualified Data.Set as S (filter, union)
import qualified Data.Text as T (append, isInfixOf, isPrefixOf, null, take, unpack, Text)
import qualified Data.Text.Encoding as TE (encodeUtf8)
import qualified Data.Text.IO as TIO (readFile)
import Data.Time.Calendar (Day(toModifiedJulianDay, ModifiedJulianDay))
import Numeric.Natural (Natural)
import System.Directory (doesFileExist, getXdgDirectory, makeAbsolute, XdgDirectory(XdgCache))
import System.Exit (ExitCode(ExitFailure, ExitSuccess))
import System.FilePath (dropExtension, takeExtension, takeFileName)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (fileSize, getFileStatus)
import Text.Read (readMaybe)

import Control.Concurrent.Async (mapConcurrently)
import qualified Control.Monad.Parallel as Par (mapM)

import Crypto.Hash.SHA1 (hash) -- cryptohash
import Data.ByteString.Base16 (encode) -- base16-bytestring
import Data.FileStore.Utils (runShellCommand)

import Network.URI.TLD (parseTLD) -- tld

import Text.Pandoc (nullAttr, nullMeta, runPure, writeHtml5String, Block(Para), Inline(Link, Str), Pandoc(Pandoc))
import Text.Pandoc.Walk (walkM)

import Boundary (escapedNonASCII, fileT, readMaybeT)
import Count (mkMachineCount, queryLimit, Count)
import LinkArchive.Ref (archiveFile, archiveHref, archiveText, knownArchiveRef, parseArchiveRef, ArchiveRef)
import LinkArchive.Schedule (additionItem, classifyFailure, finish, persist, restore, schedule, Addition(..), Attempt(Captured, Retryable), Retry,
                             RetryReason(NoOutput))
import LinkMetadataTypes (ArchiveMetadata, ArchiveMetadataItem, ArchiveMetadataList, Path, SizeDB)
import Metadata.GTXLock (withGTXLock, withGTXReadLock)
import Metadata.LinkKey (keyText, toKey, LinkKey)
import RepoFile (existingFile, repoFilePath, RepoFile)
import ShowParser (list, natural, pair, parseAll, ppValue, string, symbol, vText, word, Value(Con, Integer, List, Neg, Tuple))
import URLParts (dropFragment)
import Utils (calculateSizeToPercentileMap, errorT, getDirectoryContentsSizeRecursive, logError, logInfo, logWarning, outputText, safeGetFileSize,
              safeHtmlWriterOptions, showT, toPandoc, tshow, writeUpdatedFile, Topic(File, Url, Web))

import qualified Config.LinkArchive as C (archiveDelay, internetArchiveMax, isCheapArchive, isInternetArchive, localizeLinktestCases, localizeLinkTestDB, transformURLsForArchiving, transformURLsForLiveLinking,
                                          transformURLsForMobile, whiteList)
import qualified Config.Misc as CM (cd, todayDay)

-- | Calculate file size and percentile rank for each entry in the archive database.
--   Percentiles are calculated relative to all entries with positive file sizes.
--   Returns a map from URL to (Size, Percentile).
calculateArchiveSizePercentiles :: ArchiveMetadata -> IO SizeDB
calculateArchiveSizePercentiles am = do
    let keys = M.keys am
    sizes <- Par.mapM (getTotalSizeArchiveURL am) keys
    -- Each URL (including its fragment) contributes independently, even
    -- when several URLs refer to the same bytes on disk.
    let measured = [(url, n) | (url, Measured n) <- zip keys sizes, n > 0]
        ranks = calculateSizeToPercentileMap (map snd measured)
    return $ M.fromList [(url, (n, ranks M.! n)) | (url, n) <- measured]

data ArchiveSize = Unarchived | MissingArchive | Measured Natural deriving (Eq, Show)

getTotalSizeArchiveURL :: ArchiveMetadata -> LinkKey -> IO ArchiveSize
getTotalSizeArchiveURL am url = do
    archive <- rewriteLink am url
    case archive of
      Nothing  -> return Unarchived
      Just ref -> maybe MissingArchive Measured <$> getTotalSizeArchive (archiveFile ref)

-- | A missing primary file has no measurement. Split HTML archives include
-- all resources beneath the directory named for the file without its extension.
getTotalSizeArchive :: RepoFile -> IO (Maybe Natural)
getTotalSizeArchive file = do
    path <- makeAbsolute (repoFilePath file)
    exists <- doesFileExist path
    if not exists then return Nothing else do
        primary <- safeGetFileSize path
        resources <- if takeExtension path == ".html"
                     then getDirectoryContentsSizeRecursive (dropExtension path)
                     else return 0
        return $ Just (primary + resources)

localizeLink :: ArchiveMetadata -> Inline -> IO Inline
localizeLink adb (Link (identifier, classes, pairs) b (targetURL, targetDescription)) = do
  -- `rewriteLink` queues an unknown URL to be archived, so do not even look up an `.archive-not` link:
  archived <- if "archive-not" `elem` classes then return Nothing else fmap archiveHref <$> rewriteLink adb (toKey targetURL)
  let mobileURL = C.transformURLsForMobile targetURL
      liveURL   = C.transformURLsForLiveLinking targetURL
      archiveAttributes = case archived of
                            Nothing   -> []
                            Just path -> [("data-url-archive", path), ("data-url-original", targetURL)]
      allAttributes = archiveAttributes ++
                          (if mobileURL == targetURL then [] else [("data-href-mobile", mobileURL)]) ++
                          (if liveURL  == targetURL then [] else [("data-url-iframe",    liveURL)])
  -- Pandoc reads HTML data-* attributes without the prefix, but writes both spellings as data-*.
  -- Merge by canonical key: fresh archive provenance wins; existing iframe/mobile overrides beat defaults.
  let canonicalize (key, value) = (if key `elem` ["url-archive", "url-original", "href-mobile", "url-iframe"]
                                     then "data-" `T.append` key else key, value)
      attributes = M.toAscList $ M.fromList archiveAttributes `M.union`
                                  M.fromList (reverse $ map canonicalize pairs) `M.union` M.fromList allAttributes
      archiveAnnotatedLink = Link (identifier, nubOrd classes, attributes)
                                  b
                                  (fromMaybe targetURL archived,
                                    targetDescription)
  return archiveAnnotatedLink
localizeLink _ x = return x

-- simplified `localizeLink`: simply return the value of `data-url-archive` if it would exist when a Link with a given URL is rewritten by `localizeLink`.
localizeLinkURL :: ArchiveMetadata -> Path -> IO Path
localizeLinkURL _   ""  = error "LinkArchive.localizeLinkURL: called on an empty URL! This should never happen."
localizeLinkURL adb url = do (Link (_,_,kvs) _ _) <- localizeLink adb (Link nullAttr [] (url,""))
                             case lookup "data-url-archive" kvs of
                               Nothing   -> return url
                               Just url' -> return url'

testLinkRewrites :: IO [(Inline, Inline)]
testLinkRewrites = filterNotEqual $ mapM (\(u, results) -> do
                            linkActual <- localizeLink linkRewriteTestDB (l u)
                            return (l' u results, linkActual)
    ) C.localizeLinktestCases

  where filterNotEqual :: IO [(Inline, Inline)] -> IO [(Inline, Inline)]
        filterNotEqual values = filterM (\(x, y) -> return (x /= y)) =<< values
        l :: T.Text -> Inline
        l url = Link nullAttr [] (url, "")
        l' :: T.Text -> (T.Text, T.Text, T.Text, [T.Text]) -> Inline
        l' url ("", mobile, html, classes) = Link ("", classes,
                                                        filter (\(_,b) -> b/="") (sort [("data-href-mobile", mobile), ("data-url-iframe", html)]))
                                                  [] (url, "")
        l' url (archive, mobile, html, classes) = Link ("", classes,
                                                        filter (\(_,b) -> b/="") (sort [("data-url-archive", archive), ("data-href-mobile", mobile), ("data-url-iframe", html), ("data-url-original", url)]))
                                                  [] (archive, "")

-- Missing no-archive fixtures must never cause a test to write to metadata/archive.hs.
linkRewriteTestDB :: ArchiveMetadata
linkRewriteTestDB = C.localizeLinkTestDB `M.union`
  M.fromList [(toKey url, Right Nothing) | (url, _) <- C.localizeLinktestCases]

-- Exercise the HTML reader/writer boundary too: Pandoc changes the spelling of data-* keys.
-- Compare rendered HTML, since unequal AST keys can still produce duplicate HTML attributes.
testLinkRewritesHTML :: IO [(T.Text, T.Text)]
testLinkRewritesHTML = do
  fixtures <- fmap concat $ mapM check cases
  rules <- mapM (\(url, _) -> do
      first <- localizeLink linkRewriteTestDB (link url [] [])
      second <- rewriteHTML linkRewriteTestDB (renderLink first)
      return (renderLink first, second)) C.localizeLinktestCases
  return $ filter (uncurry (/=)) (fixtures ++ rules)
  where
    render doc = either (error . show) id $ runPure $ writeHtml5String safeHtmlWriterOptions doc
    renderLink inline = render $ Pandoc nullMeta [Para [inline]]
    rewriteHTML archiveDB html = fmap render $ walkM (localizeLink archiveDB) $ toPandoc html
    check (before, expected) = do
      first <- localizeLink db before
      nativeAgain <- localizeLink db first
      htmlAgain <- rewriteHTML db (renderLink first)
      return [(renderLink expected, actual) | actual <-
                [renderLink first, renderLink nativeAgain, htmlAgain]]
    link url classes attrs = Link ("citation", classes, attrs) [Str "citation"] (url, "citation title")
    wanted url classes attrs = link url classes (sort attrs)
    wiki = "https://en.wikipedia.org/wiki/Gene_Wolfe"
    iframe = "https://en.m.wikipedia.org/wiki/Gene_Wolfe#bodyContent"
    arxiv = "https://arxiv.org/abs/1909.05858#salesforce"
    archive = "/doc/www/arxiv.org/test.pdf"
    db = M.fromList [(toKey arxiv, Right (Just (knownArchiveRef "doc/www/arxiv.org/test.pdf")))] `M.union` linkRewriteTestDB
    unrelated = [("aria-label", "keep this"), ("foo", "keep this too")]
    cases =
      [ (link wiki [] [("data-url-iframe", iframe)], wanted wiki [] [("data-url-iframe", iframe)])
      , (link wiki [] [("url-iframe", "/custom-iframe"), ("data-url-iframe", iframe)],
         wanted wiki [] [("data-url-iframe", "/custom-iframe")])
      , (link arxiv [] [("url-archive", "/stale-archive"), ("data-url-original", "/stale-original"),
                        ("href-mobile", "/custom-mobile")],
         wanted archive [] [("data-url-archive", archive), ("data-url-original", arxiv),
                            ("data-href-mobile", "/custom-mobile")])
      , (link arxiv ["archive-not"] [("href-mobile", "/custom-mobile"), ("url-iframe", "/custom-iframe")],
         wanted arxiv ["archive-not"] [("data-href-mobile", "/custom-mobile"), ("data-url-iframe", "/custom-iframe")])
      ] ++
      -- All four aliases, both orders, with equal and conflicting values; first explicit value wins.
      [ (link archive [] ([(firstKey, "/kept"), (secondKey, other)] ++ unrelated),
         wanted archive [] (("data-" `T.append` key, "/kept") : unrelated))
      | key <- ["url-archive", "url-original", "href-mobile", "url-iframe"]
      , (firstKey, secondKey) <- [(key, "data-" `T.append` key), ("data-" `T.append` key, key)]
      , other <- ["/kept", "/stale"] ]

-- archive the first _n_ links which are due, and all pending 'cheap' archives.
-- Can be scripted like `$ cd ~/wiki/ && ghci -istatic/build/ ./static/build/LinkArchive.hs -e 'manualArchive 10'`
manualArchive :: Integer -> IO ()
manualArchive n = case mkMachineCount n of
  Nothing -> error $ "LinkArchive.manualArchive: expected a positive Int, got " ++ show n
  Just quota -> archiveDue quota

-- Include both files in the comparison. A retry can change while the
-- corresponding archive.hs entry still has the same discovery day.
data ArchiveSnapshot = Snapshot ArchiveMetadata (M.Map LinkKey Retry)

readSnapshot :: FilePath -> IO ArchiveSnapshot
readSnapshot cache = do
  rows <- readArchiveMetadata
  exists <- doesFileExist cache
  retries <- if exists then do
      raw <- readFile cache
      case readMaybe raw of
        Just entries -> pure (M.fromList [(toKey url, retry) | (url, retry) <- entries])
        Nothing -> logWarning File "readSnapshot" "ignoring unreadable archive retry cache" [showT (fileT cache)] >> pure M.empty
    else pure M.empty
  pure (Snapshot rows retries)

-- Compare each observed key independently. This also guards the deletions
-- and rechecks from checkArchiveMetadata, and discards orphaned retries.
commitSnapshot :: FilePath -> ArchiveSnapshot -> ArchiveSnapshot -> IO ()
commitSnapshot cache (Snapshot old retries) (Snapshot proposed saved) =
  withGTXLock "metadata" $ do
    Snapshot current latest <- readSnapshot cache
    let unchanged p = M.lookup p old == M.lookup p current && M.lookup p retries == M.lookup p latest
        keys = S.filter unchanged (S.union (M.keysSet old) (M.keysSet retries))
        merge new live = M.union (M.restrictKeys new keys) (M.withoutKeys live keys)
        next = merge proposed current
        nextRetries = merge saved latest
    unless (next == current) $ writeArchiveMetadata next
    unless (nextRetries == latest) $ writeUpdatedFile "archive-retries" cache (tshow (M.toAscList nextRetries))

archiveDue :: Count -> IO ()
archiveDue quota = do
  CM.cd
  cache <- getXdgDirectory XdgCache "gwernnet/archive-retries.hs"
  original@(Snapshot raw retries) <- withGTXReadLock "metadata" (readSnapshot cache)
  adb <- checkArchiveMetadata raw
  today <- ModifiedJulianDay <$> CM.todayDay
  let states = M.mapWithKey (\url item -> restore item (M.lookup url retries)) adb
      jobs = M.mapMaybeWithKey (\url -> schedule (C.archiveDelay (keyText url)) today) states
      itemsWithDates = [(url, toModifiedJulianDay day) | (url,(day,_)) <- M.toList jobs]
  let (cheapItems, sortedItems) = archiveSelections quota itemsWithDates
  unless (null cheapItems) $ logInfo "archiveDue" "cheap" (map tshow cheapItems)
  unless (null sortedItems) $ logInfo "archiveDue" "due" (map tshow sortedItems)

  let urlsToArchive = nubOrd $ map fst $ cheapItems ++ sortedItems
  -- WARNING: bound the concurrency: the quota does not limit cheap items, and hundreds of simultaneous downloads/Dockers/OCRs
  -- exhaust the RAM and cause timeouts.
  slots <- newQSem 8
  internetArchive <- newQSem 1 -- its own queue, so that waiting for it does not hold up everything else
  let slot url = if C.isInternetArchive (keyText url) then internetArchive else slots
      attempt url = finish (snd (jobs M.! url)) <$> archiveURL (C.transformURLsForArchiving (keyText url))
  results <- mapConcurrently (\url -> bracket_ (waitQSem (slot url)) (signalQSem (slot url)) (attempt url)) urlsToArchive
  let updated = fmap persist (M.union (M.fromList $ zip urlsToArchive results) states)
      saved = M.mapMaybe snd updated
  commitSnapshot cache original (Snapshot (fmap fst updated) saved)
  -- A cron job writes ~/ARCHIVE-PROBLEM.txt if this file is over a week old. (For 9 days in 2026-12, archiving silently did not run.)
  -- The dates of the snapshots themselves do not show that, as other tools rewrite & import them.
  when (or [True | (Right (Just _), _) <- map persist results]) $
    getXdgDirectory XdgCache "gwernnet/archive-last-success" >>= \stamp -> writeFile stamp (show today ++ "\n")

-- Include all cheap items (but only the oldest few from the Internet Archive) and the oldest N due items. They can overlap.
archiveSelections :: Count -> [(LinkKey, Integer)] -> ([(LinkKey, Integer)], [(LinkKey, Integer)])
archiveSelections quota items =
  (filter (C.isCheapArchive . keyText . fst) others ++ take C.internetArchiveMax (sortOn snd slow), take (queryLimit quota) $ sortOn snd others)
  where (slow, others) = partition (C.isInternetArchive . keyText . fst) items

archiveItemDue :: T.Text -> Integer -> ArchiveMetadataItem -> Bool
archiveItemDue url today item = case schedule (C.archiveDelay url) (ModifiedJulianDay today) (restore item Nothing) of
  Just _ -> True
  Nothing -> False

-- An import is already named for the supplied URL. Reject a mismatch before
-- mvuri moves the saved file, and also guard direct imports.
checkArchiveImport :: Path -> IO ()
checkArchiveImport url = unless (url == clean) $ fail ("Import the clean URL instead: " ++ show clean)
  where clean = keyText (toKey url)

insertLinkIntoDB :: Addition -> Path -> IO ()
insertLinkIntoDB entry url = case entry of
  Discovered _ -> void $ recordAddition entry (toKey url)
  Imported _   -> checkArchiveImport url >> void (recordAddition entry (toKey url))

-- Discovery can race with another process or even a later page of this
-- build. Only an explicit import may replace an existing entry.
--
-- Each new link rewrites the whole database (~1s). Batching the writes was considered & rejected (2026-12-26): normal use adds
-- 5--10 links a day, so it would save seconds per build, which is not worth the complexity of a pending state to flush, merge
-- with other processes' writes & lose in a crash. Only a rare bulk update (~1,000+ new links) would notice.
recordAddition :: Addition -> LinkKey -> IO ArchiveMetadataItem
recordAddition _ url | T.null (keyText url) = error "LinkArchive.insertLinkIntoDB: empty URL"
recordAddition entry url = do
  CM.cd
  withGTXLock "metadata" $ do
    let store adb = do
          let item = additionItem entry
          writeArchiveMetadata (M.insert url item adb)
          pure item
    case entry of
      Discovered _ -> do
        adb <- readArchiveMetadata
        maybe (store adb) pure (M.lookup url adb)
      Imported _ -> do
        cache <- getXdgDirectory XdgCache "gwernnet/archive-retries.hs"
        Snapshot adb retries <- readSnapshot cache
        item <- store adb
        case M.lookup url retries of
          Nothing -> pure ()
          Just _ -> writeUpdatedFile "archive-retries" cache (tshow (M.toAscList (M.delete url retries)))
        pure item

writeArchiveMetadata :: ArchiveMetadata -> IO ()
writeArchiveMetadata adb = do
  let text = archiveMetadataText adb
  writeUpdatedFile "archive-metadata-auto.db.hs" "metadata/archive.hs" text
  writeIORef lastArchiveRead (Just (text, adb))

-- The database as last read or written by this process, & its text. A build adds each newly seen link by itself (`recordAddition`),
-- rereading the file in case another process has changed it; it seldom has, & to compare the text is much cheaper than to parse
-- the text & respell its ~43k keys again.
lastArchiveRead :: IORef (Maybe (T.Text, ArchiveMetadata))
lastArchiveRead = unsafePerformIO (newIORef Nothing)
{-# NOINLINE lastArchiveRead #-}

-- | The text of metadata/archive.hs: the same bytes as `ppShow (M.toAscList adb)`, without the detour through `show` & a
-- re-parse (see `ShowParser`).
archiveMetadataText :: ArchiveMetadata -> T.Text
archiveMetadataText adb = ppValue $ List [ Tuple [vText (keyText url), item i] | (url, i) <- M.toAscList adb ]
  where item (Left day)          = Con "Left" [if day < 0 then Neg (Integer (show (negate day))) else Integer (show day)]
        item (Right Nothing)     = Con "Right" [Con "Nothing" []]
        item (Right (Just path)) = Con "Right" [Con "Just" [vText (archiveText path)]]

-- | The rows as they are in the file, eg. to check their spelling.
readArchiveRows :: IO ArchiveMetadataList
readArchiveRows = archiveRows <$> readArchiveText

readArchiveText :: IO T.Text
readArchiveText = CM.cd >> TIO.readFile "metadata/archive.hs"

archiveRows :: T.Text -> ArchiveMetadataList
archiveRows pdlText = fromMaybe (errorT $ "LinkArchive.archiveRows: Failed to read metadata/archive.hs. First 10k characters of read string: " <> T.take 10000 pdlText) $
  parseArchiveMetadataText pdlText <|> (readMaybeT pdlText :: Maybe ArchiveMetadataList) -- (if not in the layout we expected, let `Read` decide)

-- fast path:
readArchiveMetadata :: IO ArchiveMetadata
readArchiveMetadata = do text <- readArchiveText
                         previous <- readIORef lastArchiveRead
                         case previous of
                           Just (old, adb) | old == text -> return adb
                           _ -> do
                             -- Fatal, because this is also read to be written back: to drop the row would lose it.
                             adb <- either (errorT . ("metadata/archive.hs: " <>)) (return . M.fromListWith saved) (traverse checked (archiveRows text))
                             writeIORef lastArchiveRead (Just (text, adb))
                             return adb
  where -- 2 spellings of 1 page: the later row, unless only the earlier has an archive
        saved _ old@(Right (Just _)) = old
        saved new _                  = new
        checked (url, row) = (,) (toKey url) <$> either (const $ Left $ "bad row for " <> url <> ": " <> tshow row) Right (traverse (traverse parseArchiveRef) row)

-- | Parse the text of metadata/archive.hs: a `show`n `ArchiveMetadataList`, ie. `[(url, Left day | Right Nothing | Right (Just "path"))]`
-- as pretty-printed by `writeArchiveMetadata`. See `ShowParser`; `Nothing` if the input is not exactly such a value.
parseArchiveMetadataText :: T.Text -> Maybe ArchiveMetadataList
parseArchiveMetadataText = parseAll (list (pair string item))
  where item t = case word "Left" t of
                   Just t' -> do (day, rest) <- natural t'
                                 Just (Left day, rest)
                   Nothing -> do t' <- word "Right" t
                                 case word "Nothing" t' of
                                   Just rest -> Just (Right Nothing, rest)
                                   Nothing   -> do (path, t'') <- string =<< word "Just" =<< symbol '(' t'
                                                   rest <- symbol ')' t''
                                                   Just (Right (Just path), rest)
-- slow path with error-checking:
-- TODO (2024-02-07): refactor into a pure check, which just checks URL/URI, and an IO check, which checks file existences.
readArchiveMetadataAndCheck :: IO ArchiveMetadata
readArchiveMetadataAndCheck = readArchiveMetadata >>= checkArchiveMetadata

checkArchiveMetadata :: ArchiveMetadata -> IO ArchiveMetadata
checkArchiveMetadata pdl = do
    -- check for failed archives:
    pdl' <- filterM (\(key,ami) -> let p = keyText key in case ami of
             Right (Just u)  -> if not ("http" `T.isPrefixOf` p || "\n" `T.isInfixOf` p) then
                                  logWarning Url "checkArchiveMetadata" "did a local link slip in somehow? (this will be removed automatically)" [tshow (p, u, ami)] >> return False
                                else
                                  if isNothing (parseTLD (escapedNonASCII p)) then -- (`parseTLD` (`Network.URI.TLD`) takes a `String`, & rejects raw non-ASCII)
                                   logError Url "checkArchiveMetadata" "invalid URI link in archive?" [tshow (p, u, ami)] >> return False
                                  else do let filepath = repoFilePath (archiveFile u)
                                          exists <- doesFileExist filepath
                                          unless exists $ error ("LinkArchive.checkArchiveMetadata: Archive file not found: " ++ filepath ++ " (original path in archive.hs: " ++ show (archiveText u) ++ "; original tuple: " ++ show (p,ami) ++ ")")
                                          size <- getFileStatus filepath >>= \s -> return $ fileSize s
                                          if size == 0 then
                                            logError File "checkArchiveMetadata" "empty archive file; not using" [tshow (p, u, ami)] >> return False
                                            else if size > 1024 then return True else return False
             Right Nothing   -> return True
             Left  _         -> return True)
         $ M.toList pdl
    let pdl'' = filter (\(key,_) -> let p = keyText key in "http" `T.isPrefixOf` p && not (C.whiteList p)) pdl'
    -- for mismatches, we know they were archived before, so we should archive them ASAP:
    let pdl''' = map (\(p,ami) ->  if checksumIsValid (keyText p) ami then (p,ami) else (p, Left 0)) pdl''
    return $ M.fromList pdl'''

-- Match archiveDue and linkArchive.py: rewrite first, then drop the remaining fragment.
-- A LessWrong #commentID becomes part of the GreaterWrong request path. Dropping it
-- before rewriting would compare a comment capture with the digest of the whole post.
checksumIsValid :: Path -> ArchiveMetadataItem -> Bool
checksumIsValid _ (Left _) = True
checksumIsValid _ (Right Nothing) = True
checksumIsValid url (Right (Just file)) = let derivedChecksum = Data.ByteString.Base16.encode $ Crypto.Hash.SHA1.hash $
                                                TE.encodeUtf8 (dropFragment (C.transformURLsForArchiving url) <> "\n") -- as UTF-8, like `linkArchive.py`: must stay byte-identical to its hash of the URL, which names the snapshot (`Char8.pack` truncated non-ASCII, so no such URL ever matched)
                                              storedChecksum = TE.encodeUtf8 $ fileT $ takeWhile (/= '.') $ takeFileName $ repoFilePath $ archiveFile file
                                          in derivedChecksum == storedChecksum

-- rewriteLink:
-- 1. Skip whitelisted URLs.
-- 2. Access what we know about the URL, defaulting to "First I've heard of it.".
-- 3. If not seen before, insert into the archive DB with the current date as 'first-seen'
-- 4. Else, return the archive. `Nothing` is "no archive (yet)".
rewriteLink :: ArchiveMetadata -> LinkKey -> IO (Maybe ArchiveRef)
rewriteLink adb url
  | C.whiteList (keyText url) = pure Nothing
  | otherwise = do
      item <- case M.lookup url adb of
        Just known -> pure known
        Nothing -> do
          today <- CM.todayDay
          recordAddition (Discovered (ModifiedJulianDay today)) url
      pure $ fromRight Nothing item

-- take a URL, archive it, and if successful return the hashed path
archiveURL :: Path -> IO Attempt
archiveURL url = do
                  let l = T.unpack url -- OK: a process argument
                  let args = if C.isCheapArchive url then ["--no-preview", l] else [l]
                  (exit,stderr',stdout) <- runShellCommand "./" Nothing "linkArchive.py" args
                  case exit of
                     ExitSuccess -> do let result = outputText stdout
                                       logInfo "archiveURL" "archived" [showT url <> " → " <> showT (outputText stdout)]
                                       if result == "" then return (Retryable NoOutput) else
                                         do ref <- either (\message -> errorT ("LinkArchive.archiveURL: linkArchive.py returned " <> message <> " for URL: " <> url)) pure (parseArchiveRef result)
                                            found <- existingFile (Just (archiveFile ref))
                                            when (isNothing found) $ errorT ("LinkArchive.archiveURL: Archived file not found: " <> tshow ref <> " (for URL: " <> url <> "); this should never happen.")
                                            return $ Captured ref
                     ExitFailure status -> do
                       let failure = classifyFailure status
                       logError Web "archiveURL" "archive attempt failed" [showT url <> ": " <> tshow failure, outputText stderr']
                       return failure
