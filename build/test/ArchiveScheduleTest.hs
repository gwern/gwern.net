{-# LANGUAGE OverloadedStrings #-}
module ArchiveScheduleTest (main) where

import Control.Exception (try, ErrorCall)
import Control.Monad (forM_, join, unless)
import Data.Bifunctor (bimap)
import Data.Either (isLeft)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M (empty, fromList, keys, lookup, size)
import Data.Maybe (isNothing)
import qualified Data.Text as T (pack, unpack)
import Data.Time.Calendar (addDays, Day(ModifiedJulianDay))
import System.Directory (createDirectoryIfMissing, withCurrentDirectory)
import System.Environment (setEnv)
import System.IO.Error (tryIOError)
import System.Posix.Files (setFileMode)
import Text.Read (readMaybe)

import System.IO.Temp (withSystemTempDirectory)

import Text.Pandoc (Inline(Link))

import LinkArchive (archiveItemDue, insertLinkIntoDB, localizeLink, localizeLinkURL, manualArchive, readArchiveMetadata, readArchiveMetadataAndCheck,
                    Addition(Discovered, Imported))
import LinkArchive.Ref (knownArchiveRef)
import LinkArchive.Schedule (classifyFailure, finish, persist, restore, schedule, Attempt(Captured))
import LinkMetadataTypes (ArchiveMetadataItem)
import Metadata.LinkKey (LinkKey)
import Path (pathKey, pathText, Path)
import PathLiteral ()

import Config.LinkArchive (archiveDelay, isCheapArchive, transformURLsForArchiving, transformURLsForLiveLinking, transformURLsForMobile, whiteList)
import qualified Config.Misc as CM (root)

main :: IO ()
main = do
  forM_ cases $ \(label, item, expected) -> do
    unless (archiveItemDue page today item == expected) $ fail ("archiveItemDue: " ++ label)
    unless (persist (restore item Nothing) == (item,Nothing)) $ fail ("legacy archive round trip: " ++ label)
  unless (archiveDelay tweet < archiveDelay page && archiveDelay "https://x.com/user" == archiveDelay page &&
          archiveItemDue tweet today (pending (toInteger (archiveDelay tweet))) && not (archiveItemDue tweet today (pending (toInteger (archiveDelay tweet) - 1))))
    $ fail "tweets must have their own, shorter delay"
  checkRewrites
  checkRestart
  let now = ModifiedJulianDay today
      tomorrow = addDays 1 now
      lastTry = addDays 7 tomorrow
      pendingRow = pending delay
      initial = restore pendingRow Nothing
      first = complete now initial (classifyFailure 7)
      (wire,cache) = persist first
      reload = restore wire (join (readMaybe (show cache)))
      second = complete tomorrow reload (classifyFailure 1)
      done = complete lastTry second (classifyFailure 3)
  unless (wire == pendingRow && first == reload && isNothing (due now reload) && fmap fst (due tomorrow reload) == Just tomorrow)
    $ fail "rate limit must survive restart, retain first seen and retry tomorrow"
  unless (isNothing (due tomorrow second) && fmap fst (due lastTry second) == Just lastTry && persist done == (Right Nothing,Nothing))
    $ fail "bounded network retry"
  unless (persist (complete tomorrow reload (Captured (ref "a.pdf"))) == (Right (Just (ref "a.pdf")),Nothing))
    $ fail "a successful retry clears the cache"
  unless (persist (complete now initial (classifyFailure 2)) == (Right Nothing,Nothing))
    $ fail "dead after fallbacks must be terminal"
  unless (complete now initial (classifyFailure 8) == initial && complete now (restore (Left 0) Nothing) (classifyFailure 8) == restore (Left 0) Nothing &&
          fmap fst (due tomorrow (complete tomorrow reload (classifyFailure 8))) == Just tomorrow &&
          persist (complete lastTry (complete lastTry second (classifyFailure 8)) (classifyFailure 7)) == (Right Nothing,Nothing))
    $ fail "an attempt which was postponed must not count"
  forM_ [Left 0, Left today, Right Nothing, Right (Just (ref "done"))] $ \row ->
    unless (persist (restore row cache) == (row,Nothing)) $ fail "stale retry overrode another state"
 where
  due = schedule (archiveDelay page)
  complete day state = case due day state of
    Just (_, job) -> finish job
    Nothing -> error "expected a due job"
  today = 61000
  delay = toInteger (archiveDelay page)
  page = "https://example.org/a"
  tweet = "https://x.com/user/status/1"
  pending age = Left (today - age)
  cases = [ ("future first-seen date", pending (-1), False)
          , ("first seen today", pending 0, False)
          , ("one day before due", pending (delay - 1), False)
          , ("exactly due", pending delay, True)
          , ("past due", pending (delay + 1), True)
          , ("prioritized by resetting first-seen date", Left 0, True)
          , ("failed attempt", Right Nothing, False)
          , ("completed attempt", Right (Just (ref "test.pdf")), False) ]
  ref = knownArchiveRef . ("doc/www/" <>)

-- The path decides the preview type. Only the outer host decides the X rewrite.
checkRewrites :: IO ()
checkRewrites = do
  forM_ [ ("/doc/a.docx#page=2", "/doc/a.docx.html#page=2")
        , ("/doc/a.xlsx?v=1#sheet?2", "/doc/a.xlsx.html?v=1#sheet?2")
        , ("/doc/a.csv#", "/doc/a.csv.html#") ] $ \(u, expected) ->
    unless (transformURLsForLiveLinking u == expected) $ fail ("wrong HTML preview: " ++ show u)
  forM_ ["/gpt-3#foo.docx", "/doc/a.pdf?name=.docx", "/doc/a.docx.html", "/doc/a.csv/b.pdf"] $ \u ->
    unless (transformURLsForLiveLinking u == u) $ fail ("spurious HTML preview: " ++ show u)
  let post = "https://x.com/user/status/1"
  unless (transformURLsForMobile post == post &&
          transformURLsForArchiving post == "http://localhost:8081/user/status/1" && isCheapArchive post)
    $ fail "X post rewrite"
  forM_ ["https://x.com.example.org/a", "https://example.org/?next=https://x.com/a", "https://slatestarcodex.com/a"] $ \u ->
    unless (transformURLsForMobile u == u && transformURLsForArchiving u == u && not (isCheapArchive u))
      $ fail ("false X host match: " ++ show u)
  unless (whiteList "https://gwern.net/doc/a.pdf" && whiteList "https://www.gwern.net/a" &&
          not (whiteList "https://gwern.net.example.org/a") && not (whiteList "https://example.org/?next=https://gwern.net/a"))
    $ fail "archive whitelist must check the host"

-- Run the actual scheduler twice against the same pending URL, with no network.
checkRestart :: IO ()
checkRestart = withSystemTempDirectory "archive-retry" $ \home -> do
  setEnv "HOME" home
  setEnv "XDG_CACHE_HOME" (home ++ "/cache")
  setEnv "PATH" home
  let wiki = home ++ "/wiki/"
      script = home ++ "/linkArchive.py"
      db = "metadata/archive.hs"
      initial = [("https://example.org/audit/synthetic-01", Left 1)] :: [(String, Either Integer (Maybe FilePath))]
  unless (CM.root == wiki) $ fail "expected a temporary wiki"
  createDirectoryIfMissing True (wiki ++ "metadata")
  writeFile script "#!/bin/sh\necho called >> calls\nexit 7\n"
  setFileMode script 0o700
  withCurrentDirectory wiki $ do
    writeFile db (show initial)
    manualArchive 1
    manualArchive 1
    rows <- readFile db
    calls <- readFile "calls"
    unless (readMaybe rows == Just initial && lines calls == ["called"]) $
      fail "a rate limit must keep the original pending row and defer another attempt"

    -- A page rendered from an old snapshot must reuse newer data.
    let url = "https://example.org/audit/synthetic-01"
    insertLinkIntoDB (Discovered (ModifiedJulianDay 99)) url
    pendingDB <- readArchiveMetadata
    unless (M.lookup (pathKey url) pendingDB == Just (Left 1)) $ fail "reset discovery"
    insertLinkIntoDB (Imported (knownArchiveRef "doc/www/saved.html")) url
    localized <- localizeLinkURL M.empty url
    unless (localized == "/doc/www/saved.html") $ fail "stale discovery replaced an import"

    -- Tracking variants must hit an existing capture and never start a separate job.
    tracked <- localizeLinkURL M.empty (url <> "?utm_source=test")
    unless (tracked == "/doc/www/saved.html") $ fail "tracking variant missed the saved archive"
    insertLinkIntoDB (Discovered (ModifiedJulianDay 99)) (url <> "?gclid=test")
    rejected <- tryIOError (insertLinkIntoDB (Imported (knownArchiveRef "doc/www/tracked.html")) (url <> "?utm_source=test"))
    unless (isLeft rejected) $ fail "tracking import would have a mismatched filename"
    stored <- readArchiveMetadata
    unless (M.keys stored == [pathKey url]) $ fail "tracking variants created archive rows"

    -- `.archive-not` must prevent archiving, not merely hide the archive.
    _ <- localizeLink M.empty (Link ("", ["archive-not"], []) [] ("https://example.org/audit/profile", ""))
    unqueued <- readArchiveMetadata
    unless (M.keys unqueued == [pathKey url]) $ fail "an .archive-not link was queued for archiving"

    -- Simulate another writer between scheduling and publication. Include
    -- both a replacement and a new row, while a third row is unchanged.
    let other = "https://example.org/audit/other"
        added = "https://example.org/audit/new"
        after = [(url, Right (Just "doc/www/newer.html")), (added, Left 2), (other, Left 3)]
    writeFile db (show [(url, Left 0 :: Either Integer (Maybe FilePath)), (other, Left 3)])
    writeFile script ("#!/bin/sh\nprintf '%s' '" ++ show after ++ "' > metadata/archive.hs\nexit 7\n")
    manualArchive 1
    current <- readArchiveMetadata
    unless (current == M.fromList (typed after)) $ fail "scheduler overwrote another writer"
    sidecar <- readFile (home ++ "/cache/gwernnet/archive-retries.hs")
    unless (sidecar == "[]") $ fail "stale retry survived an import"

    -- The archiver receives a comment path even for a fragment-form key. Stub the
    -- worker with the filename linkArchive.py computes from that request plus LF.
    let post = "https://www.lesswrong.com/posts/abc/foo"
        comment = post <> "#123aKje3en6bnhabc"
        query = post <> "?commentId=123aKje3en6bnhabc"
        request = "https://www.greaterwrong.com/posts/abc/foo/comment/123aKje3en6bnhabc?format=preview&theme=classic"
        saved = "doc/www/9b08d2ba814c41042ff253a874b45f61183be9e0.html"
    createDirectoryIfMissing True "doc/www"
    writeFile saved (replicate 2048 'x')
    writeFile db (show [(comment, Left 0 :: Either Integer (Maybe FilePath))])
    writeFile script ("#!/bin/sh\necho \"$2\" >> requests\nprintf '%s' " ++ saved ++ "\n")
    manualArchive 1
    manualArchive 1
    requests <- readFile "requests"
    unless (lines requests == [request]) $ fail "wrong archive request or spurious recapture"
    let captured = Right (Just saved) :: Either Integer (Maybe FilePath)
    writeFile db (show [(comment, captured), (query, captured), (post, captured)])
    checked <- readArchiveMetadataAndCheck
    unless (checked == M.fromList (typed [(comment, captured), (query, captured), (post, Left 0)])) $
      fail "comment spelling changed the digest or the checker accepted the wrong page"

    -- 2 spellings of 1 page are 1 key, whichever is asked for, & an archive is not lost to a pending row.
    writeFile db (show [("https://example.org/st%C3%B8r" :: Path, Right (Just "doc/www/a.html")), ("https://example.org/st\248r", Left 5 :: Either Integer (Maybe FilePath))])
    spellings <- readArchiveMetadata
    found <- mapM (localizeLinkURL spellings) ["https://example.org/st%C3%B8r", "https://example.org/st\248r", "https://example.org/st\248r?utm_source=x"]
    unless (M.size spellings == 1 && found == replicate 3 "/doc/www/a.html") $ fail ("2 spellings of 1 key: " ++ show (spellings, found))

    -- A row which names no archived file is fatal, & named, & the database is left as it was: to skip it would lose it at the next write.
    forM_ ["", "/doc/www/a.html", "doc/a.pdf", "doc/www/", "doc/www/../../me.md", "https://example.org/a.html", "doc/www/a.html?x"] $ \bad -> do
      let damaged = show [(url, Right (Just bad) :: Either Integer (Maybe FilePath))]
      writeFile db damaged
      result <- try (insertLinkIntoDB (Discovered (ModifiedJulianDay 99)) other)
      kept <- readFile db
      unless (either (\e -> T.unpack (pathText url) `isInfixOf` show (e :: ErrorCall)) (const False) result && kept == damaged) $
        fail ("accepted a bad archive row: " ++ show bad)
 where
  typed :: [(Path, Either Integer (Maybe FilePath))] -> [(LinkKey, ArchiveMetadataItem)]
  typed = map (bimap pathKey (fmap (fmap (knownArchiveRef . T.pack))))
