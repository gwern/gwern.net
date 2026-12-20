{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (forM_, join, unless)
import Data.Maybe (isNothing)
import Config.LinkArchive (archiveDelay)
import LinkArchive (Addition(..), archiveItemDue, manualArchive, readArchiveMetadata, insertLinkIntoDB, localizeLinkURL)
import qualified Data.Map.Strict as M
import qualified Config.Misc as CM (root)
import System.Directory (createDirectoryIfMissing, withCurrentDirectory)
import System.Environment (setEnv)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import LinkArchive.Schedule (Attempt(Captured), classifyFailure, restore, persist, schedule, finish)
import Data.Time.Calendar (Day(..), addDays)
import Text.Read (readMaybe)

main :: IO ()
main = do
  forM_ cases $ \(label, item, expected) -> do
    unless (archiveItemDue today item == expected) $ fail ("archiveItemDue: " ++ label)
    unless (persist (restore item Nothing) == (item,Nothing)) $ fail ("legacy archive round trip: " ++ label)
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
  unless (wire == pendingRow && first == reload && isNothing (schedule now reload) && fmap fst (schedule tomorrow reload) == Just tomorrow)
    $ fail "rate limit must survive restart, retain first seen and retry tomorrow"
  unless (isNothing (schedule tomorrow second) && fmap fst (schedule lastTry second) == Just lastTry && persist done == (Right Nothing,Nothing))
    $ fail "bounded network retry"
  unless (persist (complete tomorrow reload (Captured "a.pdf")) == (Right (Just "a.pdf"),Nothing))
    $ fail "a successful retry clears the cache"
  unless (persist (complete now initial (classifyFailure 2)) == (Right Nothing,Nothing))
    $ fail "dead after fallbacks must be terminal"
  forM_ [Left 0, Left today, Right Nothing, Right (Just "done")] $ \row ->
    unless (persist (restore row cache) == (row,Nothing)) $ fail "stale retry overrode another state"
 where
  complete day state = case schedule day state of
    Just (_, job) -> finish job
    Nothing -> error "expected a due job"
  today = 61000
  delay = toInteger archiveDelay
  pending age = Left (today - age)
  cases = [ ("future first-seen date", pending (-1), False)
          , ("first seen today", pending 0, False)
          , ("one day before due", pending (delay - 1), False)
          , ("exactly due", pending delay, True)
          , ("past due", pending (delay + 1), True)
          , ("prioritized by resetting first-seen date", Left 0, True)
          , ("failed attempt", Right Nothing, False)
          , ("completed attempt", Right (Just "doc/www/test.pdf"), False) ]

-- Run the actual scheduler twice against the same pending URL, with no network.
checkRestart :: IO ()
checkRestart = withSystemTempDirectory "archive-retry" $ \home -> do
  setEnv "HOME" home
  setEnv "XDG_CACHE_HOME" (home ++ "/cache")
  setEnv "PATH" home
  let wiki = home ++ "/wiki/"
      script = home ++ "/linkArchive.sh"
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
    unless (M.lookup url pendingDB == Just (Left 1)) $ fail "reset discovery"
    insertLinkIntoDB (Imported "saved.html") url
    localized <- localizeLinkURL M.empty url
    unless (localized == "/saved.html") $ fail "stale discovery replaced an import"

    -- Simulate another writer between scheduling and publication. Include
    -- both a replacement and a new row, while a third row is unchanged.
    let other = "https://example.org/audit/other"
        added = "https://example.org/audit/new"
        after = [(url, Right (Just "newer.html")), (added, Left 2), (other, Left 3)]
    writeFile db (show [(url, Left 0 :: Either Integer (Maybe FilePath)), (other, Left 3)])
    writeFile script ("#!/bin/sh\nprintf '%s' '" ++ show after ++ "' > metadata/archive.hs\nexit 7\n")
    manualArchive 1
    current <- readArchiveMetadata
    unless (current == M.fromList after) $ fail "scheduler overwrote another writer"
    sidecar <- readFile (home ++ "/cache/gwernnet/archive-retries.hs")
    unless (sidecar == "[]") $ fail "stale retry survived an import"
