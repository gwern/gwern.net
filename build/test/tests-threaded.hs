{-# LANGUAGE OverloadedStrings #-}
-- | The test suites which need the threaded runtime: see `tests.hs`.
module Main (main) where

import Dispatch (dispatch)
import qualified GTXSnapshotTest (main)
import qualified OncePerRunTest (main)
import qualified TestAll (main)
import qualified ThumbnailAnchorTest (main)

main :: IO ()
main = dispatch
  [ ("gtx-snapshot-tests",       GTXSnapshotTest.main)
  , ("once-per-run-tests",       OncePerRunTest.main)
  , ("test-all",                 TestAll.main)
  , ("thumbnail-anchor-fixture", ThumbnailAnchorTest.main)
  ]
