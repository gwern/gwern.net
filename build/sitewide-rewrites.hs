#! /usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- Print `Config.Metadata.Sitewide.sitewideRewrites` as 'before<TAB>after' lines, for the sync script's site-wide cleanup:
-- `gwsed --sitewide` reads this list once and preserves its order. Depends only on `text`, so it needs no build.
-- (That the rules contain no tabs or line-breaks is checked by `Test.testSitewideRewrites`.)
import Data.List (sortOn)
import qualified Data.Text as T (concat, length)
import qualified Data.Text.IO as TIO (putStrLn)

import Config.Metadata.Sitewide (sitewideRewrites)

main :: IO ()
main = mapM_ (\(before, after) -> TIO.putStrLn (T.concat [before, "\t", after]))
             (sortOn (\(before, _) -> negate (T.length before)) sitewideRewrites) -- longest first, as `Metadata.Format.htmlFixedRewrites` does: " catalogued" before " catalogue"
