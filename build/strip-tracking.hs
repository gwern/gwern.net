#! /usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- Read URLs (1 per line); for each with tracking parameters or a misplaced YouTube ID (`Metadata.URLCruft`), print it & its clean version on 2 lines, as
-- arguments for `gwsed --batch`. Longest first, because one URL can be a prefix of another.
import Data.List (sortOn)
import qualified Data.Text as T (dropWhileEnd, length, lines)
import qualified Data.Text.IO as TIO (getContents, putStrLn)

import Metadata.URLCruft (stripTracking, videoFirst)

main :: IO ()
main = do urls <- map (T.dropWhileEnd (`elem` (".,;:!?*" :: String))) . T.lines <$> TIO.getContents
          mapM_ (\(old, new) -> TIO.putStrLn old >> TIO.putStrLn new) $
            sortOn (negate . T.length . fst) [(u, clean) | u <- urls, let clean = videoFirst (stripTracking u), clean /= u]
