{-# LANGUAGE OverloadedStrings #-}
{- Boundary: the `String`↔`Text` quarantine.

The backend's text is strict `Data.Text` throughout (see CONTRIBUTING.md); `String` survives only where a library demands it
(`System.Environment`, `System.Directory`, `FilePath`s). Each such boundary is wrapped here once, with a `Text` type, so that
ordinary code contains no `T.pack`/`T.unpack` at all: `Test.testRewriteLists` counts conversions in every other module (a
justified one marked `-- OK: reason`), but not in this one. Add a wrapper here instead of converting at a call site when a
boundary recurs; existing older wrappers (`runShell`, `readMaybeT`, `urlEncodeT`, `errorT`, `tshow`, `tshowPretty`) live in `Utils`. -}
module Boundary (getArgsT, fileT, doesFileExistT, doesDirectoryExistT, sitePathToFile) where

import Data.Maybe (fromMaybe)
import qualified Data.Text as T (Text, pack, stripPrefix, takeWhile, unpack)
import System.Directory (doesDirectoryExist, doesFileExist)
import System.Environment (getArgs)

-- | The command-line arguments.
getArgsT :: IO [T.Text]
getArgsT = map T.pack <$> getArgs

-- | A file name as text: for a message, or as the site-relative path of a URL.
fileT :: FilePath -> T.Text
fileT = T.pack

doesFileExistT, doesDirectoryExistT :: T.Text -> IO Bool
doesFileExistT      = doesFileExist . T.unpack
doesDirectoryExistT = doesDirectoryExist . T.unpack

-- | The file on disk (relative to the wiki root) of a site path: strip a leading '/' & any '#fragment'.
-- > sitePathToFile "/doc/foo.pdf#page=2" → "doc/foo.pdf"; sitePathToFile "doc/foo.pdf" → "doc/foo.pdf"
sitePathToFile :: T.Text -> FilePath
sitePathToFile p = T.unpack $ T.takeWhile (/= '#') $ fromMaybe p (T.stripPrefix "/" p)
