{-# LANGUAGE OverloadedStrings #-}
module SourceScanTest (main) where

import Control.Monad (forM_, unless)
import qualified Data.Text.IO as TIO (readFile)
import System.Directory (createDirectoryIfMissing, createDirectoryLink, doesFileExist)
import System.FilePath ((</>), takeDirectory)
import System.IO.Temp (withSystemTempDirectory)
import SourceScan (backendSources, stringConversions, stringConversionsTest, stringGrowth, stringUses)

main :: IO ()
main = do
  unless (null stringConversionsTest) $ fail (show stringConversionsTest)
  forM_ [ ("f :: String -> Either String [String]", 2), ("f = g (x :: String) -- String", 1), ("f = \"String\" <> toString x", 0)
        , ("import Data.String (IsString)", 0), ("f = C8.unpack x ++ B.unpack y", 1) ] $ \(source, n) ->
    unless (stringUses source == n) $ fail ("stringUses: " ++ show (source, n, stringUses source))
  withSystemTempDirectory "source-scan" $ \root -> do
    let expected = ["A.hs","Config/Sub/X.hs","Future/Nested/New.hs","app/tool.hs"]
    forM_ (expected ++ ["old/a.hs","test/A.hs","dist-newstyle/build/Z.hs",".tmp/Q.hs","readme.md"]) $ \name -> do
      createDirectoryIfMissing True (root </> takeDirectory name)
      writeFile (root </> name) "f = T.pack value"
    createDirectoryLink root (root </> "cycle")
    files <- backendSources root
    unless (files == expected) $ fail ("Unexpected source list: " ++ show files)

  -- Cabal runs from build/, while test/run-tests.sh runs from static/.
  inBuild <- doesFileExist "gwernnet.cabal"
  let root = if inBuild then "." else "build"
  files <- backendSources root
  forM_ ["Image/Dimensions.hs","LinkArchive/Schedule.hs","Metadata/Misc.hs"] $ \name ->
    unless (name `elem` files) $ fail ("Missing from source scan: " ++ name)
  forM_ (filter (/= "Boundary.hs") files) $ \name -> do
    (unmarked, _) <- stringConversions <$> TIO.readFile (root </> name)
    unless (unmarked == 0) $ fail (name ++ ": unmarked String/Text conversions: " ++ show unmarked)
  sources <- mapM (\name -> (,) name <$> TIO.readFile (root </> name)) files
  unless (stringGrowth sources == ([],[])) $ fail ("String uses (over their ceiling, no longer needed): " ++ show (stringGrowth sources))
