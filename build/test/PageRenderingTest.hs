{-# LANGUAGE OverloadedStrings #-}
-- Exercise actual Hakyll metadata decoding, context fallbacks and HTML conditionals together.
module Main (main) where

import Control.Monad (forM_, unless)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hakyll
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, withCurrentDirectory)
import System.Environment (setEnv, withArgs)
import System.Exit (ExitCode(ExitSuccess))
import System.IO.Temp (withSystemTempDirectory)
import qualified Page

main :: IO ()
main = withSystemTempDirectory "page-rendering" $ \home -> do
    let root = home ++ "/wiki"
        cases = [("absent", "", False, False, False),
                 ("help", "index: True\nerror404: false", True, False, False),
                 ("newest", "placeholder: False\nindex: true", True, False, False),
                 ("404", "index: True\nerror404: True\nplaceholder: True", True, True, True),
                 ("quoted", "index: 'False'\nerror404: 'FALSE'\nplaceholder: 'true'", False, False, True)]
    setEnv "HOME" home
    createDirectoryIfMissing True (root ++ "/metadata")
    local <- doesFileExist "template/default.html"
    copyFile (if local then "template/default.html" else "../template/default.html") (root ++ "/default.html")
    withCurrentDirectory root $ do
      forM_ cases $ \(name,header,_,_,_) -> writeFile (name ++ ".md") $ unlines
        ["---","title: Example","description: A description long enough for the validator.",
         "created: 2020-01-01","modified: 2020-01-02","status: finished","confidence: log",
         header,"...","Body."]
      result <- withArgs ["build"] $ hakyllWithExitCode defaultConfiguration $ do
        match "default.html" $ compile templateCompiler
        match "*.md" $ do
          route $ setExtension "html"
          compile $ do
            ident <- getUnderlying
            meta <- getMetadata ident
            flags <- unsafeCompiler $ Page.validatePageMetadata meta (toFilePath ident)
            let indexp = fromMaybe "" (lookupString "index" meta)
            getResourceBody >>= loadAndApplyTemplate "default.html" (Page.postCtx M.empty M.empty M.empty flags indexp "version")
      unless (result == ExitSuccess) $ fail "Hakyll render failed"
      forM_ cases $ \(name,_,index,err,placeholder) -> do
        html <- TIO.readFile ("_site/" ++ name ++ ".html")
        forM_ [("name=\"robots\" content=\"noindex",err), ("404-guesser.js",err),
               ("GW.refMappingFileVersion =",placeholder), ("FOOTER-BEGIN",not placeholder),
               ("class=\"page-description\"",not index)] $ \(marker,expected) ->
          unless ((marker `T.isInfixOf` html) == expected) $
            fail (name ++ " expected " ++ show marker ++ " presence " ++ show expected)
