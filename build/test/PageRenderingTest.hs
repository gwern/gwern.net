{-# LANGUAGE OverloadedStrings #-}
-- Exercise actual Hakyll metadata decoding, context fallbacks and HTML conditionals together.
module Main (main) where

import Control.Monad (forM_, unless)
import qualified Data.Map.Strict as M
import Data.IORef (newIORef, readIORef, writeIORef)
import Query (AnnotationLink(annotationTarget))
import PageMetadata (pageMode)
import qualified Text.Pandoc as P
import qualified Control.Exception as Ex
import qualified Data.List as List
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
    writeFile (root ++ "/metadata/archive.hs") "[]\n"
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
            let expected = [i | (name,_,i,_,_) <- cases, name ++ ".md" == toFilePath ident]
            unsafeCompiler $ do
              called <- newIORef []
              let known = "https://example.org/existing"
                  fresh = "https://example.org/new"
                  db = M.singleton known ("Existing","","","",[],[],"")
                  link url = P.Link P.nullAttr [P.Str "source"] (url,"")
                  doc = P.Pandoc P.nullMeta [P.Para [link known,link fresh,P.Link P.nullAttr [P.Str "$100"] ("$1990","")]]
              output <- Page.pandocTransformWith (writeIORef called . map annotationTarget) db (M.fromList [(u, Right Nothing) | u <- [known,fresh]]) (pageMode flags) doc
              requested <- readIORef called
              let unchanged = "$1990" `elem` P.queryWith (\i -> case i of
                    P.Link _ _ (url,_) -> [url]
                    _ -> []) output
              unless (expected == [known `notElem` requested] && fresh `elem` requested && not unchanged) $
                fail ("wrong annotation or inflation pass for " ++ show ident)
              let shortNote = P.Pandoc P.nullMeta [P.Para [P.Note [P.Para [P.Str "abc"]]]]
              checked <- Ex.try (Page.pandocTransformWith (const $ pure ()) M.empty M.empty (pageMode flags) shortNote)
              case (expected, checked) of
                ([True],Right _) -> pure ()
                ([False],Left e) | "short spaceless footnote" `List.isInfixOf` show (e :: Ex.ErrorCall) -> pure ()
                _ -> fail ("wrong footnote pass for " ++ show ident)
            getResourceBody >>= loadAndApplyTemplate "default.html" (Page.postCtx M.empty M.empty M.empty flags "version")
      unless (result == ExitSuccess) $ fail "Hakyll render failed"
      forM_ cases $ \(name,_,index,err,placeholder) -> do
        html <- TIO.readFile ("_site/" ++ name ++ ".html")
        forM_ [("name=\"robots\" content=\"noindex",err), ("404-guesser.js",err),
               ("GW.refMappingFileVersion =",placeholder), ("FOOTER-BEGIN",not placeholder),
               ("class=\"page-description\"",not index)] $ \(marker,expected) ->
          unless ((marker `T.isInfixOf` html) == expected) $
            fail (name ++ " expected " ++ show marker ++ " presence " ++ show expected)
