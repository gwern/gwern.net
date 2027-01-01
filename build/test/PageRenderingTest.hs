{-# LANGUAGE LambdaCase, OverloadedStrings #-}
-- Exercise actual Hakyll metadata decoding, context fallbacks and HTML conditionals together.
module PageRenderingTest (main) where

import Control.Exception (try, ErrorCall, SomeException)
import Control.Monad (forM_, unless)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M (empty, fromList, singleton)
import qualified Data.Text as T (isInfixOf)
import qualified Data.Text.IO as TIO (readFile)
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, withCurrentDirectory)
import System.Environment (setEnv, withArgs)
import System.Exit (ExitCode(ExitSuccess))

import System.IO.Temp (withSystemTempDirectory)

import Data.Aeson (object, Value(Array, Null, Number, String))
import qualified Data.Aeson.KeyMap as KM (fromList)
import Text.HTML.TagSoup (parseTags)

import Hakyll (compile, defaultConfiguration, getResourceBody, getResourceFilePath, getUnderlying, hakyllWithExitCode, loadAndApplyTemplate, match, route,
               setExtension, templateCompiler, toFilePath, unsafeCompiler, MonadMetadata(getMetadata))
import qualified Text.Pandoc as P (nullAttr, nullMeta, queryWith, Block(Para), Inline(Link, Note, Str), Pandoc(Pandoc))

import qualified Annotation.Gwernnet as Essay (dropToBody, parseEssayMetadata, Description(PlainDescription), EssayMetadata(essayDescription))
import Metadata.LinkKey (toKey)
import qualified Page (pandocTransformWith, postCtx, validatePageMetadata, validateYAMLMetadata)
import PageHeader (checkSourceHeader)
import PageMetadata (pageMode)
import Path (pathText)
import PathLiteral ()
import Query (AnnotationLink(annotationTarget))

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
      let reject message action = do
            result <- try action :: IO (Either SomeException ())
            case result of
              Left e | message `isInfixOf` show e -> pure ()
              _ -> fail ("expected rejection " ++ message ++ ", got " ++ show result)
          validate fields = Page.validateYAMLMetadata (KM.fromList fields) "doc/fixture/index.md"
      validate [("importance",Null), ("created",Number 2020), ("modified",String "2020-04"),
                ("previous",String "/earlier"),("next",String "/later")]
      validate [("created",String "N/A"),("modified",String "N/A"),("importance",String "N/A")]
      reject "did you mean" $ validate [("css-extensions",String "dropcaps-not")]
      reject "precedes" $ validate [("created",String "2020-01-01"),("modified",String "2019-10-04")]
      forM_ [("confidence",Array mempty),("thumbnail",object []),("importance",Number 1.5),
             ("backlink",String "flase"),("error404",Number 1),("index",Null)] $ \(key,value) ->
        reject "index.md" $ validate [(key,value)]
      forM_ ["---","..."] $ \end -> do
        writeFile "fixture.txt" ("---\r\nindex: true\r\n'index': false\r\n" ++ end ++ "\r\n")
        reject "duplicate" $ checkSourceHeader "fixture.txt"
        writeFile "fixture.txt" ("---\nindex: true\n" ++ end ++ "\nindex: false\nindex: true\n")
        checkSourceHeader "fixture.txt"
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
            getResourceFilePath >>= unsafeCompiler . checkSourceHeader
            meta <- getMetadata ident
            flags <- unsafeCompiler $ Page.validatePageMetadata meta (toFilePath ident)
            let expected = [i | (name,_,i,_,_) <- cases, name ++ ".md" == toFilePath ident]
            unsafeCompiler $ do
              called <- newIORef []
              let known = "https://example.org/existing"
                  fresh = "https://example.org/new"
                  db = M.singleton (toKey known) ("Existing","","","",[],[],"")
                  link url = P.Link P.nullAttr [P.Str "source"] (url,"")
                  doc = P.Pandoc P.nullMeta [P.Para [link known,link fresh,P.Link P.nullAttr [P.Str "$100"] ("$1990","")]]
              output <- Page.pandocTransformWith (writeIORef called . map (pathText . annotationTarget)) db (M.fromList [(toKey u, Right Nothing) | u <- [known,fresh]]) (pageMode flags) doc
              requested <- readIORef called
              let unchanged = "$1990" `elem` P.queryWith (\case
                    P.Link _ _ (url,_) -> [url]
                    _ -> []) output
              unless (expected == [known `notElem` requested] && fresh `elem` requested && not unchanged) $
                fail ("wrong annotation or inflation pass for " ++ show ident)
              let shortNote = P.Pandoc P.nullMeta [P.Para [P.Note [P.Para [P.Str "abc"]]]]
              checked <- try (Page.pandocTransformWith (const $ pure ()) M.empty M.empty (pageMode flags) shortNote)
              case (expected, checked) of
                ([True],Right _) -> pure ()
                ([False],Left e) | "short spaceless footnote" `isInfixOf` show (e :: ErrorCall) -> pure ()
                _ -> fail ("wrong footnote pass for " ++ show ident)
            getResourceBody >>= loadAndApplyTemplate "default.html" (Page.postCtx M.empty M.empty M.empty flags "version")
      unless (result == ExitSuccess) $ fail "Hakyll render failed"
      forM_ cases $ \(name,_,index,err,placeholder) -> do
        html <- TIO.readFile ("_site/" ++ name ++ ".html")
        case Essay.parseEssayMetadata (takeWhile Essay.dropToBody (parseTags html)) of
          Right essay | Essay.PlainDescription "A description long enough for the validator." <- Essay.essayDescription essay -> pure ()
          _ -> fail ("template/reader description mismatch for " ++ name)
        forM_ [("name=\"robots\" content=\"noindex",err), ("404-guesser.js",err),
               ("GW.refMappingFileVersion =",placeholder), ("FOOTER-BEGIN",not placeholder),
               ("class=\"page-description\"",not index)] $ \(marker,expected) ->
          unless ((marker `T.isInfixOf` html) == expected) $
            fail (name ++ " expected " ++ show marker ++ " presence " ++ show expected)
