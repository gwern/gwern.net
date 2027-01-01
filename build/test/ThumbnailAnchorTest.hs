{-# LANGUAGE OverloadedStrings #-}
module ThumbnailAnchorTest (main) where

import Control.Exception (try, SomeException)
import Control.Monad (forM_, unless)
import qualified Data.ByteString.Lazy.Char8 as B (unpack)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M (singleton)
import qualified Data.Text as T (pack, unpack)
import System.Directory (createDirectoryIfMissing)
import System.Environment (withArgs)
import System.Exit (ExitCode(ExitSuccess))

import Data.Aeson (encode, object, Value(Object), (.=))
import Text.HTML.TagSoup (parseTags, Tag(TagOpen))

import Hakyll (applyAsTemplate, compile, defaultConfiguration, defaultContext, getUnderlying, hakyllWithExitCode, makeItem, match, route, setExtension,
               unsafeCompiler, Context, Metadata, MonadMetadata(getMetadata))

import qualified Annotation.Gwernnet as Gwernnet (gwern)
import Image (imageMagickDimensionsInt, isImageFilename, pixelHeight, pixelWidth, staticImg)
import LinkMetadata (lookupFallback)
import Metadata.LinkKey (toKey)
import Page (imageDimensionWidth, validateYAMLMetadata)
import Path (pathText, toPath)
import PathLiteral ()
import RepoFile (repoFile)

check :: String -> Bool -> IO ()
check label ok = unless ok $ error $ "ThumbnailAnchorTest: " ++ label

-- Run from the miniature wiki which test_thumbnail_anchors.py creates (PNGs & a `curl` stand-in), using the actual site
-- validator and context fields (`Page`). Built as the suite `thumbnail-anchor-fixture`, which is therefore
-- not a test by itself: test_thumbnail_anchors.py takes the path of that binary, or else interprets this file.
main :: IO ()
main = run validateYAMLMetadata imageDimensionWidth

run :: (Metadata -> FilePath -> IO ()) -> (String -> Context String) -> IO ()
run validate dimensions = do
  let original = "/doc/ai/nn/fully-connected/2021-power-poster.png"
      item = ("Poster", "OpenAI", "2021", "", [], [], "")
      metadata = M.singleton (toKey (T.pack (original ++ "#openai"))) item
      selected = T.unpack $ pathText $ fst $ lookupFallback metadata (toPath (T.pack original))
      cases = [("plain", original, "2", "3"),
               ("affiliation", selected, "2", "3"),
               ("arbitrary", original ++ "#figure-1", "2", "3"),
               ("hash", "/doc/hash%23name.png#openai", "4", "5"),
               ("percent", "/doc/percent%2523.png#openai", "6", "7"),
               ("unicode", "/doc/na%C3%AFve%20+%20space.png#deepmind", "8", "9")]
      yaml url = case object ["thumbnail" .= url] of
        Object fields -> fields
        _ -> error "object did not produce metadata"
  check "directory lookup preserves the affiliation key" $
    selected == original ++ "#openai" && isImageFilename selected
  createDirectoryIfMissing True "pages"
  forM_ cases $ \(name, url, _, _) -> do
    validate (yaml url) "doc/ai/nn/fully-connected/index.md"
    writeFile ("pages/" ++ name ++ ".md") $
      "---\nthumbnail: " ++ B.unpack (encode url) ++ "\n---\n"
  forM_ ["/doc/missing.png#openai", "/doc/not-image.txt#poster.png",
         "doc/ai/nn/fully-connected/2021-power-poster.png#openai", ""] $ \url -> do
    result <- try $ validate (yaml url) "doc/ai/nn/fully-connected/index.md"
    case result :: Either SomeException () of
      Right () -> error $ "Invalid/missing thumbnail accepted: " ++ show url
      Left e -> check "failure retains the original thumbnail and page" $
        url `isInfixOf` show e && "doc/ai/nn/fully-connected/index.md" `isInfixOf` show e

  status <- withArgs ["build"] $ hakyllWithExitCode defaultConfiguration $ do
    match "pages/*.md" $ do
      route $ setExtension "html"
      compile $ do
        ident <- getUnderlying
        fields <- getMetadata ident
        unsafeCompiler $ validate fields "doc/ai/nn/fully-connected/index.md"
        makeItem "<img src=\"$thumbnail$\" height=\"$thumbnail-height$\" width=\"$thumbnail-width$\">" >>= applyAsTemplate
          (dimensions "thumbnail-height" <> dimensions "thumbnail-width" <> defaultContext)
  check "miniature Hakyll build succeeds" $ status == ExitSuccess
  forM_ cases $ \(name, url, height, width) -> do
    html <- readFile $ "_site/pages/" ++ name ++ ".html"
    let expected = [("src",url),("height",height),("width",width)]
    check (name ++ ": actual Hakyll thumbnail fields preserve URL and dimensions") $
      parseTags html == [TagOpen "img" expected]
    -- Fetch page metadata through the production annotation scraper. curl is
    -- replaced by an offline fixture; dimension reads use real PNGs/identify.
    writeFile "response.html" $ concat
      ["<html><head><meta name=\"title\" content=\"Fixture\">",
       "<meta name=\"description-raw\" content=\"Description.\">",
       "<meta content=\"https://gwern.net", url, "\" id=\"poster\" property=\"og:image\">",
       "<meta property=\"og:image:alt\" content=\"Poster\">",
       "<!-- optional thumbnail CSS deliberately absent -->",
       "</head><body><div class=\"abstract\"><p>Fixture abstract.</p></div></body></html>"]
    let override = M.singleton (toKey (T.pack url)) ("", "", "", "", [("invert","True")], [], "")
    annotation <- Gwernnet.gwern override "/thumbnail-regression"
    case annotation of
      Right (_,(_,_,_,_,_,_,body)) -> case [attrs | TagOpen "img" attrs <- parseTags (T.unpack body)] of
        [attrs] -> do
          check (name ++ ": scraped src retains fragment/encoding") $ lookup "src" attrs == Just url
          check (name ++ ": scraped dimensions") $
            lookup "height" attrs == Just height && lookup "width" attrs == Just width
          check (name ++ ": exact metadata key still supplies inversion") $
            maybe False (elem "invert" . words) (lookup "class" attrs)
        imgs -> error $ "Unexpected scraped images: " ++ show imgs
      failure -> error $ "Scrape failed: " ++ show failure
  literal <- maybe (error "not a file") imageMagickDimensionsInt (repoFile "doc/hash#name.png")
  check "raw filesystem hash is never stripped by the dimension reader" $ (pixelHeight literal, pixelWidth literal) == (4,5)
  rawImg <- staticImg $ TagOpen "img" [("src","/doc/hash%23name.png#openai")]
  case rawImg of
    TagOpen "img" attrs -> check "existing raw HTML image URL still works" $
      lookup "src" attrs == Just "/doc/hash%23name.png#openai" && lookup "width" attrs == Just "5"
    other -> error $ "Unexpected image: " ++ show other
  canonical <- staticImg $ TagOpen "img" [("src","/doc/na\239ve%20+%20space.png")]
  case canonical of
    TagOpen "img" attrs -> check "a raw non-ASCII URL (the canonical spelling) names the same file as an escaped one" $
      lookup "width" attrs == Just "9"
    other -> error $ "Unexpected image: " ++ show other
