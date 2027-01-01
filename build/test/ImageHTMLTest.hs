{-# LANGUAGE OverloadedStrings #-}
-- Run from static: ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/ImageHTMLTest.hs -e 'main'
-- No image files, ImageMagick processes, or network requests are needed.
module ImageHTMLTest (main) where

import Control.Exception (evaluate, try, SomeException)
import Control.Monad (forM_, unless)
import qualified Data.Map.Strict as M (insert, singleton)
import Data.Maybe (isNothing)
import qualified Data.Text as T (isInfixOf, toUpper, Text)
import qualified Data.Text.IO as TIO (putStrLn)
import System.Exit (exitFailure)

import Text.HTML.TagSoup (parseTags, Tag(TagOpen))

import Text.Pandoc (Inline(Image, Link, Str))

import Image (addImgDimensions, applyImageInversion, applyImageInversionHTML, invertGlobalOverride, invertImageInline)
import LinkMetadataTypes (metadataMap)
import Metadata.LinkKey (toKey)
import PathLiteral ()

assert :: T.Text -> Bool -> IO ()
assert label ok = unless ok $ TIO.putStrLn ("FAIL: " <> label) >> exitFailure

main :: IO ()
main = do
  -- Trigger the whole-document TagSoup path without looking up a local image.
  let image = "<img src=\"https://example.org/test.png\" />"
      voidTags = ["area", "base", "br", "col", "embed", "hr", "img", "input",
                  "link", "meta", "param", "source", "track", "wbr"]
  forM_ (voidTags <> map T.toUpper voidTags) $ \tag -> do
    let input = "<" <> tag <> " data-test=\"A &amp; B\" />" <> image
    -- A second img needs a source attribute even though the first already triggers parsing.
        fixture = if tag == "img" then "<img src=\"https://example.org/second.png\" />" <> image
                  else input
    output <- addImgDimensions fixture
    assert (tag <> " has no forbidden end tag") $ not $ ("</" <> tag <> ">") `T.isInfixOf` output
    assert (tag <> " survives") $ ("<" <> tag <> " ") `T.isInfixOf` output
    outputAgain <- addImgDimensions output
    assert (tag <> " is stable on a second pass") $ outputAgain == output

  let table = "<table><colgroup><col style=\"width: 66%\" /><col style=\"width: 34%\" /></colgroup><tbody><tr><td>A</td><td>B</td></tr></tbody></table>"
  outputTable <- addImgDimensions $ table <> image
  assert "Pandoc table keeps its columns" $ "<col style=\"width: 66%\" />" `T.isInfixOf` outputTable
  assert "Pandoc table has no col end tag" $ not $ "</col>" `T.isInfixOf` outputTable
  outputWithoutImage <- addImgDimensions table
  assert "image-free HTML is untouched" $ outputWithoutImage == table

  forM_ ["span", "div", "a", "script", "style", "textarea", "path", "mspace"] $ \tag -> do
    output <- addImgDimensions $ "<" <> tag <> "></" <> tag <> ">" <> image
    assert (tag <> " retains its required end tag") $ ("</" <> tag <> ">") `T.isInfixOf` output

  let raw = "<script>if (x < 1 && y > 2) alert(\"A&B\");</script><style>p::before { content: \"<&>\"; }</style>"
  outputRaw <- addImgDimensions $ raw <> image
  assert "script and style contents remain raw" $ raw `T.isInfixOf` outputRaw
  outputText <- addImgDimensions $ "<p title=\"A &amp; B\">&lt;col&gt; &amp; text</p>" <> image
  assert "text and attribute entities remain escaped" $ "<p title=\"A &amp; B\">&lt;col&gt; &amp; text</p>" `T.isInfixOf` outputText
  inversionTests

inversionTests :: IO ()
inversionTests = do
  let item value = ("", "", "", "", [("invert",value)], [], "")
      md = metadataMap [("/doc/photo.jpg", item "false"), ("/doc/graph.png", item "true"),
                       ("/doc/legacy.svg", item "True"), ("/doc/legacy-no.jpeg", item "False"),
                       ("https://example.org/plot.png?crop=1", item "true"),
                       ("/doc/a+b é #.png", item "true"),
                       ("/doc/encoded%20key.png", item "false")]
      mkImage classes path = Image ("test", classes, [("width","100")]) [Str "alt"] (path,"title")
      mkLink classes path = Link ("test", classes, []) [Str "link"] (path,"")
      getClasses (Image (_,classes,_) _ _) = classes
      getClasses (Link (_,classes,_) _ _) = classes
      getClasses _ = []
  forM_ [("/doc/photo.jpg", "invert-not"), ("/doc/graph.png", "invert"),
         ("/doc/legacy.svg", "invert"), ("/doc/legacy-no.jpeg", "invert-not"),
         ("https://gwern.net/doc/photo.jpg#author", "invert-not"),
         ("http://gwern.net/doc/photo.jpg?v=2#author", "invert-not"),
         ("//gwern.net/doc/graph.png", "invert"),
         ("./doc/graph.png", "invert"), ("doc/graph.png", "invert"),
         ("https://example.org/plot.png?crop=1#label", "invert"),
         ("https://gwern.net/doc/a+b%20%C3%A9%20%23.png", "invert"),
         ("/doc/encoded%20key.png", "invert-not"),
         ("/metadata/thumbnail/256px/%252Fdoc%252Fphoto.jpg", "invert-not"),
         ("https://gwern.net/metadata/thumbnail/256px/%252Fdoc%252Fa%252Bb%252520%2525C3%2525A9%252520%252523.png", "invert")] $ \(path,expected) -> do
    forM_ [mkImage, mkLink] $ \make -> do
      let before = make ["foo", "invert-auto", "invert-not-auto"] path
          after = applyImageInversion md before
      assert ("persisted inversion: " <> path) $ getClasses after == [expected,"foo"]
      assert ("inversion is idempotent: " <> path) $ applyImageInversion md after == after
  forM_ ["invert", "invert-not"] $ \manual -> do
    forM_ ["/doc/photo.jpg", "/doc/graph.png"] $ \path -> do
      let image = mkImage [manual,"foo"] path
          link = mkLink [manual,"foo"] path
      assert "manual image class wins" $ applyImageInversion md image == image
      assert "manual link class wins" $ applyImageInversion md link == link
      assert "manual image removes stale automatic judgments" $
        applyImageInversion md (mkImage ["invert-auto", manual, "foo", "invert-not-auto"] path) == image
      assert "manual link removes stale automatic judgments" $
        applyImageInversion md (mkLink ["invert-auto", manual, "foo", "invert-not-auto"] path) == link
  forM_ ["/doc/unknown.png", "https://example.org/plot.png?crop=2"] $ \path -> do
    let image = mkImage [] path
    assert "unknown images stay dynamic" $ applyImageInversion md image == image
  assert "legacy negatives bypass classifier" . (== mkImage ["invert-not"] "/doc/photo.jpg")
    =<< invertImageInline md (mkImage [] "/doc/photo.jpg")
  assert "legacy positives bypass classifier" . (== mkLink ["invert"] "/doc/graph.png")
    =<< invertImageInline md (mkLink [] "/doc/graph.png")
  assert "external query is part of identity" $ isNothing (invertGlobalOverride md "https://example.org/plot.png?crop=2")
  let bad = M.singleton (toKey "/doc/bad.jpg") $ item "maybe"
  invalid <- try (evaluate $ invertGlobalOverride bad "/doc/bad.jpg") :: IO (Either SomeException (Maybe Bool))
  assert "invalid metadata fails visibly" $ case invalid of Left _ -> True; Right _ -> False
  let raw = "<script>if (x < 1 && y > 2) alert(\"A&B\");</script><style>p::before { content: \"<&>\"; }</style>"
      fixture = raw <> "<figure><img src=\"/doc/photo.jpg\" class=\"float-right invert-auto\" />" <>
                "<a href=\"/doc/graph.png#label\">graph</a><IMG SRC=\"/doc/legacy.svg\" CLASS=\"foo\" />" <>
                "<img src=\"/doc/graph.png\" class=\"invert-not invert-auto\" /><img src=\"/doc/unknown.png\" /></figure>"
      output = applyImageInversionHTML md fixture
      classesFor tag attribute path = [lookup "class" attrs | TagOpen name attrs <- parseTags output,
                                      name == tag, lookup attribute attrs == Just path]
  assert "raw HTML photo blocks API" $ classesFor "img" "src" "/doc/photo.jpg" == [Just "invert-not float-right"]
  assert "raw HTML links pass class to popup" $ classesFor "a" "href" "/doc/graph.png#label" == [Just "invert"]
  assert "raw HTML manual override wins" $ classesFor "img" "src" "/doc/graph.png" == [Just "invert-not"]
  assert "raw HTML unknown remains dynamic" $ classesFor "img" "src" "/doc/unknown.png" == [Nothing]
  assert "uppercase attributes supported" $ "CLASS=\"invert foo\"" `T.isInfixOf` output
  assert "metadata HTML pass preserves scripts/styles" $ raw `T.isInfixOf` output
  assert "metadata HTML pass preserves void elements" $ not $ "</img>" `T.isInfixOf` output
  assert "metadata HTML pass is idempotent" $ applyImageInversionHTML md output == output
  let thumbnailHTML = "<img src=\"https://example.org/thumbnail?width=256\" data-src-size-full=\"/doc/graph.png\" />"
  assert "full-size source provides fallback metadata" $
    "class=\"invert\"" `T.isInfixOf` applyImageInversionHTML md thumbnailHTML
  let exactMD = M.insert (toKey "/metadata/thumbnail/256px/%252Fdoc%252Fphoto.jpg") (item "true") md
  assert "exact thumbnail metadata wins over original fallback" $
    invertGlobalOverride exactMD "/metadata/thumbnail/256px/%252Fdoc%252Fphoto.jpg" == Just True
  -- candidate keys: the URL as written, its canonical site path, the decoded filename; never a decoded external URL
  let keyed key = M.singleton (toKey key) (item "true")
  forM_ [ ("//gwern.net/doc/a%20b.png?v=1#f", "/doc/a b.png", True), ("https://gwern.net/doc/a.PNG#f", "/doc/a.PNG", True), ("doc/a%2523b.jpg", "/doc/a%23b.jpg", True)
        , ("./doc/a.png", "/doc/a.png", True), ("/doc/a+b.png", "/doc/a+b.png", True), ("/doc/a+b.png", "/doc/a b.png", False), ("//example.org/a%20b.png", "//example.org/a b.png", False)
        , ("/doc/%C3%BC.png", "/doc/ü.png", True), ("/metadata/thumbnail/256px/%252Fdoc%252Fa%2520b.jpg", "/doc/a b.jpg", True), ("/metadata/thumbnail/px/%252Fdoc%252Fa.jpg", "/doc/a.jpg", False) ] $ \(url, key, found) ->
    assert ("metadata key " <> key <> (if found then " serves " else " does not serve ") <> url) $ (invertGlobalOverride (keyed key) url == Just True) == found
  assert "external percent encoding is preserved" $
    isNothing (invertGlobalOverride md "https://example.org/plot.png?crop%3D1") -- (a reserved character: another URL)
  assert "an escaped unreserved character is another spelling of the same key" $
    invertGlobalOverride md "https://example.org/plot.png?crop=%31" == Just True
