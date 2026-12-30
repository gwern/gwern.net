{-# LANGUAGE OverloadedStrings #-}
-- Run from static: ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/ImageDimensionsTest.hs -e 'main'
-- Fake identify responses exercise the production IO paths without real images
-- or network requests. Fully render the results: the old ratio failure was lazy.
module ImageDimensionsTest (main) where

import Control.Exception (bracket, bracket_, evaluate, try, SomeException)
import Control.Monad (filterM, forM_, unless, void)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M (empty, singleton)
import Data.Maybe (fromMaybe, isNothing)
import qualified Data.Text as T (isInfixOf, pack, replace, unpack, words, Text)
import qualified Data.Text.IO as TIO (readFile, writeFile)
import qualified Data.Text.Read as TR (decimal)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory (createDirectory, doesFileExist, executable, getCurrentDirectory, getPermissions, setPermissions, withCurrentDirectory)
import System.Environment (getEnv, setEnv)
import System.FilePath ((</>))
import System.IO (hClose, hFlush, hGetContents, hSeek, stderr, SeekMode(AbsoluteSeek))

import System.IO.Temp (withSystemTempDirectory, withSystemTempFile)

import Text.HTML.TagSoup (Tag(TagOpen))

import Text.Pandoc (Inline(Image, Link, Str))

import Image (addImgDimensions, imageLinkHeightWidthSet, imageMagickColor, imageMagickDimensionsInt, invertImage, invertImageInline, mkDimensions, pixelHeight,
              pixelWidth, shouldInvert, sizeAspectRatioKV, staticImg, svgViewBoxDimensions, Dimensions, InversionDecision(Invert, Keep, Unavailable),
              InversionFailure(DownloadFailed, InvalidSaturation, MissingImage, UnsupportedImage))
import LinkIcon (isValidCssHexColor)
import Metadata.LinkKey (toKey)
import RepoFile (siteImageFile, RepoFile)
import Utils (tshow)

assert :: String -> Bool -> IO ()
assert label ok = unless ok $ error ("FAIL: " ++ label)

forceShown :: Show a => a -> IO ()
forceShown value = void $ evaluate $ length $ show value

captureStderr :: IO a -> IO (a, String)
captureStderr action = withSystemTempFile "image-dimensions-stderr" $ \_ handle ->
  bracket (hDuplicate stderr) hClose $ \saved -> do
    result <- bracket_ (hDuplicateTo handle stderr)
                       (hFlush stderr >> hDuplicateTo saved stderr) action
    hSeek handle AbsoluteSeek 0
    output <- hGetContents handle
    void $ evaluate $ length output
    return (result,output)

expectFailure :: Show a => String -> [String] -> IO a -> IO ()
expectFailure label pieces action = do
  result <- try (action >>= forceShown) :: IO (Either SomeException ())
  case result of
    Right () -> error $ "FAIL: " ++ label ++ " did not fail"
    Left exception -> do
      let message = show exception
      forM_ pieces $ \piece ->
        assert (label ++ " identifies " ++ show piece ++ ": " ++ message) $ piece `isInfixOf` message
      assert (label ++ " avoids the anonymous ratio crash") $ not $ "Ratio has zero denominator" `isInfixOf` message

main :: IO ()
main = do
  pureDimensions
  pureSVGDimensions
  -- Keep the real regression asset in the test: its valid fractional coordinate
  -- system has produced both 0x0 and 1x1 from different identify installations.
  -- Standalone tests, sync.sh and Cabal run from static/, wiki/ and static/build/.
  assetPaths <- filterM doesFileExist ["img/icon/yud.svg", "static/img/icon/yud.svg", "../img/icon/yud.svg"]
  yudSVG <- case assetPaths of
    path:_ -> TIO.readFile path
    [] -> error "Cannot find the real yud.svg regression asset from this working directory"
  assert "real yud asset retains its exact viewBox ratio" $
    svgViewBoxDimensions yudSVG == mkDimensions 16976 26755
  withSystemTempDirectory "image-dimensions-test" $ \directory -> do
    let bin = directory </> "bin"
        identify = bin </> "identify"
        convert = bin </> "convert"
    createDirectory bin
    createDirectory $ directory </> "doc"
    writeFile identify fakeIdentify
    permissions <- getPermissions identify
    setPermissions identify permissions{executable=True}
    writeFile convert $ unlines
      [ "#!/bin/sh"
      , "test \"$9.\" = \"$(printf '%%[fx:mean]\\n.')\" || exit 1"
      , "test \"$1\" != fail || exit 1"
      , "printf '%s' \"$1\""
      ]
    setPermissions convert permissions{executable=True}
    forM_ ["wide.png", "wider.png", "normal.png", "tall.png", "animated.gif",
           "zero.png", "negative.png", "empty.png", "malformed.png", "overflow.png",
           "identify-fail.png", "movie.mp4", "movie.mp4-poster.jpg", "no-poster.mp4"] $ \name ->
      writeFile (directory </> "doc" </> name) ""
    TIO.writeFile (directory </> "doc" </> "yud.svg") yudSVG
    writeFile (directory </> "doc" </> "explicit.svg")
      "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"100px\" height=\"50px\" viewBox=\"0 0 1 1\"></svg>"
    oldPath <- getEnv "PATH"
    (_,warnings) <- captureStderr $
      bracket_ (setEnv "PATH" (bin ++ ":" ++ oldPath)) (setEnv "PATH" oldPath) $
        withCurrentDirectory directory (ioDimensions >> ioSVGDimensions >> ioColors >> ioInversion bin)
    forM_ ["doc/wide.png", "2800×1", "doc/wider.png", "3000×1"] $ \piece ->
      assert ("thin-image warning identifies " ++ piece) $ piece `isInfixOf` warnings

ioInversion :: FilePath -> IO ()
ioInversion bin = do
  let stub name body = do
        let path = bin </> name
        writeFile path ("#!/bin/sh\n" ++ body ++ "\n")
        perms <- getPermissions path
        setPermissions path perms{executable=True}
      url = "https://example.invalid/image.png"
      remote expected = invertImage (T.pack url) >>= assert ("remote " ++ show expected) . (== expected)
  stub "curl" $ unlines
    [ "while [ $# -gt 0 ]; do"
    , "  case \"$1\" in --output) shift; out=$1;; --write-out) shift; test \"$1\" = '%{content_type}' || exit 1;; esac; shift"
    , "done"
    , "echo \"$out\" >> downloads"
    , "cat sample > \"$out\""
    , "cat mime"
    , "test ! -f fail || exit 22" ]
  stub "convert" "if [ \"$2\" = -negate ]; then cp \"$1\" \"$3\"; else cat \"$1\"; fi"
  stub "x-www-browser" "test -f \"$1\" && echo \"$1\" >> previews"
  writeFile "mime" "image/png"
  writeFile "sample" "0.09"
  remote Invert
  writeFile "sample" "0.090001"
  remote Keep
  writeFile "sample" "broken"
  remote (Unavailable InvalidSaturation)
  writeFile "mime" "text/html"
  remote (Unavailable UnsupportedImage)
  writeFile "fail" ""
  remote (Unavailable (DownloadFailed 22))
  let image cls = Image ("",cls,[]) [] (T.pack url,"")
      md = M.singleton (toKey (T.pack url)) ("","","","",[("invert","false")],[],"")
  invertImageInline M.empty (image ["invert"]) >>= assert "explicit class" . (== image ["invert"])
  invertImageInline md (image []) >>= assert "explicit metadata" . (== image ["invert-not"])
  downloads <- lines <$> readFile "downloads"
  previews <- lines <$> readFile "previews"
  assert "one download per probe, none for explicit decisions" (length downloads == 5 && length previews == 1)
  remain <- filterM doesFileExist (downloads ++ previews)
  assert "temporary images removed on success and failure" (null remain)
  invertImage "/absent.png" >>= assert "missing file" . (== Unavailable MissingImage)
  writeFile "mono.png" "0.09"
  invertImage "/mono.png?size=2#crop" >>= assert "local threshold" . (== Invert)
  invertImage "https://gwern.net/mono.png" >>= assert "this site is local" . (== Invert)
  invertImage "//example.org/mono.png" >>= assert "a network-path reference is not a file" . (== Unavailable UnsupportedImage)

ioColors :: IO ()
ioColors = do
  forM_ [("0",0), ("1",1), ("1.23e-05",1.23e-05), ("1e-05",1e-05),
         ("0.09",0.09), ("0.092314",0.092314), ("0.1\n0.01\n",0.1)] $ \(raw,expected) -> do
    observed <- imageMagickColor "test.gif" raw
    assert ("first complete mean " ++ show raw) (observed == Just expected)
    assert "inclusive threshold" (shouldInvert observed == (expected <= 0.09))
  forM_ ["fail","bad","NaN","Infinity","-0.01","1.01","0.1junk","\n0.5"] $ \raw -> do
    observed <- imageMagickColor "test.gif" raw
    assert ("bad mean " ++ show raw) (isNothing observed && not (shouldInvert observed))
  assert "short hex uses expanded channels" (isValidCssHexColor "#F00" == "#f00" && isValidCssHexColor "#002" == "#002")
  forM_ ["#001","#aaa","#fff","#zz0"] $ \color -> do
    result <- try (evaluate $ isValidCssHexColor color) :: IO (Either SomeException T.Text)
    case result of
      Left _ -> return ()
      Right _ -> fail "invalid or gray short color"

dimensionsOf :: Int -> Int -> Dimensions
dimensionsOf w h = case mkDimensions (toInteger w) (toInteger h) of
  Just d -> d
  Nothing -> error "invalid fixture"

pureDimensions :: IO ()
pureDimensions = do
  forM_ [(2800,1,"2800 / 1","1400","1"),
         (3000,1,"3000 / 1","1400","1"),
         (2800,200,"14 / 1","1400","100"),
         (1,3000,"1 / 3000","1","3000"),
         (maxBound,maxBound,"1 / 1","1400","1400"),
         (maxBound,1,tshow (maxBound :: Int) <> " / 1","1400","1")] $
    \(width,height,ratio,expectedWidth,expectedHeight) -> do
      let attributes = sizeAspectRatioKV (dimensionsOf width height)
          label = show width ++ "x" ++ show height
      forceShown attributes
      assert (label ++ " keeps the source ratio") $ lookup "data-aspect-ratio" attributes == Just ratio
      assert (label ++ " has the expected display width") $ lookup "width" attributes == Just expectedWidth
      assert (label ++ " has a positive display height") $ lookup "height" attributes == Just expectedHeight
  -- Check positivity, bounded display width, and conservation of the intrinsic
  -- ratio across the rounding boundary and at the largest representable input.
  forM_ [(w,h) | w <- [1,1399,1400,1401,2799,2800,3000,maxBound],
                  h <- [1,2,1400,maxBound]] $ \(width,height) -> do
    let attributes = sizeAspectRatioKV (dimensionsOf width height)
        attr name = case lookup name attributes of
          Just value -> value
          Nothing -> error $ "Missing dimension attribute: " ++ show name
        number :: T.Text -> Integer
        number = either error fst . TR.decimal
        displayWidth = number (attr "width")
        displayHeight = number (attr "height")
    assert "display dimensions stay positive" $ displayWidth > 0 && displayHeight > 0
    assert "display width stays capped" $ displayWidth <= 1400
    case T.words $ attr "data-aspect-ratio" of
      [numerator,"/",denominator] ->
        assert "source aspect ratio survives integer rounding" $
          number numerator * toInteger height == number denominator * toInteger width
      _ -> error "Invalid data-aspect-ratio syntax"
  let tooLarge = toInteger (maxBound :: Int) + 1
  forM_ [(0,200),(100,0),(-1,200),(100,-1),(tooLarge,1),(1,tooLarge)] $ \(width,height) ->
    assert "invalid dimensions cannot reach rendering" (isNothing (mkDimensions width height))

pureSVGDimensions :: IO ()
pureSVGDimensions = do
  forM_ [("0 0 0.16976 0.26755", (26755,16976)),
         ("0 0 1200 830", (830,1200)),
         ("-1.5,+2,1e-4,2.5E-4", (5,2)),
         ("0 0 .5 .25", (1,2)),
         ("0 0 +2. 3.", (3,2)),
         ("0 0 +.5E+1 2.5", (1,2)),
         ("0 0 2.e-1 3.e-1", (3,2)),
         ("0 0 1e-400 2e-400", (2,1))] $ \(viewBox,(height,width)) ->
    assert ("exact SVG viewBox: " ++ viewBox) $
      svgViewBoxDimensions ("<svg viewBox=\"" <> T.pack viewBox <> "\"></svg>") == mkDimensions width height
  assert "XML declaration and comment precede the SVG root" $
    svgViewBoxDimensions "<?xml version=\"1.0\"?><!-- icon --><svg viewBox=\"0 0 3 4\"/>" == mkDimensions 3 4
  assert "nested SVG does not replace outer dimensions" $
    svgViewBoxDimensions "<svg viewBox=\"0 0 10 20\"><svg viewBox=\"0 0 1 1\"/></svg>" == mkDimensions 10 20
  assert "nested viewBox is not an outer viewport" $
    isNothing (svgViewBoxDimensions "<svg><svg viewBox=\"0 0 1 1\"/></svg>")
  assert "non-SVG document root is not an SVG viewport" $
    isNothing (svgViewBoxDimensions "<div><svg viewBox=\"0 0 1 1\"/></div>")
  forM_ ["width=\"100\" height=\"50\"", "width=\"1in\"", "height=\"50%\"",
         "width=\"0\" height=\"0\"", "style=\"width: 100px; height: 50px\""] $ \viewport ->
    assert ("explicit SVG viewport defers to identify: " ++ viewport) $
      isNothing (svgViewBoxDimensions ("<svg " <> T.pack viewport <> " viewBox=\"0 0 1 1\"/>"))
  let tooLarge = show (toInteger (maxBound :: Int) + 1)
  forM_ ["", "0 0 1", "0 0 1 2 3", "0 0 0 1", "0 0 1 0", "0 0 -1 2",
         ". 0 1 2", "0 .e1 1 2",
         "0 0 NaN 1", "0 0 1 Infinity", "0 0 2px 1", "0 0 1e1025 2e1025",
         "0 0 " ++ tooLarge ++ " 1", "0 0 1e-30 1.1"] $ \viewBox ->
    assert ("invalid or unrepresentable SVG viewBox is rejected: " ++ viewBox) $
      isNothing (svgViewBoxDimensions ("<svg viewBox=\"" <> T.pack viewBox <> "\"/>"))

heightWidth :: T.Text -> IO (Int,Int)
heightWidth path = (\dims -> (pixelHeight dims, pixelWidth dims)) <$> imageMagickDimensionsInt (imageFile path)

imageFile :: T.Text -> RepoFile
imageFile path = fromMaybe (error ("not a file: " ++ show path)) (siteImageFile path)

ioSVGDimensions :: IO ()
ioSVGDimensions = do
  -- The fake identify rejects yud.svg, so these calls prove that SVG coordinate
  -- dimensions bypass raster probing instead of depending on its 0x0/1x1 result.
  dimensions <- heightWidth "/doc/yud.svg"
  assert "real fractional SVG gets positive proportional dimensions" $
    dimensions == (26755,16976)
  html <- addImgDimensions "<figure><img src=\"/doc/yud.svg\"></figure>"
  forceShown html
  assert "SVG HTML preserves exact non-square viewBox ratio" $
    "data-aspect-ratio=\"16976 / 26755\"" `T.isInfixOf` html
  link <- imageLinkHeightWidthSet $ Link ("",[],[]) [Str "yud"] ("/doc/yud.svg","")
  forceShown link
  case link of
    Link (_,_,attributes) _ _ -> do
      assert "SVG popup link preserves exact viewBox ratio" $
        lookup "data-aspect-ratio" attributes == Just "16976 / 26755"
      assert "SVG popup link uses positive proxy dimensions" $
        lookup "image-width" attributes == Just "16976" && lookup "image-height" attributes == Just "26755"
    _ -> error "imageLinkHeightWidthSet changed the SVG inline type"
  -- A fragment or query is not part of the filename: the file is found, & recognized as an SVG (no `decoding`), with the `src` left as written.
  plain <- addImgDimensions "<img src=\"/doc/explicit.svg\">"
  forM_ ["#view", "?v=1", "?v=1#view"] $ \suffix -> do
    suffixed <- addImgDimensions ("<img src=\"/doc/explicit.svg" <> suffix <> "\">")
    forceShown suffixed
    assert ("SVG with " ++ T.unpack suffix ++ " is sized as the bare SVG is: " ++ T.unpack suffixed) $
      suffixed == T.replace "/doc/explicit.svg" ("/doc/explicit.svg" <> suffix) plain && not ("decoding" `T.isInfixOf` suffixed)
  explicit <- heightWidth "/doc/explicit.svg"
  assert "explicit SVG viewport dimensions take precedence over square viewBox" $
    explicit == (50,100)
  explicitHTML <- addImgDimensions "<img src=\"/doc/explicit.svg\">"
  forceShown explicitHTML
  assert "explicit SVG viewport ratio survives HTML rendering" $
    "data-aspect-ratio=\"2 / 1\"" `T.isInfixOf` explicitHTML

ioDimensions :: IO ()
ioDimensions = do
  forM_ ["/doc/normal.png", "/doc/normal.png#fig", "/doc/n%6Frmal.png?v=1"] $ \path -> do
    dimensions <- heightWidth path
    assert ("height/width order and path resolution: " ++ show path) $ dimensions == (200,2800)
    typed <- imageMagickDimensionsInt (imageFile path)
    assert ("typed positive dimensions: " ++ show path) $ pixelWidth typed == 2800 && pixelHeight typed == 200
  portrait <- imageMagickDimensionsInt (imageFile "/doc/tall.png")
  let attrs = sizeAspectRatioKV portrait
  assert "portrait orientation survives extraction and rendering" $
    pixelWidth portrait == 1 && pixelHeight portrait == 3000 &&
    lookup "width" attrs == Just "1" && lookup "height" attrs == Just "3000" &&
    lookup "data-aspect-ratio" attrs == Just "1 / 3000"
  frames <- heightWidth "/doc/animated.gif"
  assert "animated images use the first frame" $ frames == (10,20)
  poster <- heightWidth "/doc/movie.mp4"
  assert "video dimensions come from its poster" $ poster == (90,160)

  forM_ [("wide.png","2800 / 1"),("wider.png","3000 / 1")] $ \(name,ratio) -> do
    let path = "/doc/" <> name
    tag <- staticImg $ TagOpen "img" [("src",path)]
    forceShown tag
    case tag of
      TagOpen "img" attributes -> do
        assert "static image has a positive one-pixel display height" $ lookup "height" attributes == Just "1"
        assert "static image preserves its source ratio" $ lookup "data-aspect-ratio" attributes == Just ratio
      _ -> error "staticImg changed the tag type"
    html <- addImgDimensions $ "<figure><img src=\"" <> path <> "\"></figure>"
    forceShown html
    assert "serialized strip keeps its source ratio" $ ("data-aspect-ratio=\"" <> ratio <> "\"") `T.isInfixOf` html
    link <- imageLinkHeightWidthSet $ Link ("",[],[]) [Str "image"] (path,"")
    forceShown link
    case link of
      Link (_,_,attributes) _ _ -> do
        assert "popup link preserves its source ratio" $ lookup "data-aspect-ratio" attributes == Just ratio
        assert "popup link keeps its intrinsic height" $ lookup "image-height" attributes == Just "1"
      _ -> error "imageLinkHeightWidthSet changed the inline type"

  -- A network-path reference is another host, not a file: '//HOST/doc/normal.png' must not be probed as the local file '/HOST/doc/normal.png'
  -- (which exists here: the working directory is absolute, so '/' ++ it names another "host" whose path is a real file).
  here <- getCurrentDirectory
  let networkPath = Link ("",[],[]) [Str "image"] (T.pack ("/" ++ here ++ "/doc/normal.png"), "")
  unchanged <- imageLinkHeightWidthSet networkPath
  assert "a network-path image link is not measured as a local file" $ unchanged == networkPath
  anchorOnly <- imageLinkHeightWidthSet (Link ("",[],[]) [Str "self"] ("#figure.png", ""))
  assert "an anchor-only link is skipped" $ anchorOnly == Link ("",[],[]) [Str "self"] ("#figure.png", "")

  forM_ [("zero.png",["0","1200"]),
         ("negative.png",["-7"]),
         ("empty.png",["empty diagnostic"]),
         ("malformed.png",["not-a-number","malformed diagnostic"]),
         ("overflow.png",["999999999999999999999999999999"]),
         ("identify-fail.png",["7","failed stdout","failed stderr"])] $ \(name,details) -> do
    expectFailure ("invalid identify output: " ++ name) (("doc/" ++ name):details) $
      heightWidth ("/doc/" <> T.pack name)
  expectFailure "missing local image" ["doc/missing.png"] $
    heightWidth "/doc/missing.png"
  expectFailure "missing video poster" ["doc/no-poster.mp4","doc/no-poster.mp4-poster.jpg"] $
    heightWidth "/doc/no-poster.mp4"
  expectFailure "missing video poster in a popup link" ["no-poster.mp4","no-poster.mp4-poster.jpg"] $
    imageLinkHeightWidthSet $ Link ("",[],[]) [Str "video"] ("/doc/no-poster.mp4","")
  expectFailure "invalid dimensions through the HTML image path" ["zero.png","0","1200"] $
    addImgDimensions "<img src=\"/doc/zero.png\">"
  expectFailure "invalid dimensions through the popup link path" ["zero.png","0","1200"] $
    imageLinkHeightWidthSet $ Link ("",[],[]) [Str "image"] ("/doc/zero.png","")

fakeIdentify :: String
fakeIdentify = unlines
  [ "#!/usr/bin/env bash"
  , "set -e"
  , "case \"${!#}\" in"
  , "  */wide.png) printf '1 2800\\n' ;;"
  , "  */wider.png) printf '1 3000\\n' ;;"
  , "  */normal.png) printf '200 2800\\n' ;;"
  , "  */tall.png) printf '3000 1\\n' ;;"
  , "  */animated.gif) printf '10 20\\n5 7\\n' ;;"
  , "  */movie.mp4-poster.jpg) printf '90 160\\n' ;;"
  , "  */explicit.svg) printf '50 100\\n' ;;"
  , "  */zero.png) printf '0 1200\\n' ;;"
  , "  */negative.png) printf '1 -7\\n' ;;"
  , "  */empty.png) printf 'empty diagnostic\\n' >&2 ;;"
  , "  */malformed.png) printf 'not-a-number 1200\\n'; printf 'malformed diagnostic\\n' >&2 ;;"
  , "  */overflow.png) printf '999999999999999999999999999999 1200\\n' ;;"
  , "  */identify-fail.png) printf 'failed stdout\\n'; printf 'failed stderr\\n' >&2; exit 7 ;;"
  , "  *) printf 'unexpected identify path: %s\\n' \"${!#}\" >&2; exit 9 ;;"
  , "esac"
  ]
