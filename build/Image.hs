{-# LANGUAGE OverloadedStrings #-}
-- Optimize or stylize images
-- TODO: warn on image filenames with whitespace in them!
module Image where

import Control.Monad (void, when, unless, guard)
import Data.ByteString.Lazy.Char8 as B8 (unpack)
import Data.Char (isDigit, toLower)
import Data.List (isPrefixOf, isSuffixOf, nubBy, sort)
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import qualified Data.Map as M
import Data.Ratio as R (denominator, numerator, (%))
import Data.Time.Clock (diffUTCTime, getCurrentTime, nominalDay)
import Network.HTTP (urlDecode)
import Numeric (readFloat)
import System.Directory (doesFileExist, getModificationTime, removeFile)
import System.Exit (ExitCode(ExitFailure))
import System.FilePath (takeExtension)
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (emptySystemTempFile)
import System.Posix.Temp (mkstemp)
import Text.HTML.TagSoup (renderTagsOptions, parseTags, renderOptions, optMinimize, optRawTag, Tag(TagOpen))
import Text.Read (readMaybe)
import qualified Data.Text as T (all, any, break, cons, drop, dropEnd, isInfixOf, isPrefixOf, isSuffixOf, map, null, pack, stripPrefix, takeEnd, takeWhile, toLower, unpack, unwords, words, Text, replace)
import qualified Data.Text.IO as TIO (putStrLn)

import Data.FileStore.Utils (runShellCommand)

import Text.Pandoc (Inline(Image, Link))

import LinkMetadataTypes (Metadata)
import Data.String (IsString)
import Utils (addClass, printRed, anySuffix, anySuffixT, replace, trim, isHTMLVoidTag, tshow)

-- does the filename claim to be an image-type we support? (ignores hash-anchors, so `/doc/rl/2024-foo.jpg#deepmind` → True)
-- excludes ".psd"
isImageFilename :: FilePath -> Bool
isImageFilename "" = error "Image.isImageFilename: passed empty string as filepath!"
isImageFilename i  = not ("http" `isPrefixOf` i) && -- we need to avoid doppelganger URLs like Wikimedia Commons where a '.jpg' or '.png' suffix is the HTML page *for* a file, but we also don't want to do IO to check arbitrary paths like 'doc/foo.jpg' for validity, so we just ignore anything starting with 'http' as that would have to be a hotlink and we avoid those to begin with
                     anySuffix (takeWhile (/='#') i) imageExtensions

-- (1 list each for the `FilePath` & `Text` tests)
imageExtensions, videoExtensions :: IsString a => [a]
imageExtensions = [".bmp", ".gif", ".ico", ".jpg", ".png", ".svg", ".xcf"]
videoExtensions = [".mp4", ".webm", ".avi"] -- we support only 2 types of video on Gwern.net at present

-- Resolve a raw thumbnail URL's filename without changing its metadata key or
-- rendered URL. Strip the fragment before decoding: %23 can be a literal file
-- character. Call only at URL-to-file boundaries, never on a decoded filename.
-- Site-origin/leading-slash handling remains with the caller.
thumbnailFilePath :: FilePath -> FilePath
thumbnailFilePath = urlDecode . takeWhile (/='#')

-- The same 2 tests on a link (`Text`), for callers which hold a URL & not a file name:
isImagePath, isVideoPath :: T.Text -> Bool
isImagePath "" = error "Image.isImagePath: passed empty string as path!"
isImagePath i  = not ("http" `T.isPrefixOf` i) && anySuffixT (T.takeWhile (/='#') i) imageExtensions
isVideoPath "" = error "Image.isVideoPath: passed empty string as path!"
isVideoPath i  = not ("http" `T.isPrefixOf` i) && anySuffixT (T.takeWhile (/='#') i) videoExtensions

isVideoFilename :: FilePath -> Bool
isVideoFilename "" = error "Image.isVideoFilename: passed empty string as filepath!"
isVideoFilename i  = not ("http" `isPrefixOf` i) && anySuffix (takeWhile (/='#') i) videoExtensions

-------------------------------------------
-- Dark-mode

-- Persisted GTX judgments bypass both the old build-time color heuristic and the
-- browser API. Explicit per-use classes win: an image can be deliberately shown
-- differently in different contexts. Unknown images retain the existing runtime
-- behavior; this pass never calls a classifier or downloads a file.
applyImageInversion :: Metadata -> Inline -> Inline
applyImageInversion md (Image (htmlid, classes, kvs) xs target@(p,_)) =
  Image (htmlid, imageInversionClasses md p classes, kvs) xs target
applyImageInversion md x@(Link (htmlid, classes, kvs) xs target@(p,_))
  | isImageInversionURL p =
      Link (htmlid, imageInversionClasses md p classes, kvs) xs target
  | otherwise = x
applyImageInversion _ x = x

-- (URLs are classified, & looked up in the metadata, as the `Text` they arrive & are keyed as: this runs on every link of every page & annotation.)
imageInversionClasses :: Metadata -> T.Text -> [T.Text] -> [T.Text]
imageInversionClasses md path = imageInversionClassesForPaths md [path]

imageInversionClassesForPaths :: Metadata -> [T.Text] -> [T.Text] -> [T.Text]
imageInversionClassesForPaths md paths classes
  | any (`elem` classes) ["invert", "invert-not"] = withoutAutomatic
  | otherwise = case listToMaybe $ mapMaybe (invertGlobalOverride md) paths of
      Nothing -> classes
      Just invert -> (if invert then "invert" else "invert-not") : withoutAutomatic
  where
    withoutAutomatic = filter (`notElem` ["invert-auto", "invert-not-auto"]) classes

-- Image links become <img> elements in popups; their classes are inherited by
-- Content.contentTypes.localImage. Keep this test independent of local-file IO.
-- (Only the last 5 characters before any query/fragment can matter: the longest extension is 5 long.)
isImageInversionURL :: T.Text -> Bool
isImageInversionURL path = let ending = T.map toLower $ T.takeEnd 5 $ T.takeWhile (\c -> c /= '?' && c /= '#') path
                           in any (`T.isSuffixOf` ending) [".avif", ".bmp", ".gif", ".ico", ".jpeg", ".jpg", ".png", ".svg", ".webp", ".xcf"]

-- Prefer an exact metadata key (including a deliberately specific fragment),
-- then the canonical image URL. Local query strings and fragments identify the
-- same file; external query strings can select different image content.
invertGlobalOverride :: Metadata -> T.Text -> Maybe Bool
invertGlobalOverride md path = lookupKeys $ imageInversionPaths path
  where
    lookupKeys [] = Nothing
    lookupKeys (key:keys) = case M.lookup key md of
      Nothing -> lookupKeys keys
      Just (_,_,_,_,kvs,_,_) -> case lookup "invert" kvs of
        Nothing -> lookupKeys keys
        Just value -> case T.map toLower value of
          "true" -> Just True
          "false" -> Just False
          _ -> error $ "Image.invertGlobalOverride: expected invert=True/False for " ++ show key ++ "; got " ++ show value

canonicalImagePath :: T.Text -> T.Text
canonicalImagePath path =
  let withoutOrigin
        | Just rest <- T.stripPrefix "https://gwern.net/" path = T.cons '/' rest
        | Just rest <- T.stripPrefix "http://gwern.net/" path  = T.cons '/' rest
        | Just rest <- T.stripPrefix "//gwern.net/" path       = T.cons '/' rest
        | "./" `T.isPrefixOf` path = T.drop 1 path
        | "doc/" `T.isPrefixOf` path || "static/" `T.isPrefixOf` path || "metadata/" `T.isPrefixOf` path = T.cons '/' path
        | otherwise = path
  in if "/" `T.isPrefixOf` withoutOrigin && not ("//" `T.isPrefixOf` withoutOrigin)
     then T.takeWhile (\c -> c /= '?' && c /= '#') withoutOrigin
     else T.takeWhile (/='#') withoutOrigin

-- Preserve the exact/encoded key first, then try a decoded local path. Never
-- decode an external URL: reserved characters and query parameters can change
-- the fetched image. Gwern thumbnails encode the original pathname twice;
-- keep both that pathname and its once-decoded filename as fallback keys.
imageInversionPaths :: T.Text -> [T.Text]
imageInversionPaths path = nubOrd $ [path, canonical] ++ decoded ++ thumbnail
  where
    canonical = canonicalImagePath path
    local = "/" `T.isPrefixOf` canonical && not ("//" `T.isPrefixOf` canonical)
    decoded = [percentDecode canonical | local]
    thumbnail = case T.stripPrefix "/metadata/thumbnail/" canonical of
      Just rest ->
          let (size, encoded) = T.break (=='/') rest
              digits = T.dropEnd 2 size
              original = percentDecode $ percentDecode $ T.drop 1 encoded
          in if "px" `T.isSuffixOf` size && not (T.null digits) && T.all isDigit digits &&
                "/" `T.isPrefixOf` original && not ("//" `T.isPrefixOf` original)
             then [original, percentDecode original]
             else []
      Nothing -> []

-- `Network.HTTP.urlDecode` (a `String` function), entered only by the few names which it would change: those with an escape,
-- or with a raw non-ASCII character (which it treats as a byte, & so replaces: kept for an identical list of candidate keys).
percentDecode :: T.Text -> T.Text
percentDecode t = if T.any (\c -> c == '%' || c > '\x7f') t then T.pack (urlDecode (T.unpack t)) else t -- OK: library adapter

-- Apply the same rules after HTML rendering, including raw HTML in annotations
-- and images introduced by the page template. Preserve raw script/style text and
-- HTML void tags, just as addImgDimensions does.
applyImageInversionHTML :: Metadata -> T.Text -> T.Text
applyImageInversionHTML md html =
  let tags = parseTags html
      updated = map applyTag tags
  in if tags == updated then html else
     renderTagsOptions renderOptions{
       optMinimize = isHTMLVoidTag,
       optRawTag = (`elem` ["script", "style"]) . T.toLower} updated
  where
    applyTag :: Tag T.Text -> Tag T.Text
    applyTag tag@(TagOpen name attributes)
      | T.toLower name == "img" = applyPath tag name attributes "src" False
      | T.toLower name == "a" = applyPath tag name attributes "href" True
      | otherwise = tag
    applyTag tag = tag
    applyPath tag name attributes attribute imageLink =
      case lookupAttribute attribute attributes of
        Nothing -> tag
        Just path
          | imageLink && not (isImageInversionURL path) -> tag
          | otherwise ->
              let oldClasses = maybe [] T.words $ lookupAttribute "class" attributes
                  paths = path : (if imageLink then [] else maybeToList $ lookupAttribute "data-src-size-full" attributes)
                  newClasses = imageInversionClassesForPaths md paths oldClasses
              in if oldClasses == newClasses then tag
                 else TagOpen name $ replaceClasses (T.unwords newClasses) attributes
    lookupAttribute :: T.Text -> [(T.Text,T.Text)] -> Maybe T.Text
    lookupAttribute attribute = lookup attribute . map (\(name,value) -> (T.toLower name, value))
    replaceClasses value [] = [("class", value)]
    replaceClasses value ((name,value'):attributes)
      | T.toLower name == "class" = (name,value) : filter ((/= "class") . T.toLower . fst) attributes
      | otherwise = (name,value') : replaceClasses value attributes

-- Legacy heuristic entry point, retained for callers outside the current build.
-- The normal build uses applyImageInversion and leaves unknowns to the browser.
invertImageInline :: Metadata -> Inline -> IO Inline
invertImageInline _ x@(Image _ _ ("",_)) = error $ "Image.invertImageInline called with a malformed image with no filename; this should never happen. Argument: " ++ show x
invertImageInline md x@(Image (_, classes, _) _ (path,_))
  | any (`elem` classes) ["invert", "invert-not"] || isJust (invertGlobalOverride md path) =
      return $ applyImageInversion md x
  | otherwise = do
      (invert,_,_) <- invertFile path
      return $ if invert then addClass "invert-auto" $ addLazyLoadingImage x else x
invertImageInline md x@(Link (_, classes, _) _ (path,_))
  | not (isImageInversionURL path) = return x
  | any (`elem` classes) ["invert", "invert-not"] || isJust (invertGlobalOverride md path) =
      return $ applyImageInversion md x
  | otherwise = do
      (invert,_,_) <- invertFile path
      return $ if invert then addClass "invert-auto" x else x
invertImageInline _ x = return x

invertFile :: T.Text -> IO (Bool, String, String)
invertFile "" = error "Image.invertFile called with empty filename; that should never happen."
invertFile p = do let p' = T.unpack p
                  let p'' = if head p' == '/' then tail p' else p'
                  when (p'' == "") $ error $ "Image.invertFile: file argument became empty string, rendering it invalid; input was: " ++ show p
                  invertImage p''

invertImage :: FilePath -> IO (Bool, String, String) -- invert / height / width
invertImage f | "" == f = error "Image.invertImage: argument was empty! This should never happen,"
              | "https://gwern.net/" `isPrefixOf` f = invertImageLocal $ replace "https://gwern.net/" "" f
              | "http" `isPrefixOf` f =
                -- TODO: after localizing all legacy hotlinked images, remove the download code & replace with a fatal error.
                do (_,_,mimetype) <- runShellCommand "./" Nothing "curl" ["--silent", "--user-agent", "gwern+imagescraping@gwern.net", f, "--write-out", "'%{content_type}'"]
                   if not ("image/" `isPrefixOf` unpack mimetype) then return (False, "320", "320") else
                     do (temp,_) <- mkstemp "/tmp/image-invert"
                        -- NOTE: while wget preserves it, curl erases the original modification time reported by server in favor of local file creation; this is useful for `invertImagePreview` --- we want to check downloaded images manually before their annotation gets stored permanently.
                        (status,_,_) <- runShellCommand "./" Nothing "curl" ["--location", "--silent", "--user-agent", "gwern+imagescraping@gwern.net", f, "--output", temp]
                        case status of
                          ExitFailure _ -> do printRed ("Download failed (unable to check image invertibility): " <> T.pack f) -- OK: a file name, for the message
                                              removeFile temp
                                              return (False, "320", "320") -- NOTE: most WP thumbnails are 320/320px squares, so to be safe we'll use that as a default value
                          _ -> do c <- imageMagickColor f temp
                                  (h,w) <- imageMagickDimensions temp
                                  let invertp = c < invertThreshold
                                  when invertp $ invertImagePreview temp
                                  removeFile temp
                                  return (invertp, h, w)
              | otherwise = invertImageLocal f

-- unfortunately, this heuristic often fails, eg. all of </doc/ai/nn/diffusion/midjourney/black-sun/*.jpg>
invertImageLocal :: FilePath -> IO (Bool, String, String)
invertImageLocal "" = error "Image.invertImageLocal called with an empty filename, that should never happen!"
invertImageLocal f = do let f' = takeWhile (/='#') f
                        if not (anySuffix f' [".png", ".jpg", ".webp"]) then return (False, "0", "0")  else
                         do does <- doesFileExist f'
                            if not does then printRed ("invertImageLocal: " <> T.pack f <> " " <> T.pack f' <> " does not exist") >> return (False, "0", "0") else -- OK: a file name, for the message
                              do c <- imageMagickColor f' f'
                                 (h,w) <- imageMagickDimensions f'
                                 let invertp = c <= invertThreshold
                                 return (invertp, h, w)
invertThreshold :: Float
invertThreshold = 0.09

-- Manually check the inverted version of new images which trigger the inversion heuristic. I don't
-- want to store a database of image inversion status, so I'll use the cheaper heuristic of just
-- opening up every image modified <1 day ago (which should catch all of the WP thumbnails + any
-- images added).
invertImagePreview :: FilePath -> IO ()
invertImagePreview f = do utcFile <- getModificationTime f
                          utcNow  <- getCurrentTime
                          let age  = utcNow `diffUTCTime` utcFile
                          when (age < nominalDay) $ do
                            f' <- emptySystemTempFile "inverted"
                            void $ runShellCommand "./" Nothing "convert" ["-negate", f, f']
                            void $ runShellCommand "./" Nothing "x-www-browser" [f']

imageMagickColor :: FilePath -> FilePath -> IO Float
imageMagickColor f f' = do let temp = if null f' then f else f'
                           (status,_,bs) <- runShellCommand "./" Nothing "convert" [temp, "-colorspace", "HSL", "-channel", "g", "-separate", "+channel", "-format", "%[fx:mean]", "info:"]
                           case status of
                             ExitFailure err ->  printRed ("imageMagickColor: " <> T.pack f <> " : ImageMagick color read error: " <> tshow err <> " " <> T.pack temp) >> return 1.0 -- OK: a file name, for the message
                             _ -> do let color = readMaybe (take 4 $ unpack bs) :: Maybe Float -- WARNING: for GIFs, ImageMagick returns the mean for each frame; 'take 4' should give us the first frame, more or less
                                     case color of
                                       Nothing -> printRed ("imageMagickColor: " <> T.pack f <> " : ImageMagick parsing error: " <> tshow (unpack bs) <> " " <> T.pack temp) >> return 1.0 -- OK: a file name, for the message
                                       Just c -> return c

outlineImage :: FilePath -> IO Bool
outlineImage "" = error "Image.outlineImage called with an empty filename, that should never happen!"
outlineImage f  = do let f' = (if head f /= '/' then id else tail) $ takeWhile (/='#') f
                     unless (isImageFilename f) $ error $ "Image.outlineImage called on a non-image filename? " ++ f
                     does <- doesFileExist f'
                     unless does $ error $ "Image.outlineImage called on a file which doesn't exist? File was: " ++ f ++ "; converted to: " ++ f'
                     x@(status,_,bs) <- runShellCommand "./" Nothing "php" ["static/build/should_image_have_outline.php", f']
                     case status of
                              ExitFailure _ ->  error $ "Image.outlineImage PHP command returned failure!" ++ show x ++ "; " ++ f
                              _ -> do
                                let outline = take 1 $ T.unpack $ trim $ T.pack $ unpack bs
                                when (outline == "") $ error $ "Image.outlineImage called on a file but 'should_image_have_outline.php' returned nothing? File was: " ++ f ++ "; converted to: " ++ f'
                                return $ outline == "1"

-- | Use FileStore utility to run imageMagick's 'identify', & extract the height/width dimensions
-- Note that for animated GIFs, 'identify' returns width/height for each frame of the GIF, which in
-- most cases will all be the same, so we take the first line of whatever dimensions 'identify' returns.
--
-- SVG viewBox coordinates are arbitrary user units, not raster pixels. Read a
-- viewBox-only SVG directly: identify can round valid subunit extents to 0x0
-- (or 1x1), losing the aspect ratio. Explicit viewport sizes still use identify.
imageMagickDimensions :: FilePath -> IO (String,String)
imageMagickDimensions f = do
  (height,width) <- imageMagickDimensionsInt f
  return (show height, show width)

-- Validate dimensions in IO, before a lazy HTML/Pandoc value can hide the source
-- of a parsing or ratio error. Keep the string wrapper for existing callers.
imageMagickDimensionsInt :: FilePath -> IO (Int,Int)
imageMagickDimensionsInt f =
  let f'
        | "/" `isPrefixOf` f && not ("/tmp" `isPrefixOf` f) = tail f
        | "https://gwern.net/" `isPrefixOf` f = drop (length ("https://gwern.net/" :: String)) f
        | otherwise = f
      f'' = if isVideoFilename f' then f' ++ "-poster.jpg" else f'
      context = "Image.imageMagickDimensions: image " ++ show f ++ "; resolved path " ++ show f''
      failDimensions reason = ioError $ userError $ context ++ "; " ++ reason
  in do
    exists <- doesFileExist f''
    unless exists $ failDimensions "file does not exist"
    svg <- if map toLower (takeExtension f'') == ".svg"
           then svgViewBoxDimensions <$> readFile f'' else return Nothing
    case svg of
      Just dimensions -> return dimensions
      Nothing -> do
        (status,err,bs) <- runShellCommand "./" Nothing "identify" ["-ping", "-format", "%h %w\n", f'']
        let raw = B8.unpack bs
            details = "; stdout=" ++ show raw ++ "; stderr=" ++ show (B8.unpack err)
        case status of
          ExitFailure exit -> failDimensions $ "identify exited " ++ show exit ++ details
          _ -> case mapM readMaybe (words $ takeWhile (/='\n') raw) :: Maybe [Integer] of
            Just [height,width] | all (\n -> n > 0 && n <= toInteger (maxBound :: Int)) [height,width] -> do
              when (width >= 2800 * height) $
                hPutStrLn stderr $ context ++ "; dimensions " ++ show width ++ "x" ++ show height ++
                  "; resizing to 1400px would round height to zero; keeping at least one display pixel"
              return (fromInteger height,fromInteger width)
            _ -> failDimensions $ "expected two positive Int-sized dimensions (height width)" ++ details

-- Return (height,width), preserving ordinary integral viewBoxes. Fractional
-- viewBoxes get exact proportional integers for the existing sizing API and
-- frontend's integer data-aspect-ratio syntax, not invented raster dimensions.
-- For example, yud.svg's 0.16976x0.26755 becomes 16976x26755.
-- Do not replace an explicit viewport (which may letterbox the viewBox), or
-- attempt to resolve CSS sizes here. Those cases retain the identify path.
svgViewBoxDimensions :: String -> Maybe (Int,Int)
svgViewBoxDimensions source = do
  (name,attributes) <- listToMaybe [(n,as) | TagOpen n as <- parseTags source,
                                           not (any (`isPrefixOf` n) ["?","!"])]
  guard $ name == "svg" && all (\key -> isNothing $ lookup key attributes) ["width","height","style"]
  box <- lookup "viewBox" attributes
  [_,_,width,height] <- mapM svgNumber $ words $ map (\c -> if c == ',' then ' ' else c) box
  guard $ width > 0 && height > 0
  let integral = R.denominator width == 1 && R.denominator height == 1
      ratio = width / height
      w = if integral then R.numerator width else R.numerator ratio
      h = if integral then R.numerator height else R.denominator ratio
  guard $ all (<= toInteger (maxBound :: Int)) [h,w]
  return (fromInteger h,fromInteger w)

-- SVG numbers allow .5, 1., leading signs and scientific notation. Parse as
-- Rational directly, avoiding binary floating-point rounding. Bound numeric
-- input before exponentiation; absurd exponents fall back to identify.
svgNumber :: String -> Maybe Rational
svgNumber token = do
  guard $ length token <= 256
  let (sign,unsigned) = case token of
        '-':rest -> (-1,rest)
        '+':rest -> (1,rest)
        _ -> (1,token)
      (mantissa,exponentPart) = break (`elem` ("eE" :: String)) unsigned
      leading = if "." `isPrefixOf` mantissa then '0':mantissa else mantissa
      normalized = if "." `isSuffixOf` leading then leading ++ "0" else leading
  guard $ any isDigit mantissa
  case exponentPart of
    [] -> return ()
    _:exponentText -> do
      exponentValue <- readMaybe $ case exponentText of '+':rest -> rest; _ -> exponentText
      guard $ abs (exponentValue :: Integer) <= 1024
  case readFloat (normalized ++ exponentPart) of
    [(value,"")] -> return $ sign * value
    _ -> Nothing

-- FASTER HTML RENDERING BY STATICLY SPECIFYING ALL IMAGE DIMENSIONS
-- read HTML string with TagSoup, process `<img>` tags to read the file's dimensions, and hardwire them;
-- this optimizes HTML rendering since browsers know before downloading the image how to layout the page.

-- Async decoding: when an image *does* load, can it be decoded to pixels in parallel with the text? For us, yes. Docs: <https://html.spec.whatwg.org/multipage/images.html#decoding-images> <https://developer.mozilla.org/en-US/docs/Web/API/HTMLImageElement/decoding>.
-- ~~For convenience, this will also run `addVideoPoster` on the HTML stream as well, to do the equivalent thing for `<video>` files (ie. generate a 'poster' image thumbnail, adding it to the video tags, and including the poster's image dimensions inasmuch as it is not inside a `<img>` & so is not covered by the `<img>`-processing code).~~~
--
-- Pandoc feature request to push the lazy loading upstream: <https://github.com/jgm/pandoc/issues/6197>
addImgDimensions :: T.Text -> IO T.Text
addImgDimensions html =
  if not ("<img " `T.isInfixOf` html) then return html
  else do let stream  = parseTags html
          dimensionized <- mapM staticImg stream
          -- TagSoup expands self-closing tags into open/close pairs, but its default
          -- renderer minimizes only <br>. HTML void elements must not gain end tags
          -- (eg. Pandoc's <col ... /> must not become <col ...></col>).
          let stream' = renderTagsOptions renderOptions{ optMinimize = isHTMLVoidTag,
                                                        optRawTag = (`elem` ["script", "style"]) . T.toLower}
                        dimensionized
          return stream'

{- example illustration:
 TagOpen "img" [("src","/doc/traffic/2012-01-02-2012-07-02-gwern-gwern-traffic-history.png")
                ("alt","Plot of page-hits (y-axis) versus date (x-axis)")],
 TagOpen "figcaption" [],TagText "Plot of page-hits (y-axis) versus date (x-axis)",
 TagClose "figcaption",TagText "\n",TagClose "figure" -}
staticImg :: Tag T.Text -> IO (Tag T.Text)
staticImg x@(TagOpen "img" xs) = do
  let h = lookup "height" xs
  let w = lookup "width" xs
  let lazy = lookup "loading" xs
  let loading = if isJust lazy then [] else [("loading","lazy")] -- don't override a loading="eager"
  let src = lookup "src" xs
  case src of
    Nothing -> error $ "Image.staticImg: no 'src' set on '<img>' tag? This should never happen. Original: " ++ show x
    Just p ->
     if (isNothing h || isNothing w || isNothing lazy) &&
       not ("//" `T.isPrefixOf` p || "http" `T.isPrefixOf` p) &&
       ("/" `T.isPrefixOf` p && not ("data:image/" `T.isPrefixOf` p)) then
         do
           -- the file is the URL without its fragment or query (cut before decoding: an encoded '%23' is part of the filename)
           let p' = urlDecode $ T.unpack $ T.takeWhile (\c -> c /= '#' && c /= '?') $ T.drop 1 p -- OK: URL → file on disk
           exists <- doesFileExist p'
           if not exists then printRed "staticImg: File does not exist: " >> TIO.putStrLn p >> return x else
            do (height,width) <- imageMagickDimensionsInt p'
               -- body max-width is 1600 px, sidebar is 150px, so any image wider than ~1400px
               -- will wind up being reflowed by the 'img { max-width: 100%; }' responsive-image CSS declaration;
               -- let's avoid that specific case by lying about its width, although this doesn't fix all the reflowing.
               let dims = sizeAspectRatioKV width height
               if map toLower (takeExtension p') == ".svg" then -- the file's extension (as `imageMagickDimensionsInt` tests it), not the URL's: '/doc/plot.svg#view' is an SVG
                 return $ TagOpen "img" $ uniq $ loading ++ dims ++ xs
               else
                 -- lazy load & async render all raster images
                 return $ TagOpen "img" $ uniq $ loading ++ [("decoding", "async")] ++ dims ++ xs
    else return x
  where uniq = nubBy (\a b -> fst a == fst b) . sort
staticImg x = return x

-- return image dimensions packed into data-aspect-ratio/height/width key-value dictionary suitable for a <a> or <img>:
sizeAspectRatioKV :: Int -> Int -> [(T.Text,T.Text)]
sizeAspectRatioKV width height
  | width <= 0 || height <= 0 = error $ "Image.sizeAspectRatioKV: expected positive dimensions; got " ++ show (width,height)
  | otherwise =
      let imageWidth = width `min` 1400
          -- A valid 2800x1 strip rounds to zero pixels. Clamp the displayed
          -- height, but retain the source ratio instead of the rounded ratio.
          -- Integer arithmetic also avoids Float precision loss and overflow.
          imageHeight :: Int
          imageHeight = max 1 $ round $ (toInteger height * toInteger imageWidth) % toInteger width
          imageRatioReduced = toInteger width % toInteger height
      in [("data-aspect-ratio", tshow (R.numerator imageRatioReduced) <> " / " <> tshow (R.denominator imageRatioReduced)),
          ("height", tshow imageHeight),
          ("width", tshow imageWidth)]

-- For Links to images rather than regular Images, which are not displayed (but left for the user to hover over or click-through), we still get their height/width but inline it as data-* attributes for popups.js to avoid having to reflow as the page loads. (A minor point, to be sure, but it's nicer when everything is laid out correctly from the start & doesn't reflow.)
imageLinkHeightWidthSet :: Inline -> IO Inline
imageLinkHeightWidthSet x@(Link _ _ ("",_)) = error $ "Image.imageLinkHeightWidthSet: passed an Inline path with no URL set? Input was: " ++ show x
imageLinkHeightWidthSet x@(Link (htmlid, classes, kvs) xs (p,t)) =
  let dimensionp = lookup "image-height" kvs in
    if isJust dimensionp then return x else
     let target = T.takeWhile (/='#') $ T.replace "https://gwern.net/" "/" p
         p' = T.unpack target -- OK: from here on it is a file path (unpacked only for site-local targets)
     in
      if T.null target then return x -- if it was an empty string after the `takeWhile` but wasn't before, then `p` was an anchor self-link, presumably, and we skip it.
      else
        -- a site-relative URL, not merely a leading slash: '//example.org/a.png' is another host, not the file '/example.org/a.png'
        if "/" `T.isPrefixOf` target && not ("//" `T.isPrefixOf` target) && (isImageFilename p' || isVideoFilename p') then
        do exists <- doesFileExist $ tail p'
           if not exists then printRed "imageLinkHeightWidthSet: " >> putStr (show x) >> printRed " does not exist?" >> return x else
             do let p'' = if isVideoFilename p' then p' ++ "-poster.jpg" else p'
                (h,w) <- imageMagickDimensionsInt p''
                let aspectratio = take 1 $ sizeAspectRatioKV w h
                return (Link (htmlid, classes,
                              kvs++[("image-height",tshow h),
                                    ("image-width", tshow w)] ++ aspectratio)
                        xs (p,t))
        else return x
imageLinkHeightWidthSet x = return x

-- Further, specify 'async' decoding & 'lazy-loading' for all images: the lazy attribute was introduced by Chrome 76 ~August 2019, and adopted by Firefox 75 ~February 2020 (<https://bugzilla.mozilla.org/show_bug.cgi?id=1542784>), standardized as <https://html.spec.whatwg.org/multipage/urls-and-fetching.html#lazy-loading-attributes> with >63% global availability + backwards compatibility (<https://caniuse.com/#feat=loading-lazy-attr> <https://github.com/whatwg/html/pull/3752> <https://web.dev/native-lazy-loading/>).
-- Negation: `loading="eager"`
addLazyLoadingImage :: Inline -> Inline
addLazyLoadingImage i@(Image (c, t, pairs) inlines (target, title)) = let lazy = lookup "loading" pairs in
                                                                      if isJust lazy then i else Image (c, t, ("loading","lazy"):pairs) inlines (target, title)
addLazyLoadingImage x = x
