{-# LANGUAGE OverloadedStrings #-}
-- Scrape the embedded metadata of a locally-hosted audio or video file (MP4/WebM/MKV/AVI/MP3/…) into a partial annotation, as
-- `Annotation.PDF` does for PDFs.
--
-- Most third-party media arrives with no useful tags at all (only an `Encoder`), so this mostly pays off for files which were tagged
-- at download time (`yt-dlp --embed-metadata`) or afterwards with </static/build/media-metadata.py>, which writes each container
-- format's tags losslessly:
--
-- > media-metadata.py --title '…' --author 'Foo Bar, Baz Quux' --date 2026-12-11 foo.mp4
--
-- Only the title, author, & publication date are taken. Descriptions & source URLs are deliberately *not* used: uploader descriptions
-- are mostly promotional boilerplate & link-spam, and an empty abstract is better than a junk one.
--
-- 2 tools are queried because neither reads everything: `exiftool` reads XMP (the only place an MP4 can hold what the style guide
-- asks of a PDF, `XMP-dc:Date`) but not Matroska tags; `ffprobe` reads every container's native tags but not XMP.
module Annotation.Video (video, audio, media, mediaProbe, isMediaPath, mediaExtensions, videoMetadataParse, videoDateClean, videoTest) where

import Control.Monad (unless)
import Data.Char (isDigit)
import Data.Maybe (mapMaybe)
import Data.Aeson (eitherDecode, encode, Value(Array, Number, String))
import Data.Foldable (toList)
import Annotation.Probe (ProbeResult(..), ProbeError(Malformed), runProbe, asScraper, combine)
import qualified Data.Map.Strict as M (Map, empty, findWithDefault, fromList, lookup, mapKeys, union)
import qualified Data.Text as T (all, any, drop, intercalate, isPrefixOf, length, null, split, strip, tail, take, takeWhile, toLower, Text)

import LinkMetadataTypes (Metadata, MetadataItem, Path, Failure)
import Metadata.Author (cleanAuthors)
import Metadata.Date (isDate)
import Metadata.Format (cleanAbstractsHTML, cleanTitleHTML, trimTitle, filterMeta)
import Utils (errorT, tshow, outputText, printGreen, anySuffixT, trim)
import qualified Config.Misc as C (cd, tomorrowDayStringUnsafe)
import qualified Config.FileExtension as FE (mediaExtensions)
import Boundary (doesFileExistT)

-- The audio/video containers we can read tags from: `Config.FileExtension.mediaExtensions` (a superset of its
-- `videoExtensions`, which lists only the formats which can be *displayed*).
mediaExtensions :: [T.Text]
mediaExtensions = FE.mediaExtensions

isMediaPath :: Path -> Bool
isMediaPath p = "/" `T.isPrefixOf` p && anySuffixT (T.toLower $ T.takeWhile (/='#') p) mediaExtensions

video, audio, media :: Metadata -> Path -> IO (Either Failure (Path, MetadataItem))
video = media
audio = media
media md p = asScraper <$> mediaProbe md p

mediaProbe :: Metadata -> Path -> IO (ProbeResult (Path, MetadataItem))
mediaProbe _ "" = error "Fatal error: `Annotation.Video.media` called on empty string argument; this should never happen."
mediaProbe _ p = do
               C.cd
               let file = T.takeWhile (/='#') $ if "/" `T.isPrefixOf` p then T.tail p else p
               existsp <- doesFileExistT file
               unless existsp $ errorT $ "Media file doesn't exist? Tried to query " <> p
               -- `-json` yields `[{"SourceFile": …, "Title": …}]`, simply omitting absent tags. (RIFF/AVI text is UTF-8 as `ffmpeg` writes it, not exiftool's default of Latin-1.)
               -- NOTE: we do *not* ask for `CreateDate`/`ModifyDate`/`DateTimeOriginal`/`creation_time`: those record when the *file* was muxed, not when the work was published.
               exif <- runProbe "exiftool" (["-json", "-quiet", "-charset", "riff=utf8"] ++ map ("-" <>) exiftoolTags ++ ["--", file])
               -- `{"format": {"tags": {"title": …, "ARTIST": …}}}`
               ff <- runProbe "ffprobe" ["-v", "error", "-show_entries", "format_tags", "-of", "json", "--", file]
               let exifTags = case exif of
                     Found bytes -> case eitherDecode bytes :: Either String [M.Map T.Text Value] of
                       Right (tags:_) -> Found tags
                       _ -> ProbeFailed (Malformed "exiftool")
                     ProbeFailed e -> ProbeFailed e
                     NoMetadata -> NoMetadata
                   probeTags = case ff of
                     Found bytes -> case eitherDecode bytes :: Either String (M.Map T.Text (M.Map T.Text (M.Map T.Text Value))) of
                       Right j | Just format <- M.lookup "format" j -> Found (M.findWithDefault M.empty "tags" format)
                       _ -> ProbeFailed (Malformed "ffprobe")
                     ProbeFailed e -> ProbeFailed e
                     NoMetadata -> NoMetadata
                   fields (Found m) = M.mapKeys T.toLower m
                   fields _ = M.empty
               -- tag names are case-insensitive (Matroska's are conventionally upper-case, MP4's lower-case); exiftool wins a conflict
               let tags = M.union (fields exifTags) (fields probeTags)
               let (title, author, date) = videoMetadataParse tags
               printGreen $ "Media: " <> p <> " : " <> tshow (title, author, date)
               return $ combine [exifTags,probeTags] $
                 if T.null (title <> author <> date) then Nothing else Just (p, (title, author, date, "", [], [], ""))

-- Tag names (lower-cased), in priority order within each field.
videoTitleTags, videoAuthorTags, videoDateTags, exiftoolTags :: [T.Text]
videoTitleTags  = ["title"]
videoAuthorTags = ["artist", "author", "creator"]
-- `date`: XMP `dc:date` (the style-guide's publication-date field), else what `ffprobe` calls `date` (MP4 `©day`, ID3 `TDRC`, Matroska `DATE`);
-- `contentcreatedate`: MP4 `©day` again, as exiftool names it; `releasetime`/`recordingtime`/`year`: ID3v2.4 `TDRL`/`TDRC` & ID3v1/v2.3 year;
-- `date_released`/`date_recorded`: Matroska; `datecreated`: RIFF `ICRD` (AVI/WAV).
videoDateTags   = ["date", "contentcreatedate", "releasetime", "date_released", "recordingtime", "date_recorded", "datecreated", "year"]
exiftoolTags    = ["Title", "Artist", "Author", "Creator", "Date", "ContentCreateDate", "ReleaseTime", "RecordingTime", "DateCreated", "Year"]

-- Pure core: the merged, lower-cased tags of 1 file → (title, author, date), each "" if absent or junk.
videoMetadataParse :: M.Map T.Text Value -> (T.Text, T.Text, T.Text)
videoMetadataParse tags = (title, author, date)
  where firstTag ts = case filter (not . T.null) $ map T.strip $ mapMaybe (\t -> M.lookup t tags >>= valueText) ts of
                        []    -> ""
                        (x:_) -> x
        title  = filterMeta $ trimTitle $ cleanTitleHTML $ firstTag videoTitleTags
        author = cleanAbstractsHTML $ cleanAuthors $ trim $ filterMeta $ firstTag videoAuthorTags
        date   = videoDateClean $ firstTag videoDateTags

-- exiftool's JSON prints numeric-looking values as numbers (a title of '1984', a year), and multi-valued tags (XMP `dc:creator`) as arrays.
valueText :: Value -> Maybe T.Text
valueText (String s) = Just s
valueText v@(Number _) = Just $ outputText $ encode v
valueText (Array xs) = case mapMaybe valueText (toList xs) of
                         [] -> Nothing
                         ys -> Just (T.intercalate ", " ys)
valueText _          = Nothing

-- Normalize the date formats found in video tags to 'YYYY[-MM[-DD]]', keeping only the precision given & dropping any time-of-day:
-- '2026:12:11 07:34:11Z' / '2026-12-11T07:34:11Z' / '20261211' → '2026-12-11'; '1997:05' → '1997-05'; '1997' → '1997'.
-- Anything else—unparseable, an invalid date, the all-zeros placeholder, before film existed, or in the future—is dropped: no date is better than a wrong one.
videoDateClean :: T.Text -> T.Text
videoDateClean raw = if isDate candidate && not (T.null candidate) && candidate >= "1880" && candidate <= C.tomorrowDayStringUnsafe then candidate else ""
  where d = T.takeWhile (\c -> isDigit c || c == ':' || c == '-') (T.strip raw)
        candidate | T.any (not . isDigit) d = let parts = take 3 (T.split (\c -> c == ':' || c == '-') d)
                                               in if map T.length parts `elem` [[4],[4,2],[4,2,2]] && all (T.all isDigit) parts then T.intercalate "-" parts else ""
                  | T.length d == 8         = T.intercalate "-" [T.take 4 d, T.take 2 (T.drop 4 d), T.drop 6 d]
                  | T.length d == 4         = d
                  | otherwise               = ""

-- `(input, expected, actual)` for every failing testcase; empty is a pass.
videoTest :: [(T.Text, T.Text, T.Text)]
videoTest = [ (i, e, a) | (i, e) <- dateCases, let a = videoDateClean i, a /= e ] ++
            [ (tshow i, tshow e, tshow a) | (i, e) <- parseCases, let a = videoMetadataParse (M.fromList i), a /= e ]
  where dateCases = [ ("2026:12:11 07:34:11Z", "2026-12-11"), ("2026-12-11T07:34:11Z", "2026-12-11"), ("2026:12:11", "2026-12-11")
                    , ("20261211", "2026-12-11"), ("1997:05", "1997-05"), ("1997", "1997"), (" 1997 ", "1997")
                    , ("0000:00:00 00:00:00", ""), ("2023:13:01", ""), ("2023:02:30", ""), ("1850", ""), ("9999:01:01", "")
                    , ("", ""), ("unknown", ""), ("199705", ""), ("19970", "")
                    ]
        parseCases = [ ( [("title", String "Ego Dissolution: The Puppet & the Puppeteer"), ("artist", String "Robyn Humphrys"), ("author", String "Robyn Humphrys"), ("creator", String "Robyn Humphrys")
                         , ("date", String "2026:12:11"), ("contentcreatedate", String "2026:12:11 07:34:11Z")]
                       , ("Ego Dissolution: The Puppet & the Puppeteer", "Robyn Humphrys", "2026-12-11") )
                     , ( [("title", Number 1984), ("contentcreatedate", Number 1984)], ("1984", "", "1984") )
                     , ( [("creator", Array (pure (String "Foo Bar") <> pure (String "Baz Quux")))], ("", "Foo Bar, Baz Quux", "") )
                     , ( [("author", String "Foo Bar"), ("date", String "0000:00:00")], ("", "Foo Bar", "") )
                     , ( [("title", String "Foo"), ("date_released", String "1997-05"), ("year", Number 0)], ("Foo", "", "1997-05") )
                     , ( [("recordingtime", String "2019:10:31"), ("year", Number 2019)], ("", "", "2019-10-31") )
                     , ( [("year", Number 0)], ("", "", "") )
                     , ( [("title", String "Brain Workshop 4.8.1 Tutorial (Windows)")], ("Brain Workshop 4.8.1 Tutorial (Windows)", "", "") )
                     , ( [("title", String "Interpolation video of the 2019-02-11 anime face StyleGAN")], ("Interpolation video of the 2019-02-11 anime face StyleGAN", "", "") )
                     , ( [("title", String "Untitled")], ("", "", "") )
                     , ( [], ("", "", "") )
                     ]
