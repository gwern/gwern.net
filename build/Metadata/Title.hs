{-# LANGUAGE OverloadedStrings #-}
module Metadata.Title (checkTitleForCache, checkTitleForCacheWith, cleanerInput, cleanerOutputToTitle, fixMojibake, htmlDownloadAndParseTitleClean,
                       invalidTitleControls, normalizeTitle, normalizeTitleTest, prepareTitle, titleUnfetchable, tooltipToMetadata,
                       transientDownloadFailure, wikipediaURLToTitle) where

import Control.Monad (msum)
import qualified Data.ByteString as B (pack)
import Data.Char (isAlphaNum, isControl, isLower, isUpper, ord, toUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (fromRight)
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Text as T (all, any, breakOn, drop, dropEnd, elem, intercalate, isSuffixOf, length, lines, null, pack, replace, stripPrefix, take,
                                 takeWhileEnd, toLower, uncons, unlines, unpack, Text)
import Data.Text.Encoding (decodeUtf8')
import Numeric (showHex)
import System.Exit (ExitCode(ExitFailure))

import Boundary (unEscapeT)
import Metadata.Format (cleanTitleHTML, filterMeta, pageNumberParse, trimTitle)
import Utils (anyInfixT, delete, deleteMixedMany, extension, fixedPoint, host, isURL, logError, outputText, replaceMany, rulesLongestFirst, runShell, sed,
              showT, trim, trimNbsp, tshow, Topic(Metadata, System, Web))

import qualified Config.Metadata.Title as C (badStringPatterns, badStrings, stringDelete, stringReplace, titleRewrites, titleRewriteTestCases,
                                             titleSkipExtensions, titleSkipHosts)
import qualified Config.Misc as CM (cd)

-- Attempt to parse tooltips back into citation metadata:
tooltipToMetadata :: T.Text -> T.Text -> (T.Text,T.Text,T.Text)
tooltipToMetadata path s = case T.uncons s of
  Nothing -> ("","","")
  Just (first, _)
                    | first `elem` ['/', '!', '$', '\8383'] || anyInfixT s ["Original URL:"] -> ("","","")
                    | otherwise ->
                        let title  = filterMeta $ sed "['‘“](.*)['’”], .*" "\\1" s
                            author = filterMeta $  sed "^Branwen$" "Gwern Branwen" $ T.replace " et al" ", et al" $ T.replace " & " ", " $
                                     sed "^([A-Z].*) [0-9][0-9][0-9][0-9][0-9-]*[a-z]?$" "\\1" $
                                     sed "['‘“].*['’”], ([A-Z].+) [0-9][0-9][0-9][0-9][0-9-]*[a-z]?" "\\1" s
                            date   = filterMeta $ sed "^[A-Za-z].+ ([0-9][0-9][0-9][0-9][0-9-]*)[a-z]?$" "\\1" $ sed "['‘“].+['’”], [A-Za-z].+ ([0-9][0-9][0-9][0-9][0-9-]*)[a-z]?$" "\\1" s
                            pageNumber = let n = pageNumberParse path in if T.null n then "" else " § pg" <> n
                            (t,a,d) = (minLength 6 (changed title) <> pageNumber, changed author, minLength 4 $ changed date) in
                          if a==d then (s,"","") else (t,a,d)
                    where changed x = if s==x then "" else x
                          minLength :: Int -> T.Text -> T.Text
                          minLength n x = if T.length x < n then "" else x

wikipediaURLToTitle :: T.Text -> T.Text
wikipediaURLToTitle "" = error "Metadata.Title.wikipediaURLToTitle: passed an empty string argument, which should never happen!"
wikipediaURLToTitle u  = trimTitle $ cleanTitleHTML $ T.replace "#" " § " $ unEscapeT $ T.replace "% " "%25 " $ T.replace "_" " " $ -- not `Network.HTTP.urlDecode`, which corrupts raw Latin-1 characters ("Studio_4°C" → "Studio 4\xFFFD\&C")
                          delete "https://en.wikipedia.org/wiki/" u

-- `Nothing` means a *transient* failure, which must not be cached as 'this URL has no title' (`Annotation.linkDispatcherURL`
-- turns it into a `Temporary` failure, to be retried next build); `Just ""` means there is no usable title.
htmlDownloadAndParseTitle :: T.Text -> IO (Maybe T.Text)
htmlDownloadAndParseTitle ""  = error "Metadata.Title.htmlDownloadAndParseTitle: passed an empty string argument, which should never happen!"
htmlDownloadAndParseTitle url
 | not (isURL url) = error $ "Metadata.Title.htmlDownloadAndParseTitle: passed a non-URL argument, which should never happen: " ++ show url
 | titleUnfetchable url = return (Just "")
 | otherwise =
  do CM.cd
     let args = ["static/build/download-title.sh", url]
     (status,stderr,mb) <- runShell "bash" args
     case status of
         ExitFailure err -> logError Web "htmlDownloadAndParseTitle" "download-title.sh failed" [showT url, "exit " <> tshow err, tshow mb, tshow stderr] >>
                            return (if transientDownloadFailure (tshow stderr) then Nothing else Just "")
         _ -> Just <$> checkTitleForCache url (outputText mb)

-- Rate-limits & overloaded servers: worth retrying, going by curl's error message. Anything else (403, 404, dead domains, timeouts)
-- usually stays broken, and retrying every one of those in every build would be slow.
transientDownloadFailure :: T.Text -> Bool
transientDownloadFailure err = anyInfixT err $ map ("returned error: " <>) ["429", "502", "503", "504"]

-- Known never to give a usable title, so not worth a download: see `C.titleSkipHosts` & `C.titleSkipExtensions`.
titleUnfetchable :: T.Text -> Bool
-- (Tor hidden services can never resolve: the download does not go through Tor.)
titleUnfetchable url = hostname `elem` C.titleSkipHosts || ".onion" `T.isSuffixOf` hostname
                       || T.toLower (extension url) `elem` C.titleSkipExtensions
  where h = T.toLower (host url)
        hostname = fromMaybe h (T.stripPrefix "www." h)

htmlDownloadAndParseTitleClean :: T.Text -> IO (Maybe T.Text)
htmlDownloadAndParseTitleClean "" = error "Metadata.Title.htmlDownloadAndParseTitleClean: passed an empty string argument, which should never happen!"
htmlDownloadAndParseTitleClean u  = if not (isURL u) then error $ "Metadata.Title.htmlDownloadAndParseTitleClean: passed a non-URL argument, which should never happen: " ++ show u else
 do
  download <- htmlDownloadAndParseTitle u
  case fmap prepareTitle download of
    Nothing    -> return Nothing
    Just ""    -> return (Just "") -- no need to shell out to an LLM for cleaning if it is a known-bad title
    Just title -> do cleaned <- cleanTitleWithAI u title
                     case cleaned of
                       Nothing     -> return Nothing
                       Just title' -> Just <$> checkTitleForCache u (cleanTitleHTML title')

-- The fixed rules applied to a raw title before the LLM cleaner sees it; "" if it is known to be useless.
-- NOTE: this does not cut at a separator ("Title | Site"). It used to keep only what preceded the last '—', '·' or '|', which
-- destroyed titles ("DALL·E: Creating images from text" → "DALL", "Title—Subtitle" → "Title", "Site | Title" → "Site") before
-- the cleaner, which has the URL to tell the site's name from the title, ever saw them.
prepareTitle :: T.Text -> T.Text
prepareTitle title = if title' `elem` C.badStrings || anyInfixT title' C.badStringPatterns || T.length title' < 5 || T.length title' > 500
                     then "" else title'
  where title' = trim $ T.unlines $ take 1 $ T.lines $ replaceMany C.stringReplace $ deleteMixedMany (rulesLongestFirst C.stringDelete) $ trim title

-- Normalize the spacing & punctuation of a title to house style (`C.titleRewrites`).
--
-- Every path by which an automatic title can enter or stay in auto.gtx must pass through here: new titles by
-- `Annotation.reformatTitle`, and already-cached ones by `GTX.rewriteLinkMetadata`. The latter matters because auto.gtx is a
-- cache which is never re-scraped, so without it a new rule fixed only future titles & left all the old ones wrong forever.
-- So this is kept pure, cheap (it runs on every cached title at every check), & idempotent.
normalizeTitle :: T.Text -> T.Text
normalizeTitle = fixedPoint (\t -> trimNbsp $ foldl' (\t' (before,after) -> sed before after t') (fontToSmallcaps $ fixMojibake t) C.titleRewrites)

-- Old websites faked smallcaps by shrinking capitals: 'T<font size="-1">ORCH</font>' → '<span class="smallcaps">Torch</span>'.
-- (Real smallcaps must be lowercase, which a `sed` rule cannot do. Any other `<font>` is stripped by `C.titleRewrites`.)
fontToSmallcaps :: T.Text -> T.Text
fontToSmallcaps t = case T.breakOn "<font size=" t of
  (_, "") -> t
  (before, rest)
    | Just body <- msum [T.stripPrefix tag rest | tag <- ["<font size=\"-1\">", "<font size=-1>"]]
    , (small, end) <- T.breakOn "</font>" body, Just after <- T.stripPrefix "</font>" end
    , T.any isUpper small, not (T.any (\c -> isLower c || c == '<') small) ->
        let initial = T.takeWhileEnd isUpper before in
          T.dropEnd (T.length initial) before <> "<span class=\"smallcaps\">" <> initial <> T.toLower small <> "</span>" <> fontToSmallcaps after
    | otherwise -> before <> T.take 1 rest <> fontToSmallcaps (T.drop 1 rest)

-- Repair a title which is UTF-8 misdecoded as Latin-1 or Windows-1252: "childrenâ€™s" → "children’s". Our own downloader no
-- longer does that (`download_title.py`), but some PDFs embed such a title in their metadata.
-- This is safe because it applies only if *every* character is in the legacy encoding & the bytes are then valid UTF-8, which
-- properly-decoded non-ASCII text essentially never is ("café" is not: a lone 0xE9 byte is invalid UTF-8).
fixMojibake :: T.Text -> T.Text
fixMojibake t
  | T.all (\c -> c < '\x80' || c > '\xFF') t = t -- every UTF-8 lead byte (0xC2–0xF4) is misread as a Latin-1 character
  | otherwise = case traverse toByte (T.unpack t) of -- OK: converting to bytes
                  Nothing    -> t
                  Just bytes -> fromRight t $ decodeUtf8' $ B.pack bytes
  where toByte c | c <= '\xFF' = Just $ fromIntegral $ ord c
                 | otherwise   = lookup c windows1252
        windows1252 = zip "€‚ƒ„…†‡ˆ‰Š‹ŒŽ‘’“”•–—˜™š›œžŸ"
                          [0x80,0x82,0x83,0x84,0x85,0x86,0x87,0x88,0x89,0x8A,0x8B,0x8C,0x8E,0x91,0x92,0x93,0x94,0x95,0x96,0x97,0x98,0x99,0x9A,0x9B,0x9C,0x9E,0x9F]

-- `(input, expected, actual)` for every failing case, including any expected output which is not itself stable.
normalizeTitleTest :: [(T.Text, T.Text, T.Text)]
normalizeTitleTest = [ (i, o, r) | (i, o) <- cases, let r = normalizeTitle i, r /= o ]
  where cases = C.titleRewriteTestCases ++ [ (o, o) | (_, o) <- C.titleRewriteTestCases ]

-- A failed title is reported and discarded, not allowed to contaminate cached
-- metadata/tooltips. Check again after the external cleaner and HTML rewrites.
-- HTML whitespace is allowed; C1 controls such as a misdecoded U+0092, or the replacement character U+FFFD, are not.
invalidTitleControls :: T.Text -> [Char]
invalidTitleControls = nubOrd . filter (\c -> c == '\xFFFD' || isControl c && not (c `T.elem` "\t\n\r\f")) . T.unpack -- OK: the offending characters, as a list

checkTitleForCache :: T.Text -> T.Text -> IO T.Text
checkTitleForCache = checkTitleForCacheWith (logError Metadata "checkTitleForCache" "title refused" . (:[]))

checkTitleForCacheWith :: (T.Text -> IO ()) -> T.Text -> T.Text -> IO T.Text
checkTitleForCacheWith report source title =
  case invalidTitleControls title of
    [] -> return title
    controls -> do
      report $ tshow source <>
               "; forbidden controls: " <> T.intercalate ", " (map codePoint controls)
      return ""
  where
    codePoint c = let digits = map toUpper $ showHex (ord c) ""
                  in T.pack ("U+" ++ replicate (4 - length digits) '0' ++ digits) -- OK: `showHex` digits

-- shell out to `title-cleaner.py` to clean a title using LLMs. The URL is prepended as context (the prompt's
-- "URL title" form, as in about half its few-shots): it is often the only way to tell a site name or boilerplate
-- from the real title, eg. a bare personal name is the right title of a Google Scholar profile, but junk for a blog post.
-- `Nothing` if the cleaner itself failed (eg. an API outage), which says nothing about the title.
cleanTitleWithAI :: T.Text -> T.Text -> IO (Maybe T.Text)
cleanTitleWithAI url title =
  do CM.cd
     (status,stderr,mb) <- runShell "static/build/title-cleaner.py" [cleanerInput url title]
     case status of
       ExitFailure err -> logError System "cleanTitleWithAI" "title-cleaner.py failed" [showT url, "exit " <> tshow err, tshow mb, tshow stderr] >> return Nothing
       -- Accept the cleaner's punctuation, spelling, and markup normalizations.
       _ -> return $ Just $ cleanerOutputToTitle $ delete url $ outputText mb -- in case the URL context is echoed back

cleanerInput :: T.Text -> T.Text -> T.Text
cleanerInput url title = url <> " " <> title

-- The cleaner is told to answer a useless title with the empty string, written `""`; a model does write those 2 quote
-- characters literally, and sometimes mangles them further: escaped (`\"\"`, a lone `\"`) or with a stray closing
-- bracket (`"")`, `""]`). None of these is a title, but they used to slip through and be typeset into pseudo-titles
-- like '“”', '\”' or '“”)'. So an answer without a single letter or digit means 'no title'. (No real title in the
-- GTX databases lacks one.)
cleanerOutputToTitle :: T.Text -> T.Text
cleanerOutputToTitle output = let title = trim output in
                                if T.any isAlphaNum title then title else ""
