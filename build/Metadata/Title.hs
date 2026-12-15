{-# LANGUAGE OverloadedStrings #-}
module Metadata.Title where

import Data.Char (isAlphaNum, isControl, ord, toUpper)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Text as T (any, dropWhileEnd, init, intercalate, length, lines, null, pack, uncons, unlines, unpack, Text, replace)
import Numeric (showHex)
import Network.HTTP (urlDecode)
import System.Exit (ExitCode(ExitFailure))

import Metadata.Format (filterMeta, pageNumberParse, trimTitle, cleanAbstractsHTML)
import Utils (runShell, tshow, outputText, delete, sed, anyInfixT, trim, printRed, isURL, replaceMany, deleteMixedMany, rulesLongestFirst)
import qualified Config.Misc as CM (cd)
import qualified Config.Metadata.Title as C (separators, badStrings, badStringPatterns, stringReplace, stringDelete)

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
wikipediaURLToTitle u  = trimTitle $ cleanAbstractsHTML $ T.replace "#" " § " $ T.pack $ urlDecode $ T.unpack $ T.replace "% " "%25 " $ T.replace "_" " " $ -- `urlDecode`: a `String` library function -- OK: `urlDecode` is a `String` library function
                          delete "https://en.wikipedia.org/wiki/" u

htmlDownloadAndParseTitle :: T.Text -> IO T.Text
htmlDownloadAndParseTitle ""  = error "Metadata.Title.htmlDownloadAndParseTitle: passed an empty string argument, which should never happen!"
htmlDownloadAndParseTitle url =
 if not (isURL url) then error $ "Metadata.Title.htmlDownloadAndParseTitle: passed a non-URL argument, which should never happen: " ++ show url else
 do CM.cd
    let args = ["static/build/download-title.sh", url]
    (status,stderr,mb) <- runShell "bash" args
    case status of
        ExitFailure err -> printRed ("Exit Failure: " <> T.intercalate " ::: " [url, tshow status, tshow err, tshow mb, tshow stderr]) >> return ""
        _ -> checkTitleForCache url $ outputText mb

htmlDownloadAndParseTitleClean :: T.Text -> IO T.Text
htmlDownloadAndParseTitleClean "" = error "Metadata.Title.htmlDownloadAndParseTitleClean: passed an empty string argument, which should never happen!"
htmlDownloadAndParseTitleClean u  = if not (isURL u) then error $ "Metadata.Title.htmlDownloadAndParseTitleClean: passed a non-URL argument, which should never happen: " ++ show u else
 do
  title <- htmlDownloadAndParseTitle u
  let title' = trim $ T.unlines $ take 1 $ T.lines $ replaceMany C.stringReplace $ deleteMixedMany (rulesLongestFirst C.stringDelete) $
                 if T.any (`elem` C.separators) title
                 then T.init $ T.dropWhileEnd (`notElem` C.separators) title -- keep only what precedes the last separator
                 else title
  if title' `elem` C.badStrings || anyInfixT title' C.badStringPatterns || T.length title' < 5 || T.length title' > 500
  then return "" -- no need to shell out to an LLM for cleaning if it is a known-bad title
  else do
        cleaned <- cleanTitleWithAI u title'
        checkTitleForCache u $ cleanAbstractsHTML cleaned

-- A failed title is reported and discarded, not allowed to contaminate cached
-- metadata/tooltips. Check again after the external cleaner and HTML rewrites.
-- HTML whitespace is allowed; C1 controls such as a misdecoded U+0092 are not.
invalidTitleControls :: T.Text -> [Char]
invalidTitleControls = nubOrd . filter (\c -> isControl c && c `notElem` ("\t\n\r\f" :: String)) . T.unpack -- OK: the offending characters, as a list

checkTitleForCache :: T.Text -> T.Text -> IO T.Text
checkTitleForCache = checkTitleForCacheWith printRed

checkTitleForCacheWith :: (T.Text -> IO ()) -> T.Text -> T.Text -> IO T.Text
checkTitleForCacheWith report source title =
  case invalidTitleControls title of
    [] -> return title
    controls -> do
      report $ "Metadata.Title: refusing title for " <> tshow source <>
               "; forbidden controls: " <> T.intercalate ", " (map codePoint controls)
      return ""
  where
    codePoint c = let digits = map toUpper $ showHex (ord c) ""
                  in T.pack ("U+" ++ replicate (4 - length digits) '0' ++ digits) -- OK: `showHex` digits

-- shell out to `title-cleaner.py` to clean a title using LLMs. The URL is prepended as context (the prompt's
-- "URL title" form, as in about half its few-shots): it is often the only way to tell a site name or boilerplate
-- from the real title, eg. a bare personal name is the right title of a Google Scholar profile, but junk for a blog post.
cleanTitleWithAI :: T.Text -> T.Text -> IO T.Text
cleanTitleWithAI url title =
  do CM.cd
     (status,stderr,mb) <- runShell "static/build/title-cleaner.py" [cleanerInput url title]
     case status of
       ExitFailure err -> printRed ("Exit Failure: " <> T.intercalate " ::: " [tshow status, tshow err, tshow mb, tshow stderr]) >> return ""
       -- Accept the cleaner's punctuation, spelling, and markup normalizations.
       _ -> return $ cleanerOutputToTitle $ delete url $ outputText mb -- in case the URL context is echoed back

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
