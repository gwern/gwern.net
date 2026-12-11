{-# LANGUAGE OverloadedStrings #-}
module Metadata.Title where

import Data.Char (isControl, ord, toUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.List (intercalate)
import qualified Data.Text as T (any, dropWhileEnd, init, length, lines, null, pack, uncons, unlines, unpack, Text)
import Numeric (showHex)
import Network.HTTP (urlDecode)
import Data.FileStore.Utils (runShellCommand)
import qualified Data.ByteString.Lazy.UTF8 as U (toString)
import System.Exit (ExitCode(ExitFailure))

import Metadata.Format (filterMeta, pageNumberParse, trimTitle, cleanAbstractsHTML)
import Utils (deleteT, replaceT, sedT, anyInfixT, trimT, printRed, isURLT, replaceManyT, deleteMixedManyT, rulesLongestFirst, viaText)
import qualified Config.Misc as CM (cd)
import qualified Config.Metadata.Title as C (separators, badStrings, badStringPatterns, stringReplace, stringDelete)

-- Attempt to parse tooltips back into citation metadata:
tooltipToMetadata :: T.Text -> T.Text -> (T.Text,T.Text,T.Text)
tooltipToMetadata path s = case T.uncons s of
  Nothing -> ("","","")
  Just (first, _)
                    | first `elem` ['/', '!', '$', '\8383'] || anyInfixT s ["Original URL:"] -> ("","","")
                    | otherwise ->
                        let title  = filterMeta $ sedT "['‘“](.*)['’”], .*" "\\1" s
                            author = filterMeta $  sedT "^Branwen$" "Gwern Branwen" $ replaceT " et al" ", et al" $ replaceT " & " ", " $
                                     sedT "^([A-Z].*) [0-9][0-9][0-9][0-9][0-9-]*[a-z]?$" "\\1" $
                                     sedT "['‘“].*['’”], ([A-Z].+) [0-9][0-9][0-9][0-9][0-9-]*[a-z]?" "\\1" s
                            date   = filterMeta $ sedT "^[A-Za-z].+ ([0-9][0-9][0-9][0-9][0-9-]*)[a-z]?$" "\\1" $ sedT "['‘“].+['’”], [A-Za-z].+ ([0-9][0-9][0-9][0-9][0-9-]*)[a-z]?$" "\\1" s
                            pageNumber = let n = pageNumberParse path in if T.null n then "" else " § pg" <> n
                            (t,a,d) = (minLength 6 (changed title) <> pageNumber, changed author, minLength 4 $ changed date) in
                          if a==d then (s,"","") else (t,a,d)
                    where changed x = if s==x then "" else x
                          minLength :: Int -> T.Text -> T.Text
                          minLength n x = if T.length x < n then "" else x

wikipediaURLToTitle :: T.Text -> T.Text
wikipediaURLToTitle "" = error "Metadata.Title.wikipediaURLToTitle: passed an empty string argument, which should never happen!"
wikipediaURLToTitle u  = trimTitle $ cleanAbstractsHTML $ replaceT "#" " § " $ T.pack $ urlDecode $ T.unpack $ replaceT "% " "%25 " $ replaceT "_" " " $ -- `urlDecode`: a `String` library function
                          deleteT "https://en.wikipedia.org/wiki/" u

htmlDownloadAndParseTitle :: T.Text -> IO T.Text
htmlDownloadAndParseTitle ""  = error "Metadata.Title.htmlDownloadAndParseTitle: passed an empty string argument, which should never happen!"
htmlDownloadAndParseTitle url =
 if not (isURLT url) then error $ "Metadata.Title.htmlDownloadAndParseTitle: passed a non-URL argument, which should never happen: " ++ show url else
 do CM.cd
    let args = ["static/build/download-title.sh", T.unpack url]
    (status,stderr,mb) <- runShellCommand "./" Nothing "bash" args
    case status of
        ExitFailure err -> printRed ("Exit Failure: " ++ intercalate " ::: " [T.unpack url, show status, show err, show mb, show stderr]) >> return ""
        _ -> checkTitleForCache url $ T.pack $ U.toString mb

htmlDownloadAndParseTitleClean :: T.Text -> IO T.Text
htmlDownloadAndParseTitleClean "" = error "Metadata.Title.htmlDownloadAndParseTitleClean: passed an empty string argument, which should never happen!"
htmlDownloadAndParseTitleClean u  = if not (isURLT u) then error $ "Metadata.Title.htmlDownloadAndParseTitleClean: passed a non-URL argument, which should never happen: " ++ show u else
 do
  title <- htmlDownloadAndParseTitle u
  let title' = trimT $ T.unlines $ take 1 $ T.lines $ replaceManyT C.stringReplace $ deleteMixedManyT (rulesLongestFirst C.stringDelete) $
                 if T.any (`elem` C.separators) title
                 then T.init $ T.dropWhileEnd (`notElem` C.separators) title -- keep only what precedes the last separator
                 else title
  if title' `elem` C.badStrings || anyInfixT title' C.badStringPatterns || T.length title' < 5 || T.length title' > 500
  then return "" -- no need to shell out to an LLM for cleaning if it is a known-bad title
  else do
        cleaned <- cleanTitleWithAI title'
        checkTitleForCache u $ cleanAbstractsHTML cleaned

-- A failed title is reported and discarded, not allowed to contaminate cached
-- metadata/tooltips. Check again after the external cleaner and HTML rewrites.
-- HTML whitespace is allowed; C1 controls such as a misdecoded U+0092 are not.
invalidTitleControls :: T.Text -> [Char]
invalidTitleControls = nubOrd . filter (\c -> isControl c && c `notElem` ("\t\n\r\f" :: String)) . T.unpack

checkTitleForCache :: T.Text -> T.Text -> IO T.Text
checkTitleForCache = checkTitleForCacheWith printRed

checkTitleForCacheWith :: (String -> IO ()) -> T.Text -> T.Text -> IO T.Text
checkTitleForCacheWith report source title =
  case invalidTitleControls title of
    [] -> return title
    controls -> do
      report $ "Metadata.Title: refusing title for " ++ show source ++
               "; forbidden controls: " ++ intercalate ", " (map codePoint controls)
      return ""
  where
    codePoint c = let digits = map toUpper $ showHex (ord c) ""
                  in "U+" ++ replicate (4 - length digits) '0' ++ digits

-- shell out to `title-cleaner.py` to clean a title using LLMs:
cleanTitleWithAI :: T.Text -> IO T.Text
cleanTitleWithAI title =
  do CM.cd
     (status,stderr,mb) <- runShellCommand "./" Nothing "static/build/title-cleaner.py" [T.unpack title]
     case status of
       ExitFailure err -> printRed ("Exit Failure: " ++ intercalate " ::: " [show status, show err, show mb, show stderr]) >> return ""
       -- Accept the cleaner's punctuation, spelling, and markup normalizations.
       _ -> return $ trimT $ T.pack $ U.toString mb

-- TEMPORARY (#24): `String` versions (suffix `S`) of the above, for the callers which have not yet been converted to `Text`
-- (chiefly whatever handles the still-`String` metadata tuple). Delete each once it has no users.
tooltipToMetadataS :: String -> String -> (String,String,String)
tooltipToMetadataS path s = let (t,a,d) = tooltipToMetadata (T.pack path) (T.pack s) in (T.unpack t, T.unpack a, T.unpack d)
wikipediaURLToTitleS :: String -> String
wikipediaURLToTitleS = viaText wikipediaURLToTitle
htmlDownloadAndParseTitleCleanS :: String -> IO String
htmlDownloadAndParseTitleCleanS = fmap T.unpack . htmlDownloadAndParseTitleClean . T.pack
