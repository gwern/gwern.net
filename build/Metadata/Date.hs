{-# LANGUAGE OverloadedStrings #-}

module Metadata.Date (dateRangeDuration, dateRangeDurationTestCasesTestsuite, dateTruncateBad, guessDateFromLocalSchema, guessDateFromString, isDate,
                      isDatePossibleGwernnet, isValidDate, isYear, readYear, tweetDate) where

import qualified Data.Text as T (any, append, breakOn, concat, drop, elem, isPrefixOf, isSuffixOf, length, null, replace, take, uncons, Text)
import qualified Data.Text.Read as TR (decimal)
import Data.Time (addDays, addUTCTime, firstDayOfWeekOnAfter, fromGregorian, toGregorian, DayOfWeek(Sunday), UTCTime(utctDay, UTCTime))
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import System.Exit (ExitCode(ExitFailure))

import Text.Regex.TDFA (makeRegex, match, Regex)

import Text.Pandoc (nullAttr, Inline(Span, Str, Subscript, Superscript))

import qualified Metadata.Calendar as Calendar (dateYear, isDate, isValidDate, isYear, parseDate)
import Utils (calculateDateSpan, delete, errorT, formatDaysInLargestUnit, formatIntegerWithCommas, formatIntWithCommas, logError, outputText, pathBaseName,
              runShell, sed, showT, trim, tshow, Topic(System))

import qualified Config.Misc as CD (cd, tomorrowDayStringUnsafe)
import qualified Config.Typography as C (dateRangeDurationTestCases, maxDateSecond, minDateFirst, minDuration, minRange)

dateTruncateBad :: T.Text -> T.Text
 -- we assume that dates are guaranteed to be 'YYYY[-MM[-DD]]' format because of the validation in readLinkMetadataAndCheck enforcing this
-- dates of the form 'YYYY-01-01' (or 'YYYY-01') are invariably lies, and mean just 'YYYY'.
dateTruncateBad d = if "-01-01" `T.isSuffixOf` d || (T.length d == 7 && "-01" `T.isSuffixOf` d) then T.take 4 d else d

isDate :: T.Text -> Bool
isDate = Calendar.isDate

-- verify that a supposed Gwern.net page creation date is not too far in the past, nor too far in the future
isDatePossibleGwernnet :: T.Text -> Bool
isDatePossibleGwernnet d = isDate d && "2008-01-01" < d && CD.tomorrowDayStringUnsafe > d

isYear :: T.Text -> Bool
isYear = Calendar.isYear

isValidDate :: String -> T.Text -> Bool
isValidDate = Calendar.isValidDate

-- If no accurate date is available, attempt to guess date from the local file schema of 'YYYY-surname-[title, disambiguation, etc.].ext' or 'YYYY-MM-DD-...'
-- This is useful for PDFs with bad metadata, or data files with no easy way to extract metadata (like HTML files with hopelessly inconsistent dirty metadata fields like `<meta>` tags) or where it's not yet supported (image files usually have a reliable creation date).
--  > guessDateFromLocalSchema "/doc/ai/2020-10-10-barr.png" ""
-- → "2020-10-10"
-- > guessDateFromLocalSchema "/doc/ai/2020-barr.pdf" ""
-- → "2020"
-- > guessDateFromLocalSchema "http://cnn.com" ""
-- → ""
guessDateFromLocalSchema :: T.Text -> T.Text -> T.Text
guessDateFromLocalSchema ""  ""   = error "Metadata.Date.guessDateFromLocalSchema: empty path *and* date passed in! This should definitely never happen."
guessDateFromLocalSchema ""  dt   = error $ "Metadata.Date.guessDateFromLocalSchema: empty path passed in! This should never happen. Non-empty date input was: " ++ show dt
guessDateFromLocalSchema url date = if not ("/" `T.isPrefixOf` url) || date /= "" then date
                                    else let f = pathBaseName url in
                                           case T.uncons f of
                                             Nothing -> error $ "Metadata.Date.guessDateFromLocalSchema: local path has an empty basename, so it cannot be a file with a date: " ++ show url
                                             Just (c, _) | c == '1' || c == '2' -> -- I don't have any documents from the future or from <1000 AD, so all viable matches start with '1' or '2', I think...
                                                let datePossible = sed "^([12][0-9][0-9][0-9])(-[0-9][0-9])?(-[0-9][0-9])?-.*" "\\1\\2\\3" f
                                                in if datePossible == f then ""
                                                   else if isDate datePossible then datePossible
                                                   -- a date-shaped prefix which is not a real date (eg. '2020-13-45-foo.pdf') means a misnamed file: refuse rather than store or silently drop it.
                                                   else error $ "Metadata.Date.guessDateFromLocalSchema: filename starts with an invalid date " ++ show datePossible ++ "; path: " ++ show url
                                             _ -> date

-- A tweet's ID encodes its creation time ('Snowflake': milliseconds since 2010-11-04, shifted left 22 bits), so its date needs no scraping.
-- Dates are US Eastern time, like the hand-checked ones. Tweets from before Snowflake have sequential IDs (all <30 billion), which encode nothing: "".
-- > tweetDate "https://x.com/stevenkaas/status/148884531917766656" → "2011-12-19"
tweetDate :: T.Text -> T.Text
tweetDate url = case TR.decimal $ T.drop (T.length "/status/") $ snd $ T.breakOn "/status/" $ T.replace "/statuses/" "/status/" url of
  Right (n, _) | n >= (30000000000 :: Integer) ->
    let utc = posixSecondsToUTCTime $ fromInteger ((n `div` 4194304) + 1288834974657) / 1000
        (y,_,_) = toGregorian (utctDay utc)
        sunday month weeks = addDays (7*weeks) $ firstDayOfWeekOnAfter Sunday $ fromGregorian y month 1
        -- daylight saving: from the 2nd Sunday of March to the 1st Sunday of November, changing at 2AM local time
        summer = utc >= UTCTime (sunday 3 1) (7*3600) && utc < UTCTime (sunday 11 0) (6*3600)
    in tshow $ utctDay $ addUTCTime (if summer then -4*3600 else -5*3600) utc
  _ -> ""

-- TODO (<=2024-09-06): in a few months, after more counter-examples have been added, run this on all outstanding date-less metadata items. But first check it against all known dates.
-- LinkMetadata.walkAndUpdateLinkMetadata True (\x@(a,(_,_,d,_,_,_,_)) -> if d == "" && (not (null (intersect "0123456789" a))) then let date = System.IO.Unsafe.unsafePerformIO (guessDateFromString a) in if null date then return x else putStrLn (a ++ " : " ++ System.IO.Unsafe.unsafePerformIO (guessDateFromString a)) >> return x else return x)
-- `guessDateFromString` is called by `Annotation.linkDispatcher` & `GTX.fixDate` for slow reads.
guessDateFromString :: T.Text -> IO T.Text
guessDateFromString "" = error "Metadata.Date.guessDateFromString: passed an empty string argument, which should never happen!"
guessDateFromString u  =
        do CD.cd
           (status,stderr,mb) <- runShell "static/build/date-guesser.py" [u]
           case status of
               ExitFailure err -> logError System "guessDateFromString" "date-guesser.py failed" [showT u, "exit " <> tshow err, tshow mb, tshow stderr] >> return ""
               _ -> let dateNew = delete "\"\"" $ trim $ outputText mb in
                      if isDate dateNew then return dateNew else errorT $ "Metadata.Date.guessDateFromString: date-guesser.py returned an invalid date: " <> dateNew <> "; input: " <> u

-- annotate 'YYYY--YYYY'/'YYYY-MM-DD--YYYY-MM-DD' date ranges with their range & duration since then; they are detected automatically, or can be constructed/manually written as span wrappers with the `date-range` class: eg. `<span class="date-range">1939–1945</span>` or
-- `<span class="date-range" title="The date range 2020-09-27–2023-05-17 lasted 3 years (963 days), ending 2 years ago.">2020-09-27<span class="subsup"><sub>2y</sub><sup>–</sup></span>2023-05-17</span>`
-- See </lorem-inline#date-subscripts>, </subscript#date-ranges>.
-- TODO (<=2025-09-25): handle YYYY-MM and YYYY-MM-DD dates like "Heisenberg was able to find his error by 1945-08-14"
-- NOTE: in general, we do not attempt to annotate dates in `<time>` microdata because there are no current use-cases (<https://nolanlawson.com/2025/12/14/the-time-element-should-actually-do-something/>) and it would clutter the HTML markup quite a bit & risk side-effects.
-- TODO (<=2024-09-16): handle archaeological/geological/anthropologically-sized dates using 'kya'/'mya'/'gya'?
dateRangeDuration :: Int -> Inline -> Inline
dateRangeDuration todayYear x@(Str s)                                 = dateRangeDurationRaw todayYear x s
dateRangeDuration todayYear x@(Span ("", ["date-range"], []) [Str s]) = dateRangeDurationRaw todayYear x s
dateRangeDuration _ x = x

dateRangeDurationRaw :: Int -> Inline -> T.Text -> Inline
dateRangeDurationRaw todayYear x s =
 -- The exclusion classes can leave text outside the match (eg. '~'/'#' in /danbooru, '×' in /math-error).
 -- Preserve that text as well as the captured context when rebuilding the Inline.
 let matchDate :: Regex -> (T.Text, T.Text, T.Text, [T.Text])
     matchDate r = match r s
     yearMatch       = matchDate dateRangeRegex
     fullDateMatch   = matchDate dateFullRangeRegex
     -- Keep identifiers, dotted numbers and journal pagination intact. Split them
     -- off before looking for either single years or ranges, so genuine dates
     -- in the same Str (eg. the publication year) are still annotated.
     (left, literal, right) = match nonDateRegex s :: (T.Text, T.Text, T.Text)
     annotate t = dateRangeDuration todayYear (Str t)
     singleYearMatch = matchDate singleYearRegex
     dateMatch = case yearMatch of
                   (_,_,_,[]) -> fullDateMatch
                   _ -> yearMatch
 in if not (T.any (\c -> c == '1' || c == '2') s) then x else -- fast path: all 3 regexps need a year, `[12][0-9][0-9][0-9]`; most words have none, & the capture-group regexp engine is slow
    if '$' `T.elem` s then x else -- HACK: patch over the regexps not doing a full job of excluding comma-less currencies
    if T.any (\c -> c == '.' || c == ':') s && not (T.null literal) then
      let l = annotate left
          r = annotate right
      in if l == Str left && r == Str right then x else Span nullAttr [l, Str literal, r]
    else
  case singleYearMatch of
   (prefix,_,suffix,[before,year,after]) -> let oldYearInt = readYear year
                                          in if oldYearInt < C.minDateFirst then x else
                                          Span nullAttr [dateRangeDuration todayYear $ Str (prefix `T.append` before),
                                                     dateDurationSingle todayYear oldYearInt,
                                                     dateRangeDuration todayYear $ Str (after `T.append` suffix)]
   _ -> case dateMatch of
         (_,_,_,[]) -> x
         (prefix,_,suffix,[before,dateFirst,_,_separator,dateSecond,_,after])
          | Right first <- Calendar.parseDate dateFirst, Right second <- Calendar.parseDate dateSecond ->
           let dateLongP     = T.length dateFirst > 4 && T.length dateSecond > 4 -- is full date-pair?
               dateRangeDaysInt = calculateDateSpan first second -- eg. '170' days
               dateRangeDays = formatIntegerWithCommas dateRangeDaysInt -- eg. '1,000 days'
               dateRangeDaysRounded = formatDaysInLargestUnit (fromInteger dateRangeDaysInt) -- eg. '9' → "9d" '170' -> "6m" (6 months)
               dateFirstInt  = Calendar.dateYear first
               dateSecondInt = Calendar.dateYear second
               dateRangeInt  = dateSecondInt - dateFirstInt
               dateRangeT    = formatIntWithCommas dateRangeInt
               dateDuration  = todayYear - dateSecondInt
               dateDurationT = tshow dateDuration
               description   = T.concat ["The date range ", dateFirst, "–", dateSecond, " lasted",
                                          if dateRangeInt == 0 || dateRangeDaysInt<365 then "" else " "`T.append`dateRangeT `T.append` (if dateRangeInt == 1 then " year" else " years"),
                                          if not dateLongP then "" else (if dateRangeDaysInt < 365 then " " <> dateRangeDays <> " days" else " (" <> dateRangeDays <> " days)"),
                                         if dateDuration < 2 then "." else T.concat [", ending ", dateDurationT, " years ago."]
                                        ]
               rangeP    = (dateFirst == dateSecond || toInteger dateRangeInt < toInteger C.minRange)
               durationP = todayYear < dateSecondInt || toInteger dateDuration < toInteger C.minDuration || dateSecondInt > C.maxDateSecond
           -- The inclusive span must also be positive, even within one year.
           in if dateRangeDaysInt <= 0 || rangeP && durationP || dateFirstInt > dateSecondInt || dateFirstInt < C.minDateFirst || dateSecondInt > C.maxDateSecond then x
              else Span nullAttr $ [ -- usual anonymous Span trick for Inline type-safety; the redundant Spans are cleaned up in later passes
                    dateRangeDuration todayYear $ Str (prefix `T.append` before), -- workaround Text.Regex.TDFA lack of lazy/non-greedy matches like `(.*?)`, which means it always matches the *last* date-range
                      Span ("", ["date-range"], [("title", description)]) -- overall wrapper
                      ([Str dateFirst,
                       if rangeP then Str "–" else
                         Span ("", ["subsup"], []) [Subscript   [Str $ if dateLongP then dateRangeDaysRounded else dateRangeT], -- NOTE: `<sub>` always precedes `<sup>` inside `.subsup` (the CSS stacks the superscript on top regardless)
                                                    Superscript [Str "–"]],
                       Str dateSecond] ++
                       if durationP then [] else [Subscript
                                                 [Span ("", [], [("title", dateSecond`T.append`" was "`T.append`dateDurationT`T.append`" years ago.")]) [Str (dateDurationT`T.append`"ya")]]]
                      )
                    ] ++
                   if T.null after && T.null suffix then [] else [dateRangeDuration todayYear $ Str (after `T.append` suffix)]
          | otherwise -> x
         z -> error $ "Metadata.Date.dateRangeDuration: dateRangeRegex matched an unexpected number of results: " ++ show z

-- the digits of a year matched by one of the regexps above (like `read`, an error on anything else)
readYear :: T.Text -> Int
-- Bound the input before the Int parser, which would otherwise wrap.
readYear t
  | T.length t == 4, Right (year, "") <- TR.decimal t = year
  | otherwise = error $ "Metadata.Date.readYear: not a year: " ++ show t

dateDurationSingle :: Int -> Int -> Inline
-- dateDurationSingle todayYear "" = error $ "Typography.dateDurationSingle: passed an empty string year to update, with current year " ++ show todayYear
dateDurationSingle todayYear oldYear
  | todayYear < C.minDateFirst    = error $ "Metadata.Date.dateDurationSingle: passed an absurdly old 'current' date: " ++ show todayYear ++ "; intended to update old year " ++ show todayYear
  | otherwise = let oldYearT = tshow oldYear
                    yearsSince  = todayYear - oldYear
                    yearsSinceT = formatIntWithCommas yearsSince
                in
                  if toInteger yearsSince < toInteger C.minDuration || oldYear < C.minDateFirst then Str oldYearT else
                    Span ("", ["date-range"], []) [Str oldYearT,
                                                   Subscript [Span ("", [], [("title", oldYearT`T.append`" was "`T.append`yearsSinceT`T.append`" years ago.")]) [Str (yearsSinceT`T.append`"ya")]]
                                                  ]

-- Do not insert age subscripts into visible URLs, DOIs/arXiv IDs, decimals,
-- YYYY.MM.DD, "p. 1547", "365:1978–1980" or "379 (9826): 1630–1640".
nonDateRegex :: Regex
nonDateRegex = makeRegex ("[Hh]ttps?://[^[:space:]<>]+" <>
                          "|[12][0-9]{3}(\\.[0-9]+)+|[0-9]+\\.[12][0-9]{3}\\b" <>
                          "|\\b([Pp]p?\\.[  ]*|[0-9]+[  ]*\\([0-9]+\\):[  ]*)[12][0-9]{3}([-–][12][0-9]{3})?\\b" <>
                          "|\\b[0-9]{1,3}:[12][0-9]{3}[-–][12][0-9]{3}\\b" :: T.Text)

-- match hyphen/EN-DASH-separated comma-less years from 1501--2999, or full dates 1501-01-01--2999-12-31:
-- attempt to exclude any currency amounts (not guaranteed to work)
-- Tested in `Config.Typography.dateRangeDurationTestCases`
dateRangeRegex, dateFullRangeRegex, singleYearRegex :: Regex
dateRangeRegex     = makeRegex ("(.*)([12][0-9][0-9][0-9])()(--?|–)([12][0-9][0-9][0-9])()(.*)" :: T.Text)
dateFullRangeRegex = makeRegex ("([^~#×€¢¥£\\$]*)([12][0-9][0-9][0-9]-[0-9][0-9](-[0-9][0-9])?)(--?|–)([12][0-9][0-9][0-9]-[0-9][0-9](-[0-9][0-9])?)([^~p×€¢¥£\\$]*)" :: T.Text)
singleYearRegex    = makeRegex ("(.*[^~#0-9-–×€¢¥£\\$])([12][0-9][0-9][0-9])([^0-9-s–’p][^#×€¢¥£\\$]*)" :: T.Text)

dateRangeDurationTestCasesTestsuite :: [(Int, Inline, Inline, Inline)]
dateRangeDurationTestCasesTestsuite = filter (\(_,_,expected',actual) -> expected' /= actual) $
                                      map (\(y,s,expected) -> (y, s, expected, dateRangeDuration y s)) C.dateRangeDurationTestCases
