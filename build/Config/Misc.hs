{-# LANGUAGE OverloadedStrings #-}
module Config.Misc where

import Count (lengthRange)
import Numeric.Natural (Natural)

import Data.Maybe (fromMaybe)
import qualified Data.Text as T (toLower, pack, head, takeWhile, Text)
import System.Directory (setCurrentDirectory, getHomeDirectory)
import System.IO.Unsafe (unsafePerformIO)

import Data.Time.Calendar (addDays, diffDays, toModifiedJulianDay, toGregorian, Day)
import Data.Time.Clock (getCurrentTime)
import Data.Time (utcToLocalTime, localDay, localTimeOfDay, getCurrentTimeZone, todHour)
import Data.Time.Format   (formatTime, defaultTimeLocale, parseTimeOrError)

import Utils (anyInfixT, anyPrefixT, setLike)

author, authorL :: T.Text
author = "Gwern"
authorL = T.toLower author

root :: FilePath
root = unsafePerformIO getHomeDirectory ++ "/wiki/"

cd :: IO ()
cd = setCurrentDirectory root

pageMetadataFieldsMandatory :: [String]
pageMetadataFieldsMandatory = setLike ["title", "description", "created", "status"]

pageTitleMaxWords, pageDescriptionMaxLength, pageDescriptionMinLength :: Natural
pageTitleMaxWords = 13
(pageDescriptionMinLength, pageDescriptionMaxLength) = lengthRange "page description" 20 650
-------------------
-- YAML METADATA --
-------------------
-- for documentation of valid metadata enumerations, see </style-guide#page-metadata>.
yamlValidStatuses, yamlValidConfidences, yamlValidCssExtensions :: [String]
yamlValidStatuses = setLike ["finished", "in progress", "draft", "notes", "abandoned", "obsolete"]
-- Kesselman estimative words + custom extensions. See: <https://en.wikipedia.org/wiki/Words_of_estimative_probability>
yamlValidConfidences = setLike ["certain", "highly likely", "likely", "possible", "unlikely"
                       , "highly unlikely", "remote", "impossible"
                       , "log", "emotional", "fiction"]
-- site-specific extensions:
yamlValidCssExtensions = setLike ["dark-mode", "dropcaps-not" -- "dropcap-not" is local, and "dropcaps-not" is the page-level
                         , "dropcaps-cheshire", "dropcaps-de-zs"
                         , "dropcaps-dropcat", "dropcaps-gene-wolfe", "dropcaps-goudy"
                         , "dropcaps-kanzlei", "dropcaps-yinit", "extract-not", "index"
                         , "reader-mode", "test-april-fools-2024", "test-april-fools-2025"
                         , "test-april-fools-2026", "test-christmas", "test-easter"
                         , "test-halloween", "toc-not", "interview"]

-- NOTE: all time operations are done in the local timezone, unless otherwise specified.
{-# NOINLINE currentYear #-}
currentYear :: Int
currentYear = unsafePerformIO $ do
    now <- getCurrentTime
    tz <- getCurrentTimeZone
    let localTime = utcToLocalTime tz now
    return $ (\(year,_,_) -> fromInteger year) . toGregorian . localDay $ localTime
currentYearS :: T.Text
currentYearS = T.pack (show currentYear) -- OK: `show`n number

lastYear :: Int
lastYear = currentYear - 1
lastYearS :: T.Text
lastYearS = T.pack (show lastYear) -- OK: `show`n number

todayDay :: IO Integer
todayDay = do
    now <- getCurrentTime
    tz <- getCurrentTimeZone
    return $ toModifiedJulianDay . localDay . utcToLocalTime tz $ now

{-# NOINLINE currentMonthAgo #-}
currentMonthAgo :: T.Text
currentMonthAgo = unsafePerformIO $ do
    now <- getCurrentTime
    tz <- getCurrentTimeZone
    let localTime = utcToLocalTime tz now
        today = localDay localTime
        monthAgo = addDays (negate $ toInteger isNewWithinNDays) today
    return $ T.pack $ formatTime defaultTimeLocale "%Y-%m-%d" monthAgo -- OK: `formatTime` produces a `String`

-- New generic function to format a day, relative to today, as 'YYYY-MM-DD' (`Text`, as every consumer compares it with, or stores it in, metadata dates)
dayStringFromToday :: Integer -> IO T.Text
dayStringFromToday offset = do
    now <- getCurrentTime
    tz <- getCurrentTimeZone
    let localTime = utcToLocalTime tz now
        localDay' = localDay localTime
        targetDay = addDays offset localDay'
    return $ T.pack $ formatTime defaultTimeLocale "%Y-%m-%d" targetDay -- OK: `Data.Time` formats to `String`

todayDayString :: IO T.Text
todayDayString = dayStringFromToday 0

{-# NOINLINE todayDayStringUnsafe #-}
todayDayStringUnsafe :: T.Text
todayDayStringUnsafe = unsafePerformIO $ dayStringFromToday 0

yesterdayDayString :: IO T.Text
yesterdayDayString = dayStringFromToday (-1)

{-# NOINLINE tomorrowDayStringUnsafe #-}
tomorrowDayStringUnsafe :: T.Text
tomorrowDayStringUnsafe = unsafePerformIO $ dayStringFromToday 1

-- | True when (later − earlier) > n days.
--   Example:  isOlderThan 90 "2025-01-01" "2025-06-02"  == True
isOlderThan :: Natural        -- ^ threshold in days
            -> String     -- ^ earlier date (YYYY-MM-DD)
            -> String     -- ^ later   date (YYYY-MM-DD)
            -> Bool
isOlderThan n earlier later =
    diffDays (toDay later) (toDay earlier) > toInteger n
-- | Parse YYYY-MM-DD, YYYY-MM, or YYYY into a Day.
--   Missing parts default to the first day of the period.
--     "1999"      -> 1999-01-01
--     "1999-05"   -> 1999-05-01
--     "1999-05-23"-> 1999-05-23
toDay :: String -> Day
toDay s = parseTimeOrError True defaultTimeLocale "%Y-%m-%d" padded
  where
    padded = case length s of
        4  -> s ++ "-01-01"  -- YYYY
        7  -> s ++ "-01"     -- YYYY-MM
        10 -> s              -- YYYY-MM-DD
        _  -> error $ "Config.Misc.toDay: bad date (by length): '" ++ show s ++ "'"

isNewWithinNDays :: Natural
isNewWithinNDays = 31 * 2

-- is the current time before 9AM & after midnight, suggesting a late-night operation being done after a day of work? If so, we probably want to adjust any dates
lateNight :: IO Bool
lateNight = do
  now <- getCurrentTime
  timezone <- getCurrentTimeZone
  let localTime = utcToLocalTime timezone now
      hour = todHour $ localTimeOfDay localTime
  return $ hour < 8

-- for Columns.hs:
listLengthMaxN :: Natural
listLengthMaxN = 75

-- LinkBacklinks:
sectionizeWhiteList :: [T.Text]
sectionizeWhiteList = setLike ["/danbooru2021#danbooru2018", "/danbooru2021#danbooru2019", "/danbooru2021#danbooru2020"]
sectionizeMinN :: Natural
sectionizeMinN = 3

-- generateBacklinks.hs:
backlinkBlackList :: T.Text -> Bool
backlinkBlackList "" = error "generateBacklinks.hs (Config.Misc): backlinkBlackList: Called with an empty string! This should never happen."
backlinkBlackList e
  | anyInfixT f ["/backlink/", "/link-bibliography/", "/similar/", "/private"] = True
  | anyPrefixT f ["$", "#", "!", "mailto:", "irc://", "\8383", "/doc/www/", "https://example.com"] = True
                   -- WARNING: do not filter out 'metadata/annotation' because that leads to empty databases & infinite loops
  | otherwise = False
  where f = if T.head e == '#' then e else T.takeWhile (/= '#') e -- drop anchors to avoid spurious mismatches eg. '/index#backlink-id-of-some-sort' would bypass a mere '"/index" `isSuffixOf`' check without this.

-- generateLinkbibliography.hs:
-- don't waste the user's time if the annotation is not heavily linked, as most are not, or if all the links are WP links:
mininumLinkBibliographyFragment :: Natural
mininumLinkBibliographyFragment = 3

userAgent :: T.Text
userAgent = "Mozilla/5.0 (X11; Ubuntu; Linux x86_64; rv:110.0) Gecko/20100101 Firefox/112.0"

-- Testing: unique keys
tooltipToMetadataTestcases :: [((T.Text,T.Text),(T.Text,T.Text,T.Text))]
tooltipToMetadataTestcases =
 setLike [(("","‘Title1 Title2's First Word Title3’, Foo et al 2020a"),    ("Title1 Title2's First Word Title3","Foo, et al","2020"))
      , (("","‘Title1 Title2’s First Word Title3’, Foo et al 2020a"), ("Title1 Title2’s First Word Title3","Foo, et al","2020"))
      , (("","'Title1 Title2’s First Word Title3', Foo et al 2020a"), ("Title1 Title2’s First Word Title3","Foo, et al","2020"))
      , (("","“Title1 Title2's First Word Title3”, Foo et al 2020a"), ("Title1 Title2's First Word Title3","Foo, et al","2020"))
      , (("","'Title1 Title2's First Word Title3', Foo & Bar 2020a"), ("Title1 Title2's First Word Title3","Foo, Bar","2020"))
      , (("","'Title1 Title2's First Word Title3', Foo 2020a"),       ("Title1 Title2's First Word Title3","Foo","2020"))
      , (("","'Title1 Title2's First Word Title3', John Smith 2020"), ("Title1 Title2's First Word Title3","John Smith","2020"))
      , (("","'Montaillou: The Promised Land of Error: chapter 2, the <em>domus</em>', Le Roy Ladurie 1978"), ("Montaillou: The Promised Land of Error: chapter 2, the <em>domus</em>", "Le Roy Ladurie", "1978"))
      , (("","'Meta-meta-blinker', Adam P. Goucher 2016-12-15"), ("Meta-meta-blinker", "Adam P. Goucher", "2016-12-15"))
      , (("","'Formal Theory of Creativity & Fun & Intrinsic Motivation (1990-2010)', Jurgen Schmidhuber 2010"), ("Formal Theory of Creativity & Fun & Intrinsic Motivation (1990-2010)", "Jurgen Schmidhuber", "2010"))
      , (("", "$5"),      ("","",""))
      , (("", "$20, 2g"), ("","",""))
      , (("","!W"),       ("","",""))
      , (("","₿20"),      ("","",""))
      , (("","'LaMDA: Language Models for Dialog Applications', Thoppilan?et?al?2022 (Original URL: https://arxiv.org/abs/2201.08239#google )"), ("","",""))
      , (("","'A', John Smith 2020"), ("","John Smith","2020"))
      , (("","klynch 2011"),     ("","","2011"))
      , (("","Foo 2020"),        ("", "Foo", "2020"))
      , (("","Foo 2020-06-12"),  ("", "Foo", "2020-06-12"))
      , (("","John Smith 2020"), ("", "John Smith", "2020"))
      , (("/doc/cs/css/2007-adobe-parametersforopeningpdffiles.pdf#page=5","Parameters for Opening PDF Files: You can open a PDF document with a command or URL that specifies exactly what to display (a named destination or specific page), and how to display it (using such characteristics as a specific view, scrollbars, bookmarks, annotations, or highlighting)"), ("Parameters for Opening PDF Files: You can open a PDF document with a command or URL that specifies exactly what to display (a named destination or specific page), and how to display it (using such characteristics as a specific view, scrollbars, bookmarks, annotations, or highlighting)", "", ""))
      ]

-- Testing: unique keys
cycleTestCases :: [([(Int, Int)], Bool)]
cycleTestCases = [ ([], False) -- no rules, no cycles
     , ([(1, 2)], False) -- one rule, no cycles
     , ([(1, 1)], True), ([(1, 2), (2, 3), (3, 4), (5, 5)], True), ([(1, 2), (2, 3), (4, 4), (5, 6)], True) -- self loop
     , ([(1, 2), (2, 3), (3, 4)], False) -- rules with no cycles
     , ([(1, 2), (2, 1)], True) -- simple cycle
     , ([(1, 2), (2, 3), (3, 1)], True) -- cycle with more than 2 nodes: where there is a cycle of nodes that all point to one another, but no node points to itself
     , ([(1, 2), (2, 3), (3, 4), (4, 1)], True) -- larger cycle
     , ([(1, 2), (2, 1), (3, 4), (4, 3), (5, 6), (6, 5)], True) -- Multiple disjoint cycles within a larger rule set
     , ([(1, 2), (1, 3), (2, 4), (2, 5), (3, 6), (3, 7)], False)
     , ([(1, 2), (2, 3), (4, 5), (5, 6)], False) -- separate set of rules, no cycles
     , ([(1, 2), (2, 3), (3, 1), (4, 5), (5, 6), (6, 4)], True) -- separate set of rules with cycles
     , ([(1, 2), (2, 3), (3, 2), (4, 5), (5, 4)], True) -- there is a cycle within subset of rules
     , ([(1, 2), (3, 4), (5, 6)], False) -- separate set of rules, no cycles
     , ([(1, 2), (1, 2), (2, 3), (2, 3)], False) -- repetition
     , ([(1, 2), (1, 3), (2, 4), (3, 4)], False) -- Multiple paths to the same node, but no cycles
     , ([(1, 2), (1, 3), (2, 4), (3, 4), (4, 1)], True) -- where there are multiple paths leading to a node that is part of a cycle.
     , ([(1, 1), (2, 2), (3, 3)], True) --where every node in the list points to itself (simple loop for every node)
     ]

-- convert a file extension like 'webm' to a human-readable name like 'WebM' (not always simply an upcase).
fileExtensionToEnglish :: T.Text -> T.Text
fileExtensionToEnglish ext = fromMaybe "" (lookup (T.takeWhile (/= '#') ext) extensionMapping)
  where extensionMapping = map (\(a,b) -> ("." <> a,b)) $ setLike [("json", "JSON"), ("jsonl", "JSON Lines"), ("opml", "OPML"), ("md", "Markdown")
                           , ("pdf", "PDF"), ("txt", "text"), ("xml", "XML"), ("R", "R code"), ("css", "CSS")
                           , ("hs", "Haskell"), ("js", "JavaScript"), ("patch", "patch"), ("sh", "Bash")
                           , ("php", "PHP"), ("conf", "configuration"), ("mp3", "MP3"), ("webm", "WebM")
                           , ("mp4", "MP4"), ("bmp", "bitmap"), ("gif", "GIF"), ("ico", "icon"), ("jpg", "JPG")
                           , ("png", "PNG"), ("svg", "SVG"), ("xcf", "XCF (GIMP)"), ("html", "HTML")
                           , ("csv", "CSV")
                           , ("dat", "data archive"), ("doc", "Word document"), ("docx", "Word document"), ("el", "Elisp")
                           , ("epub", "Epub"), ("ebt", "EBT document"), ("avi", "AVI video"), ("mkv", "video"),
                             ("gtx", "GTX text file"), ("htm", "HTML"), ("maff", "HTML archive"), ("mht", "HTML archive"),
                             ("ods", "OpenOffice spreadsheet"), ("odt", "OpenOffice doc")
                           , ("psd", "Photoshop"), ("py", "Python"), ("swf", "Flash"), ("tar", "tar archive"), ("tmpl", "HTML template")
                           , ("wasm", "WASM"), ("webp", "WebP"), ("otf", "font"), ("ttf", "font")
                           , ("woff", "font"), ("woff2", "font"), ("eot", "font")
                           , ("xls", "spreadsheet"), ("xlsx", "spreadsheet")
                           , ("xz", "XZ archive"), ("zip", "ZIP")
                           ]

-- What is a 'dangerous' file size? At what megabyte size should we warn readers about a file before they download it, eg. by uncollapsing & loading it?
-- We want to avoid those silly warnings like 'PDF (warning: 0.11MB)', since no one is ever going to decide to *not* read an interesting paper if it's only a few megabytes. And many webpages today think nothing of loading 10MB+ of assets, and no one demands warnings for those. So the pain point these days seems >10MB.
-- [NOTE: bump by 10%/year given <https://www.statista.com/statistics/995096/average-cellular-network-speed-in-the-us/> + <https://www.nngroup.com/articles/law-of-bandwidth/>]
minFileSizeWarning :: Natural
minFileSizeWarning = 17

-- how long should a URL's annotation's abstract be if we consider it worth marking as 'annotated' and thus showing the reader & transcluding it etc.?
minimumAnnotationLength :: Natural
minimumAnnotationLength = 250

-- Arxiv
--
-- 'significan✱' in Arxiv abstracts typically does not mean statistically-significant, but 'important' or 'large'; unfortunately,
-- this is puffery applied to every single advance, and in an Arxiv abstract, is meaningless.
-- NOTE: *ordered* (hence not a `setLike`): the specific phrases must be rewritten before the general deletions get to them,
-- or else eg. "a significant margin" → "a margin" rather than "a large margin", & "significantly" → "ly". The first rule listed is applied first.
-- Testing: unique keys; `arxivRewriteTestCases`
cleanArxivAbstracts :: [(T.Text, T.Text)]
cleanArxivAbstracts = reverse -- (`replaceMany` applies the *last* rule of a list first)
                       [ ("more significantly correlate", "more correlate")
                       , ("significantly yet smoothly", "substantially get smoothly")
                       , ("without significant overhead", "without much overhead")
                       , ("significant semantic complexity", "high semantic complexity")
                       , ("hugely significant", "important")
                       , ("more significant", "important")
                       , ("significant margin", "large margin")
                       , ("significant capital", "large capital")
                       , ("significant amount", "large amount")
                       , ("significant cost", "large cost")
                       , ("significant risk", "large risk")
                       , ("significance metric", "statistical-significance metric")
                       -- general deletions, longest first:
                       , (" significantly", ""), (" significance", ""), (" significant", "")
                      ]

-- Testing: unique keys, keys valid regexp; order-independence (`Test.rewriteListsUnordered`)
arxivAbstractRegexps, arxivAbstractFixedRewrites :: [(T.Text,T.Text)]
arxivAbstractRegexps = setLike [("\\\\citep?\\{([[:graph:]]*)\\}", "(\\texttt\\{\\1})")
                       , ("\\\\citep?\\{([[:graph:]]*, ?[[:graph:]]*)\\}", "(\\texttt\\{\\1})")
                       , ("\\\\citep?\\{([[:graph:]]*, ?[[:graph:]]*, ?[[:graph:]]*)\\}", "(\\texttt\\{\\1})")
                       , ("\\\\citep?\\{([[:graph:]]*, ?[[:graph:]]*, ?[[:graph:]]*, ?[[:graph:]]*)\\}", "(\\texttt\\{\\1})")
                       , ("(\\{\\lambda})", "(λ)")
                       ]
-- NOTE: *ordered* (hence not a `setLike`): an Arxiv abstract can contain any of '%', '\%', or '$\%$', and a bare '%' starts a LaTeX
-- comment; so we first normalize them all to '%' (and drop a commented-out sentence start), and only then escape every '%' once.
-- (In a random order, this either left percentages unescaped, or double-escaped them.) The first rule listed is applied first.
-- Testing: unique keys; `arxivRewriteTestCases`
arxivAbstractFixedRewrites = reverse -- (`replaceMany` applies the *last* rule of a list first)
                             [ ("$\\%$", "%"), ("\\%", "%"), ("%we", "We"), ("%", "\\%")
                             , ("\n  ", "\n\n"), (",\n", ", "), ("~", " \\sim"), ("(the teacher})", "(the teacher)")
                             , ("\\{Born-Again Networks (BANs)", "**Born-Again Networks (BANs)**")
                             , (" #", " \\#"), ("\\sigma\\ ", "σ "), (" \\& ", " & ")]

-- Test-cases for the 2 ordered lists above: `(list, input, output)`, where `False` = `arxivAbstractFixedRewrites` & `True` = `cleanArxivAbstracts`.
arxivRewriteTestCases :: [(Bool, T.Text, T.Text)]
arxivRewriteTestCases = [ (False, "50% of runs, 10\\% of cost, and $\\%$ signs", "50\\% of runs, 10\\% of cost, and \\% signs")
                        , (False, "%we show that", "We show that")
                        , (False, "A & B, with \\sigma\\ = 1 \\& n ~ 5", "A & B, with σ = 1 & n  \\sim 5")
                        , (True, "a significantly better result", "a better result")
                        , (True, "by a significant margin", "by a large margin")
                        , (True, "is more significant than", "is important than")
                        , (True, "which more significantly correlate with", "which more correlate with")
                        , (True, "the significance metric of significance", "the statistical-significance metric of")
                        , (True, "without significant overhead or significant cost", "without much overhead or large cost")
                        ]

-- what keys are permitted in the key-value fields of GTX files?
gtxKeyValueKeyNames :: [T.Text]
gtxKeyValueKeyNames = setLike ["id", "doi", "title", "description", "created", "modified"
                      , "status", "importance", "confidence", "css-extension", "invert", "backlink"
                      , "placeholder", "index", "thumbnail", "thumbnail-text", "thumbnail-css"]
