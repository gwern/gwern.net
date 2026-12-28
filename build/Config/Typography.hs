{-# OPTIONS_GHC -fomit-interface-pragmas #-}
{-# LANGUAGE OverloadedStrings #-}

module Config.Typography (completionMap, confidenceMap, cycleCount, dateRangeDurationTestCases, dateSuffix, essayCompletionMap, lowercaseUnicode,
                          maxDateSecond, minDateFirst, minDuration, minRange, surnameFalsePositivesWhiteList, titlecaseCommonErrors, titleCaseTestCases) where

import Data.Maybe (fromMaybe)
import qualified Data.Text as T (Text)
import Numeric.Natural (Natural)

import Text.Pandoc (Inline(Span, Str, Subscript, Superscript))

import Count (mkCount, Count)
import Utils (setLike)

import qualified Config.Metadata.Misc as Fields (confidenceDisplay, statusDisplay)

-- handle cases like 'Foo 1956/1999', 'Foo in press', 'Foo 1999a':
-- Testing: none (can't think of any nontrivial properties which can be tested outside of the unit-tests)
dateSuffix :: T.Text
dateSuffix = "([12][0-9][0-9][0-9][a-z]?|[12][0-9][0-9][0-9]/[12][0-9][0-9][0-9]|in press)"

-- sourced from /lorem#unicode-characters - this *should* be pretty much all the lowercase Unicode characters which might turn up in a surname:
-- Testing: unique characters
lowercaseUnicode :: T.Text
lowercaseUnicode = "-azØàáâãäåæçèéêëìíîïðñòóôõöøùúûüýāăąćčēęěğīİıłńņŋōŏőœřśŠšūŮůźžƆǎǐǔǿșɔəʒίαγδεηθλμνοπρστυφχψωϩавгдежзийклмнопрстухцщыьэюяḥṇṣ’"

-- Testing: unique pairs, unique keys, non-empty keys, and values parse as integer percentages 0–100 for all 3 config lists
completionMap, essayCompletionMap, confidenceMap :: [(T.Text,T.Text)]
completionMap = essayCompletionMap ++ confidenceMap
essayCompletionMap = setLike $ map Fields.statusDisplay [minBound..maxBound]
confidenceMap = setLike $ map Fields.confidenceDisplay [minBound..maxBound]

-- rewrites for mangled spans by the title-case transform:
-- Testing: unique pairs, unique keys, no cycles
titlecaseCommonErrors :: [(T.Text, T.Text)]
-- NOTE: `Class=` is lowercased first, separately (`Typography.titlecase'`), so that these rules do not need a `Class=` variant each & can be applied in any order.
-- Testing: order-independence (`Test.rewriteListsUnordered`)
titlecaseCommonErrors = setLike [("<span class=\"Smallcaps\">", "<span class=\"smallcaps\">"), ("<span class=\"SMallcaps\">", "<span class=\"smallcaps\">")
                                       , ("=\"Logotype-tex\">", "=\"logotype-tex\">"), ("=\"Logotype-Latex\">", "=\"logotype-latex\">"), ("<span class=\"Logotype-Tex\">", "<span class=\"logotype-tex\">")
                                       , ("class=\"Cite\"", "class=\"cite\""), ("Cite-author", "cite-author"), ("Cite-Author", "cite-author"), ("Cite-date", "cite-date"), ("Cite-Date", "cite-date"), ("Cite-joiner", "cite-joiner")
                                       , ("<span class=\"Date-Range\">", "<span class=\"date-range\">")
                                       , ("<span class=\"Poem\"", "<span class=\"poem\""), ("<div class=\"Poem\"", "<div class=\"poem\"")
                                       , ("<span class=\"Editorial\"","<span class=\"editorial\""), ("<span class='Editorial'","<span class='editorial'"), ("<span class=Editorial","<span class=editorial"), ("<span class=EDITORIAL","<span class=editorial"), ("<span class=\"EDITORIAL\"","<span class=\"editorial\"")
                                       , ("<span class=\"SUbsup\">", "<span class=\"subsup\">") ]


-- how many 1–n we want to generate `<hr>` versions of, to let us cycle ruler stylings instead of using a single ruler appearance everywhere.
cycleCount :: Count
cycleCount = fromMaybe (error "Config.Typography.cycleCount must be positive") (mkCount 3)

-- Testing: unique keys
titleCaseTestCases :: [(T.Text, T.Text)]
titleCaseTestCases = setLike [
  ("‘Two Truths and a Lie’ As a Class-participation Activity", "‘Two Truths and a Lie’ As a Class-Participation Activity")
            , ("end-to-end testing", "End-To-End Testing")
            , ("mother-in-law", "Mother-In-Law")
            , ("state-of-the-art technology", "State-Of-The-Art Technology")
            , ("x-ray", "X-Ray")
            , ("e-commerce", "E-Commerce")
            , ("senolytics restore α-Klotho in β-cells via TGF-β", "Senolytics Restore α-Klotho in β-Cells via TGF-β")
            , ("co-worker", "Co-Worker")
            , ("self-esteem", "Self-Esteem")
            , ("long-term plan", "Long-Term Plan")
            , ("high-quality product", "High-Quality Product")
            , ("no hyphen here", "No Hyphen Here")
            , ("double--hyphen", "Double--Hyphen")
            , ("--leading hyphen", "--Leading Hyphen")
            , ("trailing hyphen--", "Trailing Hyphen--")
            , ("hyphen-at-both-ends-", "Hyphen-At-Both-Ends-")
            , ("", "")
            , ("-", "-")
            , ("a-b-c-d-e-f", "A-B-C-D-E-F")
            , ("first-class mail", "First-Class Mail")
            , ("well-being", "Well-Being")
            , ("123-456", "123-456")
            , ("abc-def-123", "Abc-Def-123")
            , ("-start with hyphen", "-Start With Hyphen")
            , ("end with hyphen-", "End With Hyphen-")
            , ("hyphen--in--middle", "Hyphen--In--Middle")
            , ("test-case", "Test-Case")
            , ("test---case", "Test---Case")
            , ("test-Case", "Test-Case")
            , ("Test-case", "Test-Case")
            , ("TEST-CASE", "TEST-CASE")
            , ("West ‘has Not Recovered’", "West ‘Has Not Recovered’")
            , ("West 'has Not Recovered'", "West 'Has Not Recovered'")
            , ("West \"has Not Recovered\"", "West \"Has Not Recovered\"")
            , ("West “has Not Recovered”", "West “Has Not Recovered”")
            , ("Did I get Sam Altman fired from OpenAI?: Nathan\8217s red-teaming experience, noticing how the board was not aware of GPT-4 jailbreaks & had not even tried GPT-4 prior to its early release", "Did I Get Sam Altman Fired from OpenAI?: Nathan\8217s Red-Teaming Experience, Noticing How the Board Was Not Aware of GPT-4 Jailbreaks & Had Not Even Tried GPT-4 prior to Its Early Release")
            , ("Foo's bar", "Foo's Bar")
            , ("Foo’s bar", "Foo’s Bar")
            , ("Foo'Bar", "Foo'Bar")
            , ("Foo' bar", "Foo' Bar")
            , ("Foo's", "Foo's")
            , ("Foo's Bar's", "Foo's Bar's")
            , ("Foo'Bar's", "Foo'Bar's")
            , ("Foo'Bar's Baz", "Foo'Bar's Baz")
            , ("'foo bar'", "'Foo Bar'")
            , ("'foo bar's'", "'Foo Bar's'")
            , ("'foo's bar'", "'Foo's Bar'")
            , ("'foo's bar's'", "'Foo's Bar's'")
            , ("'foo'bar's'", "'Foo'Bar's'")
            , ("foo-bar's", "Foo-Bar's")
            , ("foo-bar's baz", "Foo-Bar's Baz")
            , ("foo-bar's-baz", "Foo-Bar's-Baz")
            , ("foo'bar-baz", "Foo'Bar-Baz")
            , ("foo-bar's baz-qux", "Foo-Bar's Baz-Qux")
            , ("foo'bar-baz'qux", "Foo'Bar-Baz'Qux")
            , ("foo'bar's-baz'qux", "Foo'Bar's-Baz'Qux")
            , ("foo'bar's baz'qux", "Foo'Bar's Baz'Qux")
            , ("foo'bar's-baz qux", "Foo'Bar's-Baz Qux")
            , ("Fading Hip-Hop Mogul—who’s Been Buffeted by Charges of Sexual Assault—to Salvage", "Fading Hip-Hop Mogul—Who’s Been Buffeted by Charges of Sexual Assault—To Salvage")
            , ("Scarlett Johansson says she is \"shocked, angered\" over new ChatGPT voice", "Scarlett Johansson Says She Is \"Shocked, Angered\" over New ChatGPT Voice")
            , ("'something is wrong'", "'Something Is Wrong'")
            , ("Simpler doesn't mean what Tesla thinks it means", "Simpler Doesn't Mean What Tesla Thinks It Means")
            , ("Yes, But Can the Steam Engine Do This? [invention of sandwiches]", "Yes, But Can the Steam Engine Do This? [Invention of Sandwiches]")
            , ("a janken (rock-paper-scissors) playing robot", "A Janken (Rock-Paper-Scissors) Playing Robot")
            -- inline HTML tags must pass through verbatim, while the text around them is still title-cased:
            , ("leukemia among survivors: <span class=\"date-range\" title=\"The date range 1950–2001 lasted 51 years.\">1950<span class=\"subsup\"><sub>51</sub><sup>–</sup></span>2001</span> data", "Leukemia among Survivors: <span class=\"date-range\" title=\"The date range 1950–2001 lasted 51 years.\">1950<span class=\"subsup\"><sub>51</sub><sup>–</sup></span>2001</span> Data")
            , ("more than <span class=\"inflation-adjusted\" data-year-original=\"2014\" data-amount-current=\"268.02\">$268</span> million", "More Than <span class=\"inflation-adjusted\" data-year-original=\"2014\" data-amount-current=\"268.02\">$268</span> Million")
            , ("∏<span class=\"subsup\"><sub><em>n</em> = 1</sub><sup>566</sup></span> odds", "∏<span class=\"subsup\"><sub><em>n</em> = 1</sub><sup>566</sup></span> Odds")
            , ("a <span title=\"if x > y\">big</span> test", "A <span title=\"if x > y\">big</span> Test")
              ]

-- Testing: unique list
surnameFalsePositivesWhiteList :: [T.Text]
surnameFalsePositivesWhiteList = setLike ["Et", "et", "Al", "al", "Accurate", "Aesthetics", "Africa", "After", "Alert", "America", "An", "Apr",
                                  "April", "At", "Atari", "Atlas", "August", "Aug", "Autumn", "Before", "British", "Challenge", "Chat",
                                  "Codex", "Cohort", "Commodore", "Competition", "Considered", "Copyright", "Counterfactual", "Crypto",
                                  "Daily", "Dear", "Dec", "December", "Diaries", "Differences", "Early", "Enterprise", "Esthetics", "Evolution",
                                  "Expo", "Fair", "Fall", "Fanime", "Fanimecon", "Feb", "February", "First", "For", "Friday", "Impacts",
                                  "Jan", "January", "Jul", "July", "June", "Last", "Late", "Library", "Making", "Mar", "March", "May",
                                  "Memoirs", "Monday", "Monthly", "Ms", "Nov", "November", "Oct", "October", "Original", "Otakon", "Our",
                                  "Ours", "Over", "Predicting", "Reviews", "Sample", "Saturday", "Sci", "Security", "Sep", "September",
                                  "Since", "Spring", "Standard", "Statistics", "Suisse", "Summer", "Sunday", "Surface", "Survey",
                                  "Syntheses", "Than", "The", "Then", "Things", "Throughout", "Thursday", "Tuesday", "Until", "Wednesday", "Weekly",
                                  "Winter", "Writing", "Year", "Yearly", "Zilch", "In", "Judging", "From", "Experiment",
                                  "Between", "Caseness", "Goodbye", "By", "Around", "Christmas", "One", "Wars", "Michigan", "Act", "Circa",
                                  "Horizon", "Study", "Alamos", "Dover", "War", "London", "York", "Paris", "Berlin", "Francisco", "As", "Why",
                                  "Indicators", "China", "China’s", "Books", "During", "Halloween", "Sweden", "Norway", "Finland", "Suicides",
                                  "Camps", "Tamala", "Math", "States", "Uniqueness", "On", "LessWrong", "Lesswrong", "Chemistry"
                                 , "Physics", "Literature", "Biology", "Medicine", "Peace", "Economics", "Japan", "Building", "Papers"
                                 , "It’s", "It's", "s", "Republicans’", "Republicans", "Democrats’", "Democrats", "About", "Rendering"
                                 , "Publications", "Instructions", "That", "England", "Some", "Online", "Manifest", "Easter", "Was", "Results"]


minRange, minDuration :: Natural
maxDateSecond, minDateFirst :: Int
minRange = 4
minDuration = 11
maxDateSecond = 2100 -- the latest serious AD year I see on Gwern.net currently seems to be '2561 AD', from Charles Stross’s "USENIX 2011 Keynote: Network Security in the Medium Term, 2061–2561 AD" talk. But dates past 2100 AD are too rare to care about, and much more likely to be an ordinary number
minDateFirst = 1501 -- too many ordinary numbers <1,500 which are not comma-separated

-- Testing: unique list
dateRangeDurationTestCases :: [(Int, Inline, Inline)]
dateRangeDurationTestCases = setLike [
  (2024, Str "(1) 400 patients studied from 1984\8211\&1987, expanded to 500, also tested 1984\8211\&1987"
    , Span ("",[],[]) [Span ("",[],[]) [Str "(1) 400 patients studied from ",Span ("",["date-range"],[("title","The date range 1984\8211\&1987 lasted 3 years, ending 37 years ago.")]) [Str "1984",Str "\8211",Str "1987",Subscript [Span ("",[],[("title","1987 was 37 years ago.")]) [Str "37ya"]]],Str ", expanded to 500, also tested "],Span ("",["date-range"],[("title","The date range 1984\8211\&1987 lasted 3 years, ending 37 years ago.")]) [Str "1984",Str "\8211",Str "1987",Subscript [Span ("",[],[("title","1987 was 37 years ago.")]) [Str "37ya"]]]]
    )
  , (1987, Str "(2) 401 patients studied from 1984\8211\&1987, expanded to 500, also tested 1984\8211\&1987"
    , Str "(2) 401 patients studied from 1984\8211\&1987, expanded to 500, also tested 1984\8211\&1987"
    )
  , (2000, Str "(3) 402 patients studied from 1984\8211\&1987, expanded to 500, also tested 1984\8211\&1987"
    , Span ("",[],[]) [Span ("",[],[]) [Str "(3) 402 patients studied from ",Span ("",["date-range"],[("title","The date range 1984\8211\&1987 lasted 3 years, ending 13 years ago.")]) [Str "1984",Str "\8211",Str "1987",Subscript [Span ("",[],[("title","1987 was 13 years ago.")]) [Str "13ya"]]],Str ", expanded to 500, also tested "],Span ("",["date-range"],[("title","The date range 1984\8211\&1987 lasted 3 years, ending 13 years ago.")]) [Str "1984",Str "\8211",Str "1987",Subscript [Span ("",[],[("title","1987 was 13 years ago.")]) [Str "13ya"]]]]
    )
  , (2010, Str "(4) 403 1984\8211\&1987"
    , Span ("",[],[]) [Str "(4) 403 ",Span ("",["date-range"],[("title","The date range 1984\8211\&1987 lasted 3 years, ending 23 years ago.")]) [Str "1984",Str "\8211",Str "1987",Subscript [Span ("",[],[("title","1987 was 23 years ago.")]) [Str "23ya"]]]]
    )
  , (1980, Str "(5) 404 1984\8211\&1986"
    , Str "(5) 404 1984\8211\&1986"
    )
  , (2025, Str "(6) foo 2019-2024"
    , Span ("",[],[]) [Str "(6) foo ",Span ("",["date-range"],[("title","The date range 2019\8211\&2024 lasted 5 years.")]) [Str "2019",Span ("",["subsup"],[]) [Subscript [Str "5"], Superscript [Str "\8211"]],Str "2024"]])
  , (2025, Str "(7) foo 2019-2019"
    , Str "(7) foo 2019-2019")
  , (2025, Str "(8) foo 2019-2025"
    , Span ("",[],[]) [Str "(8) foo ",Span ("",["date-range"],[("title","The date range 2019\8211\&2025 lasted 6 years.")]) [Str "2019",Span ("",["subsup"],[]) [Subscript [Str "6"], Superscript [Str "\8211"]],Str "2025"]])
  , (2025, Str "(9) foo 2019-2563"
    , Str "(9) foo 2019-2563")
  , (2025, Str "(10) foo 2563-2560"
    , Str "(10) foo 2563-2560")
  , (1980, Str "(11) foo 1941-1962"
    , Span ("",[],[]) [Str "(11) foo ",Span ("",["date-range"],[("title","The date range 1941\8211\&1962 lasted 21 years, ending 18 years ago.")]) [Str "1941",Span ("",["subsup"],[]) [Subscript [Str "21"], Superscript [Str "\8211"]],Str "1962",Subscript [Span ("",[],[("title","1962 was 18 years ago.")]) [Str "18ya"]]]]
    )
  , (2000,  Str "(12) 405 patients tested 1984-01-01--1987-01-01"
    , Span ("",[],[]) [Str "(12) 405 patients tested ",Span ("",["date-range"],[("title","The date range 1984-01-01\8211\&1987-01-01 lasted 3 years (1,097 days), ending 13 years ago.")]) [Str "1984-01-01",Str "\8211",Str "1987-01-01",Subscript [Span ("",[],[("title","1987-01-01 was 13 years ago.")]) [Str "13ya"]]]]
    )
  , (2024, Str "1. (13) WII was 1939--1945, or more specifically, 1939-09-01--1945-09-02."
    , Span ("",[],[]) [Str "1. (13) WII was ",Span ("",["date-range"],[("title","The date range 1939\8211\&1945 lasted 6 years, ending 79 years ago.")]) [Str "1939",Span ("",["subsup"],[]) [Subscript [Str "6"], Superscript [Str "\8211"]],Str "1945",Subscript [Span ("",[],[("title","1945 was 79 years ago.")]) [Str "79ya"]]],Span ("",[],[]) [Str ", or more specifically, ",Span ("",["date-range"],[("title","The date range 1939-09-01\8211\&1945-09-02 lasted 6 years (2,194 days), ending 79 years ago.")]) [Str "1939-09-01",Span ("",["subsup"],[]) [Subscript [Str "6y"], Superscript [Str "\8211"]],Str "1945-09-02",Subscript [Span ("",[],[("title","1945-09-02 was 79 years ago.")]) [Str "79ya"]]],Str "."]]
    )
  , (2024, Str "2. (14) WII was 1939-01-01--1939-06-06"
    , Span ("",[],[]) [Str "2. (14) WII was ",Span ("",["date-range"],[("title","The date range 1939-01-01\8211\&1939-06-06 lasted 157 days, ending 85 years ago.")]) [Str "1939-01-01",Str "\8211",Str "1939-06-06",Subscript [Span ("",[],[("title","1939-06-06 was 85 years ago.")]) [Str "85ya"]]]]
    )
  , (2024, Str "3. (15) WII was 1939-01-01--1946-06-06"
    , Span ("",[],[]) [Str "3. (15) WII was ",Span ("",["date-range"],[("title","The date range 1939-01-01\8211\&1946-06-06 lasted 7 years (2,714 days), ending 78 years ago.")]) [Str "1939-01-01",Span ("",["subsup"],[]) [Subscript [Str "7y"], Superscript [Str "\8211"]],Str "1946-06-06",Subscript [Span ("",[],[("title","1946-06-06 was 78 years ago.")]) [Str "78ya"]]]]
    )
  , (2024, Span ("", ["date-range"], []) [Str "(16) 4. 1945-1946"]
    , Span ("",[],[]) [Str "(16) 4. ",Span ("",["date-range"],[("title","The date range 1945\8211\&1946 lasted 1 year, ending 78 years ago.")]) [Str "1945",Str "\8211",Str "1946",Subscript [Span ("",[],[("title","1946 was 78 years ago.")]) [Str "78ya"]]]]
    )
  , (2024, Span ("", ["date-range"], []) [Str "(17) 5. 2001-01-01-2005-08-19"]
    , Span ("",[],[]) [Str "(17) 5. ",Span ("",["date-range"],[("title","The date range 2001-01-01\8211\&2005-08-19 lasted 4 years (1,692 days), ending 19 years ago.")]) [Str "2001-01-01",Span ("",["subsup"],[]) [Subscript [Str "4y"], Superscript [Str "\8211"]],Str "2005-08-19",Subscript [Span ("",[],[("title","2005-08-19 was 19 years ago.")]) [Str "19ya"]]]]
    )
  , (2024, Str "(18) The new program launched in 1980. 400 patients studied from 1984\8211\&1987, expanded to 500, also tested 1984-02-10\8211\&1987-11-30"
    , Span ("",[],[]) [Str "(18) The new program launched in ",Span ("",["date-range"],[]) [Str "1980",Subscript [Span ("",[],[("title","1980 was 44 years ago.")]) [Str "44ya"]]],Span ("",[],[]) [Str ". 400 patients studied from ",Span ("",["date-range"],[("title","The date range 1984\8211\&1987 lasted 3 years, ending 37 years ago.")]) [Str "1984",Str "\8211",Str "1987",Subscript [Span ("",[],[("title","1987 was 37 years ago.")]) [Str "37ya"]]],Span ("",[],[]) [Str ", expanded to 500, also tested ",Span ("",["date-range"],[("title","The date range 1984-02-10\8211\&1987-11-30 lasted 3 years (1,390 days), ending 37 years ago.")]) [Str "1984-02-10",Str "\8211",Str "1987-11-30",Subscript [Span ("",[],[("title","1987-11-30 was 37 years ago.")]) [Str "37ya"]]]]]]
    )
  , (2024, Str "(19) Test 1,850. Bar 1,900-2,000"
    , Str "(19) Test 1,850. Bar 1,900-2,000"
    )
  , (2024, Str "(20) Test 2,850. Bar 1,900-2000"
    , Str "(20) Test 2,850. Bar 1,900-2000"
    )
  , (2024, Str "(21) Test 3,850. Bar 1900-2,000"
    , Str "(21) Test 3,850. Bar 1900-2,000"
    )
  , (2024, Str "(22) Hirohito reigned 1926–1989."
    , Span ("",[],[]) [Str "(22) Hirohito reigned ",Span ("",["date-range"],[("title","The date range 1926\8211\&1989 lasted 63 years, ending 35 years ago.")]) [Str "1926",Span ("",["subsup"],[]) [Subscript [Str "63"], Superscript [Str "\8211"]],Str "1989",Subscript [Span ("",[],[("title","1989 was 35 years ago.")]) [Str "35ya"]]],Str "."]
    )
  , (2025, Str "(23) The first atomic bombing to surrender speech interval was 1945-08-06–1945-08-15."
    , Span ("",[],[]) [Str "(23) The first atomic bombing to surrender speech interval was ",Span ("",["date-range"],[("title","The date range 1945-08-06\8211\&1945-08-15 lasted 10 days, ending 80 years ago.")]) [Str "1945-08-06",Str "\8211",Str "1945-08-15",Subscript [Span ("",[],[("title","1945-08-15 was 80 years ago.")]) [Str "80ya"]]],Str "."]
    )
  , (2024, Str "(24) Hirohito reigned 1926-01–1989-05."
    , Span ("",[],[]) [Str "(24) Hirohito reigned ",Span ("",["date-range"],[("title","The date range 1926-01\8211\&1989-05 lasted 63 years (23,132 days), ending 35 years ago.")]) [Str "1926-01",Span ("",["subsup"],[]) [Subscript [Str "63y"], Superscript [Str "\8211"]],Str "1989-05",Subscript [Span ("",[],[("title","1989-05 was 35 years ago.")]) [Str "35ya"]]],Str "."]
    )
  , (2024, Str "(25) William Shakespeare lived 1564-04--1616-04, dying in the Jacobean era."
    , Span ("",[],[]) [Str "(25) William Shakespeare lived ",Span ("",["date-range"],[("title","The date range 1564-04\8211\&1616-04 lasted 52 years (18,994 days), ending 408 years ago.")]) [Str "1564-04",Span ("",["subsup"],[]) [Subscript [Str "52y"], Superscript [Str "\8211"]],Str "1616-04",Subscript [Span ("",[],[("title","1616-04 was 408 years ago.")]) [Str "408ya"]]],Str ", dying in the Jacobean era."]
    )
  ,(2024, Str "(26) a good book costs $1541 to print in the medieval era"
        , Str "(26) a good book costs $1541 to print in the medieval era"
        )
  , (2020, Str "(27) a good book costs $1543--$1601 to print in the medieval era"
    , Str "(27) a good book costs $1543--$1601 to print in the medieval era"
    )
  , ( 2019, Str "(28) a good book costs $1542--1600 to print in the medieval era"
    , Str "(28) a good book costs $1542--1600 to print in the medieval era"
    )
  , ( 2019, Str "(28.5) a good book costs $1,542--1,600 to print in the medieval era"
    , Str "(28.5) a good book costs $1,542--1,600 to print in the medieval era"
    )
  , (2024, Str "(29) It is now the 2000s. But as a date range, does that mean 2000, 2009, or maybe a mean date like 2004? And if that means any of those, what does 1900s mean?"
    , Span ("",[],[]) [Span ("",[],[]) [Span ("",[],[]) [Str "(29) It is now the 2000s. But as a date range, does that mean ",Span ("",["date-range"],[]) [Str "2000",Subscript [Span ("",[],[("title","2000 was 24 years ago.")]) [Str "24ya"]]],Str ", "],Span ("",["date-range"],[]) [Str "2009",Subscript [Span ("",[],[("title","2009 was 15 years ago.")]) [Str "15ya"]]],Str ", or maybe a mean date like "],Span ("",["date-range"],[]) [Str "2004",Subscript [Span ("",[],[("title","2004 was 20 years ago.")]) [Str "20ya"]]],Str "? And if that means any of those, what does 1900s mean?"]
    )
  , (2024, Str "(30) So, in 2020, the Leela team raced to train larger networks. She sourced compute from corporate donors and friends’ GTX 1070s."
    , Span ("",[],[]) [Str "(30) So, in ",Str "2020",Str ", the Leela team raced to train larger networks. She sourced compute from corporate donors and friends\8217 GTX 1070s."]
    )
  , (1996, Str "(31) he wrote a history of the 1920’s called"
    , Str "(31) he wrote a history of the 1920’s called"
    )
  , (1997, Str "(32) he wrote a history of the 1920s called"
    , Str "(32) he wrote a history of the 1920s called"
    )
  , (2025, Str "(33) Honors, #1029."
    , Str "(33) Honors, #1029."
    )
  , (2026, Str "(34) 1600px image"
    , Str "(34) 1600px image"
    )
  , (2027, Str "(35) Has not been published since 2001."
    , Span ("",[],[]) [Str "(35) Has not been published since ",Span ("",["date-range"],[]) [Str "2001",Subscript [Span ("",[],[("title","2001 was 26 years ago.")]) [Str "26ya"]]],Str "."]
    )
  , (2028, Str "We sampled ~1000 ZIP codes."
    , Str "We sampled ~1000 ZIP codes."
    )
  , (2029, Str "The malformed date range 1998–1998."
    , Span ("",[],[]) [Str "The malformed date range ",Span ("",["date-range"],[("title","The date range 1998\8211\&1998 lasted, ending 31 years ago.")]) [Str "1998",Str "\8211",Str "1998",Subscript [Span ("",[],[("title","1998 was 31 years ago.")]) [Str "31ya"]]],Str "."]
    )
  , (2030, Str "The malformed date range 1900-1900."
    , Span ("",[],[]) [Str "The malformed date range ",Span ("",["date-range"],[("title","The date range 1900\8211\&1900 lasted, ending 130 years ago.")]) [Str "1900",Str "\8211",Str "1900",Subscript [Span ("",[],[("title","1900 was 130 years ago.")]) [Str "130ya"]]],Str "."]
    )
  , (2031, Str "Say, 1000 lines of code"
    , Str "Say, 1000 lines of code"
    )
  , (2032, Str "The date-range 2023-09-13–2023-12-31 was 110 days."
    , Str "The date-range 2023-09-13\8211\&2023-12-31 was 110 days."
    )
  , (2033, Str "The date-range 1995-10-04–1996-03-27 was NGE."
    , Span ("",[],[]) [Str "The date-range ",Span ("",["date-range"],[("title","The date range 1995-10-04\8211\&1996-03-27 lasted 176 days, ending 37 years ago.")]) [Str "1995-10-04",Str "\8211",Str "1996-03-27",Subscript [Span ("",[],[("title","1996-03-27 was 37 years ago.")]) [Str "37ya"]]],Str " was NGE."]
    )
  , (2025, Str "2020-09-27–2022-11-10", Str "2020-09-27–2022-11-10")
-- Arity regression: exercises dateRangeRegex (year-only) with trailing `after` text,
  -- confirming the two padding () groups still align with the seven captures.
  , (2024, Str "(36) arity check 1960-1980 end"
    , Span ("",[],[]) [Str "(36) arity check ",Span ("",["date-range"],[("title","The date range 1960\8211\&1980 lasted 20 years, ending 44 years ago.")]) [Str "1960",Span ("",["subsup"],[]) [Subscript [Str "20"], Superscript [Str "\8211"]],Str "1980",Subscript [Span ("",[],[("title","1980 was 44 years ago.")]) [Str "44ya"]]],Str " end"]
    )
  -- Negative: stranded `YYYY-MM-` (the Shakespeare bug) must NOT parse as a date component.
  -- Under the old regex this produced dateFirst="1984-01-" with trailing hyphen.
  , (2024, Str "(37) stranded 1984-01-\8211\&1987-01- end"
    , Str "(37) stranded 1984-01-\8211\&1987-01- end"
    )
  -- Negative: single-digit day `YYYY-MM-D` must NOT parse (was accepted by old [0-9]?[0-9]?).
  , (2024, Str "(38) shortday 1984-01-1\8211\&1987-01-1 end"
    , Str "(38) shortday 1984-01-1\8211\&1987-01-1 end"
    )
  -- Negative: 4-digit run `YYYY-MMDD` without day-hyphen must NOT parse
  -- (was accepted by old regex because [0-9]?[0-9]? greedily grabbed the DD digits).
  , (2024, Str "(39) nohyphen 1984-0101\8211\&1987-0101 end"
    , Str "(39) nohyphen 1984-0101\8211\&1987-0101 end"
    )
  -- Preserve text outside bounded matches: /danbooru lost both its quantities and final image ID.
  , (2026, Str "Danbooru2021 ~4.5T of 4.9m images with 162m tag instances (of 498k defined tags, ~32⧸image) covering Danbooru uploads 2005-05-24–2021-12-31 (final ID: #5,020,995), providing the image files & a JSONL export of the metadata."
    , Span ("",[],[]) [Str "Danbooru",Str "2021",Span ("",[],[]) [Str " ~4.5T of 4.9m images with 162m tag instances (of 498k defined tags, ~32⧸image) covering Danbooru uploads ",Span ("",["date-range"],[("title","The date range 2005-05-24–2021-12-31 lasted 16 years (6,066 days), ending 5 years ago.")]) [Str "2005-05-24",Span ("",["subsup"],[]) [Subscript [Str "16y"], Superscript [Str "–"]],Str "2021-12-31"],Str " (final ID: #5,020,995), providing the image files & a JSONL export of the metadata."]]
    )
  , (2024, Str "Released in 2001. ID #2002."
    , Span ("",[],[]) [Str "Released in ",Span ("",["date-range"],[]) [Str "2001",Subscript [Span ("",[],[("title","2001 was 23 years ago.")]) [Str "23ya"]]],Str ". ID #2002."]
    )
  , (2000, Str "Dates 1984-01-01–1987-01-01 provide context."
    , Span ("",[],[]) [Str "Dates ",Span ("",["date-range"],[("title","The date range 1984-01-01–1987-01-01 lasted 3 years (1,097 days), ending 13 years ago.")]) [Str "1984-01-01",Str "–",Str "1987-01-01",Subscript [Span ("",[],[("title","1987-01-01 was 13 years ago.")]) [Str "13ya"]]],Str " provide context."]
    )
  -- Multiple partial matches must recurse over their retained suffix instead of failing the arity check.
  , (2000, Str "~first 1984-01-01–1987-01-01 ~ second 1984-01-01–1987-01-01 #end"
    , Span ("",[],[]) [Str "~first ",Span ("",["date-range"],[("title","The date range 1984-01-01–1987-01-01 lasted 3 years (1,097 days), ending 13 years ago.")]) [Str "1984-01-01",Str "–",Str "1987-01-01",Subscript [Span ("",[],[("title","1987-01-01 was 13 years ago.")]) [Str "13ya"]]],Span ("",[],[]) [Str " ~ second ",Span ("",["date-range"],[("title","The date range 1984-01-01–1987-01-01 lasted 3 years (1,097 days), ending 13 years ago.")]) [Str "1984-01-01",Str "–",Str "1987-01-01",Subscript [Span ("",[],[("title","1987-01-01 was 13 years ago.")]) [Str "13ya"]]],Str " #end"]]
    )
  , (2024, Str "~2000 samples, #2001, 1600px, €2002."
    , Str "~2000 samples, #2001, 1600px, €2002."
    )
  -- /math-error: a multiplication sign between years must not truncate the intervening text.
  , (2026, Str "In 1951, [193,707,721 × 761,838,257,287.] See 1979, pg269–270."
    , Span ("",[],[]) [Span ("",[],[]) [Str "In ",Span ("",["date-range"],[]) [Str "1951",Subscript [Span ("",[],[("title","1951 was 75 years ago.")]) [Str "75ya"]]],Str ", [193,707,721 × 761,838,257,287.] See "],Span ("",["date-range"],[]) [Str "1979",Subscript [Span ("",[],[("title","1979 was 47 years ago.")]) [Str "47ya"]]],Str ", pg269–270."]
    )
--  , (2025, Str "when they were captured and learned of the successful bombing of Hiroshima on 1945-08 ", Str "when they were captured and learned of the successful bombing of Hiroshima on 1945-08 ") -- TODO (<=2025-09-25): should be fully date-adjusted
  ]

