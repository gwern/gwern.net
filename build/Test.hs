-- see </style-guide-code#gwernnet-testing>

{-# LANGUAGE OverloadedStrings #-}
module Test (exitIfRed, testAll) where

import Control.Exception (try, SomeException)
import Control.Monad (unless, when)
import Data.Char (isAlpha, isAlphaNum, isAsciiLower, isDigit, isLower)
import Data.Either (lefts)
import Data.List (isPrefixOf, partition)
import qualified Data.Map.Strict as M (elems, keys, lookup, toList)
import Data.Maybe (isJust)
import qualified Data.Set as S (toList)
import qualified Data.Text as T (all, any, drop, dropEnd, dropWhileEnd, elem, filter, head, intersperse, isInfixOf, isPrefixOf, length, lines, map, null,
                                 replace, replicate, tail, takeWhileEnd, toLower, unlines, unpack, words, Text)
import qualified Data.Text.IO as TIO (readFile)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Control.Concurrent.Async (concurrently_, mapConcurrently_)

import Text.Regex.Base.RegexLike (makeRegexM)

import Network.URI (uriPath, uriScheme)

import Text.Pandoc (nullAttr, nullMeta, topDown, Block(BlockQuote, BulletList, Div, Para), Inline(Link, Note, Span, Str), Pandoc(Pandoc))

import Annotation (testGuessAuthorDate)
import Annotation.Video (videoTest)
import Cycle (isCycleLess)
import qualified Cycle (testCycleDetection)
import GenerateSimilar (generateSimilarTestSuite)
import Inflation (testInflation)
import Interwiki (interwikiCycleTestSuite, interwikiTestSuite, isWPArticle, isWPDisambig)
import LinkArchive (checkArchiveMetadata, readArchiveMetadata, readArchiveRows, testLinkRewrites, testLinkRewritesHTML)
import LinkIcon (linkIconTest)
import LinkID (isValidID, referenceIndex, url2ID)
import LinkLive (linkLiveHeadersTest, linkLivePrioritize, linkLiveTest)
import LinkMetadata (annotationWorthWriting, generateFileTransclusionBlock, isPagePath, overlongURLs, readLinkMetadata, readMetadataURLs)
import LinkMetadataTypes (metadataRows)
import Metadata.Author (abbreviationCandidates, authorAbbreviations, authorCanonicalize, authorCollapseTest, authorDB, authorNeedsLink, authorsCanonicalize,
                        authorsLinkifyAndExtractURLs, authorsUnknown, cleanAuthorsTest, cleanAuthorsUnitTest, cleanAuthorsWith, extractTwitterUsername,
                        uniqueAbbreviations)
import Metadata.Corrupt (corruptCharacters, corruptCharactersTestCases)
import Metadata.Date (dateRangeDurationTestCasesTestsuite, isDate)
import Metadata.Format (badUrlRegex, balanced, cleanAbstractsHTML, cleanAbstractsHTMLTest, cleanAbstractsHTMLWith, footnoteRegex, htmlFixedRewrites,
                        printDoubleTestSuite, sectionAnonymousRegex)
import Metadata.ID (asciiID, asciiIDTestCases, isValidIDTestCases)
import Metadata.LinkKey (keyText)
import Metadata.Title (titleUnfetchable, tooltipToMetadata)
import Metadata.URLCruft (canonicalURL, canonicalURLTestCases, stripTracking, stripTrackingTestCases)
import Metadata.URLEscape (canonicalEscapes, canonicalEscapesTestCases, invisibleCharacters, invisibleCharactersTestCases, undecodable, undecodableTestCases)
import Path (pathText)
import RedirectGuesser (redirectGuesserTest)
import SourceScan (backendSources, messageFunctionsTest, messageFunctionsUnknown, originGrowth, stringConversions, stringConversionsTest, stringGrowth, suffixGrowth)
import Tags (testTags)
import TestHost (testHost)
import TestIdentUniquefy (testIdentUniquefy)
import Text.Regex (Regex)
import Typography (abstractBlockquotesTest, completionProgressInline, titleCaseTest)
import Unique (isUnique, isUniqueAll, isUniqueKeys, isUniqueKeys3, isUniqueKeys4, isUniqueList)
import URLParts (dropFragment)
import Utext (rawMarkdown2Utext, rawMarkdown2UtextStyled)
import Utils (anyInfixOfList, anyInfixT, cleanUpDivsEmpty, deleteMixedMany, ensure, escapeUnicode, intersectOrd, isDomain, isURL, isURLAny, logError, logInfo,
              parseURIReferenceT, readMaybeT, redMessageCount, replaceMany, rewriteOrderDependence, rulesLongestFirst, sed, sedMany,
              topDownBlocks, tshow, Topic(Metadata, Test, Url))
import WikipediaURL (canonicalWikipediaURL, canonicalWikipediaURLTestCases)
import qualified XOfTheDay as XOTD (readTTDB)

import qualified Config.FileExtension as FE (fileExtensions)
import qualified Config.GenerateSimilar (blackListURLs, maxDistance, maxEmbedAtOnce, maximumLength, maxTitlesForTagGuessing, minTagAuto, rankingLimits)
import qualified Config.Inflation (bitcoinUSDExchangeRateHistory, inflationDollarLinkTestCases)
import qualified Config.Interwiki (quoteOverrides, redirectDB, testCases)
import qualified Config.LinkArchive (localizeLinktestCases, whiteListMatchesFixed)
import qualified Config.LinkIcon (linkIconRules, linkIconTestUnitsText, prioritizeLinkIconBlackList)
import qualified Config.LinkID (affiliationAnchors, authorCiteNames, linkIDOverrides)
import qualified Config.LinkLive (badDomainsSimple, badDomainsSub, goodDomainsSimple, goodDomainsSub)
import qualified Config.LinkLiveTestcases (badLinks, goodLinks)
import Config.LinkMetadata (allowedNonHttpURLPrefixes, annotationClasses, badAuthorSubstrings, badDOIPrefixes, badDOISubstrings, codePreviewableExtensions,
                            documentPreviewableExtensions, duplicateAffiliationWhitelist, fileTranscludesTest, fileViewableExtensions,
                            ignoredMalformedURLPrefixes, positiveAnnotationClasses, unbalancedTitleWhitelist, uriValidationExemptInfixes)
import qualified Config.LinkSuggester (badAnchorStrings, whiteList)
import qualified Config.Metadata.Author (authorCollapseTestCases, authorHandleSites, authorLinkBlacklist, authorWhitelist, canonicals, canonicalsWithInitials,
                                         cleanAuthorsFixedRewrites, cleanAuthorsRegexps, cleanAuthorsTestCases, extractTwitterUsernameTestSuite)
import qualified Config.Metadata.AuthorLink (authorLink, authorWpLinkDB, authorWpMismatches)
import qualified Config.Metadata.Format (balancedBracketTestCases, filterMetaBadSubstrings, filterMetaBadWholes, htmlAutolinkRegexps, htmlRewriteFixed,
                                         htmlRewriteOrderSamples, htmlRewriteRegexpAfter, htmlRewriteRegexpBefore, htmlRewriteTestCases)
import qualified Config.Metadata.Sitewide (sitewideRewrites)
import qualified Config.Metadata.Title (badStrings, stringDelete, stringReplace, titleSkipExtensions, titleSkipHosts, titleSkipTestCases)
import qualified Config.Misc (arxivAbstractFixedRewrites, arxivAbstractRegexps, arxivRewriteTestCases, cd, cleanArxivAbstracts, cycleTestCases,
                              tooltipToMetadataTestcases)
import qualified Config.Tags (abbreviateTagTestCases, shortTagBlacklist, shortTagTestSuite, tagsLong2Short, tagsShort2LongRewrites, wholeTagRewritesRegexes)
import qualified Config.Typography (completionMap, confidenceMap, dateRangeDurationTestCases, essayCompletionMap, lowercaseUnicode,
                                    surnameFalsePositivesWhiteList, titlecaseCommonErrors, titleCaseTestCases)
import Config.Utext (defaultStyle, utextTestSuite, Style(sLigature))
import qualified Config.XOfTheDay (quoteDBPath, siteBlackList, siteDBPath)

-- test function to validate lists of regex patterns
testRegexPatterns :: [String] -> IO ()
testRegexPatterns patterns = do
    results <- mapM validateRegex patterns
    let failures = lefts results
    unless (null failures) $ mapM_ putStrLn failures
 where -- Function to validate a regex pattern
  validateRegex :: String -> IO (Either String ())
  validateRegex pttrn = do
      result <- try (makeRegexM pttrn :: IO Regex)
      case result of
          Left e -> return . Left $ "Regex compilation failed for pattern '" ++ pttrn ++
                                    "': " ++ show (e :: SomeException)
          Right _ -> return $ Right ()

testXOTD :: IO Int
testXOTD = do s <- XOTD.readTTDB Config.XOfTheDay.siteDBPath
              q <- XOTD.readTTDB Config.XOfTheDay.quoteDBPath
              -- check that the non-URL fields are *not* valid URLs, which implies a copy-paste error, duplication, or something.
              return $ sum [length $ ensure "Test.testXOTD.sites" "isURLAny/not-isURLAny" (\(u,title,_) -> isURLAny u && not (T.null title || isURL title)) s
                          , length $ isUniqueKeys3 s
                          , length $ ensure "Test.testXOTD.quotes" "not-isURLAny" (\(qt,a,_) -> not (T.null qt || isURLAny qt) && (T.null a || not (isURLAny a))) q
                          , length $ isUniqueKeys3 q
                          ]

-- Fragment eligibility must not leave tagged directory entries as bare title links.
annotationWorthWritingTest :: [String]
annotationWorthWritingTest =
  [label | (label, item, filesize, backlinks, similars, expected) <- cases,
           annotationWorthWriting item filesize backlinks similars /= expected]
  where
    metadata tags abstract = ("Title", "Author", "2020-01-01", "2020-02-01", [], tags, abstract)
    cases = [("empty metadata", ("","","","",[],[],""), False, 0, 0, False)
            , ("title/author/date only", metadata [] "", False, 0, 0, False)
            , ("one tag", metadata ["ai"] "", False, 0, 0, True)
            , ("two tags", metadata ["ai", "cs"] "", False, 0, 0, True)
            , ("three tags", metadata ["ai", "cs", "psychology"] "", False, 0, 0, True)
            , ("short abstract", metadata [] "x", False, 0, 0, True)
            , ("filesize", metadata [] "", True, 0, 0, True)
            , ("one backlink", metadata [] "", False, 1, 0, False)
            , ("two backlinks", metadata [] "", False, 2, 0, True)
            , ("six similars", metadata [] "", False, 0, 6, False)
            , ("seven similars", metadata [] "", False, 0, 7, True)]

-- A fixed point alone cannot detect a shuffled list picking the wrong namesake.
-- Test the competing spellings before the map discards information, including a repeated
-- target, a qualified byline, a direct link, and a name which cannot generate aliases.
testAuthorAbbreviations :: Int
testAuthorAbbreviations =
    length (ensure "Test.abbreviationCandidates" "unambiguous in either order" matches cases) +
    length (ensure "Test.authorBylines" "distinct authors veto aliases in either order"
                   fromBylines bylineCases) +
    length (ensure "Test.authorAbbreviations" "only unique generated targets reach authorDB"
                   selected (M.toList (authorAbbreviations bylines))) +
    length (ensure "Test.authorLinkExcluded" "no automatic link or request for a global profile"
                   excluded ["A. Young", "A. Patel", "E. C. Johnson", "S. E. Harris", "Stephen Ross", "Xi Chen"
                            , "P. Li", "P. H. Lee", "P.H. Lee", "Phil Lee", "Robert Kaplan"]) +
    length (ensure "Test.qualifiedAuthor" "qualified names still link independently"
                   ((== 1) . length . authorsLinkifyAndExtractURLs "")
                   ["Stephen Ross#psychiatry", "Xiao Wang#MIT", "Stephen E. Harris#biology"
                   , "P. H. Lee#fiction", "Phil Lee#Kansas", "Robert S. Kaplan"])
  where
    bylines = ["Erik C. Johnson, A. Young", "E. C. Johnson", "Pan Li", "Robert M. Kaplan"]
    db = authorDB bylines
    fromBylines (names, alias, expected) =
        all (\rows -> authorCanonicalize (authorDB rows) alias == expected) [names, reverse names]
    bylineCases = [ (["A. H. Young", "Allan H. Young"], "A. H. Young", "Allan H. Young")
                  , (["P. Li", "Pan Li"], "P. Li", "P. Li")
                  , ([], "Phil H. Lee", "Phil Hyoun Lee")
                  , ([], "A.S. Young", "Alexander Strudwick Young")
                  , (["A. S. Young#fiction"], "A.S. Young", "A.S. Young")
                  , (["Alice H. Young#fiction"], "A. H. Young", "A. H. Young")
                  , (["Allan Henry Young"], "A. H. Young", "Allan H. Young")
                  , (["Allan Henry Young", "Allan Howard Young"], "A. H. Young", "A. H. Young")
                  , (["E. C. Johnson", "Somebody Else, Erik C. Johnson"], "E. C. Johnson", "E. C. Johnson")
                  , (["E. C. Johnson"], "E. C. Johnson", "Emma C. Johnson")]
    enabled = ["Alice J. Doe", "Alice J. Doe", "Arthur Doe", "Bill E. Smith"]
    known = ["Alice Doe#history", "Bill Smith", "Anonymous", "Candice Jones"]
    forward = uniqueAbbreviations (abbreviationCandidates enabled known)
    backward = uniqueAbbreviations (abbreviationCandidates (reverse enabled) (reverse known))
    matches (alias, expected) = M.lookup alias forward == expected && M.lookup alias backward == expected
    cases = [("A. Doe", Nothing), ("Alice Doe", Nothing), ("A. J. Doe", Just "Alice J. Doe")
            , ("B. Smith", Nothing), ("Bill Smith", Nothing), ("B. E. Smith", Just "Bill E. Smith"), ("C. Jones", Nothing)]
    selected (alias, names) = case S.toList names of
        [name] -> M.lookup alias db == Just name
        _      -> M.lookup alias db == lookup alias Config.Metadata.Author.canonicals
    excluded name = not (authorNeedsLink name) && null (authorsUnknown "" [name]) &&
                    null (authorsLinkifyAndExtractURLs "" (authorCanonicalize db name))

-- Cover both handwritten aliases and generated abbreviations, including chains between them.
testAuthorCanonicalization :: Int
testAuthorCanonicalization =
    length (ensure "Test.authorCanonicalize" "idempotent and a fixed point of the alias map" fixed
                   (M.keys db ++ M.elems db)) +
    length (ensure "Test.authorsCanonicalize" "expected names, order, and idempotence"
                   (\(input, expected) -> authorsCanonicalize db input == expected &&
                                          authorsCanonicalize db expected == expected) cases)
  where
    db = authorDB []
    fixed name = let canonical = authorCanonicalize db name
                 in authorCanonicalize db canonical == canonical &&
                    maybe True (== canonical) (M.lookup canonical db)
    cases :: [(T.Text, T.Text)]
    cases = [("", ""), ("Unmapped test author", "Unmapped test author")
            , ("_Ryobot", "Ryo Nakamura")
            , ("JP Aumasson", "Jean-Philippe Aumasson")
            , ("A. Young, A. H. Young, A. S. Young", "A. Young, Allan H. Young, Alexander Strudwick Young")
            , ("S. E. Harris, Sarah E Harris", "S. E. Harris, Sarah E. Harris")
            , ("A. Patel, Aniruddh Patel, Aniruddh D Patel", "A. Patel, Aniruddh Patel, Aniruddh D. Patel")
            , ("Juan Frias, Juan P. Frías", "Juan Frias, Juan Pablo Frias")
            , ("D. C. Liewald", "David C. M. Liewald")
            , ("_Ryobot, JP Aumasson, D. C. Liewald, _Ryobot",
               "Ryo Nakamura, Jean-Philippe Aumasson, David C. M. Liewald, Ryo Nakamura")]

{- Run pure config sanity checks in one place rather than in the hot paths that consume each config.
Many checks scan whole lists or maps. Embedding them in link conversion, filtering, or cleanup
functions would repeat that scan for every input element, quietly turning an otherwise-linear
pass into an accidental quadratic one.

The Int is only a strictness/accounting hook: `testAll` prints `show testConfigs`, which forces
these pure checks and reports roughly how many config entries were inspected. Failed checks abort
during evaluation with their own error messages; callers should not interpret the numeric value
as a pass/fail result. -}
testConfigs :: Int
testConfigs = sum $ [Config.GenerateSimilar.rankingLimits `seq` Config.GenerateSimilar.maxEmbedAtOnce `seq`
                      Config.GenerateSimilar.maximumLength `seq` Config.GenerateSimilar.maxTitlesForTagGuessing `seq`
                      Config.GenerateSimilar.minTagAuto `seq` Config.GenerateSimilar.maxDistance `seq` 6
              , length $ ensure "Test.GenerateSimilar.blackListURLs" "isURLAny (URL & file)" isURLAny $
                                 isUniqueList Config.GenerateSimilar.blackListURLs
                               ] ++ -- String
                               map length [isUniqueList Config.LinkIcon.prioritizeLinkIconBlackList
                                           , isUniqueList Config.LinkArchive.whiteListMatchesFixed
                                           , isUniqueList Config.LinkID.affiliationAnchors
                                           , isUniqueList Config.Metadata.Format.filterMetaBadSubstrings, isUniqueList Config.Metadata.Format.filterMetaBadWholes
                                           , isUniqueList Config.Tags.shortTagBlacklist
                                           , isUniqueList Config.Typography.surnameFalsePositivesWhiteList
                                           , isUniqueList Config.LinkLive.goodDomainsSub, isUniqueList Config.LinkLive.goodDomainsSimple, isUniqueList Config.LinkLive.badDomainsSub, isUniqueList Config.LinkLive.badDomainsSimple, isUniqueList Config.LinkLiveTestcases.goodLinks, isUniqueList Config.LinkLiveTestcases.badLinks
                                           , isUniqueList Config.LinkSuggester.badAnchorStrings
                                           , isUniqueList Config.XOfTheDay.siteBlackList
                                           , ensure "Test.XOfTheDay.siteBlackList" "isDomain" isDomain Config.XOfTheDay.siteBlackList] ++ -- T.Text
              [length $ isUniqueKeys4 Config.LinkIcon.linkIconTestUnitsText,
               length $ ensure "Test.linkIconTestUnitsText" "isURLAny" (\(u,_,_,_) -> T.head u == '#' || isURLAny u) Config.LinkIcon.linkIconTestUnitsText] ++
              [length $ isUniqueKeys Config.Interwiki.testCases, length (isUniqueKeys Config.Interwiki.redirectDB), length $ isUniqueList Config.Interwiki.quoteOverrides
              , length (ensure "Test.testConfigs.testCases" "isURL (URL of second)" safeLink Config.Interwiki.testCases)
              , length (ensure "Test.testConfigs.redirectDB" "isURL (URL of second)" (\(_,u2) -> isURL u2) Config.Interwiki.redirectDB)
              , length (ensure "Test.testConfigs.extracTwitterUsernameTestSuite" "isURL (URL of first)" (\(u1,_) -> isURL u1) Config.Metadata.Author.extractTwitterUsernameTestSuite)
              -- `anyInfixOfList` must agree with the naive `anyInfixT`: on every needle, its fragments, & texts which contain none
              , length $ ensure "Test.anyInfixOfList" "== flip anyInfixT" (\h -> anyInfixOfList Config.LinkArchive.whiteListMatchesFixed h == anyInfixT h Config.LinkArchive.whiteListMatchesFixed)
                           (concatMap (\w -> [w, T.drop 1 w, T.dropEnd 1 w, "https://" <> w <> "/x", T.intersperse '_' w]) Config.LinkArchive.whiteListMatchesFixed ++ ["", "a", "é", "https://gwern.net/doc/x.pdf"])
              , length $ ensure "Test.anyInfixOfList" "edge-cases" (\(ns,h) -> anyInfixOfList ns h == anyInfixT h ns)
                           [ (ns, h) | ns <- [[], [""], ["a"], ["ab","b"], ["é","日本"], ["aa"], ["xyz",""]], h <- ["", "a", "ab", "ba", "aab", "日本語", "caé", "xy"] ]
              -- `topDownBlocks` must agree with the generic `topDown` it replaces, including its quirks (an empty Div which becomes the head of a list by a splice survives):
              , length $ ensure "Test.topDownBlocks" "== topDown" (\bs -> let d = Pandoc nullMeta bs in topDownBlocks cleanUpDivsEmpty d == topDown cleanUpDivsEmpty d)
                           (let e = Div nullAttr; p t = Para [Str t]; k = Div ("", ["keep"], [])
                            in [ [], [p "a"], [e []], [e [p "a"]], [e [e [p "a"]]], [e [], e [p "a"]], [p "a", e [e [p "b"], p "c"], e []], [e [e [], e [p "a"]], p "b"]
                               , [k [e [p "a"], e [e [p "b"]]]], [BlockQuote [e [p "a"], e [e [p "b"]]]], [BulletList [[e [p "a"]], [p "b", e [e []]]]]
                               , [Para [Str "x", Note [e [p "n"], e [e [p "m"]]]]], [e [Para [Note [e [e [p "deep"]]]]], e [k [e [p "z"]]]]
                               , [p "a", p "b", e [p "c", e [p "d"]], p "e", e [e [e [p "f"]]]] ])
              , length $ isUniqueAll Config.LinkSuggester.whiteList
              , length $ ensure "Test.LinkSuggester.whiteList" "isURLAny" (isURLAny . fst) Config.LinkSuggester.whiteList
              , length $ ensure "Test.LinkSuggester.whiteList" "not isURL" (not . any isURL . snd) Config.LinkSuggester.whiteList
              , length $ isUniqueAll Config.Tags.tagsLong2Short, length $ isUniqueKeys Config.Tags.wholeTagRewritesRegexes, length $ isUniqueKeys Config.Tags.tagsShort2LongRewrites, length $ isCycleLess Config.Tags.tagsShort2LongRewrites, length $ isUniqueKeys Config.Tags.shortTagTestSuite
              , length $ ensure "Test.Config.Tags.tagsLong2Short" "isLower" (T.all Data.Char.isLower . T.filter Data.Char.isAlpha . fst) Config.Tags.tagsLong2Short
              , length $ isUniqueKeys Config.Typography.titleCaseTestCases
              , length $ isUniqueList $ T.unpack Config.Typography.lowercaseUnicode -- OK: the characters, as a list
              , completionMapConfigTest "completionMap" Config.Typography.completionMap
              , completionMapConfigTest "essayCompletionMap" Config.Typography.essayCompletionMap
              , completionMapConfigTest "confidenceMap" Config.Typography.confidenceMap
              , length $ isUniqueList Config.Typography.titlecaseCommonErrors
              , length $ isUniqueKeys Config.Typography.titlecaseCommonErrors
              , length $ isCycleLess Config.Typography.titlecaseCommonErrors
              , length $ isUniqueKeys Config.Misc.tooltipToMetadataTestcases
              , length $ isUniqueKeys Config.Misc.cleanArxivAbstracts
              , length $ isUniqueKeys Config.Misc.arxivAbstractRegexps
              , length $ isUniqueKeys Config.Misc.arxivAbstractFixedRewrites
              , length $ isUniqueKeys Config.Inflation.bitcoinUSDExchangeRateHistory, length $ isUniqueAll Config.Inflation.inflationDollarLinkTestCases
              , length $ ensure "Test.Inflation.dates" "isDate" (isDate . fst) Config.Inflation.bitcoinUSDExchangeRateHistory
              , length $ isUniqueAll Config.LinkID.linkIDOverrides
              , length $ ensure "Test.linkIDOverrides" "HTML identifier lambda" (\(_,ident) -> -- NOTE: HTML identifiers *must* start with `[a-zA-Z]`, and not numbers or periods etc.; they must not contain periods for CSS/JS compatibility
                                                                                        T.all (/= '.') ident && isAlpha (T.head ident))
                Config.LinkID.linkIDOverrides
               , length $ ensure "Test.linkIDOverrides" "URI (first), not URL (second)" (\(u,ident) -> isURLAny u && not (isURL ident)) Config.LinkID.linkIDOverrides
               , length $ isUniqueKeys Config.LinkID.authorCiteNames
               , length $ ensure "Test.authorCiteNames" "short name: starts with a letter" (\(_,short) -> not (T.null short) && isAlpha (T.head short)) Config.LinkID.authorCiteNames
               , length (authorDB [])
               , testAuthorCanonicalization
               , testAuthorAbbreviations
              , length $ isUniqueKeys Config.Metadata.Author.cleanAuthorsFixedRewrites, length $ isUniqueKeys Config.Misc.cycleTestCases, length $ isUniqueKeys Config.Metadata.Author.cleanAuthorsRegexps, length $ isUniqueKeys Config.Metadata.Format.htmlRewriteRegexpBefore, length $ isUniqueKeys Config.Metadata.Format.htmlRewriteRegexpAfter, length $ isUniqueKeys Config.Metadata.Format.htmlRewriteFixed, length $ isUniqueKeys Config.Metadata.Author.extractTwitterUsernameTestSuite
              , length $ filter (\(input,output) -> Metadata.Format.balanced input /= output) $ isUniqueKeys Config.Metadata.Format.balancedBracketTestCases
              , length $ isUniqueKeys Config.Metadata.Author.authorCollapseTestCases, length $ isUnique Config.Metadata.Author.authorCollapseTestCases,
                length $ isUniqueAll Config.Metadata.AuthorLink.authorLink
              , length $ ensure "Test.authorWpMismatches" "Wikipedia-only exclusions must remain eligible for other links"
                         authorNeedsLink Config.Metadata.AuthorLink.authorWpMismatches
              , length $ ensure "Test.authorWpMismatches" "excluded Wikipedia title in authorWpLinkDB"
                         (`notElem` Config.Metadata.AuthorLink.authorWpLinkDB) (isUniqueList Config.Metadata.AuthorLink.authorWpMismatches)
              , length $ isUniqueKeys Config.Metadata.Author.canonicals, length $ isUniqueList Config.Metadata.Author.canonicalsWithInitials, length $ isUniqueList Config.Metadata.Author.authorLinkBlacklist, length $ isUniqueList Config.Metadata.Author.authorHandleSites, length $ isUniqueList Config.Metadata.Author.authorWhitelist
              , length $ ensure "Test.canonicals" "no URLs in author names (neither alias nor canonical)" (\(a,b) -> not (isURLAny a || isURLAny b)) Config.Metadata.Author.canonicals
              , length $ ensure "Test.canonicalsWithInitials" "no URLs" (not . isURLAny) Config.Metadata.Author.canonicalsWithInitials
              , length $ isUniqueAll Config.Metadata.Format.htmlRewriteTestCases
              , length $ isUniqueList Config.Typography.dateRangeDurationTestCases
              , length $ ensure "Test.authorLink" "isURLAny (URL of second)" (all isURLAny) Config.Metadata.AuthorLink.authorLink
              -- Valid URL syntax alone does not enforce the root slash required by Utils.host.
              , length $ ensure "Test.authorLink" "HTTP(S) root URL has a slash before any query or fragment"
                (\(_,u) -> case parseURIReferenceT (escapeUnicode u) of
                             Just uri -> uriScheme uri `notElem` ["http:", "https:"] || not (null $ uriPath uri)
                             Nothing -> False) Config.Metadata.AuthorLink.authorLink
              , length $ ensure "Test.authorLink" "no broken HTML entities indicated by a '&'" (\name -> not ('&' `T.elem` name)) (map fst Config.Metadata.AuthorLink.authorLink)
              , length $ isCycleLess Config.Metadata.Author.canonicals, length $ isCycleLess Config.Metadata.AuthorLink.authorLink
              , length $ map fst Config.Metadata.AuthorLink.authorLink `intersectOrd` map fst Config.Metadata.Author.canonicals
              , length $ isUniqueList Config.Metadata.Title.badStrings, length $ isUniqueList Config.Metadata.Title.stringDelete, length $ isUniqueKeys Config.Metadata.Title.stringReplace
              , length $ isUniqueList Config.Metadata.Title.titleSkipHosts, length $ isUniqueList Config.Metadata.Title.titleSkipExtensions
              , length $ isUniqueKeys Config.Metadata.Title.titleSkipTestCases
              -- matched exactly against a lowercased hostname with any "www." dropped, so any other spelling could never match:
              , length $ ensure "Test.titleSkipHosts" "bare lowercase hostname (no scheme, port, path, or leading 'www.')"
                  (\h -> isDomain h && h == T.toLower h && not ("www." `T.isPrefixOf` h) && T.all (\c -> c /= ':' && c /= '/') h) Config.Metadata.Title.titleSkipHosts
              , length $ ensure "Test.titleSkipExtensions" "lowercase '.ext'"
                  (\e -> T.length e > 1 && T.head e == '.' && T.all (\c -> isAsciiLower c || isDigit c) (T.tail e)) Config.Metadata.Title.titleSkipExtensions
              , length $ ensure "Test.titleSkipTestCases" "isURL" (isURL . fst) Config.Metadata.Title.titleSkipTestCases
              , length $ isUniqueList Config.LinkMetadata.badDOISubstrings
              , length $ isUniqueList Config.LinkMetadata.badDOIPrefixes
              , length $ isUniqueList Config.LinkMetadata.allowedNonHttpURLPrefixes
              , length $ isUniqueList Config.LinkMetadata.uriValidationExemptInfixes
              , length $ isUniqueList Config.LinkMetadata.ignoredMalformedURLPrefixes
              , length $ isUniqueList Config.LinkMetadata.badAuthorSubstrings
              , length $ isUniqueList Config.LinkMetadata.duplicateAffiliationWhitelist
              , length $ isUniqueList Config.LinkMetadata.unbalancedTitleWhitelist
              , length $ ensure "Config.LinkMetadata.allowedNonHttpURLPrefixes" "looks like a URI scheme/prefix" (\p -> ":" `T.isInfixOf` p) Config.LinkMetadata.allowedNonHttpURLPrefixes
              , length $ isUniqueList Config.LinkMetadata.documentPreviewableExtensions
              , length $ isUniqueList Config.LinkMetadata.codePreviewableExtensions
              , length $ isUniqueList Config.LinkMetadata.fileViewableExtensions
              , length $ isUniqueList Config.LinkMetadata.positiveAnnotationClasses
              , length $ isUniqueList Config.LinkMetadata.annotationClasses
              , length $ ensure "documentPreviewableExtensions" "leading dot" (T.isPrefixOf ".") Config.LinkMetadata.documentPreviewableExtensions
              , length $ ensure "codePreviewableExtensions" "leading dot" (T.isPrefixOf ".") Config.LinkMetadata.codePreviewableExtensions
              -- the extension whitelist (#26): well-formed, without repeats, a superset of every list about a kind of local file, & each with a link-icon
              -- (so that a file type cannot be whitelisted and then abort the site build in `Config.LinkIcon`):
              , length $ isUniqueList (FE.fileExtensions :: [T.Text])
              , length $ ensure "Config.FileExtension.fileExtensions" "'.' then letters/digits" (\e -> "." `T.isPrefixOf` e && T.length e > 1 && T.all isAlphaNum (T.drop 1 e)) FE.fileExtensions
              , length $ ensure "Config.LinkMetadata.*Extensions" "in Config.FileExtension.fileExtensions" (`elem` (FE.fileExtensions :: [T.Text]))
                           (Config.LinkMetadata.documentPreviewableExtensions ++ Config.LinkMetadata.codePreviewableExtensions ++ Config.LinkMetadata.fileViewableExtensions)
              , length $ ensure "Config.FileExtension.fileExtensions" "has a link-icon rule" (\e -> Config.LinkIcon.linkIconRules ("/doc/test" <> e) /= ("","","")) FE.fileExtensions
              ] ++
              [sum $ map length [ ensure "goodDomainsSimple" "isDomain" isDomain Config.LinkLive.goodDomainsSimple
                                , ensure "goodDomainsSub"    "isDomain" isDomain Config.LinkLive.goodDomainsSub
                                , ensure "badDomainsSimple"  "isDomain" isDomain Config.LinkLive.badDomainsSimple
                                , ensure "badDomainsSub"     "isDomain" isDomain Config.LinkLive.badDomainsSub
                                , ensure "Test.prioritizeLinkIconBlackList" "isDomain" isDomain Config.LinkIcon.prioritizeLinkIconBlackList]
              ] ++
              [length (ensure "Test.localizeLinktestCases" "URL/URI" (\(u, (af, mobileversion, html, _)) -> isURL u && (af=="" || isURLAny af) && (mobileversion=="" || isURL mobileversion) && (html=="" || isURL html)) Config.LinkArchive.localizeLinktestCases)]
  where safeLink :: (Show a) => (a,Inline) -> Bool
        safeLink (_, Link _ _ (u,_)) = isURL u
        safeLink x = error $ "Test.isURL (URL of second).safeLink: passed an Inline which was not a 'Link' (with a valid URL)? erroring out. Original: " ++ show x

        completionMapConfigTest :: String -> [(T.Text,T.Text)] -> Int
        completionMapConfigTest label xs =
          sum [ length $ isUniqueList xs
              , length $ isUniqueKeys xs
              , length $ ensure ("Test.Config.Typography." ++ label) "non-empty status key" (not . T.null . fst) xs
              , length $ ensure ("Test.Config.Typography." ++ label) "percentage integer 0–100" completionPercentage xs
              ]

        completionPercentage :: (T.Text,T.Text) -> Bool
        completionPercentage (_, value) =
          not (T.null value) && T.all isDigit value &&
          case readMaybeT value :: Maybe Integer of -- (not `Int`: an oversized number would wrap around into the range)
            Just n  -> n >= 0 && n <= 100
            Nothing -> False

completionProgressExpected :: T.Text -> T.Text -> Inline
completionProgressExpected status progress =
  Span ("", ["completion-status"], [("progress-percentage", progress)]) [Str status]

--------------------------------------------------------------------------------------------------------
-- Rewrite-rule lists & order of application.
--
-- A list of rewrite rules given to one of the `Utils` `*Many` functions is either:
--
-- 1. *unordered*: a `setLike`, which is shuffled on every run precisely so that nothing can come to depend on its order.
--    But rewrite rules can depend on order without anyone noticing (a general rule & a specific rule matching the same input;
--    a rule whose output another rule matches), and then the output silently varies from build to build. So every unordered
--    list is registered in `rewriteListsUnordered`, and must give the same result in any order on its test inputs.
-- 2. *ordered*: order is part of the meaning (eg. specific phrases before general ones). Then it must *not* be a `setLike`;
--    it is registered by name in `rewriteListsOrdered`, and should have its own input/output test-cases.
--
-- `testRewriteLists` enforces both, and also reads the source code to check that every `Config` list passed to a `*Many` function
-- is registered as one or the other: so a new rule list cannot be added without deciding which it is.

-- (name, order-dependence violations on the test inputs); an empty list of violations is a pass.
rewriteListsUnordered :: [T.Text] -> [(T.Text, [T.Text])] -- (name, as it appears in the sources; violations)
rewriteListsUnordered titlesT =
  [ ("stringReplace",           check (uncurry T.replace) replaceMany Config.Metadata.Title.stringReplace
                                  (pairInputs Config.Metadata.Title.stringReplace ++ titlesT))
  -- (overlapping deletions like " - Site" & " - Review - Site" are legitimate here, so no pairwise check: it is applied longest-first, as in `Metadata.Title`)
  -- (likewise: `Metadata.Format.htmlFixedRewrites` sorts its rules longest-key-first, so a specific rule like "</ol> <p>" beats a general one like " <p>" wherever it is in the list)
  , ("htmlRewriteFixed",        checkWhole Metadata.Format.htmlFixedRewrites Config.Metadata.Format.htmlRewriteFixed
                                  (map fst Config.Metadata.Format.htmlRewriteFixed))
  -- (the regex lists have no canonical order; instead their rules are written not to overlap, checked on the test-cases through the whole pipeline)
  , ("htmlRewriteRegexpBefore", checkWhole (\rs -> cleanAbstractsHTMLWith rs Config.Metadata.Format.htmlRewriteFixed Config.Metadata.Format.htmlRewriteRegexpAfter Config.Metadata.Format.htmlAutolinkRegexps)
                                  Config.Metadata.Format.htmlRewriteRegexpBefore htmlCases)
  , ("htmlRewriteRegexpAfter",  checkWhole (\rs -> cleanAbstractsHTMLWith Config.Metadata.Format.htmlRewriteRegexpBefore Config.Metadata.Format.htmlRewriteFixed rs Config.Metadata.Format.htmlAutolinkRegexps)
                                  Config.Metadata.Format.htmlRewriteRegexpAfter htmlCases)
  , ("htmlAutolinkRegexps",     checkWhole (cleanAbstractsHTMLWith Config.Metadata.Format.htmlRewriteRegexpBefore Config.Metadata.Format.htmlRewriteFixed Config.Metadata.Format.htmlRewriteRegexpAfter)
                                  Config.Metadata.Format.htmlAutolinkRegexps htmlCases)
  -- (applied to a fixed point, the fixed strings longest-first: `Metadata.Author.cleanAuthorsWith`)
  , ("cleanAuthorsRegexps",     checkWhole (`cleanAuthorsWith` Config.Metadata.Author.cleanAuthorsFixedRewrites) Config.Metadata.Author.cleanAuthorsRegexps authorCases)
  , ("cleanAuthorsFixedRewrites", checkWhole (cleanAuthorsWith Config.Metadata.Author.cleanAuthorsRegexps) Config.Metadata.Author.cleanAuthorsFixedRewrites authorCases)
  , ("stringDelete",            checkWhole (deleteMixedMany . rulesLongestFirst) Config.Metadata.Title.stringDelete
                                  (concatMap (\d -> [d, "Title" <> d, d <> "Title", "Title" <> d <> "Title"]) Config.Metadata.Title.stringDelete ++ titlesT))
  , ("titlecaseCommonErrors",   check (uncurry T.replace) replaceMany Config.Typography.titlecaseCommonErrors
                                  (pairInputs Config.Typography.titlecaseCommonErrors ++ titlesT))
  , ("arxivAbstractRegexps",    check (uncurry sed) sedMany Config.Misc.arxivAbstractRegexps
                                  (["\\cite{a}", "\\citep{a}", "\\cite{a,b}", "\\citep{a, b}", "\\cite{a, b, c}", "\\citep{a, b, c, d}", "({\\lambda})"
                                  , "As shown \\cite{foo2020} and \\citep{bar2021, baz2022}, ({\\lambda}) matters \\cite{a, b, c}."] :: [T.Text]))
  -- (also checked on every real tag, in `Tags.testTags`)
  , ("wholeTagRewritesRegexes", check (uncurry sed) sedMany Config.Tags.wholeTagRewritesRegexes
                                  (map fst Config.Tags.abbreviateTagTestCases ++ map fst Config.Tags.tagsLong2Short ++ map snd Config.Tags.tagsLong2Short))
  ]
  where
        htmlCases = map fst Config.Metadata.Format.htmlRewriteTestCases ++ Config.Metadata.Format.htmlRewriteOrderSamples
        authorCases = map fst Config.Metadata.Author.cleanAuthorsTestCases ++ map fst Config.Metadata.Author.cleanAuthorsFixedRewrites
        -- pairwise: for each input a rule changes, every other rule must commute with it; whole-list: several orders must agree.
        check :: (Show rule, Show s, Eq s) => (rule -> s -> s) -> ([rule] -> s -> s) -> [rule] -> [s] -> [T.Text]
        check applyOne applyAll rules inputs =
          map (\(i,a,b,ab,ba) -> "input " <> tshow i <> ": rule " <> tshow a <> " then " <> tshow b <> " → " <> tshow ab <> ", but the reverse → " <> tshow ba)
              (take 5 (rewriteOrderDependence applyOne rules inputs)) ++ checkWhole applyAll rules inputs
        checkWhole :: (Show s, Eq s) => ([rule] -> s -> s) -> [rule] -> [s] -> [T.Text]
        checkWhole applyAll rules inputs =
          take 5 [ "input " <> tshow i <> ": the whole list gives " <> tshow r1 <> ", but in another order " <> tshow r2
                 | let orders = [rules, reverse rules, rotate rules, reverse (rotate rules)]
                 , let rewriters = map applyAll orders -- 1 partial application per order, shared by all inputs: the `*Many` functions validate & compile their rule list once per partial application
                 , i <- inputs, let rs = map ($ i) rewriters, let r1 = head rs, r2 <- take 1 (filter (/= r1) rs) ]
        rotate xs = let (a,b) = splitAt (length xs `div` 2) xs in b ++ a
        -- every search string & every replacement is itself a test input (so overlapping rules are found without needing a corpus):
        pairInputs :: [(T.Text,T.Text)] -> [T.Text]
        pairInputs rules = map fst rules ++ filter (not . T.null) (map snd rules)

-- `Config.Metadata.Sitewide.sitewideRewrites` is also applied by `gwsed` to raw source files, repeatedly; so each rule must
-- be one which `gwsed` accepts (non-empty, different, no tabs/line-breaks) & which does not grow on re-application (the
-- replacement must not contain the key). Returns the offending rules; empty is a pass.
testSitewideRewrites :: [(T.Text,T.Text)]
testSitewideRewrites = [ r | r@(before, after) <- isUniqueKeys Config.Metadata.Sitewide.sitewideRewrites -- (errors on a duplicate key)
                           , T.null before || T.null after || before == after || before `T.isInfixOf` after
                             || T.any (\c -> T.elem c before || T.elem c after) "\t\n\r" ]

-- ordered by design; must not be a `setLike`.
rewriteListsOrdered :: [T.Text]
rewriteListsOrdered = [ "cleanArxivAbstracts", "arxivAbstractFixedRewrites" -- specific-before-general; normalize-then-escape (test-cases: `arxivRewriteTestCases`)
                      , "tagsLong2Short" -- 'first one wins' (test-cases: `abbreviateTagTestCases`)
                      ]

testRewriteLists :: [T.Text] -> IO ()
testRewriteLists titles = do
  -- 1. unordered lists must be order-independent:
  mapM_ (\(name, violations) -> unless (null violations) $
          logError Test "testRewriteLists" ("Rewrite list `" <> name <> "` is unordered (a `setLike`, applied in a random order each run), but its result depends on the order of its rules: either make the rules independent, or make it an ordered list & move it to `Test.rewriteListsOrdered`. ") violations)
        (rewriteListsUnordered titles)
  -- 2. ordered lists: fixed test-cases
  let arxiv = [ (i, o, r) | (isClean, i, o) <- Config.Misc.arxivRewriteTestCases
                          , let r = replaceMany (if isClean then Config.Misc.cleanArxivAbstracts else Config.Misc.arxivAbstractFixedRewrites) i, r /= o ]
  unless (null arxiv) $ logError Test "testRewriteLists" "Arxiv abstract rewrite test-cases failed; `(input, intended output, current output)`" (map tshow arxiv)
  -- 3. source checks (we are in the wiki root: `Config.Misc.cd`)
  let root = "static/build/"
  paths <- backendSources root
  -- Each file is read once and shared by both checks.
  allSources <- mapM (\f -> do src <- TIO.readFile (root ++ f)
                               pure (f,src)) paths
  let (configSources, sources) = partition (("Config/" `isPrefixOf`) . fst) allSources
  let configs = map snd configSources
  let registered = map fst (rewriteListsUnordered []) ++ rewriteListsOrdered
      helpers    = ["sedMany", "replaceMany", "deleteMany", "deleteMixedMany"]
      tokens src = filter (/= "rulesLongestFirst") $ T.words (T.map (\c -> if c `T.elem` "()$,[]" then ' ' else c) src)
      -- a `*Many` helper immediately followed by a qualified config name, like `replaceMany C.stringReplace`:
      uses       = [ (file, name) | (file, src) <- sources, let ts = tokens src, (f, arg) <- zip ts (drop 1 ts), f `elem` helpers
                                  , T.elem '.' arg, T.head arg == 'C', let name = T.takeWhileEnd (/= '.') arg ]
      unregistered = filter (\(_, name) -> name `notElem` registered) uses -- O(n) OK: a few dozen config lists
      -- an ordered list defined as `name = setLike …` (on the same or the following line):
      configLines  = T.lines (T.unlines configs)
      shuffled     = [ name | name <- rewriteListsOrdered
                            , any (\(l, l') -> (name <> " =") `T.isPrefixOf` l && ("setLike" `T.isInfixOf` l || ("setLike" `T.isInfixOf` l' && (name <> " =") == T.dropWhileEnd (== ' ') l))) (zip configLines (drop 1 configLines)) ]
  unless (null unregistered) $
    logError Test "testRewriteLists" "These config rule lists are passed to a `*Many` rewrite function, but are not registered in `Test.rewriteListsUnordered` (if a `setLike`) or `Test.rewriteListsOrdered` (if order matters); `(file, list)`" (map tshow unregistered)
  unless (null shuffled) $
    logError Test "testRewriteLists" "These rule lists are registered as ordered in `Test.rewriteListsOrdered`, but are defined as a `setLike` (ie. shuffled on every run)" (map tshow shuffled)
  -- 4. `String`↔`Text` conversions (#24): the backend's text is `Data.Text`; `String` is for library boundaries (file paths,
  -- `Network.URI`, shell & CLI arguments, Hakyll fields). A conversion in the middle of ordinary code usually means a `String`
  -- crept back in. No unmarked calls are allowed outside Boundary.
  -- A justified new one is marked `-- OK: reason` on its line and counted separately.
  -- Only calls in code are counted, not mentions in comments or strings: see `SourceScan`, whose own test-cases are checked first.
  -- (The test-suites are not covered: their fixtures & labels convert freely.)
  unless (null stringConversionsTest) $
    logError Test "testRewriteLists" "The conversion scanner fails its test-cases; `(source, expected (unmarked, justified), actual)`" (map tshow stringConversionsTest)
  unless (null messageFunctionsTest) $
    logError Test "testRewriteLists" "The message scanner fails its test-cases; `(source, expected, actual)`" (map tshow messageFunctionsTest)
  let unknownFunctions = [ (file, unknown) | (file, src) <- allSources, let unknown = messageFunctionsUnknown src, not (null unknown) ]
  unless (null unknownFunctions) $
    logError Test "testRewriteLists" "These messages name a function which their file does not define at top level: rename it in the message too; `(file, [(line, function)])`" (map tshow unknownFunctions)
  -- (`Boundary` is the quarantine module of wrapped library boundaries, so its conversions are by design & not counted.)
  let counts = [ (file, unmarked, marked) | (file, src) <- allSources, file /= "Boundary.hs"
                                          , let (unmarked, marked) = stringConversions src ]
      gained = [ (file, n) | (file, n, _) <- counts, n > 0 ]
  unless (null gained) $
    logError Test "testRewriteLists" "These files have gained `T.pack`/`T.unpack` conversions (#24): keep text as `Text`, converting only at a library boundary (& mark that line `-- OK: reason`); `(file, unmarked)`" (map tshow gained)
  -- Code written on `String` throughout converts nothing, so its uses are counted too, against a ceiling per file.
  let (grown, stale) = stringGrowth allSources
  unless (null grown) $
    logError Test "testRewriteLists" "These files use `String` more than `SourceScan.stringCeilings` permits (#24): use `Text`; `(file, ceiling, uses)`" (map tshow grown)
  unless (null stale) $
    logError Test "testRewriteLists" "These files no longer use `String`: delete them from `SourceScan.stringCeilings`" (map tshow stale)
  let (originGrown, originStale) = originGrowth allSources
  unless (null originGrown) $
    logError Test "testRewriteLists" "These files cut or compare this site's origin more than `SourceScan.originCeilings` permits (#26): use `Metadata.LinkKey.toKey` or `RepoFile`; `(file, ceiling, uses)`" (map tshow originGrown)
  unless (null originStale) $
    logError Test "testRewriteLists" "These files no longer mention this site's origin: delete them from `SourceScan.originCeilings`" (map tshow originStale)
  let (suffixGrown, suffixStale) = suffixGrowth allSources
  unless (null suffixGrown) $
    logError Test "testRewriteLists" "These files look for a URL's '#' or '?' by hand more than `SourceScan.suffixCeilings` permits (#26): use `URLParts`; `(file, ceiling, uses)`" (map tshow suffixGrown)
  unless (null suffixStale) $
    logError Test "testRewriteLists" "These files no longer mention a '#' or '?': delete them from `SourceScan.suffixCeilings`" (map tshow suffixStale)
  logInfo "testRewriteLists" ("String↔Text conversions: " <> tshow (sum [ n | (_, n, _) <- counts ]) <> " unmarked, " <> tshow (sum [ n | (_, _, n) <- counts ]) <> " justified (`-- OK: reason`)") []

--------------------------------------------------------------------------------------------------------

-- | Run any of the test suites (`testAll`, `TestHost.testHost`, `testTags`…) & exit with status 1 if it reported a problem:
-- eg. `ghc -ignore-dot-ghci -v0 -package random -ibuild build/Test.hs -e 'exitIfRed TestHost.testHost'`.
exitIfRed :: IO () -> IO ()
exitIfRed test = do n <- countRed test
                    when (n > 0) $ do hPutStrLn stderr (show n ++ " test problem(s) reported.")
                                      exitFailure

countRed :: IO () -> IO Int
countRed test = do before <- redMessageCount
                   test
                   after <- redMessageCount
                   return (after - before)

testAll :: IO ()
testAll = do Config.Misc.cd

             -- NOTE: `testHost` must run alone: it captures the warnings it provokes by temporarily redirecting the process's stderr.
             logInfo "testAll" "Testing URL host diagnostics…" []
             testHost

             -- The groups below are independent of each other, so they run concurrently (when the RTS has >1 capability);
             -- their progress messages may therefore interleave. Each reports problems with `logError`: see `exitIfRed`.
             mapConcurrently_ id
               [ do
                   testIdentUniquefy

                   unless (null annotationWorthWritingTest) $ logError Test "testAll" "Annotation fragment eligibility has errors" (map tshow annotationWorthWritingTest)

                   logInfo "testAll" "Testing link icon matches…" []
                   unless (null linkIconTest) $ logError Test "testAll" "Link icon rules have errors" (map tshow linkIconTest)

                   logInfo "testAll" "Testing interwiki rewrite rules…" []
                   unless (null interwikiTestSuite) $ logError Test "testAll" "Interwiki rules have errors" (map tshow interwikiTestSuite)
                   let wpCanonicalFailures = [(i, o, c) | (i, o) <- canonicalWikipediaURLTestCases, let c = canonicalWikipediaURL i, c /= o]
                   unless (null wpCanonicalFailures) $ logError Test "testAll" "Wikipedia URL canonicalization test-cases failed; `(input, intended, actual)`" (map tshow wpCanonicalFailures)
                   let overlong = ["https://example.com/" <> T.replicate 219 "a", "/doc/" <> T.replicate 30 "新" <> ".jpg"] -- 247 & 283 characters encoded
                   unless (map snd (overlongURLs ("/doc/a.pdf" : ("https://example.com/" <> T.replicate 218 "a") : overlong)) == overlong) $
                     logError Test "testAll" "Overlong-URL lint failed" [tshow (overlongURLs overlong)]
                   let urlFailures = [(i, o, c) | (i, o) <- canonicalURLTestCases, let c = canonicalURL i, c /= o || canonicalURL c /= c]
                   unless (null urlFailures) $ logError Test "testAll" "URL canonicalization test-cases failed; `(input, intended, actual)`" (map tshow urlFailures)
                   let escapeFailures = [(i, o, c) | (i, o) <- canonicalEscapesTestCases, let c = canonicalEscapes i, c /= o || canonicalEscapes c /= c]
                   unless (null escapeFailures) $ logError Test "testAll" "URL escape-spelling test-cases failed; `(input, intended, actual)`" (map tshow escapeFailures)
                   let invisibleFailures = [(i, o, c) | (i, o) <- invisibleCharactersTestCases, let c = invisibleCharacters i, c /= o]
                   unless (null invisibleFailures) $ logError Test "testAll" "Invisible-character URL test-cases failed; `(input, intended, actual)`" (map tshow invisibleFailures)
                   let undecodableFailures = [(i, o) | (i, o) <- undecodableTestCases, undecodable i /= o]
                   unless (null undecodableFailures) $ logError Test "testAll" "Undecodable-URL test-cases failed; `(input, intended)`" (map tshow undecodableFailures)
                   let corruptFailures = [(i, o, c) | (i, o) <- corruptCharactersTestCases, let c = corruptCharacters i, c /= o]
                   unless (null corruptFailures) $ logError Test "testAll" "Corrupt-character test-cases failed; `(input, intended, actual)`" (map tshow corruptFailures)
                   let idFailures = [(i, o) | (i, o) <- isValidIDTestCases, isValidID i /= o]
                   unless (null idFailures) $ logError Test "testAll" "`isValidID` test-cases failed; `(input, intended)`" (map tshow idFailures)
                   let asciiIDFailures = [(i, o, c) | (i, o) <- asciiIDTestCases, let c = asciiID i, c /= o || asciiID c /= c]
                   unless (null asciiIDFailures) $ logError Test "testAll" "`asciiID` test-cases failed; `(input, intended, actual)`" (map tshow asciiIDFailures)
                   let overrideIDs = filter (not . isValidID . snd) Config.LinkID.linkIDOverrides
                   unless (null overrideIDs) $ logError Test "testAll" "Config.LinkID.linkIDOverrides: IDs must be ASCII `[a-z0-9-]` (see `Metadata.ID.isValidID`)" (map tshow overrideIDs)
                   let trackingFailures = [(i, o, c) | (i, o) <- stripTrackingTestCases, let c = stripTracking i, c /= o || stripTracking c /= c]
                   unless (null trackingFailures) $ logError Test "testAll" "Tracking-parameter test-cases failed; `(input, intended, actual)`" (map tshow trackingFailures)
                   -- a redirect between 2 spellings of 1 article ('Foo_%28bar%29' → 'Foo_(bar)') does nothing now that every link is canonicalized:
                   let wpRedirectsRedundant = [(a', b) | (a', b) <- Config.Interwiki.redirectDB, canonicalWikipediaURL (dropFragment a') == canonicalWikipediaURL b]
                   unless (null wpRedirectsRedundant) $ logError Test "testAll" "Interwiki redirects between spellings of 1 article (delete them)" (map tshow wpRedirectsRedundant)
                   unless (null interwikiCycleTestSuite) $ logError Test "testAll" "Interwiki redirect rewrite rules have errors" (map tshow interwikiCycleTestSuite)

                   logInfo "testAll" "Tested config rules for uniqueness requirements, verified" [tshow testConfigs]

                   archives <- testLinkRewrites
                   unless (null archives) $ logError Test "testAll" "Link-archive rewrite test suite has errors" (map tshow archives)
                   archiveHTML <- testLinkRewritesHTML
                   unless (null archiveHTML) $ logError Test "testAll" "Link-archive HTML roundtrip test suite has errors" (map tshow archiveHTML)
                   logInfo "testAll" "Testing regexps for regex validity…" []
                   testRegexPatterns $
                     [footnoteRegex, sectionAnonymousRegex, badUrlRegex] ++
                     map (T.unpack . fst) (Config.Tags.wholeTagRewritesRegexes ++ Config.Metadata.Author.cleanAuthorsRegexps ++ Config.Metadata.Format.htmlRewriteRegexpBefore ++ Config.Metadata.Format.htmlRewriteRegexpAfter) ++ -- OK: the regex compiler under test takes a `String`
                     map (T.unpack . fst) Config.Misc.arxivAbstractRegexps -- OK: the regex compiler under test takes a `String`
                   let regexUnitTests = filter (\(before,after) -> Metadata.Format.cleanAbstractsHTML before /= after) Config.Metadata.Format.htmlRewriteTestCases
                   unless (null regexUnitTests) $ logError Test "testAll" "Regex rewrite unit test suite has errors" (map tshow regexUnitTests)
                   let twitterUsernameTests = filter (\(u,username) -> extractTwitterUsername u /= username) Config.Metadata.Author.extractTwitterUsernameTestSuite
                   unless (null twitterUsernameTests) $ logError Test "testAll" "Twitter username parsing unit test suite has errors" (map tshow twitterUsernameTests)
               , do
                   logInfo "testAll" "Reading in metadata databases…" []
                   md <- readLinkMetadata
                   -- every ID is valid & has 1 owner: the check which `checkMetadata` aborts on, so that a collision made by a
                   -- change to ID generation (eg. 'Kühn' & 'Kuhn' both transliterating to 'kuhn-et-al-2014') fails here first
                   either (logError Url "testAll" "Link IDs: invalid or conflicting reference IDs; give each annotation a unique `id`" . map tshow) (const (return ())) (referenceIndex md)
                   -- every local key is an essay or a file of a whitelisted type: `isPagePath` aborts on any other extension
                   let localKeys = filter ("/" `T.isPrefixOf`) (map keyText (M.keys md))
                   when (not (null localKeys) && not (any isPagePath localKeys)) $ logError Test "testAll" "No local metadata key is an essay?" []
                   -- every key, in all 4 databases, has the one spelling of its URL (#26): any other spelling is a second record for 1 page
                   urls <- readMetadataURLs
                   let uncanonical = [(k, canonicalURL (pathText k)) | k <- urls, canonicalURL (pathText k) /= pathText k]
                   unless (null uncanonical) $ logError Url "testAll" ("Metadata keys not in their canonical spelling (" <> tshow (length uncanonical) <> "); `(key, canonical)`") (map tshow (take 20 uncanonical))
                   let invisible = [(k, invisibleCharacters (pathText k)) | k <- urls, not (null (invisibleCharacters (pathText k)))]
                   unless (null invisible) $ logError Url "testAll" "Metadata keys with invisible characters; `(key, characters)`" (map tshow invisible)
                   -- no field holds a control character, bidirectional control, byte-order mark or U+FFFD: damage from a scrape or bad decoding
                   let corrupt = [(k, bad) | (k, (title, author, _, _, _, _, abstract)) <- metadataRows md, let bad = concatMap corruptCharacters [pathText k, title, author, abstract], not (null bad)]
                   unless (null corrupt) $ logError Metadata "testAll" ("Metadata records with corrupt characters (" <> tshow (length corrupt) <> "); `(key, characters)`") (map tshow (take 30 corrupt))
                   -- Inspect all stored keys before filtering. Compiled links have already lost tracking parameters.
                   rawArchives <- readArchiveMetadata
                   archiveKeys <- map fst <$> readArchiveRows
                   let archiveUncanonical = [(k, clean) | k <- archiveKeys, let clean = canonicalURL (pathText k), clean /= pathText k]
                   unless (null archiveUncanonical) $ logError Url "testAll" ("Archive keys with tracking parameters or noncanonical escapes (" <> tshow (length archiveUncanonical) <> "); `(key, canonical)`") (map tshow (take 20 archiveUncanonical))
                   am <- checkArchiveMetadata rawArchives
                   concurrently_
                      (do
                         logInfo "testAll" "Testing rewrite-rule lists for order-independence…" []
                         testRewriteLists (take 3000 $ filter (not . T.null) $ map (\(t,_,_,_,_,_,_) -> t) $ M.elems md)
                      )
                      (do
                         let linkids = map (url2ID . keyText) $ M.keys md
                         let linkidLength = length $ isUniqueList linkids
                         logInfo "testAll" "Checked URL hash uniqueness for" [tshow linkidLength]

                         let invalidIDs = filter (\i -> not (isValidID i || isDate i)) linkids
                         unless (null invalidIDs) $ logError Test "testAll" "IDs: Some IDs are valid dates, which should never happen and indicates metadata corruption" (map tshow invalidIDs)

                         logInfo "testAll" "Testing file-transclusions…" []
                         let fileTranscludes = fileTranscludesTest generateFileTransclusionBlock md am
                         let fileTranscludesResults = filter (uncurry (/=)) fileTranscludes
                         unless (null fileTranscludesResults) $ logError Test "testAll" "File-transclude unit test suite has errors" (map tshow fileTranscludesResults)

                         unless (null authorCollapseTest) $ logError Test "testAll" "Author-collapse test suite has errors" (map tshow authorCollapseTest)

                         xn <- testXOTD
                         logInfo "testAll" "Testing X-of-the-day data… verified" [tshow xn]
                      )
               , do
                   unless (null printDoubleTestSuite) $ logError Test "testAll" "Double-printing function test suite has errors" (map tshow printDoubleTestSuite)

                   unless (null Cycle.testCycleDetection) $ logError Test "testAll" "Cycle-detection test suite has errors" (map tshow Cycle.testCycleDetection)

                   unless (null titleCaseTest) $ logError Test "testAll" "Title-case typography test suite has errors" (map tshow titleCaseTest)
                   unless (null abstractBlockquotesTest) $ logError Test "testAll" "Abstract-blockquote typography test suite has errors" (map tshow abstractBlockquotesTest)

                   let completionProgressTests =
                         filter (\(status,progress) -> completionProgressInline status /= completionProgressExpected status progress) $
                         Config.Typography.completionMap ++ [("0","0"), ("50","50"), ("100","100")]
                   unless (null completionProgressTests) $ logError Test "testAll" "Completion-progress typography test suite has errors" (map tshow completionProgressTests)

                   unless (null dateRangeDurationTestCasesTestsuite) $ logError Test "testAll" "Date-range-duration subscript typography test suite has errors" (map tshow dateRangeDurationTestCasesTestsuite)

                   logInfo "testAll" "Tested HTML/author cleanup rules for infinite loops, verified" [tshow (length (cleanAbstractsHTMLTest <> cleanAuthorsTest))]
                   unless (null testSitewideRewrites) $ logError Test "testAll" "Site-wide rewrite rules unsafe for `gwsed` (empty, identical, self-containing, or with tabs/line-breaks)" (map tshow testSitewideRewrites)
                   unless (null cleanAuthorsUnitTest) $ logError Test "testAll" "Author cleanup test-cases failed; `(input, intended output, current output)`" (map tshow cleanAuthorsUnitTest)

                   -- every listed host & extension must actually be skipped, & the test-cases must come out as intended:
                   let titleSkipFailures = filter (\(u, skip) -> titleUnfetchable u /= skip) $
                         Config.Metadata.Title.titleSkipTestCases
                         ++ [("https://" <> h <> "/page", True) | h <- Config.Metadata.Title.titleSkipHosts]
                         ++ [("https://www." <> h <> "/page", True) | h <- Config.Metadata.Title.titleSkipHosts]
                         ++ [("https://example.com/file" <> e, True) | e <- Config.Metadata.Title.titleSkipExtensions]
                   unless (null titleSkipFailures) $ logError Test "testAll" "Title-download skip rules (`Metadata.Title.titleUnfetchable`) have errors; `(URL, intended skip)`" (map tshow titleSkipFailures)

                   logInfo "testAll" "Testing tag rewrites…" []
                   testTags

                   logInfo "testAll" "Testing live-link-popup rules…" []
                   unless (null linkLiveTest) $ logError Test "testAll" "Live link popup rules have errors" (map tshow linkLiveTest)
                   unless (null linkLiveHeadersTest) $ logError Test "testAll" "Live link popup header-checking rules have errors; `(test, intended, actual)`" (map tshow linkLiveHeadersTest)
               , do
                   _ <- linkLivePrioritize -- generate testcases for new live-link targets
                   -- NOTE: we skip `linkLiveTestHeaders` due to requiring too much time & IO & bandwidth, and instead do it once in a while post-sync

                   testInflation

                   let tooltipResults = filter (\((t1, t2), goodResult) -> tooltipToMetadata t1 t2 /= goodResult) Config.Misc.tooltipToMetadataTestcases
                   unless (null tooltipResults) $ logError Test "testAll" "Tooltip-parsing rules have errors" (map tshow tooltipResults)

                   let fileGuessResults = testGuessAuthorDate
                   unless (null fileGuessResults) $ logError Test "testAll" "File metadata-guessing unit-tests have errors" (map tshow fileGuessResults)
                   unless (null videoTest) $ logError Test "testAll" "Video metadata-parsing unit-tests have errors" (map tshow videoTest)

                   fakeDate <- lookupEnv "FAKETIME" -- set by `test-isolated.py --date`: at a later date, Wikipedia's TLS certificate has expired
                   interwikiUnitTests <- if isJust fakeDate then pure True else do
                     a <- Interwiki.isWPArticle False "https://en.wikipedia.org/wiki/George_Washington_XYZ"
                     b <- Interwiki.isWPArticle False "https://en.wikipedia.org/wiki/George_Washington"
                     c <- Interwiki.isWPDisambig "Mercury"
                     d <- Interwiki.isWPDisambig "George_Washington"
                     pure (not a && b && c == Just True && d == Just False)

                   let utext = utextTestSuite rawMarkdown2Utext (rawMarkdown2UtextStyled (defaultStyle { sLigature = True }))
                   unless (null utext) $ logError Test "testAll" "Utext test suite has errors" (map tshow utext)

                   unless interwikiUnitTests $
                     logError Test "testAll" "Interwiki disambig or non-existence checks failed?" []

                   generateSimilarTestSuite

                   unless (null redirectGuesserTest) $
                     logError Test "testAll" "Redirect guesser tests have errors" (map tshow redirectGuesserTest)
               ]

             logInfo "testAll" "Testing finished" []
