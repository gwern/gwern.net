{-# LANGUAGE OverloadedStrings #-}
-- Various string-munging utilities aimed at metadata; authors are handled in Metadata.Author, titles in Metadata.Title, dates in Metadata.Date

module Metadata.Format where

import Data.List (intercalate, unfoldr)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T (drop, isInfixOf, isPrefixOf, null, pack, stripSuffix, unpack, Text)
import Numeric (showFFloat)

import Text.Regex.TDFA ((=~))

import Cycle (testInfixRewriteLoops)
import Metadata.HTML (mapHTMLText, mapHTMLTextOutsideLinks, protectNativeHTMLAttributes, containsHTMLTag, balancedInlineHTMLReplacement)
import Utils (anyInfixT, fixedPoint, replaceT, replaceManyT, sedT, sedManyT, trimT, deleteT, viaText)
import Unique (isUniqueList)
import qualified Config.Metadata.Format as C

-- | Check if brackets & quotes in a string are balanced.
--
-- Checks for balance of '()', '[]', & '{}' brackets, and double-quotes in the input string.
-- Returns an empty string if balanced, or the substring from the first unbalanced
-- bracket otherwise. It uses a helper function with a stack to track open brackets.
--
-- Examples:
--  > balanced "(abc[de]{fg})" → "" (balanced)
--  > balanced "(abc]de)"     → "c]de)" (unbalanced)
--  > balanced  "foo bar bar \" test test" → "\" test test"
--
-- Returns: Empty string if balanced, substring from first unbalanced bracket otherwise.
balanced :: T.Text -> T.Text
balanced str = helper (T.unpack str) "" 0 0
  where
    helper :: String -> String -> Int -> Int -> T.Text -- (remaining characters, stack of open brackets, position, position of the outermost open bracket)
    helper [] stack _ idx = if null stack then "" else T.drop idx str
    helper (s:ss) stack n idx
      | s == '"' =
          if not (null stack) && head stack == '"'
            then helper ss (tail stack) (n+1) (if null stack then n else idx)
            else helper ss ('"':stack)  (n+1) (if null stack then n else idx)
      | s `elem` openBrackets = helper ss (s:stack) (n+1) (if null stack then n else idx)
      | s `elem` closeBrackets =
          if not (null stack) && head stack == matchingBracket s
            then helper ss (tail stack) (n+1) (if null stack then n else idx)
            else T.drop n str
      | otherwise = helper ss stack (n+1) idx
    openBrackets = "([{" :: String
    closeBrackets = ")]}" :: String
    matchingBracket ')' = '('
    matchingBracket ']' = '['
    matchingBracket '}' = '{'
    matchingBracket _ = error "Invalid bracket"

-- print out Doubles long-form, not in scientific notation. By default, Haskell will print values like '10e8', which is bad for downstream users like the inflation-adjuster JavaScript. But it turns out to be surprisingly hard to print out the literal of a Double/Float without rounding, scientific notation, fractions, precision limitations, or other issues. This tries to do so using Numeric.showFFloat, and includes a test-suite of examples to ensure the String is as expected. For very small amounts like '1.0000000000000002', they will be rounded (to '1').
-- Precision '0' means nothing after the decimal point, like '0'; '1' means 1 digit after the decimal like '0.1', etc.
printDouble :: Int -> Double -> T.Text
printDouble precision x
    | x > 1.7976931348623157e308 || x < -1.7976931348623157e308 =
        error $ "printDouble: Extreme unsupported value past what showFFloat supports; you'll have to handle this differently: " ++ show x
    | otherwise = T.pack $ addCommas $ removeTrailingZeros $ showFFloat (Just precision) x "" -- NOTE: `String` internally: `showFFloat` is a `String` function
  where
    removeTrailingZeros, drop1IfDot :: String -> String
    removeTrailingZeros "-0"   = "0"
    removeTrailingZeros "-0."  = "0"
    removeTrailingZeros "-0.0" = "0"
    removeTrailingZeros "0.0"  = "0"
    removeTrailingZeros "0"    = "0"
    removeTrailingZeros y = drop1IfDot $ reverse $ dropWhile (== '0') $ reverse y
    drop1IfDot xs = if last xs == '.' then init xs else xs

    addCommas :: String -> String
    addCommas str
        | '-' `elem` str = '-' : addCommas (tail str)
        | '.' `elem` str = let (intPart, fracPart) = break (== '.') str
                           in addCommasToIntPart intPart ++ fracPart
        | otherwise = addCommasToIntPart str

    addCommasToIntPart :: String -> String
    addCommasToIntPart = reverse . intercalate "," . chunksOf 3 . reverse

    chunksOf :: Int -> [a] -> [[a]]
    chunksOf n = takeWhile (not . null) . unfoldr (Just . splitAt n)

printDoubleTestSuite :: [(Double, Int, T.Text, T.Text)]
printDoubleTestSuite = filter (\(_,_,expected,actual) -> expected /= actual) $ map (\(n,prec,s) -> (n,prec,s, printDouble prec n )) C.printDoubleTests

footnoteRegex, sectionAnonymousRegex, badUrlRegex :: String -- regex patterns (for `=~`), not data
-- 'YYYY[-MM[-DD]?]?': '2020', '2020-01', '2020-01-01' etc
-- '/Foo#fn3', 'Foo#fn1', 'Foo-Bar-2020#fn999' etc
footnoteRegex         = "^/?[[:alnum:]-]+#fn[1-9][0-9]*$"
-- unnamed sections which receive Pandoc positional auto-names like "#section-1", "#section-15"; unstable, should be named if ever to be linked to, etc.
sectionAnonymousRegex = "^#section-[0-9]+$"
badUrlRegex           = "http.*http|doc/.*doc/"::String

-- Heuristic checks for specific link sources:
checkURL :: T.Text -> IO ()
checkURL u = do let doubleURL = u =~ badUrlRegex -- I keep accidentally concatenating Arxiv URLs when tagging.
                if not doubleURL then return () else error ("Metadata.Format.checkURL: double URL check failed, was the URL mangled or accidentally duplicated or 2 URLs concatenated? Retry with fixed URL. Input: " ++ T.unpack u)

processDOI, processDOIArxiv :: T.Text -> T.Text
processDOI "" = error "Metadata.Format.processDOI: passed an empty DOI string to clean up, which should never happen."
processDOI d = replaceManyT [("–", "-"), ("—", "-"), ("https://doi.org/", "")] $ sedT "^doi:" "" d
 -- Arxiv has some weird URLs and edge-cases like <https://arxiv.org/abs/hep-ph/0204295> (note double-subdirectory & lack of period-separation).
processDOIArxiv "" = error "Metadata.Format.processDOIArxiv: passed an empty DOI string to clean up, which should never happen."
processDOIArxiv url = "10.48550/arXiv." <>
                               sedT "https://arxiv.org/[a-z-]+/([0-9]+\\.[0-9]+).*" "\\1" -- regular current Arxiv URL pattern
                               (sedT "https://arxiv.org/abs/[a-z-]+/([0-9]+).*" "\\1" url) -- old-style like 'hep-ph'

-- test for possible infinite-loops in the rewrite suite; our initial source of cases is just the fixed-string rewrites.
-- The cycle detector is not enough because the rewrites operate infix, not by replacing the *whole* string, so it's possible to have expansion/contraction which produces loops.
cleanAbstractsHTMLTest :: [(T.Text,T.Text,T.Text)]
cleanAbstractsHTMLTest = testInfixRewriteLoops C.htmlRewriteFixed cleanAbstractsHTML

-- run all necessary rewrites on a string to clean up malformation, inconsistent formatting, errors, convert to house style, etc
cleanAbstractsHTML :: T.Text -> T.Text
cleanAbstractsHTML = protectNativeHTMLAttributes ruleStrings (fixedPoint cleanAbstractsHTML')
 where cleanAbstractsHTML' :: T.Text -> T.Text
       cleanAbstractsHTML' = trimT . mapHTMLTextOutsideLinks (sedManyT C.htmlAutolinkRegexps) .
                            htmlRegexRewrites C.htmlRewriteRegexpAfter .
                            htmlFixedRewrites C.htmlRewriteFixed . htmlRegexRewrites C.htmlRewriteRegexpBefore
       ruleStrings = concatMap (\(before, after) -> [before, after]) $
         C.htmlRewriteRegexpBefore ++ C.htmlRewriteFixed ++ C.htmlRewriteRegexpAfter ++ C.htmlAutolinkRegexps

-- Retain replaceMany/sedMany's right-to-left rule ordering. Only plain-prose
-- patterns producing balanced inline markup are restricted to text tokens;
-- explicit HTML repairs and plain-text URL canonicalization retain their scope.
-- A no-match shortcut avoids reparsing HTML for every configured fixed rule.
htmlFixedRewrites :: [(T.Text, T.Text)] -> T.Text -> T.Text
htmlFixedRewrites rules = apply
  where
    rewrites = map scoped (isUniqueList rules)
    apply input = foldr ($) input rewrites
    scoped (before, after)
      | not (containsHTMLTag before) && balancedInlineHTMLReplacement after = \input ->
          if before `T.isInfixOf` input then mapHTMLText (replaceT before after) input else input
      | otherwise = replaceT before after

-- Regex '<' can encode HTML matching in ways a literal tag scanner cannot
-- classify. Leave those rules structural; the native title/alt guard still
-- protects their attributes. Avoid a second regex pass when nothing matched.
htmlRegexRewrites :: [(T.Text, T.Text)] -> T.Text -> T.Text
htmlRegexRewrites rules = apply
  where
    rewrites = map scoped (isUniqueList rules)
    apply input = foldr ($) input rewrites
    scoped (before, after)
      | not ("<" `T.isInfixOf` before) && balancedInlineHTMLReplacement after = \input ->
          let result = sedT before after input
          in if result == input then input else mapHTMLText (sedT before after) input
      | otherwise = sedT before after

linkCanonicalize :: T.Text -> T.Text
linkCanonicalize l | "https://gwern.net/" `T.isPrefixOf` l = replaceT "https://gwern.net/" "/" l
                   -- so we can more carelessly tag PDFs,
                     -- like `gwtag adversarial https://arxiv.org/pdf/2406.20053`, and create the annotation for the abstract page instead:
                   -- eg. "https://arxiv.org/pdf/2406.20053#org=foo"
                   -- → "https://arxiv.org/abs/2406.20053#org=foo"
                   | "https://arxiv.org/" `T.isPrefixOf` l = replaceT "https://arxiv.org/html/" "https://arxiv.org/abs/" $ replaceT "https://arxiv.org/abs//" "https://arxiv.org/abs/" $ sedManyT [("https://arxiv.org/pdf/([0-9.]+)([&#]org=[a-z]+)?$", "https://arxiv.org/abs/\\1\\2")] l
                   -- | head l == '#' = l
                   | otherwise = deleteT "\8203" $ replaceT "https://xcancel.com/" "https://x.com/" $ replaceT "https://www.greaterwrong.com/" "https://www.lesswrong.com/" l

filterMeta :: T.Text -> T.Text
filterMeta ea = if anyInfixT ea C.filterMetaBadSubstrings || elem ea C.filterMetaBadWholes then "" else ea

-- title clean up: delete the period at the end of many titles, extraneous colon spacing, remove Arxiv's newline+double-space, and general whitespace cleaning
trimTitle :: T.Text -> T.Text
trimTitle t = let t' = sedManyT [("†.*", ""), -- eg. "Relation of Serum 25-Hydroxyvitamin D to Heart Rate and Cardiac Work (from the National Health and Nutrition Examination Surveys)†\n†Conflict of interest: Dr. Simpson receives support from Abbott Laboratories, Chicago, Illinois"
                                          ("([a-z])_ ", "\\1: ")] $ -- a lot of Elsevier papers replace colons with underscores (‽) in PDF metadata eg. "Compensatory conspicuous communication_ Low status increases jargon use"
                       replaceManyT [(" : ", ": "), ("\n ", " ")] $ trimT t in
                if T.null t then "" else fromMaybe t' (T.stripSuffix "." t') -- delete a (single) final period

 -- eg. "foo.pdf#page=50&org=openai" → "50"; "foo.pdf" → ""
pageNumberParse :: T.Text -> T.Text
pageNumberParse u = let pg = sedT ".*\\.pdf#page=([0-9]+).*" "\\1" u
                    in if u == pg then "" else pg

-- TEMPORARY (#24): `String` versions (suffix `S`) of the above, for the callers which have not yet been converted to `Text`
-- (chiefly whatever handles the still-`String` metadata tuple). Delete each once it has no users.
balancedS, cleanAbstractsHTMLS, linkCanonicalizeS, filterMetaS, trimTitleS, pageNumberParseS, processDOIS, processDOIArxivS :: String -> String
balancedS           = viaText balanced
cleanAbstractsHTMLS = viaText cleanAbstractsHTML
linkCanonicalizeS   = viaText linkCanonicalize
filterMetaS         = viaText filterMeta
trimTitleS          = viaText trimTitle
pageNumberParseS    = viaText pageNumberParse
processDOIS         = viaText processDOI
processDOIArxivS    = viaText processDOIArxiv
checkURLS :: String -> IO ()
checkURLS = checkURL . T.pack
