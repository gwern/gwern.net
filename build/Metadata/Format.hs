{-# LANGUAGE OverloadedStrings #-}
-- Various string-munging utilities aimed at metadata; authors are handled in Metadata.Author, titles in Metadata.Title, dates in Metadata.Date

module Metadata.Format (badUrlRegex, balanced, checkURL, cleanAbstractsHTML, cleanAbstractsHTMLTest, cleanAbstractsHTMLWith, cleanTitleHTML,
                        cleanTitleHTMLTest, filterMeta, footnoteRegex, htmlFixedRewrites, htmlRegexRewrites, pageNumberParse, preferredSource,
                        printDouble, printDoubleTestSuite, processDOI, processDOIArxiv, sectionAnonymousRegex, trimTitle) where

import Data.Char (isAlpha, isAlphaNum, isMark, isSpace)
import Data.List (intercalate, partition, sortOn)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T (any, breakOn, breakOnAll, breakOnEnd, drop, dropEnd, elem, head, isInfixOf, isPrefixOf, isSuffixOf, last, length, null, pack, replace, span,
                                 splitAt, strip, stripPrefix, stripSuffix, takeWhile, takeWhileEnd, uncons, unsnoc, Text)
import Numeric (showFFloat)
import Numeric.Natural (Natural)

import Text.Regex.TDFA ((=~))

import Count (chunksOfCount, positiveSetting)
import Cycle (testInfixRewriteLoops)
import Metadata.Arxiv (arxivDOI, parseArxiv)
import Metadata.HTML (balancedInlineHTMLReplacement, containsHTMLTag, mapHTMLText, mapHTMLTextEdges, mapHTMLTextOutsideLinks, protectNativeHTMLAttributes)
import Metadata.URLCruft (deduplicateURL)
import Unique (isUniqueList)
import Utils (anyInfixT, delete, errorT, fixedPoint, isFinite, replaceMany, sed, sedMany, trim, trimNbsp, tshow)

import qualified Config.Metadata.Format as C (filterMetaBadSubstrings, filterMetaBadWholes, htmlAutolinkRegexps, htmlRewriteFixed, htmlRewriteFixedTitle,
                                              htmlRewriteRegexpAfter, htmlRewriteRegexpBefore, printDoubleTests, titleHTMLTestCases)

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
balanced str = let visible = dropProseComments str in go visible [] visible
  where
    -- An HTML comment of prose is never seen by the reader, & may well quote half of a parenthetical: '<!-- TODO: "(foo" is a typo -->'.
    -- But one of punctuation alone is a deliberate counterweight to a bracket which *should* be unbalanced, so it counts:
    -- "Really bumming me out :( <!-- :) --> Sleep is difficult."
    dropProseComments :: T.Text -> T.Text
    dropProseComments t = case T.breakOn "<!--" t of
      (before, "")   -> before
      (before, rest) -> let (comment, after) = T.breakOn "-->" rest in
                          before <> (if T.any isAlpha comment then "" else comment) <> dropProseComments (T.drop 3 after)
    -- (what is left to scan, the stack of open brackets, the text from the outermost open bracket on).
    -- Runs on every title & abstract of every metadata check, so it skips from one bracket or quote to the next
    -- on the `Text`, rather than unpacking megabytes of abstracts into `String`s.
    go :: T.Text -> String -> T.Text -> T.Text
    go t stack outer = let (skipped, rest) = T.span (not . special) t in
      case T.uncons rest of
        Nothing -> if null stack then "" else outer
        Just (s, ss)
          | emoticon skipped s ss && take 1 stack /= "(" -> go ss stack outer -- (inside parentheses, it closes them: '(Except the last one :-)')
          | s == '"' -> case stack of
                          ('"':stack') -> go ss stack' outer
                          _            -> go ss ('"':stack) outer'
          | s `elem` openBrackets -> go ss (s:stack) outer'
          | otherwise -> case stack of -- a closing bracket
                           (top:stack') | top == matchingBracket s -> go ss stack' outer
                           _                                       -> rest
          where outer' = if null stack then rest else outer
    -- A smiley's mouth is not a bracket: ' :-)', ' ;)' etc, set off by a space before & not running into a word after.
    emoticon skipped s ss = s == ')' && any (`T.isSuffixOf` skipped) [" :", " ;", " :-", " ;-"] &&
                            maybe True (not . isAlphaNum . fst) (T.uncons ss)
    special c = c == '"' || c == '(' || c == ')' || c == '[' || c == ']' || c == '{' || c == '}'
    openBrackets = "([{" :: String
    matchingBracket ')' = '('
    matchingBracket ']' = '['
    matchingBracket '}' = '{'
    matchingBracket _ = error "Metadata.Format.balanced: Invalid bracket"

-- print out Doubles long-form, not in scientific notation. By default, Haskell will print values like '10e8', which is bad for downstream users like the inflation-adjuster JavaScript. But it turns out to be surprisingly hard to print out the literal of a Double/Float without rounding, scientific notation, fractions, precision limitations, or other issues. This tries to do so using Numeric.showFFloat, and includes a test-suite of examples to ensure the String is as expected. For very small amounts like '1.0000000000000002', they will be rounded (to '1').
-- Precision '0' means nothing after the decimal point, like '0'; '1' means 1 digit after the decimal like '0.1', etc.
printDouble :: Natural -> Double -> T.Text
printDouble precision x
    | not (isFinite x) = error $ "Metadata.Format.printDouble: non-finite input " ++ show x
    | precision > fromIntegral (maxBound :: Int) = error "Metadata.Format.printDouble: precision exceeds Int"
    | otherwise = T.pack $ addCommas $ trimFraction $ showFFloat (Just places) x "" -- OK: showFFloat produces a String
  where
    -- A binary64 value needs at most 1074 fractional decimal places.
    places = fromIntegral (min 1074 precision)
    trimFraction s =
      let (whole, suffix) = break (== '.') s
          digits = reverse $ dropWhile (== '0') $ reverse $ drop 1 suffix
      in if null digits then if whole == "-0" then "0" else whole
         else whole ++ "." ++ digits

    addCommas :: String -> String
    addCommas str
        | '-' `elem` str = '-' : addCommas (tail str)
        | '.' `elem` str = let (intPart, fracPart) = break (== '.') str
                           in addCommasToIntPart intPart ++ fracPart
        | otherwise = addCommasToIntPart str

    addCommasToIntPart :: String -> String
    addCommasToIntPart = reverse . intercalate "," . chunksOfCount (positiveSetting "digit group width" 3) . reverse

printDoubleTestSuite :: [(Double, Natural, T.Text, T.Text)]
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
                if not doubleURL then return () else errorT ("Metadata.Format.checkURL: double URL check failed, was the URL mangled or accidentally duplicated or 2 URLs concatenated? Retry with fixed URL. Input: " <> u)

processDOI, processDOIArxiv :: T.Text -> T.Text
processDOI "" = error "Metadata.Format.processDOI: passed an empty DOI string to clean up, which should never happen."
processDOI d = replaceMany [("–", "-"), ("—", "-"), ("https://doi.org/", "")] $ sed "^doi:" "" d
processDOIArxiv url = case parseArxiv url of
  Just (paper,_) -> arxivDOI paper
  Nothing -> errorT ("Metadata.Format.processDOIArxiv: Invalid arXiv paper URL: " <> url)

-- test for possible infinite-loops in the rewrite suite; our initial source of cases is just the fixed-string rewrites.
-- The cycle detector is not enough because the rewrites operate infix, not by replacing the *whole* string, so it's possible to have expansion/contraction which produces loops.
cleanAbstractsHTMLTest :: [(T.Text,T.Text,T.Text)]
cleanAbstractsHTMLTest = testInfixRewriteLoops C.htmlRewriteFixed cleanAbstractsHTML

-- run all necessary rewrites on a string to clean up malformation, inconsistent formatting, errors, convert to house style, etc
cleanAbstractsHTML :: T.Text -> T.Text
cleanAbstractsHTML = cleanAbstractsHTMLWith C.htmlRewriteRegexpBefore C.htmlRewriteFixed C.htmlRewriteRegexpAfter C.htmlAutolinkRegexps . mapHTMLTextOutsideLinks openAdverbs . numberListMarkers

-- An '-ly' adverb is not hyphenated to the word it modifies ("highly cited", not "highly-cited"), except in "statistically-significant":
-- see `/style-guide-gwerndown#adverb-hyphens`. Skipped: links & titles (`cleanTitleHTML`), which may quote a published title, and longer
-- compounds ("infinitely-many-sites model"). Adverbs are listed by ending, to avoid nouns & adjectives ("family-", "early-").
-- `sync.sh` lints for the same endings.
openAdverbs :: T.Text -> T.Text
openAdverbs = T.replace "tatistically signif" "tatistically-signif" . fixedPoint (sed ("(^|[^-/.a-zA-Z0-9])(" <> adverbs <> ")-([a-z]+)($|[^-a-zA-Z])") "\\1\\2 \\4\\5")
  where adverbs = "[a-zA-Z]{2,}(ally|[aiu]bly|ntly|ngly|edly|ously|ively|tely|arily|ctly)|[Ff]ully|[Hh]ighly|[Ww]idely|[Nn]ewly|[Pp]oorly|[Pp]urely|[Bb]roadly|[Rr]oughly|[Ww]eakly|[Cc]losely|[Hh]eavily|[Ee]asily|[Oo]verly|[Nn]early|[Mm]ostly|[Rr]andomly|[Cc]ommonly|[Uu]niformly|[Ss]imilarly|[Ff]reshly|[Tt]ightly|[Ff]inely|[Bb]adly|[Pp]roperly|[Cc]learly"

-- Inline list markers → house style: `(i) foo, (ii) bar`, `i) foo, ii) bar`, `a) foo, b) bar`, or `1) foo, 2) bar` → `(1) foo, (2) bar`.
-- As fixed-string rules, these also rewrote function arguments & variables: 'F(x)' → 'F(10)', 'f(f(i))' → 'f(f(1))'.
-- So a marker is converted only as part of a run starting at the first marker & with at least 2 markers (an 'x' is a 10 only
-- after i–ix), & only where it stands alone: not attached to a preceding symbol, inline markup included ('<em>f</em>(x)').
numberListMarkers :: T.Text -> T.Text
numberListMarkers t0 = foldl number t0 [ (attachable, [ "(" <> r <> ")" | r <- romans ])
                                       , (halfOpen,   [ r <> ")" | r <- romans ])
                                       , (halfOpen,   [ T.pack [c, ')'] | c <- ['a'..'k'] ]) -- OK: built from code points
                                       , (halfOpen,   [ tshow n <> ")" | n <- [(1::Int)..20] ]) ]
  where
    romans = ["i", "ii", "iii", "iv", "v", "vi", "vii", "viii", "ix", "x"]
    number t (valid, markers)
      | length run < 2 = t
      | otherwise = foldl (\acc (n, m) -> replaceValid valid m ("(" <> tshow n <> ")") acc) t (zip [(1::Int)..] run)
      where run = takeWhile (\m -> not (null (offsets valid m t))) markers
    offsets valid m t = [ T.length pre | (pre, rest) <- T.breakOnAll m t, not (insideTag pre), valid pre (T.drop (T.length m) rest) ]
    -- back to front, so that a replacement does not shift the remaining offsets:
    replaceValid valid m new t = foldr (\i acc -> let (pre, rest) = T.splitAt i acc in pre <> new <> T.drop (T.length m) rest) t (offsets valid m t)
    attachable pre _ = maybe True (\c -> not (isAlphaNum c || isMark c || c `T.elem` ")]}|'′’*_")) (precedingChar pre)
    -- `a)` has no opening parenthesis of its own, so it must not close somebody else's: '(plan a) is'
    halfOpen pre post = maybe True isSpace (precedingChar pre) && maybe True (\(c,_) -> isSpace c || c == '<') (T.uncons post) &&
                        not ("(" `T.isSuffixOf` T.dropEnd (T.length (T.takeWhileEnd (not . (`T.elem` "()")) pre)) pre)
    insideTag pre = let afterBracket = T.takeWhileEnd (not . (`T.elem` "<>")) pre in
                      "<" `T.isSuffixOf` T.dropEnd (T.length afterBracket) pre && maybe False (\(c,_) -> isAlpha c || c == '/' || c == '!') (T.uncons afterBracket)
    -- the character displayed before this point: looks through inline tags; `Nothing` at the start of a block
    precedingChar pre = case T.unsnoc pre of
      Nothing -> Nothing
      Just (before, '>') | "<" `T.isInfixOf` before ->
        let (upToTag, tag) = T.breakOnEnd "<" before
            name = T.takeWhile isAlphaNum (fromMaybe tag (T.stripPrefix "/" tag))
        in if name `elem` ["em", "strong", "i", "b", "sub", "sup", "span", "a", "code"] then precedingChar (T.dropEnd 1 upToTag) else Nothing
      Just (_, c) -> Just c

-- The same for titles, without the rules which alter wording or add links: see `C.htmlRewriteFixedTitle`. Every scraper must
-- use this for titles, as `cleanAbstractsHTML` damages them irreversibly.
cleanTitleHTML :: T.Text -> T.Text
cleanTitleHTML = cleanAbstractsHTMLWith C.htmlRewriteRegexpBefore C.htmlRewriteFixedTitle C.htmlRewriteRegexpAfter []

cleanTitleHTMLTest :: [(T.Text,T.Text,T.Text)]
cleanTitleHTMLTest = [ (i, o, r) | (i, o) <- C.titleHTMLTestCases, let r = cleanTitleHTML i, r /= o ]

-- The pipeline, parameterized by its 4 rule lists (before-regexps, fixed strings, after-regexps, autolink regexps), so that
-- `Test.rewriteListsUnordered` can check that reordering any one of them does not change the results.
cleanAbstractsHTMLWith :: [(T.Text,T.Text)] -> [(T.Text,T.Text)] -> [(T.Text,T.Text)] -> [(T.Text,T.Text)] -> T.Text -> T.Text
cleanAbstractsHTMLWith before fixed after autolink = protectNativeHTMLAttributes ruleStrings (fixedPoint cleanAbstractsHTML')
 where cleanAbstractsHTML' :: T.Text -> T.Text
       cleanAbstractsHTML' = trim . mapHTMLTextOutsideLinks (sedMany autolink) .
                            htmlRegexRewrites after .
                            htmlFixedRewrites fixed . htmlRegexRewrites before
       ruleStrings = concatMap (\(b, a) -> [b, a]) $ before ++ fixed ++ after ++ autolink

-- Fixed rules are applied in a canonical order, longest key first (ties: reverse-alphabetical), whatever their order
-- in the config list: a rule whose key contains another rule's key is the more specific & must get the first chance
-- to match. (The regex rules below are still applied in list order, right-to-left.) A rule of a phrase to itself
-- is an exception, protecting that phrase from all the other rules. Only plain-prose
-- patterns producing balanced inline markup are restricted to text tokens;
-- explicit HTML repairs and plain-text URL canonicalization retain their scope.
-- A no-match shortcut avoids reparsing HTML for every configured fixed rule.
htmlFixedRewrites :: [(T.Text, T.Text)] -> T.Text -> T.Text
htmlFixedRewrites rules = apply
  where
    (exceptions, rewriteRules) = partition (uncurry (==)) (isUniqueList rules)
    rewrites = map scoped (sortOn (\(before, _) -> (T.length before, before)) rewriteRules) -- canonical order: longest key first
    -- An *exception* is a rule which 'rewrites' a phrase to itself, like `("Approximately this", "Approximately this")`:
    -- the phrase is swapped for a private-use placeholder while the other rules run & then put back, so that no rule
    -- (here, `("Approximately ", "~")`) can touch it. Longest exception first, so that one may contain another.
    placeholders = zip (map fst (sortOn (\(before, _) -> (negate (T.length before), before)) exceptions))
                       [ T.pack ['\xF8F0', toEnum (0xE000 + i), '\xF8F1'] | i <- [(0::Int)..] ] -- OK: placeholders built from code points
    apply input = case filter (\(phrase, _) -> phrase `T.isInfixOf` input) placeholders of
                    []   -> foldr ($) input rewrites
                    hits -> foldl (\x (phrase, placeholder) -> T.replace placeholder phrase x)
                                  (foldr ($) (foldl (\x (phrase, placeholder) -> T.replace phrase placeholder x) input hits) rewrites)
                                  hits
    scoped (before, after)
      | not (containsHTMLTag before) && balancedInlineHTMLReplacement after =
          -- A rule which begins/ends with a space on both sides, like `(" L0", " 𝓁<sub>0</sub>")`, uses the space to mean
          -- 'at a word boundary'. A block boundary (`<p>L0 norm…`) is one too but has no space, so such rules silently never
          -- fired there; we match them against a text token temporarily padded with a space at a block boundary.
          let anchorL = " " `T.isPrefixOf` before && " " `T.isPrefixOf` after
              anchorR = " " `T.isSuffixOf` before && " " `T.isSuffixOf` after
              core    = T.strip before
              padded blockBefore blockAfter t =
                let padL = anchorL && blockBefore && not (T.null t) && not (isSpace (T.head t))
                    padR = anchorR && blockAfter  && not (T.null t) && not (isSpace (T.last t))
                    t'   = T.replace before after ((if padL then " " else "") <> t <> (if padR then " " else ""))
                in (if padR then T.dropEnd 1 else id) ((if padL then T.drop 1 else id) t')
          in if (anchorL || anchorR) && not (T.null core)
             then \input -> if core `T.isInfixOf` input then mapHTMLTextEdges padded input else input
             else \input -> if before `T.isInfixOf` input then mapHTMLText (T.replace before after) input else input
      | otherwise = T.replace before after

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
          let result = sed before after input
          in if result == input then input else mapHTMLText (sed before after) input
      | otherwise = sed before after

-- | Which page to annotate, when a link has no record yet: an arXiv abstract & not its PDF, LessWrong & not a mirror.
-- This may be another page, so it must not be used to find the record or the files of a link: that is `Metadata.LinkKey.toKey`.
preferredSource :: T.Text -> T.Text
preferredSource u | "https://gwern.net/" `T.isPrefixOf` l = T.replace "https://gwern.net/" "/" l
                   -- so we can more carelessly tag PDFs,
                     -- like `gwtag adversarial https://arxiv.org/pdf/2406.20053`, and create the annotation for the abstract page instead:
                   -- eg. "https://arxiv.org/pdf/2406.20053#org=foo"
                   -- → "https://arxiv.org/abs/2406.20053#org=foo"
                   | "https://arxiv.org/" `T.isPrefixOf` l = T.replace "https://arxiv.org/html/" "https://arxiv.org/abs/" $ T.replace "https://arxiv.org/abs//" "https://arxiv.org/abs/" $ sedMany [("https://arxiv.org/pdf/([0-9.]+)([&#]org=[a-z]+)?$", "https://arxiv.org/abs/\\1\\2")] l
                   -- | head l == '#' = l
                   | otherwise = delete "\8203" $ T.replace "https://xcancel.com/" "https://x.com/" $ T.replace "https://www.greaterwrong.com/" "https://www.lesswrong.com/" l
  where l = deduplicateURL u

filterMeta :: T.Text -> T.Text
filterMeta ea = if anyInfixT ea C.filterMetaBadSubstrings || elem ea C.filterMetaBadWholes then "" else ea

-- title clean up: delete the period at the end of many titles, extraneous colon spacing, remove Arxiv's newline+double-space, and general whitespace cleaning
trimTitle :: T.Text -> T.Text
trimTitle t = let t' = sedMany [("†.*", ""), -- eg. "Relation of Serum 25-Hydroxyvitamin D to Heart Rate and Cardiac Work (from the National Health and Nutrition Examination Surveys)†\n†Conflict of interest: Dr. Simpson receives support from Abbott Laboratories, Chicago, Illinois"
                                          ("([a-z])_ ", "\\1: ")] $ -- a lot of Elsevier papers replace colons with underscores (‽) in PDF metadata eg. "Compensatory conspicuous communication_ Low status increases jargon use"
                       replaceMany [(" : ", ": "), ("\n ", " ")] $ trim $ trimNbsp t in
                if T.null t then "" else fromMaybe t' (T.stripSuffix "." t') -- delete a (single) final period

 -- eg. "foo.pdf#page=50&org=openai" → "50"; "foo.pdf" → ""
pageNumberParse :: T.Text -> T.Text
pageNumberParse u = let pg = sed ".*\\.pdf#page=([0-9]+).*" "\\1" u
                    in if u == pg then "" else pg
