{-# LANGUAGE OverloadedStrings #-}
module MetadataFormatTest (main) where

import Control.Exception (displayException, evaluate, try, ErrorCall)
import Control.Monad (forM_, replicateM, unless)
import Data.Bits (finiteBitSize)
import Data.Char (isAlphaNum, isDigit)
import Data.List (isInfixOf, permutations)
import Data.Maybe (isJust)
import qualified Data.Text as T (all, any, chunksOf, concat, drop, filter, index, intercalate, isInfixOf, justifyRight, length, null, pack, replace, replicate,
                                 reverse, singleton, splitOn, strip, take, takeEnd, unpack, Text)
import System.FilePath (takeBaseName, takeDirectory, takeExtension, takeFileName)

import Data.Aeson (Value(String))
import qualified Data.Aeson.Key as Key (fromText)
import qualified Data.Aeson.KeyMap as KeyMap (singleton)
import Text.HTML.TagSoup (parseTags, Tag(TagClose, TagOpen))

import Text.Pandoc (nullAttr, Inline(Link, Span, Str))

import Cycle (cycleExists, findCycles, testCycleDetection, testInfixRewriteLoops)
import Image (isImageFilename, isImagePath, isVideoFilename, isVideoPath)
import Inflation (nominalToRealInflationAdjuster, nominalToRealInflationAdjusterHTML, testInflation)
import Metadata.Date (isDate, isValidDate, isYear, readYear)
import Metadata.Format (balanced, cleanAbstractsHTML, htmlFixedRewrites, htmlRegexRewrites, printDouble, printDoubleTestSuite)
import Metadata.HTML (balancedInlineHTMLReplacement, containsHTMLTag, mapHTMLText, mapHTMLTextEdges, mapHTMLTextOutsideLinks, protectNativeHTMLAttributes)
import qualified Metadata.Misc as Misc (entry, fromPairs, pairs, render)
import Page (validateYAMLMetadata)
import PageMetadata (importanceValid)
import Text.Regex (compileTemplate)
import Typography (completionProgressInline)
import Utils (escapeBareAmpersands, formatIntWithCommas, pathBaseName, pathDirectory, pathExtension, pathFileName, sed, sedMany, sedManyUngrouped, trimNbsp,
              tshow)

import qualified Config.Inflation as Prices (annualLevels, validPrice)
import qualified Config.Metadata.Author as CA (cleanAuthorsRegexps)
import qualified Config.Metadata.Format as C (htmlAutolinkRegexps, htmlRewriteFixed, htmlRewriteRegexpAfter, htmlRewriteRegexpBefore, htmlRewriteTestCases)
import qualified Config.Metadata.Misc as Fields (confidenceDisplay, parseLabel, statusDisplay, yamlValidConfidences, yamlValidCssExtensions, yamlValidStatuses,
                                                 Confidence(Impossible))
import Config.Misc (fileExtensionToEnglish)

main :: IO ()
main = do
  check "configured cycle fixtures" (null testCycleDetection)
  let cycleEdges = [(1::Int,2),(2,1)]
  forM_ (permutations ((1,3):cycleEdges)) $ \edges -> do
    check "a second outgoing edge cannot hide a cycle" (cycleExists edges)
    check "only the cycle edges are reported" (findCycles edges == cycleEdges)
  check "repetition is not a cycle" (not (cycleExists [(1::Int,2),(1,2),(1,3),(2,3)]))
  check "duplicate edges, self-loop and a bridge between components" $
    findCycles (cycleEdges ++ [(1,2),(2,3),(3,3),(3,3)]) == cycleEdges ++ [(3,3)]
  -- Test.testAll consumes exactly the list length. A lazy result field used
  -- to make a failing rewrite appear among the successfully tested rules.
  let count step = length (testInfixRewriteLoops [(False, True)] step)
  loop <- try (evaluate (count not)) :: IO (Either ErrorCall Int)
  case loop of
    Left err -> check "reported actual rewrite cycle" ("Cycle detected!" `isInfixOf` displayException err)
    Right _ -> fail "Counted a cyclic rewrite as verified"
  check "counted convergent rewrite" (count (const True) == 1)

  testInflation
  check "decimal formatting including precision zero" (null printDoubleTestSuite)
  let rejected label value = do
        result <- try (evaluate $ length $ show value) :: IO (Either ErrorCall Int)
        case result of
          Left _ -> return ()
          Right _ -> fail label
      adjust text date = nominalToRealInflationAdjuster (Link nullAttr [Str text] (date, ""))
  rejected "oversized precision" (printDouble (fromIntegral (maxBound :: Int) + 1) 10)
  forM_ [0/0,1/0,-1/0] $ \x -> rejected "non-finite formatted amount" (printDouble 2 x)
  forM_ [0,-1,0/0,1/0,-1/0] $ \x -> do
    rejected "invalid annual level" (Prices.annualLevels 2000 [1,x])
    check "invalid bitcoin quote" (not $ Prices.validPrice x)
  forM_ ["$1e309","$1e308k","$1e308"] $ \amount -> rejected "overflowing dollars" (adjust amount "$1913")
  forM_ ["₿NaN","₿Infinity","₿1e308"] $ \amount -> rejected "invalid bitcoin" (adjust amount "₿2019-01-01")
  forM_ ["0x10","0o12","(10)","1,2.3,4",",191","1,,000","1234,567","1.2,345","1e1,000","1e-400"," 12","12 "] $ \bad -> do
    rejected "malformed dollars" (adjust ("$" <> bad) "$1913")
    rejected "malformed bitcoin" (adjust ("₿" <> bad) "₿2019-01-01")
  forM_ ["$0x10k","$1,2m","$$1","$1$2","$1 23","$1 23"] $ \bad ->
    rejected "malformed dollar syntax" (adjust bad "$1913")
  rejected "repeated bitcoin symbol" (adjust "₿1₿2" "₿2019-01-01")
  forM_ ["$0xFF","$ 999","$123","$20000","$-123"] $ \bad ->
    rejected "a zero amount must still validate the target year" (adjust "$0" bad)
  let current value = case value of
        Span (_,_,attrs) _ -> lookup "amount-current" attrs
        _ -> Nothing
      sameAmount date a b = do
        let result = current (adjust a date)
        check ("different adjusted amounts: " <> a <> ", " <> b)
          (isJust result && result == current (adjust b date))
  forM_ ["$1,234.50","$1 234.50","$1 234.50","$1.2345k","$1.2345e+3"] $
    sameAmount "$1913" "$1234.5"
  sameAmount "$1913" "$-1.5E2" "$-150"
  sameAmount "₿2019-01-01" "₿1,000.5" "₿1000.5"
  let title = "A malformed $1,2.3,4 price"
  equal "skip unparseable automatic title prices" title (nominalToRealInflationAdjusterHTML "1913" title)
  forM_ ["","999","12345"," 999","0xFF","１２３４","18446744073709553642"] $ \bad ->
    rejected "invalid year" (readYear bad)
  check "four-digit year, including leading zero" (readYear "0999" == 999 && readYear "2026" == 2026)
  testBalancedAndDates
  testRulesKeepSpaces
  testSedManyGrouping
  testReplacementTemplates
  testPathComponents
  testNumericBounds
  testSharedVocabulary

  forM_ C.htmlRewriteTestCases $ \(before, expected) ->
    equal ("existing rewrite: " <> before) expected (cleanAbstractsHTML before)

  let original = "<p>Registered with <a href=\"https://clinicaltrials.gov/study/NCT03574597\">ClinicalTrials.gov, NCT03574597</a>.</p>"
      old = sedMany [(" (NCT[0-9]+)", "<a href=\"https://clinicaltrials.gov/show/\\1\">\\1</a>")] original
  check "negative control reproduces Lancet nested anchor" ("ClinicalTrials.gov,<a " `T.isInfixOf` old)
  equal "existing ClinicalTrials anchor" original (cleanAbstractsHTML original)

  let examples =
        [ ("bare trial", "<p>Trial NCT03574597.</p>", "<p>Trial <a href=\"https://clinicaltrials.gov/show/NCT03574597\">NCT03574597</a>.</p>")
        , ("bare URL", "<p>See https://example.org/paper.</p>", "<p>See <a href=\"https://example.org/paper\">https://example.org/paper</a>.</p>")
        , ("URL at EOF", "See https://example.org/paper", "See <a href=\"https://example.org/paper\">https://example.org/paper</a>")
        , ("URL before parenthesis", "See (URL https://example.org/paper).", "See (URL <a href=\"https://example.org/paper\">https://example.org/paper</a>).")
        , ("bare GitHub", "Code is available at github.com/microsoft/SPACH.</p>", "Code is available at <a href=\"https://github.com/microsoft/SPACH\">github.com/microsoft/SPACH</a>.</p>")
        , ("two trials", "<p>Trials NCT03574597 and NCT00000001.</p>", "<p>Trials <a href=\"https://clinicaltrials.gov/show/NCT03574597\">NCT03574597</a> and <a href=\"https://clinicaltrials.gov/show/NCT00000001\">NCT00000001</a>.</p>")
        ]
  forM_ examples $ \(name, before, expected) -> do
    let after = cleanAbstractsHTML before
    equal name expected after
    equal (name <> " fixed point") after (cleanAbstractsHTML after)

  let untouched =
        [ "<a href=\"https://example.org/\">See https://example.org/paper</a>"
        , "<A HREF='https://example.org/'>Trial NCT03574597</A>"
        , "<img alt=\"Trial NCT03574597\" src='/x.png'>"
        , "<a href='/x' title='Trial NCT03574597 > 2'>label</a>"
        , "<span title=\"See https://example.org/paper\">label</span>"
        , "<code>Trial NCT03574597</code>"
        , "<pre>See https://example.org/paper</pre>"
        , "<!-- Trial NCT03574597 -->"
        , "<script>var x = '<a>'; // Trial NCT03574597</script>"
        , "<style>/* Trial NCT03574597 */</style>"
        , "<textarea>Trial NCT03574597</textarea>"
        , "<title>Trial NCT03574597</title>"
        , "<svg><text>Trial NCT03574597</text></svg>"
        , "<math><mtext>Trial NCT03574597</mtext></math>"
        , "<select><option>Trial NCT03574597</option></select>"
        , "<button>Trial NCT03574597</button>"
        , "<a title=\"Trial NCT03574597"
        , "<a/> Trial NCT03574597"
        , "Trial NCT03574597suffix"
        , "See https://example.org/?x=1&amp;y=2"
        ]
      autolink = mapHTMLTextOutsideLinks (sedMany C.htmlAutolinkRegexps)
  forM_ untouched $ \before -> equal ("autolink preserves: " <> before) before (autolink before)

  let scannerExamples =
        [ ("word <span title=\"word > word\">word</span>", "WORD <span title=\"word > word\">WORD</span>")
        , ("word <span title='word > word'>word</span>", "WORD <span title='word > word'>WORD</span>")
        , ("word <span title=word>word</span>", "WORD <span title=word>WORD</span>")
        , ("word <!-- word --> word", "WORD <!-- word --> WORD")
        , ("word <![CDATA[word]]> word", "WORD <![CDATA[word]]> WORD")
        , ("word <?word?> word", "WORD <?word?> WORD")
        , ("word <!DOCTYPE html> word", "WORD <!DOCTYPE html> WORD")
        , ("word <code><span>word</span></code> word", "WORD <code><span>word</span></code> WORD")
        , ("word <script>if (x < y) { x = '<a>word'; }</script> word", "WORD <script>if (x < y) { x = '<a>word'; }</script> WORD")
        , ("word <textarea><a>word</textarea> word", "WORD <textarea><a>word</textarea> WORD")
        , ("word <plaintext>word", "WORD <plaintext>word")
        , ("word < 5 &lt;word&gt;", "WORD < 5 &lt;WORD&gt;")
        , ("word <span title='word", "WORD <span title='word")
        , ("word <!-- word", "WORD <!-- word")
        , ("word <a>word</a>", "WORD <a>WORD</a>")
        , ("<svg/><math/>word", "<svg/><math/>WORD")
        , ("<svg><code/></svg>word", "<svg><code/></svg>WORD")
        ]
  forM_ scannerExamples $ \(before, expected) ->
    equal ("HTML text scanner: " <> before) expected (mapHTMLText (T.replace "word" "WORD") before)

  -- block boundaries count as word boundaries for space-anchored rules; inline tags do not:
  equal "HTML text scanner: block edges" "[]<p>[one <em>two</em> three]</p>[\n]<ul>[]<li>[four]</li>[]</ul>" -- (empty tokens between adjacent tags are visited too)
        (mapHTMLTextEdges (\start end t -> (if start then "[" else "") <> t <> (if end then "]" else "")) "<p>one <em>two</em> three</p>\n<ul><li>four</li></ul>")
  equal "space-anchored rule at a block start" "<p><em>p</em> &lt; 0.05 was found.</p>" (cleanAbstractsHTML "<p>p &lt; 0.05 was found.</p>")
  equal "space-anchored rule not inside a word" "<p>The top &lt; 5.</p>" (cleanAbstractsHTML "<p>The top &lt; 5.</p>")

  let notation = "h2SNP ηp2"
      formatted = "<em>h</em><span class=\"subsup\"><sub>SNP</sub><sup>2</sup></span> η<span class=\"subsup\"><sub>p</sub><sup>2</sup></span>"
      attributeNotation = "<p title=\"" <> notation <> "\">" <> notation <> "</p>"
      expectedNotation = "<p title=\"" <> notation <> "\">" <> formatted <> "</p>"
  equal "quoted attributes are not notation source" expectedNotation (cleanAbstractsHTML attributeNotation)
  equal "code is not notation source" ("<code>" <> notation <> "</code>") (cleanAbstractsHTML $ "<code>" <> notation <> "</code>")
  equal "image alt is not notation source" ("<img alt='" <> notation <> "' src='/x.png'>") (cleanAbstractsHTML $ "<img alt='" <> notation <> "' src='/x.png'>")
  equal "URL/data attributes are not notation source" "<a href='/h2SNP' data-note='ηp2'>label</a>"
    (cleanAbstractsHTML "<a href='/h2SNP' data-note='ηp2'>label</a>")
  equal "N-back link target is not prose" "<p><a href=\"https://en.wikipedia.org/wiki/N-back\"><em>N</em>-back</a>.</p>"
    (cleanAbstractsHTML "<p><a href=\"https://en.wikipedia.org/wiki/N-back\">N-back</a></p>")
  equal "n-back code is not prose" "<code>N-back n-back</code>"
    (cleanAbstractsHTML "<code>N-back n-back</code>")
  equal "Cauchy-density replacement closes its formula" "<em>f(x; x<sub>0</sub>,γ)</em>"
    (cleanAbstractsHTML "$f(x; x_0,\\gamma)$")
  equal "plain list items remain siblings" "<ul><li><p>first</p></li><li><p>second</p></li></ul>"
    (cleanAbstractsHTML "<ul><li>first</li><li>second</li></ul>")
  equal "inline-rich item is not greedily wrapped" "<ul><li>first <em>rich</em> text</li><li><p>second</p></li></ul>"
    (cleanAbstractsHTML "<ul><li>first <em>rich</em> text</li><li>second</li></ul>")
  equal "Keywords are deleted" "<p>Abstract.</p>" (T.strip (cleanAbstractsHTML "<p>Abstract.</p>\n<p>[<strong>Keywords</strong>: alpha, beta]</p>"))
  equal "Keywords rewrite cannot nest comments" "<p>[<strong>Keywords</strong>: alpha <!-- note --> beta]</p>"
    (cleanAbstractsHTML "<p>[<strong>Keywords</strong>: alpha <!-- note --> beta]</p>")
  let nativeAttributeCases =
        [ "<img TITLE='h2SNP ηp2' ALT=ηp2 src='/x.png'>"
        , "<img title=\"*word* **word** Study 3 Experiment 4\" alt=' x &lt; 5 &amp; y > 4 ' src='/x.png'>"
        , "<img title='20th 2^n-1 <em>literal</em>' alt=\"A &quot;quoted&quot; title\" src='/x.png'>"
        , "<img title='' alt=\"\" src='/x.png'>"
        , "<img title='\xe000\xe001 h2SNP' alt='ηp2' src='/x.png'>"
        , "<img title='See https://example.org/?x=1&amp;y=2' alt='Trial NCT03574597' src='/x.png'>"
        ]
  forM_ nativeAttributeCases $ \before -> do
    equal ("native attributes: " <> before) before (cleanAbstractsHTML before)
    equal "native attribute mask roundtrip" before (protectNativeHTMLAttributes [] id before)
  equal "literal data-title does not masquerade as title" "<p data-title='NEW' title='old'>NEW</p>"
    (protectNativeHTMLAttributes ["old", "NEW"] (T.replace "old" "NEW") "<p data-title='old' title='old'>old</p>")
  equal "mask protects original private-use character" "<p title='\xe000 old'>NEW</p>"
    (protectNativeHTMLAttributes ["old", "NEW"] (T.replace "old" "NEW") "<p title='\xe000 old'>old</p>")
  equal "malformed suffix is preserved" "NEW <img title='old"
    (protectNativeHTMLAttributes ["old", "NEW"] (T.replace "old" "NEW") "old <img title='old")
  let escape = T.replace "'" "&#39;" . T.replace "\"" "&quot;" . T.replace "&" "&amp;"
      allFixedAttributes = T.concat $ map (\(before, _) -> "<img title=\"" <> escape before <> "\" alt='" <> escape before <> "' src='/x.png'>") C.htmlRewriteFixed
  equal "every configured fixed-rewrite source is protected in native attributes"
    allFixedAttributes (cleanAbstractsHTML allFixedAttributes)
  let scopedFixed = filter (\(before, after) -> not (containsHTMLTag before) && balancedInlineHTMLReplacement after) C.htmlRewriteFixed
  check "scoped fixed-rule inventory remains nontrivial" (length scopedFixed > 350)
  forM_ scopedFixed $ \rule@(before, _) -> do
    let raw = "<code>" <> before <> "</code>"
        attrs = "<a href='" <> escape before <> "' data-note=\"" <> escape before <> "\">label</a>"
    equal ("every inline producer preserves code: " <> before) raw (htmlFixedRewrites [rule] raw)
    equal ("every inline producer preserves attributes: " <> before) attrs (htmlFixedRewrites [rule] attrs)
  equal "fixed-rule order matches replaceMany" "<em>x</em>" (htmlFixedRewrites [("y", "<em>x</em>"), ("z", "y")] "z")
  equal "regex producer cannot rewrite href" "<a href='/1.2E10-3'>label</a>"
    (htmlRegexRewrites [("([0-9.]+)E10[-−–—]([0-9]+)", "\\1 × 10<sup>−\\2</sup>")] "<a href='/1.2E10-3'>label</a>")
  check "mathematical less-than source is prose" (not $ containsHTMLTag "U_d<")
  check "partial tag repair is structural" (not $ balancedInlineHTMLReplacement "</em>")
  check "void-element closer is invalid" (not $ balancedInlineHTMLReplacement "<br></br>")
  check "orphan void-element closer is invalid" (not $ balancedInlineHTMLReplacement "</wbr>")
  check "XHTML void syntax is valid" (balancedInlineHTMLReplacement "<br/>")
  let tagRepairs =
        [ ("< /b>", "</strong>"), ("< sub>", "<sub>"), ("</ italic>", "</em>")
        , ("< /italic>", "</em>"), ("< /i>", "</i>")
        , ("&lt;/i&gt;&lt;/b&gt;", "</em>"), ("&lt;b&gt;&lt;i&gt;", "<em>")
        , (" < jats:sub>", "<sub>")
        ]
      inlineNames :: [T.Text]
      inlineNames = ["em", "strong", "sup", "sub", "span", "code", "s", "small", "mark", "i", "b", "u", "del", "ins", "q", "abbr", "cite", "kbd", "samp", "var", "br", "wbr"]
      inlineOutput after = let names = [name | tag <- parseTags after, name <- case tag of TagOpen n _ -> [n]; TagClose n -> [n]; _ -> []]
                           in not (null names) && all (`elem` inlineNames) names
      proseOutputs = [rule | rule@(before, after) <- C.htmlRewriteFixed, not (containsHTMLTag before), inlineOutput after]
  forM_ proseOutputs $ \rule@(_, after) ->
    check ("unbalanced prose replacement (or undocumented tag repair): " <> tshow rule)
      (rule `elem` tagRepairs || balancedTags (parseTags after))
  forM_ (C.htmlRewriteRegexpBefore <> C.htmlRewriteRegexpAfter) $ \rule@(before, after) ->
    unless (T.any (== '<') before || not (inlineOutput after)) $
      check ("unbalanced regex replacement: " <> tshow rule) (balancedTags $ parseTags after)

  let mathExamples =
        [ ("1.2E10-3", "1.2 × 10<sup>−3</sup>")
        , ("a^nb^{2n}", "<em>a<sup>n</sup>b<sup>2n</sup></em>")
        , ("a^nb^mc^{n+m}", "<em>a<sup>n</sup>b<sup>m</sup>c<sup>n+m</sup></em>")
        , ("a^nb^nc^n", "<em>a<sup>n</sup>b<sup>n</sup>c<sup>n</sup></em>")
        , ("a^nb^n", "<em>a<sup>n</sup>b<sup>n</sup></em>")
        ]
  forM_ mathExamples $ \(before, expected) -> do
    let input = if "E10" `T.isInfixOf` before then before else "<span class=\"math inline\">\\(" <> before <> "\\)</span>"
        after = cleanAbstractsHTML input
    equal ("balanced replacement: " <> before) expected after
    equal ("balanced replacement fixed point: " <> before) after (cleanAbstractsHTML after)

-- `balanced` & `isDate` were rewritten for speed (the metadata check runs them on every title, abstract, author & date):
-- they must agree with the implementations they replaced, kept here as the reference.
balancedReference :: T.Text -> T.Text
balancedReference str = helper (T.unpack str) "" 0 0
  where
    helper :: String -> String -> Int -> Int -> T.Text
    helper [] stack _ idx = if null stack then "" else T.drop idx str
    helper (s:ss) stack n idx
      | s == '"' =
          if not (null stack) && head stack == '"'
            then helper ss (tail stack) (n+1) (if null stack then n else idx)
            else helper ss ('"':stack)  (n+1) (if null stack then n else idx)
      | s `elem` ("([{" :: String) = helper ss (s:stack) (n+1) (if null stack then n else idx)
      | s `elem` (")]}" :: String) =
          if not (null stack) && head stack == matching s
            then helper ss (tail stack) (n+1) (if null stack then n else idx)
            else T.drop n str
      | otherwise = helper ss stack (n+1) idx
    matching ')' = '('
    matching ']' = '['
    matching _   = '{'

isDateReference :: T.Text -> Bool
isDateReference "" = True
isDateReference d = case length (T.splitOn "-" d) of
    1 -> isYear d
    2 -> (T.length d == 7)  && isValidDate "%Y-%m"    d
    3 -> (T.length d == 10) && isValidDate "%Y-%m-%d" d
    _ -> False

testBalancedAndDates :: IO ()
testBalancedAndDates = do
  let fragments = ["", "a", "é", "日本", "(", ")", "[", "]", "{", "}", "\"", "x(y", "x)y", " \"q\" ", "([{", "}])", "(]", "🙂("]
      texts = fragments ++ [ T.concat [a, b, c] | a <- fragments, b <- fragments, c <- fragments ]
           ++ ["(abc[de]{fg})", "(abc]de)", "foo bar bar \" test test", "a \"quoted (paren\" outside)", T.replicate 5000 "word " <> "(" <> T.replicate 5000 " word" <> "]"]
      wrongBalance = [ t | t <- texts, balanced t /= balancedReference t ]
  check ("balanced == reference; differs on: " <> tshow (take 5 wrongBalance)) (null wrongBalance)
  equal "balanced: example 1" "" (balanced "(abc[de]{fg})")
  equal "balanced: first bad closer" "]de)" (balanced "(abc]de)")
  equal "balanced: outermost unclosed opener" "(b [c] d" (balanced "a (b [c] d")
  let two n = T.justifyRight 2 '0' (tshow (n :: Int))
      dates = [ T.intercalate "-" [y, two m, two d] | y <- ["0000", "1900", "2023", "2024", "2100", "9999", " 202", "20 4", "+202", "-202", "２０２４"], m <- [0..13], d <- [0..32] ]
           ++ [ T.intercalate "-" [y, two m] | y <- ["0000", "2024", "+202", " 202"], m <- [0..13] ]
           ++ ["", "2024", "0000", "202", "20245", "abcd", " 202", "202 ", "+202", "-202", "２０２４", "2024-1-01", "2024-01-1", "2024/01/01", "2024-01-01 ", "2024--01", "----", "-", "2024-", "2024-01-", "2024-01-01-01"
              , "Jane Smith", "John", "J. Do", "1234567", "1234567890", "12-34-56", "aaaa-bb-cc", "2024-0a-01", "2024-01-0a", "٢٠٢٤-٠١-٠١", "2024-02-29", "2023-02-29", "1900-02-29", "2000-02-29"]
           -- each digit of a valid date replaced in turn by a letter (the fast path once marked digits with 'd', so a literal 'd' passed for one)
           ++ [ T.take i v <> T.singleton c <> T.drop (i+1) v | v <- ["2024", "2024-04", "1990-04-15"], i <- [0 .. T.length v - 1], T.index v i /= '-', c <- ("d0Dx" :: String) ]
           ++ ["dddd", "dddd-dd", "dddd-dd-dd", "19d0-04-15", "0000-00", "0000-00-00"]
      wrongDates = [ d | d <- dates, isDate d /= isDateReference d ]
  check ("isDate == reference; differs on: " <> tshow (take 10 wrongDates)) (null wrongDates)

-- `sedMany` skips a group of rules when their combined regex finds no match: it must give exactly what running every
-- rule gives (`sedManyUngrouped`). And a broken rule must abort, naming itself, the first time its list is used,
-- whether or not the input matches it or any other rule; and must not break the rules used after it.
-- The replacement-string parser against its original definition (1 literal per character, merged afterwards).
testReplacementTemplates :: IO ()
testReplacementTemplates = do
  let beyond = show ((2 :: Integer) ^ finiteBitSize (0 :: Int) + 1)
      repl = '\\' : beyond
  result <- try (evaluate (T.length (sed "(a)b" (T.pack repl) "ab"))) :: IO (Either ErrorCall Int)
  check "oversized group cannot wrap to group 1" $
    case result of
        Left e -> beyond `isInfixOf` displayException e
        Right _ -> False
  equal "multi-digit references and full match" "jab/abcdefghij"
    (sed "(a)(b)(c)(d)(e)(f)(g)(h)(i)(j)" "\\10\\1\\2/\\0" "abcdefghij")
  equal "absent optional group" "a" (sed "(a)(b)?" "\\1\\2" "a")
  let reference :: String -> [Either T.Text Int]
      reference = merge . go
        where go []                               = []
              go ('\\':'\\':rest)                 = Left "\\" : go rest
              go ('\\':rest@(c:_)) | isDigit c      = let (digits, rest') = span isDigit rest in Right (read digits) : go rest'
              go (c:rest)                         = Left [c] : go rest
              merge (Left a : Left b : xs) = merge (Left (a ++ b) : xs)
              merge (Left a : xs)          = Left (T.pack a) : merge xs
              merge (Right n : xs)         = Right n : merge xs
              merge []                     = []
      pieces = ["", "a", "é", "\\", "\\\\", "\\1", "\\0", "\\12", "\\x", "1", " ", "<b>"]
      templates = [ concat [a, b, c, d] | a <- pieces, b <- pieces, c <- pieces, d <- pieces ] ++ map T.unpack (concatMap (\(a,b) -> [a,b]) C.htmlRewriteRegexpAfter)
      wrong = [ t | t <- templates, compileTemplate (T.pack t) /= reference t ]
  check ("compileTemplate == reference; differs on: " <> tshow (take 5 wrong)) (null wrong)
  check "template: groups, escaped backslash, trailing backslash" (compileTemplate "a\\1b\\\\c\\0\\" == [Left "a", Right 1, Left "b\\c", Right 0, Left "\\"])

-- A rule matching the space beside a word must keep it, or it glues 2 words together: `(" utilize", "use")` turned "we utilized" into "weused".
testRulesKeepSpaces :: IO ()
testRulesKeepSpaces = forM_ C.htmlRewriteFixed $ \(before, after) ->
  check ("rule glues words together: " <> tshow (before, after)) $
    T.null after || not (glues (T.take 2 before) (T.take 1 after) || glues (T.reverse $ T.takeEnd 2 before) (T.takeEnd 1 after))
  where glues edge new = T.take 1 edge == " " && T.all isAlphaNum (T.drop 1 edge) && T.all isAlphaNum new

testSedManyGrouping :: IO ()
testSedManyGrouping = do
  let htmlInputs   = concatMap (\(a, b) -> [a, b]) C.htmlRewriteTestCases
      authorInputs = ["", "Smith, J.", "Smith, J.; Doe, J.", "By A.Smith", "John HAB Smith,  Jane LK Barnes,", "Foo Bar,Quuz Baz", "J. Smith, Foo Bar", "C.A.B. Smith", "John H A. Smith", "Ünïcödé Ñame, 日本 太郎"]
      lists = [ ("author rules", CA.cleanAuthorsRegexps, authorInputs ++ htmlInputs)
              , ("HTML rules, before", C.htmlRewriteRegexpBefore, htmlInputs ++ authorInputs)
              , ("HTML rules, after", C.htmlRewriteRegexpAfter, htmlInputs ++ authorInputs)
              , ("anchors & alternation", [("^a|b$", "X"), ("^$", "empty"), ("c+", "C"), ("(d)(e)?", "\\2\\1")], ["", "a", "ab", "xb", "b\na", "ccc", "de", "d", "zzz", "\n"])
              , ("1 rule", [("a+", "b")], ["", "aaa", "xyz"])
              , ("26 rules, 2 groups", [ (T.singleton c, T.pack [c, c]) | c <- ['a'..'z'] ], ["", "a", "z", "hello world", "XYZ", "né"]) ]
  forM_ lists $ \(name, rules, inputs) ->
    forM_ inputs $ \input -> equal ("sedMany == sedManyUngrouped: " <> name <> ": " <> tshow input) (sedManyUngrouped rules input) (sedMany rules input)
  let broken = [ ("invalid pattern", "(unclosed", [("a", "b"), ("(unclosed", "x"), ("c", "d")])
               , ("self-rewriting rule", "'q' → 'q'", [("a", "b"), ("q", "q"), ("c", "d")])
               , ("replacement refers to a missing group", "\\3", [("(a)", "\\3")]) ]
  forM_ broken $ \(name, mention, rules) ->
    forM_ ([ (f, input) | f <- [sedMany rules, sedManyUngrouped rules, \i -> foldr (uncurry sed) i rules], input <- ["a", "zzz", "c", "a q c"] ]) $ \(f, input) ->
      -- (the missing-group rule can only fail once its pattern matches)
      unless (name == "replacement refers to a missing group" && not ("a" `T.isInfixOf` input)) $ do
        result <- try (evaluate (f input)) :: IO (Either ErrorCall T.Text)
        case result of
          Left err -> check ("broken rule is named: " <> name <> ": " <> T.pack (displayException err)) (mention `isInfixOf` displayException err)
          Right output -> error ("a broken regex rule (" <> T.unpack name <> ") did not abort on " <> show input <> "; it returned: " <> show output)
  equal "a valid rule still works after broken ones" "xbx" (sed "a+" "b" "xaaax")

-- The `Text` path components are the "System.FilePath" (POSIX) ones: on every path assembled from these segments
-- (empty ones, dots, slashes at either end & doubled, non-ASCII, anchors & queries), and on some real shapes.
testPathComponents :: IO ()
testPathComponents = do
  let segments = ["", "doc", "ai", "index", "2020-foo.pdf", "a.tar.gz", ".hidden", "trailing.", "..", ".", "ü.png", "x#page=3", "q?a=b.c", "http:", "example.com", "a b"]
      joined   = [ T.intercalate "/" parts | n <- [1..4 :: Int], parts <- replicateM n (take (if n < 4 then 16 else 7) segments) ]
      paths    = joined ++ ["/doc/ai/index", "/index", "index", "/doc/ai/", "//index", "/doc//index", "https://example.com/", "https://example.com/a/b.html#c.d", "/doc/ai/2020-foo.pdf#page=3", "/", "//", "a//", ""]
  forM_ paths $ \path -> do
    let viaString f = T.pack (f (T.unpack path))
        label what = what <> " of " <> tshow path
    equal (label "directory") (viaString takeDirectory) (pathDirectory path)
    equal (label "file name") (viaString takeFileName)  (pathFileName path)
    equal (label "base name") (viaString takeBaseName)  (pathBaseName path)
    equal (label "extension") (viaString takeExtension) (pathExtension path)
    -- the link (`Text`) & file-name (`String`) media tests agree; so does the description of a file type
    unless (T.null path) $ do
      check (label "image test") (isImagePath path == isImageFilename (T.unpack path))
      check (label "video test") (isVideoPath path == isVideoFilename (T.unpack path))
  check "an image, a video & neither" (isImagePath "/doc/a.png#x" && isVideoPath "/doc/a.mp4" && not (isImagePath "https://example.com/a.png") && not (isVideoPath "/doc/a.png"))
  equal "file type of a PDF page link" "PDF" (fileExtensionToEnglish (pathExtension "/doc/ai/2020-foo.pdf#page=3"))
  equal "file type of an unknown extension" "" (fileExtensionToEnglish (pathExtension "/doc/ai/2020-foo.unknown"))
  equal "trailing &nbsp; of a title" "Does Empirical Finance Replicate?" (trimNbsp "Does Empirical Finance Replicate?&nbsp;")
  equal "repeated & leading &nbsp;s, with spaces" "A&nbsp;B" (trimNbsp " &nbsp;&nbsp; A&nbsp;B &nbsp; ")
  equal "nothing to trim" "plain title" (trimNbsp "plain title")
  equal "only &nbsp;" "" (trimNbsp "&nbsp;")
  equal "bare ampersands escaped, references kept" "AT&amp;T &amp; P&amp;G: 3 &amp; 4 &#38; &#x26; ?a=1&amp;b=2 &amp;" (escapeBareAmpersands "AT&T &amp; P&G: 3 & 4 &#38; &#x26; ?a=1&b=2 &")
  equal "unterminated or empty references are bare" "&amp;oldid=5 &amp;#; &amp;#x; &amp;;" (escapeBareAmpersands "&oldid=5 &#; &#x; &;")
  equal "no ampersand" "plain" (escapeBareAmpersands "plain")
  equal "file type of a page" "" (fileExtensionToEnglish (pathExtension "/doc/ai/index"))

-- Hakyll supplies String fields, while the same values in GTX are already Text.
-- Exercise both validators and the established on-disk spellings.
testSharedVocabulary :: IO ()
testSharedVocabulary = do
  let yaml k v = validateYAMLMetadata (KeyMap.singleton (Key.fromText k) (String v)) "fixture/index.md"
      fields = [("status", Fields.yamlValidStatuses), ("confidence", Fields.yamlValidConfidences),
                ("css-extension", Fields.yamlValidCssExtensions ++ ["reader-mode toc-not"])]
  forM_ fields $ \(k, values) -> do
    forM_ values $ \v -> do
      yaml k v
      check ("GTX value changed: " <> v) (fmap Misc.pairs (Misc.fromPairs [(k,v)]) == Right [(k,v)])
    let bad = "unknown-value"
    rejected <- try (yaml k bad) :: IO (Either ErrorCall ())
    case rejected of
      Left e | "unknown-value" `isInfixOf` displayException e -> pure ()
      _ -> fail ("Expected YAML rejection for " ++ show k)
    case Misc.entry k bad of
      Left _ -> pure ()
      Right _ -> fail ("Expected GTX rejection for " ++ show k)
  let checkDisplay display value = do
        let (label,n) = display value
        check ("round trip " <> label) (Fields.parseLabel display label == Just value)
        check ("progress " <> label) (completionProgressInline label ==
          Span ("", ["completion-status"], [("progress-percentage", n)]) [Str label])
  mapM_ (checkDisplay Fields.statusDisplay) [minBound..maxBound]
  mapM_ (checkDisplay Fields.confidenceDisplay) [minBound..maxBound]
  check "impossible is a zero-confidence label" (Fields.confidenceDisplay Fields.Impossible == ("impossible","0"))
  forM_ [("confidence","draft"), ("status","impossible")] $ \(k,v) -> do
    result <- try (yaml k v) :: IO (Either ErrorCall ())
    check ("wrong field " <> k) (either (const True) (const False) result &&
                                either (const True) (const False) (Misc.entry k v))
  let original = [("status","in progress"),("confidence","highly likely"),
                  ("importance","05"),("css-extension","reader-mode  toc-not")]
      expected = [("status","in progress"),("confidence","highly likely"),
                  ("importance","5"),("css-extension","reader-mode toc-not")] :: [(T.Text,T.Text)]
  check "canonical GTX rendering" (fmap Misc.render (Misc.fromPairs original) == Right (tshow expected))

-- Range checks are made on the number as written, not on what is left of it in a machine word: an `Int` read of
-- 2^64 + 5 is 5. The oversized examples are generated from the word size, each offset by an in-range value.
testNumericBounds :: IO ()
testNumericBounds = do
  let wordSpan = 2 ^ finiteBitSize (0 :: Int) :: Integer
      wrapped inRange = [show (wordSpan + inRange), show (inRange - wordSpan), show (3 * wordSpan + inRange)]
      malformed = ["0xA","0o10","(5)"," 5","5 ","-0","５"]
  forM_ ["N/A", "0", "5", "05", "10"] $ \value -> check ("valid importance rejected: " <> value) (importanceValid value)
  forM_ (["-1", "11", "5.0", "", "five", "N/A ", "1e1", "10 0"] ++ malformed ++ concatMap wrapped [0, 5, 10]) $ \value ->
    check ("invalid importance accepted: " <> T.pack value) (not (importanceValid (T.pack value)))
  let progress value = try (evaluate (completionProgressInline (T.pack value))) :: IO (Either ErrorCall Inline)
      percentage value = Span ("", ["completion-status"], [("progress-percentage", T.pack value)]) [Str (T.pack value)]
  forM_ (["0", "1", "42", "99", "100"] :: [String]) $ \value -> do
    result <- progress value
    check ("valid progress rejected or altered: " <> T.pack value) (either (const False) (== percentage value) result)
  finished <- progress "finished"
  check "named progress status lost" (either (const False) (== Span ("", ["completion-status"], [("progress-percentage", "100")]) [Str "finished"]) finished)
  forM_ (["-1", "101", "4.2", "many"] ++ malformed ++ concatMap wrapped [0, 42, 100]) $ \value -> do
    result <- progress value
    check ("invalid progress accepted: " <> T.pack value) (either (const True) (const False) result)
  -- the sign is not a digit to group
  forM_ [(0, "0"), (999, "999"), (1000, "1,000"), (1234567, "1,234,567"), (-1, "-1"), (-100, "-100"), (-1000, "-1,000"), (-100000, "-100,000")] $ \(n, expected) ->
    equal ("formatIntWithCommas " <> tshow n) expected (formatIntWithCommas n)
  let digits = T.filter isDigit
  check "formatIntWithCommas minBound" (formatIntWithCommas minBound == "-" <> T.intercalate "," (reverse (map T.reverse (T.chunksOf 3 (T.reverse (digits (tshow (minBound :: Int))))))))

equal :: T.Text -> T.Text -> T.Text -> IO ()
equal name expected actual = unless (expected == actual) $
  error (T.unpack name <> "\nexpected: " <> show expected <> "\nactual: " <> show actual)

check :: T.Text -> Bool -> IO ()
check name result = unless result (error (T.unpack name))

-- Validate replacement output independently with TagSoup, including closers;
-- a missing closer must fail even if it made the rule ineligible for scoping.
balancedTags :: [Tag T.Text] -> Bool
balancedTags = go []
  where
    go stack [] = null stack
    go stack (TagOpen name _ : rest)
      | name `elem` ["br", "wbr"] = go stack rest
      | otherwise = go (name : stack) rest
    go (name : stack) (TagClose closing : rest) | name == closing = go stack rest
    go _ (TagClose _ : _) = False
    go stack (_ : rest) = go stack rest
