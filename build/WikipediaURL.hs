{-# LANGUAGE OverloadedStrings #-}
{- WikipediaURL: the one spelling of a Wikipedia article URL.

A Wikipedia URL can be spelled many ways ('Foo_(bar)' & 'Foo_%28bar%29'; 'Jürgen' & 'J%C3%BCrgen'), & every spelling is a
separate key to the site: a separate auto.gtx entry, annotation fragment & backlinks list, & a page tagged under 2 spellings
is listed twice in its tag directory. So every URL is put into the spelling which `!W` interwiki links produce
(`escapeWikiArticleTitle`) at each place where a key gets its spelling: the compiled link (`Interwiki`), the GTX writers (`GTX`)
& the exact editor (`Metadata.Edit`). (`LinkMetadata.readLinkMetadataSlowAndHarshlyCheck` reports any other spelling in the
hand-edited databases.)

Kept free of the other site modules (but `Boundary`, which imports only libraries), so that the lean `Metadata.*` modules
can use it. -}
module WikipediaURL (canonicalWikipediaURL, canonicalWikipediaURLTestCases, escapeWikiArticleTitle) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isSpace)
import qualified Data.Text as T (any, breakOn, drop, elem, filter, isInfixOf, isPrefixOf, isSuffixOf, length, map, null, replace, span, stripPrefix, take, takeWhile, toUpper,
                                 Text)

import Data.Text.Normalize (normalize, NormalizationMode(NFC))

import qualified Network.URI.Encode as E (encodeTextWith, isAllowed)

import Boundary (unEscapeT)
import Metadata.URLEscape (canonicalEscapes, isInvisible, isReadable)
import URLParts (splitFragment, splitSuffix)

-- | Escape an article title (as written in an `!W` link, or decoded from a URL) for a Wikipedia URL: spaces become
-- underscores; ASCII letters, digits, '-_.~', & ';@$!*(),/:' are literal (as in MediaWiki's own URLs, `wfUrlencode`), with '#'
-- (an `!W` link may name a section); so is readable non-ASCII text ('Jürgen', not 'J%C3%BCrgen': the general rule of
-- `Metadata.URLEscape`, which this spelling used to contradict); everything else is percent-encoded as UTF-8.
-- No title contains an invisible character, but anchor text often does (a no-break space, or a zero-width space or
-- word joiner put in to control line-breaking or auto-formatting: '[193\x200B\&9 VFL Grand Final](!W)'), & pasted URLs
-- sometimes: so any kind of space is a space, & the rest are deleted. The title is put in NFC, as MediaWiki does.
escapeWikiArticleTitle :: T.Text -> T.Text
escapeWikiArticleTitle ""    = error "WikipediaURL.escapeWikiArticleTitle: called with an empty string! This should never happen."
escapeWikiArticleTitle title = E.encodeTextWith (\c -> E.isAllowed c || c `T.elem` ";@$!*(),/:#" || isReadable c) $
                               replaceAll [(" ", "_"), ("<span class=\"smallcaps\"", ""), ("</span>", "")] $
                               T.filter (not . isInvisible) $ T.map (\c -> if isSpace c && c /= '\x2009' then ' ' else c) $ -- (a thin space separates digits or initials: deleted)
                               replaceAll [("‘", "\'"), ("’", "\'"), ("\x2009", "")] $ normalize NFC title
  where replaceAll rules t = foldl (\acc (before, after) -> T.replace before after acc) t rules

-- | A Wikipedia article URL in the `!W` spelling: the title decoded & re-escaped by `escapeWikiArticleTitle` (& on the
-- English Wikipedia, capitalized, as MediaWiki does). The '#fragment', any other URL on a Wikipedia host ('/w/index.php?title=…')
-- & a title which would not survive the round-trip (an escaped '#', or bytes which are not UTF-8) get only the general
-- spelling of their escapes (`canonicalEscapes`). Anything else is returned unchanged.
-- A '?' in an article URL is part of the title ("Where's_Wally?") unless a parameter follows it ('?oldid=1'): then it starts a
-- query, which is not part of the title & must not be escaped into it (that names a nonexistent article). A script under
-- '/wiki/' ('/wiki/index.php?title=…', which MediaWiki treats as an article name) gets its real path, '/w/index.php'.
-- Idempotent: `canonicalWikipediaURL . canonicalWikipediaURL == canonicalWikipediaURL`.
canonicalWikipediaURL :: T.Text -> T.Text
canonicalWikipediaURL url
  | not (".wikipedia.org/" `T.isInfixOf` url) = url
  | not (".wikipedia.org/wiki/" `T.isInfixOf` url) = if onWikipedia then canonicalEscapes url else url
  | "index.php?" `T.isPrefixOf` pageAndQuery && not (T.null query) = canonicalEscapes (host <> "/w/" <> pageAndQuery <> fragment)
  | T.null title || T.any (`T.elem` "#\xFFFD") decoded || T.null decoded = canonicalEscapes url
  | otherwise = prefix <> escapeWikiArticleTitle capitalized <> canonicalEscapes (query <> fragment)
  where onWikipedia       = any (\scheme -> maybe False ((".wikipedia.org" `T.isSuffixOf`) . T.takeWhile (/= '/')) (T.stripPrefix scheme url)) ["https://", "http://"]
        (host, rest)      = T.breakOn "/wiki/" url
        prefix            = host <> "/wiki/"
        (pageAndQuery, fragment) = splitFragment (T.drop (T.length ("/wiki/" :: T.Text)) rest)
        (title, query)    = splitQuery pageAndQuery
        decoded           = unEscapeT title
        capitalized       = if "//en.wikipedia.org" `T.isInfixOf` host then T.toUpper (T.take 1 decoded) <> T.drop 1 decoded else decoded

-- | Split 'Title?key=value' before the first '?' which a parameter follows; the query is empty if there is none.
splitQuery :: T.Text -> (T.Text, T.Text)
splitQuery page = case splitSuffix page of -- (no fragment left)
  (_, "")       -> (page, "")
  (before, rest)
    | isParameter (T.drop 1 rest) -> (before, rest)
    | otherwise                   -> let (title, query) = splitQuery (T.drop 1 rest) in (before <> "?" <> title, query)
  where isParameter t = let (key, value) = T.span (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-') t
                        in not (T.null key) && "=" `T.isPrefixOf` value

-- | `(input, expected)`: run by `Test.testAll`.
canonicalWikipediaURLTestCases :: [(T.Text, T.Text)]
canonicalWikipediaURLTestCases =
  [ ("https://en.wikipedia.org/wiki/Charles_Murray_%28political_scientist%29", "https://en.wikipedia.org/wiki/Charles_Murray_(political_scientist)")
  , ("https://en.wikipedia.org/wiki/Charles_Murray_(political_scientist)",     "https://en.wikipedia.org/wiki/Charles_Murray_(political_scientist)")
  , ("https://en.wikipedia.org/wiki/Jürgen_Schmidhuber",                       "https://en.wikipedia.org/wiki/Jürgen_Schmidhuber")
  , ("https://en.wikipedia.org/wiki/J%c3%bcrgen_Schmidhuber",                  "https://en.wikipedia.org/wiki/Jürgen_Schmidhuber")
  , ("https://en.wikipedia.org/wiki/J%C3%BCrgen_Schmidhuber",                  "https://en.wikipedia.org/wiki/Jürgen_Schmidhuber")
  , ("https://en.wikipedia.org/wiki/Man'y%C5%8Dsh%C5%AB",                      "https://en.wikipedia.org/wiki/Man%27yōshū")
  , ("https://en.wikipedia.org/wiki/The_Illuminatus%21_Trilogy",               "https://en.wikipedia.org/wiki/The_Illuminatus!_Trilogy")
  , ("https://en.wikipedia.org/wiki/The_Illuminatus!_Trilogy",                 "https://en.wikipedia.org/wiki/The_Illuminatus!_Trilogy")
  , ("https://en.wikipedia.org/wiki/Star%2A%40%24%3Bx",                         "https://en.wikipedia.org/wiki/Star*@$;x")
  , ("https://en.wikipedia.org/wiki/AT%26T",                                   "https://en.wikipedia.org/wiki/AT%26T")
  , ("https://en.wikipedia.org/wiki/AT&T",                                     "https://en.wikipedia.org/wiki/AT%26T")
  , ("https://en.wikipedia.org/wiki/Ralph_B._D'Agostino",                      "https://en.wikipedia.org/wiki/Ralph_B._D%27Agostino")
  , ("https://en.wikipedia.org/wiki/C%2B%2B",                                  "https://en.wikipedia.org/wiki/C%2B%2B")
  , ("https://en.wikipedia.org/wiki/C++",                                      "https://en.wikipedia.org/wiki/C%2B%2B")
  , ("https://en.wikipedia.org/wiki/Percent_sign_%25",                         "https://en.wikipedia.org/wiki/Percent_sign_%25")
  , ("https://en.wikipedia.org/wiki/List_of_Latin_phrases_%28E%29#et_alii",    "https://en.wikipedia.org/wiki/List_of_Latin_phrases_(E)#et_alii")
  , ("https://en.wikipedia.org/wiki/Foo%23bar",                                "https://en.wikipedia.org/wiki/Foo%23bar") -- an escaped '#': left alone
  , ("https://en.wikipedia.org/wiki/iPhone",                                   "https://en.wikipedia.org/wiki/IPhone")
  , ("https://en.wikipedia.org/wiki/193%E2%80%8B9_VFL_Grand_Final",            "https://en.wikipedia.org/wiki/1939_VFL_Grand_Final") -- invisible characters are never part of a title
  , ("https://en.wikipedia.org/wiki/U.\x2060S._National\x00A0Institutes_of%C2%A0Health", "https://en.wikipedia.org/wiki/U.S._National_Institutes_of_Health")
  , ("https://en.wikipedia.org/wiki/Ju%CC%88rgen_Schmidhuber",                 "https://en.wikipedia.org/wiki/Jürgen_Schmidhuber") -- MediaWiki normalizes titles to NFC
  , ("https://en.wikipedia.org/wiki/'—All_You_Zombies—'",                       "https://en.wikipedia.org/wiki/%27%E2%80%94All_You_Zombies%E2%80%94%27")
  , ("https://de.wikipedia.org/wiki/stra%C3%9Fe",                              "https://de.wikipedia.org/wiki/straße")
  , ("https://en.wikipedia.org/wiki/Japanese_aesthetics#Y%C5%ABgen",           "https://en.wikipedia.org/wiki/Japanese_aesthetics#Yūgen")
  , ("https://en.wikipedia.org/w/index.php?title=H%C4%81fu&oldid=689268209#List_of_notable_h%C4%81fus", "https://en.wikipedia.org/w/index.php?title=Hāfu&oldid=689268209#List_of_notable_hāfus")
  , ("https://web.archive.org/web/2020/https://en.wikipedia.org/w/index.php?title=H%C4%81fu", "https://web.archive.org/web/2020/https://en.wikipedia.org/w/index.php?title=H%C4%81fu")
  , ("https://web.archive.org/web/2020/https://en.wikipedia.org/wiki/J%C3%BCrgen_%28x%29", "https://web.archive.org/web/2020/https://en.wikipedia.org/wiki/Jürgen_(x)") -- an article URL nested in an archive URL is respelled too, as it always was
  , ("https://en.wikipedia.org/wiki/Where's_Wally?",                           "https://en.wikipedia.org/wiki/Where%27s_Wally%3F") -- a '?' in a title
  , ("https://en.wikipedia.org/wiki/Where%27s_Wally%3F?oldid=1#Books",         "https://en.wikipedia.org/wiki/Where%27s_Wally%3F?oldid=1#Books") -- a query
  , ("https://en.wikipedia.org/wiki/Who?_What?action=history",                 "https://en.wikipedia.org/wiki/Who%3F_What?action=history")
  , ("https://en.wikipedia.org/wiki/Special:RecentChanges?hidebots=1&limit=70", "https://en.wikipedia.org/wiki/Special:RecentChanges?hidebots=1&limit=70")
  , ("https://en.wikipedia.org/wiki/index.php?title=Lightsaber_combat&oldid=220748376#Choreography", "https://en.wikipedia.org/w/index.php?title=Lightsaber_combat&oldid=220748376#Choreography")
  , ("https://en.wikipedia.org/wiki/",                                         "https://en.wikipedia.org/wiki/")
  , ("https://en.wikipedia.org/w/index.php?title=Foo_%28bar%29&oldid=1",       "https://en.wikipedia.org/w/index.php?title=Foo_%28bar%29&oldid=1")
  , ("https://example.com/Foo_%28bar%29",                                      "https://example.com/Foo_%28bar%29")
  ]
