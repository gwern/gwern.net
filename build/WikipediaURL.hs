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
module WikipediaURL (escapeWikiArticleTitle, canonicalWikipediaURL, canonicalWikipediaURLTestCases) where

import qualified Data.Text as T (Text, any, breakOn, drop, elem, isInfixOf, length, null, replace, take, toUpper)
import qualified Network.URI.Encode as E (encodeTextWith, isAllowed)

import Boundary (unEscapeT)

-- | Escape an article title (as written in an `!W` link, or decoded from a URL) for a Wikipedia URL: spaces become
-- underscores; ASCII letters, digits, '-_.~', & ';@$!*(),/:' are literal (as in MediaWiki's own URLs, `wfUrlencode`), with '#'
-- (an `!W` link may name a section); everything else is percent-encoded as UTF-8.
escapeWikiArticleTitle :: T.Text -> T.Text
escapeWikiArticleTitle ""    = error "WikipediaURL.escapeWikiArticleTitle: called with an empty string! This should never happen."
escapeWikiArticleTitle title = E.encodeTextWith (\c -> E.isAllowed c || c `elem` (";@$!*(),/:#" :: String)) $
                               replaceAll [(" ", "_"), ("<span class=\"smallcaps\"", ""), ("</span>", "")] $
                               replaceAll [("‘", "\'"), ("’", "\'"), ("\x00A0", " "), ("\x200A", " "), ("\x2009", "")] title
  where replaceAll rules t = foldl (\acc (before, after) -> T.replace before after acc) t rules

-- | A Wikipedia article URL in the `!W` spelling: the title decoded & re-escaped by `escapeWikiArticleTitle` (& on the
-- English Wikipedia, capitalized, as MediaWiki does). The '#fragment' is kept as it is. Anything else is returned unchanged,
-- as is a title which would not survive the round-trip (an escaped '#', or bytes which are not UTF-8).
-- Idempotent: `canonicalWikipediaURL . canonicalWikipediaURL == canonicalWikipediaURL`.
canonicalWikipediaURL :: T.Text -> T.Text
canonicalWikipediaURL url
  | not (".wikipedia.org/wiki/" `T.isInfixOf` url) = url
  | T.null title || T.any (`T.elem` "#\xFFFD") decoded || T.null decoded = url
  | otherwise = prefix <> escapeWikiArticleTitle capitalized <> fragment
  where (host, rest)      = T.breakOn "/wiki/" url
        prefix            = host <> "/wiki/"
        (title, fragment) = T.breakOn "#" (T.drop (T.length ("/wiki/" :: T.Text)) rest)
        decoded           = unEscapeT title
        capitalized       = if "//en.wikipedia.org" `T.isInfixOf` host then T.toUpper (T.take 1 decoded) <> T.drop 1 decoded else decoded

-- | `(input, expected)`: run by `Test.testAll`.
canonicalWikipediaURLTestCases :: [(T.Text, T.Text)]
canonicalWikipediaURLTestCases =
  [ ("https://en.wikipedia.org/wiki/Charles_Murray_%28political_scientist%29", "https://en.wikipedia.org/wiki/Charles_Murray_(political_scientist)")
  , ("https://en.wikipedia.org/wiki/Charles_Murray_(political_scientist)",     "https://en.wikipedia.org/wiki/Charles_Murray_(political_scientist)")
  , ("https://en.wikipedia.org/wiki/Jürgen_Schmidhuber",                       "https://en.wikipedia.org/wiki/J%C3%BCrgen_Schmidhuber")
  , ("https://en.wikipedia.org/wiki/J%c3%bcrgen_Schmidhuber",                  "https://en.wikipedia.org/wiki/J%C3%BCrgen_Schmidhuber")
  , ("https://en.wikipedia.org/wiki/Man'y%C5%8Dsh%C5%AB",                      "https://en.wikipedia.org/wiki/Man%27y%C5%8Dsh%C5%AB")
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
  , ("https://de.wikipedia.org/wiki/stra%C3%9Fe",                              "https://de.wikipedia.org/wiki/stra%C3%9Fe")
  , ("https://en.wikipedia.org/wiki/",                                         "https://en.wikipedia.org/wiki/")
  , ("https://en.wikipedia.org/w/index.php?title=Foo_%28bar%29&oldid=1",       "https://en.wikipedia.org/w/index.php?title=Foo_%28bar%29&oldid=1")
  , ("https://example.com/Foo_%28bar%29",                                      "https://example.com/Foo_%28bar%29")
  ]
