{-# LANGUAGE OverloadedStrings #-}
module TitleControlsTest (main) where

import Control.Monad (unless)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Text as T (elem, isInfixOf, null, Text)

import Text.HTML.TagSoup (parseTags, renderTags, Tag)

import Annotation.Gwernnet (dropToID, sectionTitle, stripDateAnnotations, unwrapFigures)
import Metadata.Format (cleanTitleHTMLTest)
import Metadata.Title (checkTitleForCacheWith, cleanerInput, cleanerOutputToTitle, invalidTitleControls, normalizeTitleTest, prepareTitle,
                       transientDownloadFailure, wikipediaURLToTitle)

main :: IO ()
main = do
  let good :: T.Text
      good = "夏への扉; まごころを、君に; Editor’s note — 日本語\t\n\r\f"
  check "meaningful Unicode and HTML whitespace remain valid" $ null $ invalidTitleControls good
  check "C0, DEL and C1 controls are detected once" $
    invalidTitleControls "\0\127\128\146\146\xFFFD" == ("\0\127\128\146\xFFFD" :: String)
  diagnostics <- newIORef []
  let report message = modifyIORef' diagnostics (++ [message])
  valid <- checkTitleForCacheWith report "https://example.org/japanese" good
  check "valid title returned unchanged" $ valid == good
  messagesBefore <- readIORef diagnostics
  check "valid title emits no diagnostic" $ null messagesBefore
  rejected <- checkTitleForCacheWith report "https://example.org/cleaner-output" "Editor\146s note"
  check "bad cleaner title is discarded without throwing" $ T.null rejected
  messages <- readIORef diagnostics
  check "rejection names source and code point without raw control" $
    length messages == 1 && "https://example.org/cleaner-output" `T.isInfixOf` head messages &&
    "U+0092" `T.isInfixOf` head messages && not (T.elem '\146' (head messages))
  check "a cleaner answer with no letter or digit means no title" $
    all (T.null . cleanerOutputToTitle) ["\"\"", " \"\"\n", "''", "“”", "``", "", "\" \"", "\"", "\\\"\\\"", "\\\"", "\\”", "\"\")", "\"\"]", "“”)", "…", "—"]
  check "the cleaner is given the URL as context, in the prompt's 'URL title' form" $
    cleanerInput "https://example.org/a" "Foo - Example" == "https://example.org/a Foo - Example"
  check "a real title from the cleaner is kept, quotes included" $
    map cleanerOutputToTitle ["“Foo” and Bar\n", "\"Quoted\"", "日本語", "42"] == ["“Foo” and Bar", "\"Quoted\"", "日本語", "42"]
  check "titles are not cut at separators before the cleaner sees them" $
    all (\t -> prepareTitle t == t) ["DALL·E: Creating images from text", "Foo Theory—A Subtitle", "The Guardian | How the octopus got its brain", "Breaking reCAPTCHAv2"]
  check "known-useless titles never reach the cleaner" $
    all (T.null . prepareTitle) ["", "Home", "Amazon.com", " 404 Not Found\n", "429 Too Many Requests", "Just a moment...", "Foo"]
  check "only rate-limits & overload are transient download failures" $
    map (\code -> transientDownloadFailure ("curl: (22) The requested URL returned error: " <> code <> "\\n")) ["429", "503", "403", "404", "500"] == [True, True, False, False, False]
  check "a Wikipedia URL gives the same title whether or not its non-ASCII is escaped" $
    map (wikipediaURLToTitle . ("https://en.wikipedia.org/wiki/" <>)) ["Studio_4°C", "Studio_4%C2%B0C", "Studio_4℃", "Pokémon", "100%_renewable_energy", "Tree#Bark"] ==
    ["Studio 4°C", "Studio 4°C", "Studio 4℃", "Pokémon", "100% renewable energy", "Tree § Bark"]
  check ("house-style title punctuation: " ++ show normalizeTitleTest) $ null normalizeTitleTest
  check ("title wording is kept: " ++ show cleanTitleHTMLTest) $ null cleanTitleHTMLTest
  let figure t = renderTags $ unwrapFigures $ parseTags (t :: T.Text)
  check "scraped figures lose their paragraph wrappers" $
    figure "<figure>\n<p><img src=\"/a.jpg\"></p>\n<figcaption><p>A <em>b</em></p></figcaption>\n</figure><p>c</p>" ==
    "<figure>\n<img src=\"/a.jpg\">\n<figcaption>A <em>b</em></figcaption>\n</figure><p>c</p>"
  let long = "<figcaption><p>One</p>\n<p>Two</p></figcaption>"
  check "a multi-paragraph caption is unchanged" $ figure long == long
  let page = parseTags "<section id=\"srcset\" class=\"level2\">\n<h2><a href=\"#srcset\" title=\"Link\"><code>srcset</code> Mobile <span class=\"smallcaps\">Opt</span>imization</a></h2>\n\
                       \<p>Foo <span id=\"passage\">bar</span> baz.<a href=\"#fn75\"><sup>75</sup></a></p></section>\n\
                       \<section id=\"next\"><h2><a href=\"#next\">Next <em>Section</em></a></h2></section>\n\
                       \<section id=\"study\"><h2><a href=\"#study\">Nichols <span class=\"date-range\">1976<sub><span title=\"1976 was 50 years ago.\">50ya</span></sub></span>: <em>A Study</em></a></h2></section>\n\
                       \<section id=\"deep\" class=\"level7\"><p class=\"heading\"><a href=\"#deep\">Deep</a></p></section>" :: [Tag T.Text]
      titleOf anchor = sectionTitle anchor $ dropWhile (dropToID anchor) $ stripDateAnnotations page
  check "a heading's markup is kept balanced" $ titleOf "srcset" == "<code>srcset</code> Mobile Optimization"
  check "a heading ending in markup" $ titleOf "next" == "Next <em>Section</em>"
  check "no elapsed-years subscript is stored" $ titleOf "study" == "Nichols 1976: <em>A Study</em>"
  check "no duration or elapsed years is scraped from a date range, & other spans & subscripts are kept" $
    renderTags (stripDateAnnotations $ parseTags "(<span class=\"date-range\" title=\"The date range 1788–1858 lasted 70 years, ending 168 years ago.\">1788<span class=\"subsup\"><sub>70</sub><sup>–</sup></span>1858<sub><span title=\"1858 was 168 years ago.\">168ya</span></sub></span>) <span class=\"smallcaps\">x</span><sub>2</sub> <span class=\"subsup\"><sub>a</sub><sup>b</sup></span>") ==
    ("(1788–1858) <span class=\"smallcaps\">x</span><sub>2</sub> <span class=\"subsup\"><sub>a</sub><sup>b</sup></span>" :: T.Text)
  check "a level-7 heading, which is a paragraph" $ titleOf "deep" == "Deep"
  check "an anchor which is not a heading has no title, rather than the text of the next link" $ T.null $ titleOf "passage"

check :: String -> Bool -> IO ()
check label result = unless result $ error $ "Title controls regression: " ++ label
