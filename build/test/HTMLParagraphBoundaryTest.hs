module HTMLParagraphBoundaryTest (main) where

import Control.Monad (forM_, unless)
import qualified Data.Text as T (pack, unpack, Text)

import Text.Pandoc (def, readerExtensions, readMarkdown, runPure, writeHtml5String)

import Metadata.Format (cleanAbstractsHTML)
import Paragraph (htmlComments, paragraphized, unwrapInlineLists)
import Utils (markdownExtensions, safeHtmlWriterOptions)

assert :: String -> Bool -> IO ()
assert label result = unless result $ error ("HTMLParagraphBoundaryTest: " ++ label)

main :: IO ()
main = do
  -- cleanAbstractsHTML is shared by abstracts, titles and authors. Turning two
  -- breaks into </p><p> assumes a paragraph that need not exist, and can cross
  -- an open inline wrapper. Preserve the line breaks instead.
  let cases =
        [ ("bare fragment", "one<br><br>two", "one<br><br>two")
        , ("XHTML breaks", "one<br/><br />two", "one<br><br>two")
        , ("existing paragraph", "<p>one<br><br>two</p>", "<p>one<br><br>two</p>")
        , ("paragraph attributes", "<p id=\"verse\" class=\"poem\">one<br><br>two</p>", "<p id=\"verse\" class=\"poem\">one<br><br>two</p>")
        , ("open emphasis", "<em>one<br><br>two</em>", "<em>one<br><br>two</em>")
        , ("open editorial span", "<span class=\"editorial\">one<br><br>two</span>", "<span class=\"editorial\">one<br><br>two</span>")
        , ("link label", "<a href=\"/test\">one<br><br>two</a>", "<a href=\"/test\">one<br><br>two</a>")
        , ("quoted attribute", "<a href=\"/test\" title=\"one<br><br>two\">label</a>", "<a href=\"/test\" title=\"one<br><br>two\">label</a>")
        , ("code", "<code>one<br><br>two</code>", "<code>one<br><br>two</code>")
        , ("preformatted poem", "<pre class=\"poem-html\">one<br><br>two</pre>", "<pre class=\"poem-html\">one<br><br>two</pre>")
        , ("comment", "<!-- one<br><br>two -->", "<!-- one<br><br>two -->")
        , ("already separate paragraphs", "<p>one</p>\n<p>two</p>", "<p>one</p>\n<p>two</p>")
        , ("inline introduction before block", "one<br><br>two<figure><img src=\"/test.png\" alt=\"test\"></figure>", "one<br><br>two<figure><img src=\"/test.png\" alt=\"test\"></figure>")
        -- Real stored poetry contains this form. Do not broaden double-break
        -- paragraph splitting to whitespace-separated breaks.
        , ("poem stanza separation", "<p>one<br>\n<br>two</p>", "<p>one<br>\n<br>two</p>")
        ]
  forM_ cases $ \(label, input, expected) -> do
    let actual = clean input
    assert (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
      (actual == expected)
    assert (label ++ ": cleanup is idempotent")
      (clean actual == actual)

  -- An inline enumeration at the start of a paragraph is not a list; items on their own lines, or '1.' items, are.
  let lists =
        [ ("inline enumeration", "We:\n\n(1) foo, (2) bar, and (3) baz.", "<p>We:</p>\n<p>(1) foo, (2) bar, and (3) baz.</p>")
        , ("lone later marker", "(2) bar", "<p>(2) bar</p>")
        , ("half-split enumeration", "(1) foo, (2) bar\n\n(3) baz", "<p>(1) foo, (2) bar</p>\n<p>(3) baz</p>")
        , ("last item swallows", "(1) foo\n\n(2) bar, (3) baz", "<p>(1) foo</p>\n<p>(2) bar, (3) baz</p>")
        , ("real list", "(1) foo\n(2) bar", "<ol type=\"1\">\n<li>foo</li>\n<li>bar</li>\n</ol>")
        , ("period list", "1. foo (2) bar", "<ol type=\"1\">\n<li>foo (2) bar</li>\n</ol>")
        ]
  forM_ lists $ \(label, input, expected) -> do
    let actual = render (T.pack input)
    assert (label ++ ": expected " ++ show expected ++ ", got " ++ show actual) (actual == expected)

  -- A hidden comment is neither a paragraph nor lost.
  let split = paragraphized . T.pack
      comment = "<!-- <p>[<strong>Keywords</strong>: a, b]</p> -->"
  assert "a hidden paragraph does not count" (not (split ("<p>one</p>\n" ++ comment)))
  assert "2 real paragraphs count" (split ("<p>one</p>\n<p>two</p>\n" ++ comment))
  assert "a list with attributes counts" (split "<ol start=\"2\">\n<li>one</li>\n</ol>")
  -- An annotation can opt out, but only of the lint it names, & with a reason.
  forM_ [("paragraphs, 1 tight unit", True), ("paragraphs", False), ("urls, paragraphs, x", False)] $ \(override, expected) ->
    assert ("lint override: " ++ override) (split ("<p>one</p>\n<!-- NOTE: lint override: " ++ override ++ " -->") == expected)
  assert "comments are kept" (map T.unpack (htmlComments (T.pack ("a" ++ comment ++ "b<!-- c -->d"))) == [comment, "<!-- c -->"])

render :: T.Text -> String
render markdown = either show T.unpack $ runPure $
  readMarkdown def{readerExtensions = markdownExtensions} markdown >>= writeHtml5String safeHtmlWriterOptions . unwrapInlineLists

-- the fixtures are `String`s:
clean :: String -> String
clean = T.unpack . cleanAbstractsHTML . T.pack
