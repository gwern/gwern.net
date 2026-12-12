module Main (main) where

import Control.Monad (forM_, unless)
import qualified Data.Text as T (pack, unpack)
import qualified Utils (wrapInlineHTMLInParagraph)

assert :: String -> Bool -> IO ()
assert label result = unless result $ error ("AnnotationBlockTest: " ++ label)

-- (The cases are `String` literals; the function is on `Text`.)
wrapInlineHTMLInParagraph :: String -> String
wrapInlineHTMLInParagraph = T.unpack . Utils.wrapInlineHTMLInParagraph . T.pack

main :: IO ()
main = do
  let inlineCases =
        [ "Bare text &amp; entities."
        , "<em>Emphasis.</em> A <a href=\"/source\">link</a>."
        , "<picture><img src=\"/image.png\" alt=\"Image\"></picture>"
        , "<!-- <pre> is only a comment -->Inline text."
        , "&lt;pre&gt; is escaped text."
        ]
      -- Opening lines of MacLeish's 1969 moon poem, from the real GTX entry
      -- https://www.nytimes.com/1969/07/21/archives/voyage-to-the-moon.html.
      -- The complete source begins with this pre, followed by a separate p.
      poem = "<pre class=\"poem-html\">\n<span class=\"smallcaps\">Presence</span> among us,\n     wanderer in our skies,\ndazzle of silver in our leaves and on our\nwaters silver,\n</pre>\n\n<p>Publication note.</p>\n"
      blockCases =
        [ poem
        , "<p class=\"editorial\">Already a paragraph.</p>"
        , " \n<!-- introduction -->\n<PRE class='poem-html'>\r\n  Indented\r\n</PRE>\r\n"
        , "<ul><li>One</li><li>Two</li></ul>"
        , "<ol><li>One</li></ol>"
        , "<dl><dt>Term</dt><dd>Definition</dd></dl>"
        , "<blockquote><p>Quote.</p></blockquote>"
        , "<figure><img src=\"/image.png\" alt=\"Image\"><figcaption>Caption.</figcaption></figure>"
        , "<table><tr><td>Cell</td></tr></table>"
        , "<h1>Heading</h1><p>Text.</p>"
        , "<h4>Heading</h4><p>Text.</p>"
        , "<hr>"
        , "<section><p>Section.</p></section>"
        , "<details><summary>Summary</summary><p>Details.</p></details>"
        , "Inline introduction. <div>Following block.</div>"
        ]
  forM_ inlineCases $ \html ->
    assert ("inline fragment gains paragraph: " ++ html)
      (wrapInlineHTMLInParagraph html == "<p>" ++ html ++ "</p>")
  forM_ blockCases $ \html ->
    assert ("block fragment stays byte-identical: " ++ take 70 html)
      (wrapInlineHTMLInParagraph html == html)
  forM_ ["", " \n\t\r\n"] $ \html ->
    assert "empty content does not gain an empty paragraph"
      (wrapInlineHTMLInParagraph html == html)
  forM_ (inlineCases ++ blockCases) $ \html ->
    assert "paragraph wrapping is idempotent"
      (wrapInlineHTMLInParagraph (wrapInlineHTMLInParagraph html) == wrapInlineHTMLInParagraph html)
