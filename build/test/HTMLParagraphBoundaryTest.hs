module Main (main) where

import Control.Monad (forM_, unless)
import Metadata.Format (cleanAbstractsHTML)
import qualified Data.Text as T (pack, unpack)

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

-- the fixtures are `String`s:
clean :: String -> String
clean = T.unpack . cleanAbstractsHTML . T.pack
