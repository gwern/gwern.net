{-# LANGUAGE OverloadedStrings #-}
-- Exercise the real blog-link producer and its Markdown publication path.
module BlogTitleFixture (main) where

import qualified Data.ByteString.Lazy.Char8 as B (putStrLn)
import qualified Data.Text as T (pack, unpack)

import Data.Aeson (encode)

import Text.Pandoc (def, nullMeta, readerExtensions, readMarkdown, runPure, writeHtml5String, writeMarkdown, writerExtensions, Format(Format),
                    Inline(RawInline), Pandoc(Pandoc))
import Text.Pandoc.Walk (query)

import Blog (generateBlogLink)
import PathLiteral ()
import Typography (titlecase')
import Utils (markdownExtensions)

fixtures :: [(String, String)]
fixtures =
  [ ("short-plain", "A Small Blog Title")
  , ("long-plain", unwords $ replicate 20 "Testing")
  , ("exact-limit", replicate 70 'X')
  , ("over-limit", replicate 71 'X')
  , ("short-rich", "An <em>Important</em> &amp; <code>Useful</code> Note")
  , ("long-attribute", "<span title=\"" ++ replicate 200 'X' ++ " &amp; &quot; Detail\" class=\"original\">Short</span>")
  , ("entity-boundary", replicate 65 'X' ++ "&amp;Y More Text to Truncate")
  , ("escaped-markup", replicate 62 'X' ++ "&lt;em&gt; &amp; Tail With More Text")
  , ("nested-rich", "<em>Alpha<span class=\"editorial\" title=\"A &amp; B\"><sup>" ++ replicate 80 'X' ++ "</sup> Zeta</span></em>")
  , ("unknown-inline", "<abbr title=\"Original &quot;Quote&quot; &amp; More\">" ++ replicate 80 'X' ++ "</abbr>")
  , ("mixed-case", "<EM>" ++ replicate 80 'X' ++ "</em>")
  , ("long-link", "<a href=\"https://example.org/" ++ replicate 160 'x' ++ "\"><em>Short Label</em></a>")
  , ("long-link-text", "<a href=\"/original\"><em>" ++ replicate 90 'X' ++ "</em></a>")
  , ("voids", "<em>Alpha<br>Beta<wbr /><img src=\"/image.png\" alt=\"Original &amp; image\">" ++ replicate 80 'X' ++ "</em>")
  , ("mixed-voids", "<EM>Alpha<BR>Beta<WbR /><IMG SRC=\"/image.png\" ALT=\"Original &amp; Image\">" ++ replicate 80 'X' ++ "</em>")
  , ("custom-element", "<not-html>" ++ replicate 80 'X' ++ "</not-html>")
  , ("comment", "Alpha<!-- " ++ replicate 200 'X' ++ " --> Beta")
  , ("short-angle-url", "See <https://example.org/> Now")
  , ("long-angle-url", "See <https://example.org/" ++ replicate 100 'x' ++ "> Now")
  , ("unfinished-markup", "<em>" ++ replicate 80 'X')
  ]

renderFixture :: (String, String) -> (String, String, [String], String, String)
renderFixture (name, title) =
  let blocks = generateBlogLink ("/blog/2026/example", (T.pack title, "Gwern", "2026-12-07", "", [], [], ""), "https://example.org/original")
      document = Pandoc nullMeta blocks
      label = query rawHTML document
      result = runPure $ do
        html <- writeHtml5String def document
        markdown <- writeMarkdown def{writerExtensions = markdownExtensions} document
        reread <- readMarkdown def{readerExtensions=markdownExtensions} markdown
        published <- writeHtml5String def reread
        return (T.unpack html, T.unpack published)
  in case result of
       Left err -> error (show err)
       Right (html, published) -> (name, T.unpack (titlecase' (T.pack title)), label, html, published)
  where
    rawHTML (RawInline (Format "html") text) = [T.unpack text]
    rawHTML _ = []

main :: IO ()
main = B.putStrLn $ encode $ map renderFixture fixtures
