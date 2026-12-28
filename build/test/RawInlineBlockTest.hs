{-# LANGUAGE OverloadedStrings #-}
module RawInlineBlockTest (main) where

import Control.Monad (forM_, unless)
import qualified Data.Text as T (isInfixOf, Text)

import Text.Pandoc (def, nullAttr, nullMeta, readerExtensions, readMarkdown, runPure, writeHtml5String, Block(BulletList, Para, Plain, RawBlock),
                    Format(Format), Inline(Code, Emph, RawInline, SoftBreak, Space, Str), Pandoc(..))

import Typography (typographyTransformTemporary)
import Utils (markdownExtensions, safeHtmlWriterOptions, wrapInParagraphs)

assert :: String -> Bool -> IO ()
assert label condition = unless condition $ error ("RawInlineBlockTest: " ++ label)

render :: Pandoc -> T.Text
render doc = either (error . show) id $ runPure $ writeHtml5String safeHtmlWriterOptions doc

parse :: T.Text -> Pandoc
parse input = either (error . show) id $ runPure $
  readMarkdown def{readerExtensions=markdownExtensions} input

main :: IO ()
main = do
  let audio = "<figure><audio controls preload=\"none\" src=\"/music.mp3\"></audio> <figcaption><p>Track &amp; source <a href=\"/source\">link</a>.</p></figcaption></figure>"
      video = "<figure><video controls src='/movie.webm'><source src='/movie.mp4'></video><figcaption>Movie</figcaption></figure>"
      raw = RawInline (Format "HTML")
      block = RawBlock (Format "HTML")
      compile = wrapInParagraphs . typographyTransformTemporary . parse
  forM_ [audio, video, "<div><p>Block.</p></div>", "<table><tr><td>Cell.</td></tr></table>"] $ \html -> do
    let list = Pandoc nullMeta [BulletList [[Plain [raw html]]]]
        expected = Pandoc nullMeta [BulletList [[block html]]]
    assert "raw flow element becomes a list-item block, retaining bytes"
      (wrapInParagraphs list == expected)
    let fromMarkdown = compile ("- `" <> html <> "`{=HTML}\n")
        output = render fromMarkdown
    assert "production Markdown/typography path has no paragraph around figure"
      (not ("<p><figure>" `T.isInfixOf` output) && html `T.isInfixOf` output)
    assert "standalone raw HTML block is promoted too"
      (wrapInParagraphs (Pandoc nullMeta [Para [raw html]]) == Pandoc nullMeta [block html])
    assert "promotion is idempotent" (wrapInParagraphs expected == expected)
  let mixed = Pandoc nullMeta [Para [Str "Before", Space, raw audio, Space, Str "After"]]
  assert "surrounding prose remains in separate sibling paragraphs"
    (wrapInParagraphs mixed == Pandoc nullMeta
      [Para [Str "Before", Space], block audio, Para [Space, Str "After"]])
  assert "adjacent raw blocks do not gain empty paragraphs"
    (wrapInParagraphs (Pandoc nullMeta [Plain [raw audio, Space, raw video, SoftBreak]]) ==
      Pandoc nullMeta [block audio, block video])
  forM_ ["<em>Inline.</em>", "<code>&lt;figure&gt;code&lt;/figure&gt;</code>",
         "<!-- <figure>comment</figure> -->", "&lt;figure&gt;text&lt;/figure&gt;",
         "<figure><audio src='/music.mp3'></audio>", "<figure><em>crossed</figure></em>"] $ \html -> do
    let doc = Pandoc nullMeta [Para [raw html]]
    assert "inline, escaped, comment-only, and malformed fragments stay unchanged"
      (wrapInParagraphs doc == doc)
  let literal = Pandoc nullMeta [Para [Code nullAttr audio]]
      nested = Pandoc nullMeta [Para [Emph [raw audio]]]
      split = Pandoc nullMeta [Para [raw "<figure>", Str "Caption", raw "</figure>"]]
      rawWrapper = Pandoc nullMeta [Para [raw "<a href='/source'>", raw audio, raw "</a>"]]
      explicit = Pandoc nullMeta
        [RawBlock (Format "html") "<p>", Plain [raw audio], RawBlock (Format "html") "</p>"]
  forM_ [literal, nested, split, rawWrapper, explicit] $ \doc ->
    assert "do not cross code, inline formatting, partial, or authored paragraph boundaries"
      (wrapInParagraphs doc == doc)
  assert "ordinary list prose keeps the site's paragraph wrapper"
    (wrapInParagraphs (Pandoc nullMeta [BulletList [[Plain [Str "Words"]]]]) ==
      Pandoc nullMeta [BulletList [[Para [Str "Words"]]]])
