{-# LANGUAGE OverloadedStrings #-}
module HTMLStructureTest (main) where

import Control.Monad (forM_, unless)
import qualified Data.Map.Strict as M (lookup)
import Data.Maybe (isJust)
import qualified Data.Text as T (breakOn, concat, count, isInfixOf, isPrefixOf, unlines, unpack, Text)
import Data.Text.Encoding (encodeUtf8)

import Data.Aeson (Value(Bool, String))
import Data.Yaml (decodeEither')
import Text.HTML.TagSoup (parseTags, Tag(TagClose, TagOpen))

import Hakyll (defaultHakyllReaderOptions)
import Text.Pandoc (def, enableExtension, lookupMeta, nullMeta, pandocExtensions, readMarkdown, runPure, writeHtml5String,
                    Block(BulletList, CodeBlock, DefinitionList, Para, Plain, RawBlock), Extension(Ext_smart), Format(Format), Inline(Code, RawInline, Str),
                    Pandoc(..), ReaderOptions(readerExtensions))
import Text.Pandoc.Walk (query)

import Blog (annotation2Markdown)
import Metadata.HTMLStructure (invalidURLAttributes)
import Page (woptions)
import PathLiteral ()
import Utils (balancedHTMLFragment, isHTMLVoidTag, markdownExtensions, parseRawAllClean, parseRawAllCleanAndInline, safeHtmlWriterOptions, toMarkdownFromHTML,
              wrapInParagraphs)

assert :: String -> Bool -> IO ()
assert label ok = unless ok $ error label

parse :: T.Text -> Pandoc
parse = either (error . show) id . runPure . readMarkdown def{readerExtensions=markdownExtensions}

render :: Pandoc -> T.Text
render = either (error . show) id . runPure . writeHtml5String safeHtmlWriterOptions

compile :: T.Text -> T.Text
compile = render . wrapInParagraphs . parseRawAllClean . parse

count :: String -> [Tag String] -> Int
count tag = length . filter (== TagClose tag)

checkFrontMatter :: IO ()
checkFrontMatter = do
  let page byline kvs = annotation2Markdown "/blog/2020/post"
        ("Example",byline,"2020-03-02","2021-01-01",kvs,[],"<p>Body.</p>")
      ordinary = T.unlines ["---","title: 'Example'","author: Gwern","description: \"N/A\"",
                  "created: 2020-03-02","modified: 2021-01-01","status: finished","importance: N/A",
                  "confidence: log","css-extension: dropcaps-de-zs toc-not","backlink: True","...",""]
      description = "The \"best\" method: C:\\tools #1, O'Brien"
      author = "Gwern: Editor #1"
      alt = "<em title=\"hi\">Bob's</em> \\\\notes"
      output = page author [("description", description), ("thumbnail","/doc/n.png#poster"), ("thumbnail-text",alt)]
  assert "ordinary blog header changed" (ordinary `T.isPrefixOf` page "Gwern" [])
  case decodeEither' (encodeUtf8 (fst (T.breakOn "\n..." output))) of
    Left e -> fail (show e)
    Right fields -> do
      forM_ [("author",author),("description",description),("thumbnail","/doc/n.png#poster"),("thumbnail-text",alt)] $
        \(key,v) -> assert "YAML changed blog metadata" (M.lookup (key :: T.Text) fields == Just (String v))
      assert "backlink remains boolean" (M.lookup "backlink" fields == Just (Bool True))
  case runPure (readMarkdown def{readerExtensions=pandocExtensions} output) of
    Right (Pandoc meta _) -> assert "Pandoc lost blog front matter" (isJust (lookupMeta "description" meta))
    Left e -> fail (show e)

main :: IO ()
main = do
  checkFrontMatter
  checkAttributes
  assert "URL whitespace is detected in quoted attributes" $
    invalidURLAttributes "<a href=\"https://example.org/A B.pdf#page=15\"><img SRC='/a\tb'></a>" ==
      [("href", "https://example.org/A B.pdf#page=15"), ("SRC", "/a\tb")]
  assert "character references cannot hide whitespace in URLs" $
    invalidURLAttributes "<a href='/a&#32;b' data-url-original='/c\nd'>text</a>" ==
      [("href", "/a b"), ("data-url-original", "/c\nd")]
  assert "emphasis belongs in link text, never inside an href" $
    invalidURLAttributes "<a href='/wiki/<em>N</em>-back'>N-back</a>" ==
      [("href", "/wiki/<em>N</em>-back")]
  assert "encoded markup is also rejected in a URL attribute" $
    invalidURLAttributes "<a href='/article/%3Cem%3Ep%3C/em%3E'>p</a>" ==
      [("href", "/article/%3Cem%3Ep%3C/em%3E")]
  assert "escaped URLs, prose and multiple srcset candidates are allowed" $
    null $ invalidURLAttributes "<!-- <a href='/x y'> --><a title='two words' href='/A%20B.pdf#page=15'>A B</a><img srcset='/a 1x, /b 2x'>"

  assert "void names are case insensitive" (all isHTMLVoidTag (["col", "IMG", "source", "wbr"] :: [T.Text]))
  assert "ordinary elements aren't void" (not $ isHTMLVoidTag "figure")
  assert "balanced fragment with void child" (balancedHTMLFragment "<figure><IMG src='x'><figcaption>Caption</figcaption></figure>")
  assert "XHTML void elements are balanced" (balancedHTMLFragment "<p>a<br>b<img src=\"x\" /></p>")
  assert "split figure opener is partial" (not $ balancedHTMLFragment "<figure>")
  assert "split figure closer is partial" (not $ balancedHTMLFragment "</figure>")
  assert "crossed tags are partial" (not $ balancedHTMLFragment "<a><em>x</a></em>")
  assert "comments do not affect balance" (balancedHTMLFragment "<!-- <figure> --><p>x</p>")

  let figure = "<figure class=\"float-right\">\n<img src=\"/cat.jpg\">\n<figcaption>Cat caption</figcaption>\n</figure>"
      figureHTML = compile figure
      figureTags = parseTags (T.unpack figureHTML)
  assert "one figure close after split raw blocks" (count "figure" figureTags == 1)
  assert "figure retains its caption and class" ("float-right" `T.isInfixOf` figureHTML && "Cat caption" `T.isInfixOf` figureHTML)
  assert "raw opener does not become an empty native figure" (not $ "<figure class=\"float-right\">\n\n</figure>" `T.isInfixOf` figureHTML)

  let paragraph = "<p class=\"dropcap-kanzlei\">\n[Long before]{.smallcaps}, I read [Space Age](!W).\n</p>"
      paragraphHTML = compile paragraph
  assert "explicit raw paragraph has one closing tag" (count "p" (parseTags $ T.unpack paragraphHTML) == 1)
  assert "explicit paragraph class survives" ("dropcap-kanzlei" `T.isInfixOf` paragraphHTML)
  assert "Markdown in explicit paragraph is still parsed" ("href=\"!W\"" `T.isInfixOf` paragraphHTML)
  assert "tight list becomes loose" ("<li><p>item</p></li>" `T.isInfixOf` compile "- item")
  assert "definition-list definitions become paragraphs" (wrapInParagraphs (Pandoc nullMeta [DefinitionList [([Str "term"], [[Plain [Str "meaning"]]])]]) == Pandoc nullMeta [DefinitionList [([Str "term"], [[Para [Str "meaning"]]])]])
  assert "native figure caption keeps its paragraph" ("<figcaption" `T.isInfixOf` compile "![Cat caption](/cat.jpg)" && "<p>Cat caption</p>" `T.isInfixOf` compile "![Cat caption](/cat.jpg)")
  let rawItem = Pandoc nullMeta [BulletList [[RawBlock (Format "html") "<p>", Plain [Str "item"], RawBlock (Format "html") "</p>"]]]
  assert "list item with explicit raw paragraph isn't nested" (wrapInParagraphs rawItem == rawItem)
  let boundary = Pandoc nullMeta [Para [RawInline (Format "html") "<sub>",Str "2",RawInline (Format "html") "</sub>"]]
  assert "inline structural boundaries survive" (parseRawAllCleanAndInline boundary == boundary)

  let body = "<p><a href=\"/q\">Q*</a> and Q* again.</p>\n<ol>\n  <li><p>First</p>\n    <p>Second paragraph.</p></li>\n  <li><p>Quote:</p>\n    <blockquote>\n      <p>Quoted words.</p>\n    </blockquote></li>\n</ol>\n<p><code class=\"sourceCode haskell\"><span class=\"dv\">3</span><span class=\"op\">+</span><span class=\"dv\">4</span></code></p>"
      blog = toMarkdownFromHTML body
      blogDoc = parse blog
      blogHTML = compile blog
      codeBlocks (CodeBlock _ _) = [True]
      codeBlocks _ = []
      inlineCodes (Code _ value) = [value]
      inlineCodes _ = []
  assert "GTX indentation does not become code" (null $ query codeBlocks blogDoc)
  assert "literal stars do not become emphasis" ("Q*</a> and Q* again." `T.isInfixOf` blogHTML)
  assert "nested quote is real blockquote" (count "blockquote" (parseTags $ T.unpack blogHTML) == 1)
  assert "highlighted inline code content survives" (T.concat (query inlineCodes blogDoc) == "3+4")

  -- Check the site writer before sync.sh post-processing. Pandoc 3.1.3 emitted an
  -- aside for footnotes and flagged valid HTML attributes and C decimals as errors.
  let sample = parse "`<a href=\"x\" class=\"link\">x</a>`{.HTML}^[Note.]\n\n~~~{.C}\ndouble x = 0.6;\n~~~"
      page = either (error . show) id $ runPure $ writeHtml5String woptions sample
  let footnoteSection (TagOpen "section" attrs) = lookup "id" attrs == Just "footnotes"
      footnoteSection _ = False
  assert "footnotes render as a section" $ any footnoteSection (parseTags page)
  assert "HTML and C are highlighted" $
    all (`T.isInfixOf` page) ["sourceCode html", "sourceCode c"]
  assert "HTML attributes and C decimals are valid tokens" $
    not ("<span class=\"er\">" `T.isInfixOf` page)

-- #22 and jgm/skylighting#210. Exercise inline and fenced code with the
-- site's reader and writer options, and check that highlighting ran.
checkAttributes :: IO ()
checkAttributes = do
  let tag = "<div class=\"foo\">"
      example = "<div class=\"columns\"> <a href=\"/bar.pdf\" title=\"'Title', Surname Year\"> <div class=\"epigraph poem\" id=\"example-poem-2\"> <pre style=\"white-space: pre-wrap\"> <object id=\"dataset\" data=\"dataset.sqlite3\" type=\"application/x-sqlite3\" width=\"0\" height=\"0\"> <html lang=\"en-us\"> <meta charset=\"utf-8\">"
      inlineExample t lang = "`" <> t <> "`{." <> lang <> "}"
      cases :: [T.Text]
      cases = [inlineExample tag "html",inlineExample tag "HTML","~~~{.html}\n" <> tag <> "\n~~~",inlineExample example "HTML"]
      errors = T.count "<span class=\"er\">"
      reader = defaultHakyllReaderOptions {readerExtensions = enableExtension Ext_smart markdownExtensions}
  forM_ cases $ \input -> do
    html <- either (fail . show) pure $ runPure $
      readMarkdown reader input >>= writeHtml5String woptions
    assert ("HTML attributes misclassified in " ++ show input) $
      errors html == 0 && T.isInfixOf "sourceCode html" html &&
      T.isInfixOf "class=\"ot\"> class</span>" html
