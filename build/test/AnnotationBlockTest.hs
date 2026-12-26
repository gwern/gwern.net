module AnnotationBlockTest (main) where

import Control.Monad (forM_, unless, (<=<))
import System.Directory (createDirectoryIfMissing, doesFileExist, withCurrentDirectory, getModificationTime, removeFile)
import System.Environment (setEnv)
import System.FilePath (takeDirectory)
import System.IO.Temp (withSystemTempDirectory)
import qualified Data.Map.Strict as M (empty)
import qualified Data.Text as T (count, isInfixOf, pack, unpack, Text)
import Text.Pandoc (Inline(..), nullMeta, runPure, writeHtml5String, Block(RawBlock), Format(Format), Pandoc(Pandoc))
import LinkBacklink (FragmentKind(..), fragmentFor, fragmentHref, fragmentFile)
import LinkMetadata (writeAnnotationFragments, writeWithControlChecks, staleAnnotationControls, generateAnnotationTransclusionBlock, auxiliaryControls, AuxLinks(..))
import qualified Utils (parseRawAllClean, safeHtmlWriterOptions, wrapInlineHTMLInParagraph)
import LinkMetadataTypes (metadataMap)
import Metadata.LinkKey (toKey)

assert :: String -> Bool -> IO ()
assert label result = unless result $ error ("AnnotationBlockTest: " ++ label)

-- (The cases are `String` literals; the function is on `Text`.)
wrapInlineHTMLInParagraph :: String -> String
wrapInlineHTMLInParagraph = T.unpack . Utils.wrapInlineHTMLInParagraph . T.pack

render :: [Block] -> T.Text
render = either (error . show) id . runPure . writeHtml5String Utils.safeHtmlWriterOptions . Utils.parseRawAllClean . Pandoc nullMeta

main :: IO ()
main = do
  retirement
  let opt kind = [Nothing,Just (fragmentFor kind (toKey (T.pack "/test")))]
  forM_ [(hasTags,b,s,l) | hasTags <- [True,False], b <- opt Backlink, s <- opt Similar, l <- opt Bibliography] $
    \(hasTags,b,s,l) -> do
      let slots = auxiliaryControls hasTags (AuxLinks b s l)
          present = [fragmentHref f | Just f <- [b,s,l]]
          actual = [href | xs <- slots, Span _ [Link _ _ (href,_)] <- xs]
          startsWithSeparator (Str semi:Space:_) = semi == T.pack ";"
          startsWithSeparator _ = False
      assert "control slots and destination order" (length slots == 3 && actual == present)
      assert "only visible predecessors require separators" $
        map startsWithSeparator (filter (not . null) slots) == zipWith (\i _ -> hasTags || i > (0::Int)) [0..] present
  -- An untitled link displays its URL through a raw HTML inline, so it must be escaped by us:
  let untitled = render $ generateAnnotationTransclusionBlock M.empty (T.pack "https://example.com/?v=foo&t=1s", (mempty,mempty,mempty,mempty,[],[],mempty))
  assert "URL used as a title is HTML-escaped" (T.pack "<code>https://example.com/?v=foo&amp;t=1s</code>" `T.isInfixOf` untitled)
  -- Highlighted code which has already been through Pandoc must not accumulate wrappers with duplicate IDs:
  let code  = "<pre class=\"sourceCode haskell\"><code class=\"sourceCode haskell\">x = 1</code></pre>"
      wrap attr html = "<div class=\"sourceCode\"" ++ attr ++ ">" ++ html ++ "</div>"
      codeHTML = render . (:[]) . RawBlock (Format (T.pack "html")) . T.pack
  forM_ [code, wrap "" code, wrap " id=\"cb1\"" code, wrap "" (wrap " id=\"cb1\"" code)] $ \html ->
    assert ("code block gets exactly 1 'cb1' ID: " ++ html) (T.count (T.pack "id=\"cb1\"") (codeHTML html) == 1)
  assert "code block wrapper with a hand-written ID is kept" (T.pack "id=\"cb-custom\"" `T.isInfixOf` codeHTML (wrap " id=\"cb-custom\"" code))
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

retirement :: IO ()
retirement = withSystemTempDirectory "retire-annotation" $ \home -> withCurrentDirectory home $ do
  setEnv "HOME" home
  createDirectoryIfMissing True "wiki"
  withCurrentDirectory "wiki" $ do
    let empty = T.pack ""
        titleOnly = (T.pack "Title",empty,empty,empty,[],[],empty)
        key = T.pack "/doc/obsolete.pdf"
        long suffix = T.pack ("/doc/" ++ replicate 270 'a' ++ suffix)
        file = fragmentFile . fragmentFor Annotation . toKey
        trees u = [file u,"./_site/" ++ file u]
        unknown = T.pack "/unknown"
        protected = concatMap trees [long "1",unknown]
        run targets = writeAnnotationFragments M.empty (metadataMap [(u,titleOnly) | u <- targets]) M.empty
        keys = [key,long "1",long "2"]
    assert "fixture collides" (file (long "1") == file (long "2"))
    forM_ (trees key ++ protected) $ \f -> do
      createDirectoryIfMissing True (takeDirectory f)
      writeFile f "stale"
    run keys True
    forM_ (trees key) $ assert "missing-only preserves" <=< doesFileExist
    run keys False
    run [key,long "1"] False
    forM_ (trees key) $ (assert "full retires" . not) <=< doesFileExist
    forM_ protected $ (assert "ambiguous and unknown preserved" . (== "stale")) <=< readFile

    -- A mirror & its original are 2 records with 2 files: a popup requests the file named by its own link.
    let pair = map T.pack ["https://www.greaterwrong.com/posts/a","https://www.lesswrong.com/posts/a"]
        tagged = (T.pack "Test",empty,empty,empty,[],[T.pack "cs"],empty)
    createDirectoryIfMissing True "metadata"
    writeFile "metadata/archive.hs" "[]\n"
    writeAnnotationFragments M.empty (metadataMap [(u,tagged) | u <- pair]) M.empty True
    forM_ (concatMap trees pair) $ assert "a mirror's annotation has its own file" <=< doesFileExist

    let u = T.pack "/doc/control,test.pdf"
        md = metadataMap [(u,(T.pack "Test",empty,empty,empty,[],[T.pack "cs"],empty))]
        check = writeWithControlChecks M.empty md M.empty
        audit expected = staleAnnotationControls md >>= assert "control audit" . (== expected)
        verify f expected = forM_ (trees u) $ \tree -> do
          html <- T.pack <$> readFile tree
          assert "both trees reflect actual destination" (T.isInfixOf (fragmentHref f) html == expected)
    check
    audit []
    forM_ [Backlink,Similar,Bibliography] $ \kind -> do
      let f = fragmentFor kind (toKey u)
      createDirectoryIfMissing True (takeDirectory $ fragmentFile f)
      writeFile (fragmentFile f) "present"
      audit [u]
      verify f False
      check
      verify f True
      audit []
      times <- mapM getModificationTime (trees u)
      check
      mapM getModificationTime (trees u) >>= assert "unchanged controls rewritten" . (== times)
      writeFile (file u) "<a class=\"aux-links\" href=\"wrong\">outdated</a>"
      audit [u]
      check
      verify f True
      removeFile (fragmentFile f)
      audit [u]
      check
      verify f False
    forM_ protected $ (assert "unknown owners untouched" . (== "stale")) <=< readFile
