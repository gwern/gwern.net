module AnnotationBlockTest (main) where

import Control.Monad (forM_, unless, (<=<))
import qualified Data.Map.Strict as M (empty)
import Data.String (fromString)
import qualified Data.Text as T (count, isInfixOf, pack, replace, unpack, Text)
import qualified Data.Text.Encoding as TE (encodeUtf8)
import System.Directory (createDirectoryIfMissing, doesFileExist, getModificationTime, removeFile, withCurrentDirectory)
import System.Environment (setEnv)
import System.FilePath (takeDirectory)

import System.IO.Temp (withSystemTempDirectory)

import Data.Aeson (decodeStrict, object, Value(String), (.=))

import Text.Pandoc (nullMeta, runPure, writeHtml5String, Block(BlockQuote, Div, Para, RawBlock), Format(Format), Inline(Link, Space, Span, Str), Pandoc(Pandoc))

import AnnotationJSON (annotationJSON, fileSizeHTML, AnnotationFacts(..))
import LinkBacklink (fragmentFile, fragmentFor, fragmentHref, fragmentJSONFile, FragmentKind(Annotation, Backlink, Bibliography, Similar))
import LinkMetadata (auxiliaryControls, generateAnnotationTransclusionBlock, staleAnnotationControls, writeAnnotationFragments, writeWithControlChecks,
                     AuxLinks(AuxLinks))
import LinkMetadataTypes (metadataMap)
import Metadata.LinkKey (toKey)
import Path (pathText, toPath)
import PathLiteral ()
import qualified Utils (parseRawAllClean, safeHtmlWriterOptions, wrapInlineHTMLInParagraph)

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
  json
  let opt kind = [Nothing,Just (fragmentFor kind (toKey (T.pack "/test")))]
  forM_ [(hasTags,b,s,l) | hasTags <- [True,False], b <- opt Backlink, s <- opt Similar, l <- opt Bibliography] $
    \(hasTags,b,s,l) -> do
      let slots = auxiliaryControls hasTags (AuxLinks b s l)
          present = [pathText (fragmentHref f) | Just f <- [b,s,l]]
          actual = [href | xs <- slots, Span _ [Link _ _ (href,_)] <- xs]
          startsWithSeparator (Str semi:Space:_) = semi == T.pack ";"
          startsWithSeparator _ = False
      assert "control slots and destination order" (length slots == 3 && actual == present)
      assert "auxiliary links are not pages" $ and [T.pack "link-page" `notElem` classes | xs <- slots, Span _ [Link (_,classes,_) _ _] <- xs]
      assert "only visible predecessors require separators" $
        map startsWithSeparator (filter (not . null) slots) == zipWith (\i _ -> hasTags || i > (0::Int)) [0..] present
  -- An untitled link displays its URL through a raw HTML inline, so it must be escaped by us:
  let untitled = render $ generateAnnotationTransclusionBlock M.empty (toPath (T.pack "https://example.com/?v=foo&t=1s"), (mempty,mempty,mempty,mempty,[],[],mempty))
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

-- Every field, & that absent ones are left out rather than empty:
json :: IO ()
json = do
  let t = T.pack
      link classes = Link (t "annotation-a-2014", map t classes, [(t "doi", t "10.1/x"), (t "link-icon", t "pdf")]) [Str (t "“A & B”")] (t "/doc/a.pdf", t "")
      span' cls = Span (t "", map t cls, [])
      none = AnnotationFacts (t "") Nothing
      aux cls = span' [cls] [Link (t "", map t ["aux-links","id-not",cls], []) [Str (t "x")] (t ("/" ++ cls), t "")]
      auxHTML cls = t ("<a href=\"/" ++ cls ++ "\" class=\"aux-links id-not " ++ cls ++ "\">x</a>")
      check label facts blocks expected = do
        result <- annotationJSON pure facts blocks
        assert (label ++ ": " ++ T.unpack result) (decodeStrict (TE.encodeUtf8 result) == Just (object expected))
      titled classes = [ fromString t' .= String (t v) | (t',v) <- [("title","“A &amp; B”"),("href","/doc/a.pdf"),("class",classes)] ]
                       ++ [fromString "data" .= object [fromString "doi" .= t "10.1/x", fromString "link-icon" .= t "pdf"]]
  check "minimal" none [Para [link ["link-annotated-partial"]], Para [], Para []] (titled "title-link")
  forM_ [["link-annotated"], ["link-live","link-annotated"]] $ \classes -> do
    result <- annotationJSON pure none [Para [Link (t "", map t classes, [(t "url-iframe", t "/i")]) [Str (t "A")] (t "/a", t "")]]
    assert ("iframe URL implies link-live, once: " ++ T.unpack result) (T.isInfixOf (t "\"class\":\"title-link link-live\"") result)
  check "full" (AnnotationFacts (t "2014-03-29") (Just 11528469))
    [ Para [link ["link-live","link-annotated"]], Para [Space, span' ["author","cite-author"] [Str (t "Q")]]
    , Para [span' ["date","cite-date"] [Str (t "2014")]], Para [span' ["link-tags"] [Str (t "x")]], Para [span' ["filesize"] []]
    , Para [aux "backlinks"], Para [Str (t ";"), Space, aux "similars"], Para [Str (t ";"), Space, aux "link-bibliography"]
    , BlockQuote [Para [Str (t "p")], BlockQuote [Para [Str (t "nested")]]]
    , Div (t "",[t "aux-links-transclude-file"],[]) [Para [Str (t "f")]] ]
    (titled "title-link link-live" ++
     [ fromString "author" .= t "Q", fromString "authorClass" .= t "cite-author", fromString "date" .= t "2014-03-29", fromString "tags" .= t "x"
     , fromString "fileSize" .= t "12 <span class=\"file-size-units\">mb</span>"
     , fromString "backlinks" .= auxHTML "backlinks", fromString "similars" .= auxHTML "similars", fromString "linkBibliography" .= auxHTML "link-bibliography"
     , fromString "abstract" .= t "<p>p</p>\n<blockquote>\n<p>nested</p>\n</blockquote>", fromString "fileIncludes" .= t "<p>f</p>" ])

  -- As annotations.js did it: a threshold of 10MB, & rounding at each step (so 10,499,500 → 10,500 → 11).
  forM_ [ (0,Nothing), (9999999,Nothing), (10000000,Just "10 mb"), (10499499,Just "10 mb"), (10499500,Just "11 mb"), (999999999,Just "1000 mb")
        , (1000500000,Just "1 gb"), (183000000000,Just "183 gb") ] $ \(bytes,expected) ->
    assert ("file size: " ++ show bytes) $
      fmap (T.replace (t "</span>") (t "") . T.replace (t "<span class=\"file-size-units\">") (t "")) (fileSizeHTML bytes) == fmap t expected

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
        jsonFile = fragmentJSONFile . fragmentFor Annotation . toKey
        trees u = concat [[f,"./_site/" ++ f] | f <- [file u, jsonFile u]]
        unknown = T.pack "/unknown"
        protected = concatMap trees [long "1",unknown]
        run targets = writeAnnotationFragments M.empty (metadataMap [(toPath u,titleOnly) | u <- targets]) M.empty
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
        tagged = (T.pack "Test",empty,T.pack "2014-03-29",empty,[],[T.pack "cs"],empty)
    createDirectoryIfMissing True "metadata"
    writeFile "metadata/archive.hs" "[]\n"
    writeAnnotationFragments M.empty (metadataMap [(toPath u,tagged) | u <- pair]) M.empty True
    forM_ (concatMap trees pair) $ assert "a mirror's annotation has its own file" <=< doesFileExist
    forM_ pair $ (assert "JSON has the full date" . T.isInfixOf (T.pack "\"date\":\"2014-03-29\"") . T.pack) <=< readFile . jsonFile

    let u = T.pack "/doc/control,test.pdf"
        md = metadataMap [(toPath u,(T.pack "Test",empty,empty,empty,[],[T.pack "cs"],empty))]
        check = writeWithControlChecks M.empty md M.empty
        audit expected = staleAnnotationControls md >>= assert "control audit" . (== expected)
        verify f expected = forM_ (trees u) $ \tree -> do
          html <- T.pack <$> readFile tree
          assert "both trees reflect actual destination" (T.isInfixOf (pathText (fragmentHref f)) html == expected)
    check
    audit []
    forM_ [Backlink,Similar,Bibliography] $ \kind -> do
      let f = fragmentFor kind (toKey u)
      createDirectoryIfMissing True (takeDirectory $ fragmentFile f)
      writeFile (fragmentFile f) "present"
      audit [toPath u]
      verify f False
      check
      verify f True
      audit []
      times <- mapM getModificationTime (trees u)
      check
      mapM getModificationTime (trees u) >>= assert "unchanged controls rewritten" . (== times)
      removeFile (jsonFile u) -- eg. an annotation from before there was JSON
      check
      forM_ (trees u) $ assert "a missing JSON version is written" <=< doesFileExist
      writeFile (file u) "<a class=\"aux-links\" href=\"wrong\">outdated</a>"
      audit [toPath u]
      check
      verify f True
      removeFile (fragmentFile f)
      audit [toPath u]
      check
      verify f False
    forM_ protected $ (assert "unknown owners untouched" . (== "stale")) <=< readFile
