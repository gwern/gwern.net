{-# LANGUAGE OverloadedStrings #-}
-- Sizes & counts which decide whether an annotation is worth writing:
-- archive sizes of anchored URLs, sizes of local essays & files, and the number of similar-links.
-- Also which links are marked as recently changed.
module SizeCountTest (main) where

import Control.Exception (evaluate, try, ErrorCall)
import Control.Monad (forM_, unless)
import Data.Bifunctor (bimap, first)
import qualified Data.Map.Strict as M (empty, fromList, insert, keys, lookup, map, toList, (!))
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as T (concat, isInfixOf, isPrefixOf, null, pack, replicate, unpack, Text)
import qualified Data.Text.IO as TIO (writeFile)
import Numeric.Natural (Natural)
import System.Directory (createDirectoryIfMissing, setCurrentDirectory)
import System.Environment (setEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO (hSetFileSize, withBinaryFile, IOMode(WriteMode))

import System.IO.Temp (withSystemTempDirectory)

import Text.Pandoc (nullAttr, Inline(Link, Space, Span, Str))
import Text.Pandoc.Shared (stringify)

import Boundary (unEscapeT)
import LinkArchive (calculateArchiveSizePercentiles, getTotalSizeArchive, getTotalSizeArchiveURL, ArchiveSize(Measured, MissingArchive, Unarchived))
import LinkArchive.Ref (archiveFile, knownArchiveRef)
import LinkBacklink (countSimilarLinks, fragmentFile, fragmentFiles, fragmentFor, fragmentHref, getBackLinkCheck, getBackLinkCount, getSimilarLinkCount,
                     FragmentKind(Backlink, Similar))
import LinkMetadata (addCanPrefetch, addRecentlyChanged, annotationSizeDB, annotationWorthWriting, authorLooksDated, authorLooksMangled, authorLooksScraped,
                     authorsSingleWord, filesizeSpan, generateFileTransclusionBlock, localSizeFile, titleHasTeX)
import LinkMetadataTypes (isPagePath, metadataMap, visibleAbstract, ArchiveMetadata, Metadata, MetadataItem)
import Metadata.Author (authorProfile)
import Metadata.LinkKey (keyText, toKey)
import Path (pathKey, pathText, toPath)
import PathLiteral ()
import Percentile (mkPercentile, percentileValue)
import RepoFile (repoFilePath, sitePathToFile)
import Utils (calculatePercentilesFromWholeNumbers, calculateSizeToPercentileMap, isHostOrArchive, isLocal, visibleText)

import Config.FileExtension (fileExtensions)
import Config.LinkMetadata (maxPrefetchBytes)
import Config.Misc (minFileSizeWarning)

check :: String -> Bool -> IO ()
check label ok = unless ok $ error ("FAIL: " ++ label)

equal :: (Eq a, Show a) => String -> a -> a -> IO ()
equal label expected actual = unless (expected == actual) $ error ("FAIL: " ++ label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

bytes :: FilePath -> Int -> IO ()
bytes path n = writeFile path (replicate n 'x')

item :: MetadataItem
item = ("", "", "", "", [], [], "")

main :: IO ()
main = withSystemTempDirectory "gwernnet-size-count" $ \root -> do
  -- The fragment readers change directory to $HOME/wiki.
  let wiki = root </> "wiki"
  setEnv "HOME" root
  createDirectoryIfMissing True wiki
  setCurrentDirectory wiki
  mapM_ (createDirectoryIfMissing True) ["doc/www/example.org/split/css", "doc/www/example.org/split/img/deep", "doc/ai", "doc/personal/2011-gwern-yourmorals.org", "doc/fiction/hardtruthsfromsoftcats.tumblr.com"]
  -- 1. archives: the fragment is part of the URL (the key), not of the file
  bytes "doc/www/example.org/book.pdf" 5000
  bytes "doc/www/example.org/empty.pdf" 0
  bytes "doc/www/example.org/split.html" 3
  bytes "doc/www/example.org/split/css/a.css" 2
  bytes "doc/www/example.org/split/img/deep/b.png" 3
  let archived = Right . Just . knownArchiveRef
      am :: ArchiveMetadata
      am = M.fromList $ map (first toKey) [ ("http://example.org/book.pdf",          archived "doc/www/example.org/book.pdf")
                      , ("http://example.org/book.pdf#page=133", archived "doc/www/example.org/book.pdf#page=133")
                      , ("http://example.org/book.pdf#page=7",   archived "doc/www/example.org/book.pdf#page=7")
                      , ("http://example.org/split",             archived "doc/www/example.org/split.html")
                      , ("http://example.org/split#section",     archived "doc/www/example.org/split.html#section")
                      , ("http://example.org/empty",             archived "doc/www/example.org/empty.pdf")
                      , ("http://example.org/failed",            Right Nothing)
                      , ("http://example.org/gone#x",            archived "doc/www/example.org/gone.html#x")
                      , ("http://example.org/pending",           Left 61000) ]
  equal "missing primary" Nothing =<< getTotalSizeArchive (archiveFile (knownArchiveRef "doc/www/example.org/gone.html"))
  equal "empty primary" (Just 0) =<< getTotalSizeArchive (archiveFile (knownArchiveRef "doc/www/example.org/empty.pdf#page=2"))
  sizes <- mapM (\u -> (,) (keyText u) <$> getTotalSizeArchiveURL am u) (M.keys am)
  equal "archive sizes by URL"
        [ ("http://example.org/book.pdf", Measured 5000), ("http://example.org/book.pdf#page=133", Measured 5000), ("http://example.org/book.pdf#page=7", Measured 5000)
        , ("http://example.org/empty", Measured 0), ("http://example.org/failed", Unarchived)
        , ("http://example.org/gone#x", MissingArchive), ("http://example.org/pending", Unarchived)
        , ("http://example.org/split", Measured 8), ("http://example.org/split#section", Measured 8) ] sizes
  db <- calculateArchiveSizePercentiles am
  let sizeOf u = M.lookup (toKey u) db
  equal "each anchored URL keeps its own entry; missing & unarchived URLs have none"
        ["http://example.org/book.pdf", "http://example.org/book.pdf#page=133", "http://example.org/book.pdf#page=7", "http://example.org/split", "http://example.org/split#section"] (map keyText (M.keys db))
  equal "anchors share the base file's size & percentile" (sizeOf "http://example.org/book.pdf") (sizeOf "http://example.org/book.pdf#page=133")
  equal "nested resources are counted through an anchor" (sizeOf "http://example.org/split") (sizeOf "http://example.org/split#section")
  check "percentiles are ordered by size" (fmap snd (sizeOf "http://example.org/split") < fmap snd (sizeOf "http://example.org/book.pdf"))

  equal "each anchor contributes to the histogram" (Just (8,25)) (fmap percentileValue <$> sizeOf "http://example.org/split")

  -- 2. local essays & files
  let sizeFile = maybe (error "names no file") (bimap repoFilePath repoFilePath) . localSizeFile
  equal "essay" (Left "gpt-3.md") (sizeFile "/gpt-3")
  equal "essay, anchor" (Left "gpt-3.md") (sizeFile "/gpt-3#prompts")
  equal "essay, dotted anchor" (Left "gpt-3.md") (sizeFile "/gpt-3#section-1.2")
  equal "essay under a dotted directory" (Left "doc/personal/2011-gwern-yourmorals.org/index.md") (sizeFile "/doc/personal/2011-gwern-yourmorals.org/index")
  equal "file" (Right "doc/ai/2020-foo.pdf") (sizeFile "/doc/ai/2020-foo.pdf")
  equal "file, page anchor" (Right "doc/ai/2020-foo.pdf") (sizeFile "/doc/ai/2020-foo.pdf#page=3")
  equal "file under a dotted directory, dotted anchor" (Right "doc/a.b/c.pdf") (sizeFile "/doc/a.b/c.pdf#x.y")
  equal "essay, query" (Left "gpt-3.md") (sizeFile "/gpt-3?x=1.5#a.b")
  equal "file, query" (Right "doc/a.pdf") (sizeFile "/doc/a.pdf?v=1#page=2")
  -- #26: an anchor or query is not part of the file name, so a dot in one is not an extension
  forM_ ["/gpt-3", "/gpt-3#prompts", "/gpt-3#section-1.5", "/gpt-3?x=1.5", "https://gwern.net/gpt-3#a.b", "/doc/ai/index"] $ \u ->
    check ("page: " <> T.unpack u) (isPagePath u)
  forM_ ["/doc/a.pdf", "/doc/a.pdf#page=3", "/static/build/sync", "https://gwern.net", "https://gwern.net.example.com/x", "https://example.com/x", "#top"] $ \u ->
    check ("not a page: " <> T.unpack u) (not (isPagePath u))
  equal "a dotted section anchor shares its essay's backlinks" (fragmentFiles Backlink "/gpt-3") (fragmentFiles Backlink "/gpt-3#section-1.5")
  check "an archive belongs to its exact host" (isHostOrArchive "example.com" "/doc/www/example.com/abc.html" && isHostOrArchive "example.com" "https://example.com/x"
                                                 && not (isHostOrArchive "example.com" "/doc/www/example.community/abc.html"))
  forM_ (fileExtensions :: [T.Text]) $ \e -> check ("whitelisted extension is a file: " <> T.unpack e) (not (isPagePath ("/doc/test" <> e <> "#a.b")))
  check "an unknown extension under /static/ is not judged" (not (isPagePath "/static/build/foo.unknown"))
  equal "the root names no file" Nothing (localSizeFile "/")
  forM_ [("isPagePath, unknown extension", evaluate (isPagePath "/doc/ai/2020-foo.pfd")), ("isPagePath, dotted essay name", evaluate (isPagePath "/gpt-3.5")),
         ("isPagePath", evaluate (isPagePath "//example.org/post")), ("isLocal", evaluate (isLocal "//example.org/post"))
        , ("sitePathToFile", evaluate (isJust (sitePathToFile "//example.org/a.png"))), ("sitePathToFile, URL", evaluate (isJust (sitePathToFile "https://example.org/a.png")))] $ \(name, action) -> do
    result <- try action
    check ("network-path reference or URL is fatal: " <> name) (either (\e -> seq (e :: ErrorCall) True) (const False) result)
  bytes "gpt-3.md" 700
  bytes "doc/personal/2011-gwern-yourmorals.org/index.md" 10598
  bytes "doc/fiction/hardtruthsfromsoftcats.tumblr.com/index.md" 30846
  bytes "doc/ai/2020-foo.pdf" 900
  bytes "doc/ai/empty.txt" 0
  let urls = [ "/gpt-3", "/gpt-3#section-1.2", "/doc/personal/2011-gwern-yourmorals.org/index", "/doc/fiction/hardtruthsfromsoftcats.tumblr.com/index"
             , "/doc/ai/2020-foo.pdf", "/doc/ai/2020-foo.pdf#page=3", "/doc/ai/empty.txt", "/doc/ai/missing.pdf", "/missing-essay", "https://example.com/a.pdf" ]
      md :: Metadata
      md = metadataMap (map (\u -> (u, item)) urls)
  local <- annotationSizeDB md M.empty
  equal "local sizes (zero-byte & missing files keep their zero entries; external URLs have none)"
        [ ("/doc/ai/2020-foo.pdf", 900), ("/doc/ai/2020-foo.pdf#page=3", 900), ("/doc/ai/empty.txt", 0), ("/doc/ai/missing.pdf", 0)
        , ("/doc/fiction/hardtruthsfromsoftcats.tumblr.com/index", 30846), ("/doc/personal/2011-gwern-yourmorals.org/index", 10598)
        , ("/gpt-3", 700), ("/gpt-3#section-1.2", 700), ("/missing-essay", 0) ]
        (map (bimap keyText fst) (M.toList local))
  -- essays & files are 2 separate populations for the percentiles: the biggest of each is at the top of its own
  equal "biggest essay & biggest file are both top of their own histogram"
        (fmap snd (M.lookup (toKey "/doc/fiction/hardtruthsfromsoftcats.tumblr.com/index") local)) (fmap snd (M.lookup (toKey "/doc/ai/2020-foo.pdf") local))

  bytes "empty.pdf" 0
  bytes "one.pdf" 1
  bytes "short.md" 3
  let documents = ["/missing.pdf", "/empty.pdf", "/one.pdf", "/missing", "/short", "/short#x.y"]
  small <- annotationSizeDB (metadataMap [(u,item) | u <- documents]) M.empty
  equal "independent local histograms include ties at zero"
        [(0,50),(0,50),(1,100),(0,0),(3,100),(3,100)] (map (fmap percentileValue . (small M.!) . pathKey) documents)

  -- A missing PDF still gets an annotation. Both prefetch and its caption inspect the file.
  let pdf u classes = Link ("id", classes, []) [Str "Paper"] (u, "Title")
      missing = pdf "/missing.pdf"
  equal "missing PDF disables automatic prefetch" (missing ["prefetch-not"]) =<< addCanPrefetch (missing [])
  equal "explicit prefetch wins" (missing ["prefetch"]) =<< addCanPrefetch (missing ["prefetch"])
  equal "empty PDF is present" (pdf "/empty.pdf" []) =<< addCanPrefetch (pdf "/empty.pdf" [])
  equal "small PDF is prefetchable" (pdf "/one.pdf" []) =<< addCanPrefetch (pdf "/one.pdf" [])
  let limit = toInteger maxPrefetchBytes
  forM_ [(limit-1, []), (limit, ["prefetch-not"]), (limit+1, ["prefetch-not"])] $ \(size,classes) -> do
    withBinaryFile "limit.pdf" WriteMode (`hSetFileSize` size)
    equal "PDF prefetch boundary" (pdf "/limit.pdf" classes) =<< addCanPrefetch (pdf "/limit.pdf" [])
  -- The threshold rises every year, so the sizes are relative to it. Exact halves round to the even MB, from below & from above.
  let threshold = toInteger minFileSizeWarning
      even' = if even threshold then threshold + 2 else threshold + 1
      mb n = T.pack (show n) <> "MB" -- OK: a number
  forM_ [(threshold*1000000 - 500001, ""), (threshold*1000000 - 499999, mb threshold), (even'*1000000 - 500000, mb even'), (even'*1000000 + 500000, mb even')] $ \(size,label) -> do
    let name = "warning-" ++ show size ++ ".pdf"
    withBinaryFile name WriteMode (`hSetFileSize` size)
    let caption = stringify (generateFileTransclusionBlock M.empty ("/" <> toPath (T.pack name)) Nothing) -- OK: a local filename
    check ("rounded MB warning " ++ show size) $
      if T.null label then not ("MB" `T.isInfixOf` caption) else label `T.isInfixOf` caption

  check "missing PDF caption omits the size" $
    "View PDF:" `T.isPrefixOf` stringify (generateFileTransclusionBlock M.empty "/missing.pdf" Nothing)

  let b = fromIntegral (maxBound :: Int) :: Natural
      huge = 2^(1024 :: Int)
      ranks xs = M.toList (M.map percentileValue (calculateSizeToPercentileMap xs))
  check "all whole percentiles round-trip" $
    all (\n -> (percentileValue <$> mkPercentile (toInteger n)) == Just n) [0..100]
  check "reject out-of-range percentiles before narrowing" $
    all (isNothing . mkPercentile) [-1, 101, 2 * toInteger b + 3, toInteger huge]
  equal "empty histogram" [] (ranks [])
  equal "singleton zero" [(0,100)] (ranks [0])
  equal "highest rank for ties" [(50,0),(100,67),(150,100)] (ranks [100,50,150,100])
  equal "all tied" [(0,100)] (ranks [0,0,0])
  equal "round half to even" [0,12,25,38,50,62,75,88,100] (map snd $ ranks [0..8])
  equal "exact half above an odd integer" (Just 58) (lookup 23 $ ranks [0..40])
  equal "exact half above an even integer" (Just 62) (lookup 25 $ ranks [0..40])
  equal "legacy helper skips nonpositive values and keeps ties in input order"
        [100,0,67,67] (calculatePercentilesFromWholeNumbers [4,0,1,2,-1,2])
  equal "unbounded sizes" [(b,0),(b+1,50),(huge,100)] (ranks [huge,b+1,b])
  Just top <- return $ mkPercentile 100
  let sdb = M.insert (toKey "/huge") (huge,top) small
      spanFor = filesizeSpan sdb
      eligible u = annotationWorthWriting item (not $ null $ spanFor u) 0 0
  equal "absent size" [] (spanFor "/unknown")
  equal "zero percentile renders as decimal digits"
    [Span ("", ["filesize"], [])
      [Span ("", ["filesize-bytes"], []) [Str "0"], Space,
       Span ("", ["filesize-percentage"], []) [Str "0"]]] (spanFor "/missing")
  equal "exact byte and percentile markup"
    [Span ("", ["filesize"], [])
      [Span ("", ["filesize-bytes"], []) [Str (T.pack (show (toInteger huge)))], Space,
       Span ("", ["filesize-percentage"], []) [Str "100"]]] (spanFor "/huge")
  check "a zero measurement still enables publication" (eligible "/empty.pdf" && not (eligible "/unknown"))

  -- 3. similar-links
  let a classes = "<li><p><a href=\"/x\" class=\"" <> classes <> "\" data-link-icon=\"pdf\">x</a></p></li>"
      heading = "<p><a href=\"/design#similar-links\" class=\"icon-special\" data-link-icon=\"≈\">Similar Links</a>:</p>"
      search = a "backlink-not id-not link-live-not archive-not"
      fragment n = heading <> T.concat (replicate n (a "link-live link-annotated id-not backlink-not")) <> search <> search
  equal "exact serialization" 1 (countSimilarLinks (a "link-annotated id-not backlink-not"))
  equal "extra class" 1 (countSimilarLinks (a "link-live link-annotated id-not backlink-not"))
  equal "reordered classes" 1 (countSimilarLinks (a "backlink-not  extra id-not\tlink-annotated"))
  equal "single quotes & uppercase" 1 (countSimilarLinks "<A HREF='/x' CLASS='link-annotated id-not backlink-not'>x</A>")
  equal "search link" 0 (countSimilarLinks search)
  equal "heading" 0 (countSimilarLinks heading)
  equal "class token, not substring" 0 (countSimilarLinks (a "link-annotated-not id-not backlink-not"))
  equal "text which mentions the classes" 0 (countSimilarLinks "<p>class=\"link-annotated id-not backlink-not\"</p>")
  equal "6 recommendations" 6 (countSimilarLinks (fragment 6))
  equal "7 recommendations" 7 (countSimilarLinks (fragment 7))
  equal "empty" 0 (countSimilarLinks "")

  let target = toKey "/count-test"
      getBackLink = fragmentFor Backlink
      getSimilarLink = fragmentFor Similar
      writeFragment locate contents = do
        let file = wiki </> fragmentFile (locate target)
        createDirectoryIfMissing True (takeDirectory file)
        TIO.writeFile file contents
      publish = annotationWorthWriting item False
      beyondInt = fromIntegral (maxBound :: Int) + 1 :: Natural
  forM_ [("",""),("<!-- a -->",""),("<p>a</p>\n<!-- b -->\n","<p>a</p>"),("<!-- a --><p>b</p><!-- c -->","<p>b</p>"),("a <!-- b","a"),("<!-->a-->","")] $ \(before,after) ->
    equal ("visible part of " <> show before) after (visibleAbstract before)
  let commented abstract = annotationWorthWriting ("Title","Author","2020","",[],[],abstract) False 0 0
  equal "a comment is not an abstract" [False,True] (map commented ["<!-- TODO -->","<p>Text.</p><!-- TODO -->"])
  equal "visible length ignores markup, but not captions" "Text & caption." (visibleText "<p>Text &amp; <figure><img src=\"/a.png\" alt=\"A long description.\"><figcaption>caption.</figcaption></figure></p><!-- b -->")
  equal "missing backlink file" 0 =<< getBackLinkCount target
  equal "missing recommendation file" 0 =<< getSimilarLinkCount target
  writeFragment getBackLink "<a class='backlink-not'>[backlink context]</a><a class='backlink-not'>other</a>"
  writeFragment getSimilarLink (fragment 6)
  forM_ ["/a#section","/doc/café.pdf#page=7","/a,b?x=1&y=2","/a%20b"] $ \u ->
    forM_ [getBackLink,getSimilarLink] $ \locate -> do
      let (path,href) = (fragmentFile (locate (toKey u)), fragmentHref (locate (toKey u)))
      equal "href decodes to the disk filename" (T.pack ('/':path)) (unEscapeT (pathText href)) -- OK: a file name
  equal "essay anchors share a backlink" (getBackLink (toKey "/a")) (getBackLink (toKey "/a#section"))
  forM_ [239..249] $ \n -> do
    let u = "/" <> T.replicate n "x" <> "é"
        (file,href) = (fragmentFile (getBackLink (toKey u)), fragmentHref (getBackLink (toKey u)))
    equal "truncation also applies to href" (T.pack ('/':file)) (unEscapeT (pathText href)) -- OK: a file name
  let long = "/" <> T.replicate 260 "x"
  case fragmentFiles Backlink long of
    [current,old] -> do
      TIO.writeFile (wiki </> old) "[backlink context]"
      legacy <- getBackLinkCheck (toKey long)
      equal "old name remains readable" (Just old) (fragmentFile <$> legacy)
      equal "legacy href points to legacy file" (Just (T.pack ('/':old))) (unEscapeT . pathText . fragmentHref <$> legacy) -- OK: a file name
      TIO.writeFile (wiki </> current) ""
      equal "prefer current spelling" 0 =<< getBackLinkCount (toKey long)
    _ -> fail "lost historical backlink spelling"
  bl <- getBackLinkCount target
  sl <- getSimilarLinkCount target
  equal "markers and recommendation anchors only" (1,6) (bl,sl)
  check "neither threshold is inclusive" (not (publish bl sl))
  writeFragment getBackLink "[backlink context] [backlink context]"
  writeFragment getSimilarLink (fragment 7)
  bl' <- getBackLinkCount target
  sl' <- getSimilarLinkCount target
  equal "counts above thresholds" (2,7) (bl',sl')
  check "either count can justify a fragment" (publish bl' 0 && publish 0 sl')
  check "large counts do not wrap" (publish beyondInt 0 && publish 0 beyondInt)

  -- 4. recently-changed links: Wikipedia articles & indexes are excluded by their URL, whatever the title says
  let changed title url = case addRecentlyChanged (title, "", "", "9999-01-01", [], [], "") (Link nullAttr [Str "x"] (url, "")) of
                            Link (_, classes, _) _ _ -> "link-modified-recently" `elem` classes
                            _                        -> False
  equal "ordinary recent link" True (changed "Tree" "https://example.org/tree")
  equal "recent Wikipedia link, with an ordinary title" False (changed "Tree" "https://en.wikipedia.org/wiki/Tree")
  equal "ordinary recent link whose title mentions a Wikipedia URL" True (changed "On en.wikipedia.org/wiki/Tree" "https://example.org/on-tree")
  equal "recent index" False (changed "Tree" "/doc/tree/index")
  equal "no modification date" False (case addRecentlyChanged ("Tree", "", "", "", [], [], "") (Link nullAttr [Str "x"] ("https://example.org/tree", "")) of
                                        Link (_, classes, _) _ _ -> "link-modified-recently" `elem` classes
                                        _                        -> False)

  -- 5. the author check: a '&' protected by a ZERO WIDTH SPACE is deliberate, an unprotected one is not
  equal "TeX math in a title" True (titleHasTeX "expressions like $\\frac{\\Xi}{\\overline{\\Xi}}$.")
  equal "two dollar amounts in a title" False (titleHasTeX "A $700 GPU and a $1,000 CPU")
  equal "a TeX command outside math in a title" False (titleHasTeX "The \\marginnote command costs $5")
  equal "an unclosed dollar sign in a title" False (titleHasTeX "$5 for \\Xi")
  equal "protected ampersand in an author" False (authorLooksMangled "Revive &\8203 Restore")
  equal "protected ampersand, among other authors" False (authorLooksMangled "Jane Doe, Present &\8203 Correct")
  equal "unprotected ampersand in an author" True (authorLooksMangled "Smith & Jones")
  equal "1 protected & 1 unprotected ampersand" True (authorLooksMangled "Revive &\8203 Restore & Co")
  equal "other separators are still flagged next to a protected ampersand" True (authorLooksMangled "Revive &\8203 Restore; Jane Doe")
  equal "trailing punctuation" True (authorLooksMangled "Jane Doe,")
  equal "apostrophe in a transliterated surname" False (authorLooksMangled "S. Yu. Shtrygol’")
  equal "transliterated surname last in a byline" False (authorLooksMangled "O. V. Tovchiga, S. Yu. Shtrygol’")
  equal "stray apostrophe after a name" True (authorLooksMangled "Jane Doe’")
  equal "punctuation exception only covers the final author" True (authorLooksMangled "Smith & Jones, S. Yu. Shtrygol’")
  equal "trailing period of an initial" False (authorLooksMangled "Jane D.")
  equal "ordinary author list" False (authorLooksMangled "Jane Doe, John Smith")
  equal "empty author" False (authorLooksMangled "")
  equal "handle ending in an underscore" False (authorLooksMangled "CaptainTechno_")
  equal "handle wrapped in underscores" False (authorLooksMangled "_jackdk_")
  equal "role in parentheses" True (authorLooksMangled "Bochan_bird (translator)")
  equal "unopened closing parenthesis" True (authorLooksMangled "Jane Doe)")
  equal "trailing semicolon" True (authorLooksMangled "Jane Doe;")
  equal "a section title as author" True (authorLooksMangled "Berner,: §4.2: Validating Surgery with Rerun")
  equal "a journal issue as author" True (authorLooksMangled "July Vol. 65 No. 7")
  -- 6. dates & PDF software as authors
  let dated    = ["Mar 15, 2017", "Written on Sat, 24 Jul 2021", "2017-03-15", "2017", "Jane Doe, 2017", "June 30th", "Sept. 2020", "15 March"]
      undated  = ["", "April Smith", "Theresa May", "May", "jwh1975", "17th-angel", "1317", "Gwern, GPT-5.4 Pro, Claude-4.6-opus", "JPL 99", "Regional Court of Munich, 3rd Civil Chamber"]
  mapM_ (\aut -> equal ("date as author: " <> show aut) True  (authorLooksDated aut)) dated
  mapM_ (\aut -> equal ("not a date: "     <> show aut) False (authorLooksDated aut)) undated
  let software = ["Xerox WorkCentre 5645", "DVIPSONE 2.2.0 http://www.YandY. com", "Pscript.dll Version 5.0", "Word", "PSIcapture 7.5.0.25"]
  mapM_ (\aut -> equal ("software as PDF author: " <> show aut) True (authorLooksScraped False "/doc/a.pdf#page=2" aut)) software
  equal "software name, but not a PDF" False (authorLooksScraped True "https://blogs.microsoft.com/blog/" "Microsoft")
  equal "a company may write a PDF" False (authorLooksScraped True "/doc/a.pdf" "American Governance Foundation Inc")
  equal "single-word authors" ["Zzkonopka", "zzmeyer"] (authorsSingleWord "/doc/a.pdf" "Zzkonopka, Jane Doe, zzmeyer")
  equal "blacklisted or linked single-word authors" [] (authorsSingleWord "/doc/a.pdf" "Anonymous, Gwern, FDA")
  equal "handles have profiles" [] (concatMap (`authorsSingleWord` "zzmeyer") ["https://www.reddit.com/r/a/", "https://news.ycombinator.com/item?id=1"])
  equal "forums of pseudonyms" ([], ["Zza"]) (authorsSingleWord "https://web.archive.org/web/20110716033741/http://eva.onegeek.org/pipermail/oldeva/1998-April/012885.html" "Zza", authorsSingleWord "https://example.com/forum" "Zza")
  mapM_ (\(url, sole, aut, profile) -> equal ("author profile: " <> show (url, aut)) profile (authorProfile url sole aut))
    [ ("https://huggingface.co/Zza/model", True, "Zza", Just "https://huggingface.co/Zza"), ("https://huggingface.co/blog/b", True, "Zza", Nothing)
    , ("https://soundcloud.com/zza/sets/b", True, "zza", Just "https://soundcloud.com/zza")
    , ("https://www.reddit.com/r/a/comments/1/b/", True, "Zz_a-1", Just "https://www.reddit.com/user/Zz_a-1")
    , ("https://news.ycombinator.com/item?id=1", False, "zza", Just "https://news.ycombinator.com/user?id=zza")
    , ("https://web.archive.org/web/20260610155422/https://zza.ai/blog/1", True, "Zza", Just "https://web.archive.org/web/20260610155422/https://zza.ai/")
    , ("https://web.archive.org/web/20260610155422/https://github.com/zza/b", True, "Z", Just "https://github.com/zza")
    , ("https://web.archive.org/web/20010304203436/zz-a.com/b/c.html", True, "Zz-A.com", Just "https://web.archive.org/web/20010304203436/https://zz-a.com/")
    , ("https://web.archive.org/", True, "Zza", Nothing)
    , ("https://www.lesswrong.com/posts/x/y", True, "Zz_A", Just "https://www.lesswrong.com/users/zz_a")
    , ("https://www.lesswrong.com/posts/x/y", False, "p.b.", Just "https://www.lesswrong.com/users/p-b-1")
    , ("https://news.ycombinator.com/item?id=1", True, "josh", Just "https://news.ycombinator.com/user?id=josh") -- another 'josh'
    , ("https://x.com/zz_official/status/1", True, "Zz", Just "https://x.com/zz_official")
    , ("https://github.com/zza/repo", True, "艾", Just "https://github.com/zza")
    , ("https://github.com/zza/repo/issues/1", True, "zzb", Just "https://github.com/zzb") -- not the repository's owner
    , ("https://github.com/zza/repo", False, "zzb", Just "https://github.com/zzb")
    , ("https://zza.tumblr.com/post/1", True, "Zz", Just "https://zza.tumblr.com/")
    , ("https://www.reddit.com/r/a/", True, "Anonymous", Nothing)
    , ("https://www.reddit.com/r/a/", True, "Jane Doe", Nothing)
    , ("https://example.com/zza", True, "zza", Nothing), ("https://example.com/a", True, "Com", Nothing)
    , ("https://blog.zzexample.com/a", True, "ZZExample", Just "https://blog.zzexample.com/"), ("https://zz.example/a", False, "zz.example", Just "https://zz.example/")
    , ("/doc/a.pdf", True, "zza", Nothing), ("", True, "zza", Nothing) ]
  equal "ordinary PDF authors" False (authorLooksScraped True "/doc/a.pdf" "Jane Doe, John Smith")
  equal "blacklisted account name left in the cache" True (authorLooksScraped True "/doc/a.pdf" "pilc2501")
  equal "the blacklist is not applied to curated entries" False (authorLooksScraped False "/doc/a.pdf" "Lukas Wallrich, Sayeh Yousefi")
  equal "a blacklisted account name inside a real name" False (authorLooksScraped True "/doc/a.pdf" "Lukas Wallrich, Sayeh Yousefi")
