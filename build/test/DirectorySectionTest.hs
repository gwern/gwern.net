{-# LANGUAGE OverloadedStrings #-}
-- | Tag-directory section IDs & entry deduplication, through the real producers in the library module `GenerateDirectory`
-- (`generateSections'`, `generateReferenceToPreviousSection`, `listTagged`). Quiet on success.
-- Run by `run-tests.sh` as `directory-section-tests`, or interpreted via test_directory_sections.py.
module DirectorySectionTest (main) where
import Control.Exception (bracket_)
import Control.Monad (forM_, unless)
import Data.List (sort)
import qualified Data.Map.Strict as M (empty, fromList, insert, keys, singleton, union)
import Data.Maybe (isJust)
import qualified Data.Text as T (count, isInfixOf, isPrefixOf, toLower, unpack, unwords, words, Text)
import Numeric.Natural (Natural)
import System.Directory (createDirectoryIfMissing, doesFileExist, withCurrentDirectory)
import System.Environment (getEnv, setEnv)
import System.FilePath (takeDirectory, (</>))
import System.Posix.Files (setFileMode)

import System.IO.Temp (withSystemTempDirectory)

import Text.HTML.TagSoup (parseTags, Tag(TagClose, TagOpen))

import Text.Pandoc (compileTemplate, def, lookupMeta, nullMeta, pandocExtensions, readMarkdown, runPure, writeHtml5String, writeMarkdown,
                    Block(CodeBlock, Header, Para), Format(Format), Inline(Code, Image, Link, RawInline, Str), Pandoc(Pandoc), ReaderOptions(readerExtensions),
                    WriterOptions(writerExtensions, writerSectionDivs, writerTableOfContents, writerTemplate))
import Text.Pandoc.Walk (query)

import qualified GenerateDirectory as Directory (directoryArgument, directoryMarkdown, directoryPlan, enoughForAutoTags, filterDbNewest,
                                                 generateReferenceToPreviousSection, generateSections, generateSections', generateYAMLHeader, listTagged,
                                                 DirectoryCounts(DirectoryCounts),
                                                 DirectoryHeader(directoryCounts, directoryName, directoryTag, directoryThumbnail, nextPage, DirectoryHeader),
                                                 DirectoryJob(DirectoryJob), DirectoryThumbnail(DirectoryThumbnail), NewestLimits(NewestLimits))
import GenerateDirectory.Section (allocateSectionIDs, sectionIDFor, uniqueDirectoryEntries)
import qualified GenerateSimilar as Similar (clusterName, nameClustersWith, processTitles, readListName)
import LinkAttributes (canonicalDirectoryLink, linkAttributeWarnings)
import LinkID (generateID)
import LinkMetadata (directoryMatch, lookupFallback, DirectoryMatch(AmbiguousFragments, ExactItem, MissingItem, UniqueFragment))
import LinkMetadataTypes (metadataMap, MetadataItem)
import Metadata.LinkKey (keyText, toKey)
import Path (pathKey, pathText, Path)
import PathLiteral ()
import Utils (frequency, markdownExtensions, safeHtmlWriterOptions)

assert :: String -> Bool -> IO ()
assert label condition = unless condition $ error ("DirectorySectionFixture: " ++ label)
item :: T.Text -> T.Text -> T.Text -> [(T.Text,T.Text)] -> [T.Text] -> MetadataItem
item title author date kvs tags = (title,author,date,date,kvs,tags,"") :: MetadataItem
law, wiki :: Path
law = "/doc/law/2026-11-28-gpt62astra-nyc-isreversegraffitiinsubwayslegal.md.txt"
wiki = "/doc/wikipedia/2026-11-29-gpt62astra-benlerner-thehofmannwobble-lakoffrockridgefondationreport.md.txt"
lawItem, wikiItem :: MetadataItem
lawItem = item "Can Cleaning Subway Walls Be Vandalism? Yes"
  "GPT-6.2 Astra, Claude-5.2-fable, Gemini-4 Neon, GPT-6.2 Sol, Claude-5.5-opus, Gwern" "2026-11-28" [] []
wikiItem = item "Ben Lerner, George Lakoff, and Wikipedia Framing"
  "GPT-6.2 Astra, GPT-6.2 Sol, Claude-5.2-Fable, Claude-5.5-opus, Gemini-4 Neon, Gwern" "2026-11-29" [] []
headers :: Block -> [T.Text]
headers (Header _ (ident,_,_) _) = [ident]
headers _ = []
targets :: Inline -> [T.Text]
targets (Link _ _ (url,_)) = [url]
targets _ = []

-- Exercise the final directory writer, read its Markdown back, and compare
-- HTML attributes as the browser sees them, including ID, href and title.
linkOrder :: IO ()
linkOrder = do
  let link cs kv = Link ("stable",cs,kv) [Str "example"] ("/dest","title")
      input = link ["link-annotated","id-not","include-annotation"]
                   [("link-icon","example"),("link-icon-type","text"),("link-icon-color","red")]
      expected = link ["id-not","include-annotation","link-annotated"]
                      [("link-icon","example"),("link-icon-color","red"),("link-icon-type","text")]
      doc = Pandoc nullMeta [Para [input], CodeBlock ("",["python","bash"],[]) "print(1)"]
      readBack t = runPure $ readMarkdown def{readerExtensions = markdownExtensions} t
      render d = case runPure (writeHtml5String safeHtmlWriterOptions d) of
        Left err -> error (show err)
        Right html -> map normalize (parseTags html)
      normalize (TagOpen "a" attrs) = TagOpen "a" $ sort
        [(k,if k=="class" then T.unwords (sort $ T.words v) else v) | (k,v) <- attrs]
      normalize other = other
      untouched = [link ["icon-z","icon-a"] [], link ["link-tag","id-not","id-not"] [],
                   link ["link-tag","id-not"] [("rel","a"),("rel","b")],
                   link [] [("k","a"),("data-k","b")],
                   Image ("",["link-tag","id-not"],[]) [] ("/img",""),
                   Code ("",["python","bash"],[]) "x"]
  assert "preserve ambiguous or non-link attributes" $ map canonicalDirectoryLink untouched == untouched
  assert "report duplicates" $ all (not . null . linkAttributeWarnings) (take 2 (drop 1 untouched))
  forM_ [[("data-k","a"),("k","b")], [("k","a"),("data-k","a")],
         [("data-K","a"),("k","b")]] $ \pairs -> do
    let example = link [] pairs
        anchors = [attrs | TagOpen "a" attrs <- render (Pandoc nullMeta [Para [example]])]
    assert "writer emits duplicate data-k" (any ((== 2) . length . filter ((== "data-k") . T.toLower . fst)) anchors)
    assert "lint emitted collisions without rewriting"
      (linkAttributeWarnings example == ["duplicate HTML attribute data-k on /dest"] &&
       canonicalDirectoryLink example == example)
  assert "HTML rel differs from data-rel" (null (linkAttributeWarnings (link [] [("data-rel","a"),("rel","b")])))
  assert "sort only link class names and attribute keys" (canonicalDirectoryLink input == expected)
  case Directory.directoryMarkdown doc of
    Left err -> fail (show err)
    Right md -> case readBack md of
      Left err -> fail (show err)
      Right parsed -> do
        assert "directory writer ordered link" (query (\x -> [x | x == expected]) parsed == [expected])
        assert "stable second pass" (either (const False) (== md) (Directory.directoryMarkdown parsed))
        assert "same HTML and code highlighting" (render parsed == render doc)

clusterNames :: IO ()
clusterNames = withSystemTempDirectory "cluster-names" $ \dir -> withCurrentDirectory dir $ do
  createDirectoryIfMissing True "metadata"
  let groups = [[(p,(pathText p,"","","",[],[],""))] | p <- ["/a","/b","/c","/d"]]
      noCall _ _ = fail "unexpected naming call"
      guess _ titles = pure $ case titles of
        ["/a"] -> Similar.clusterName "Two words"
        ["/b"] -> Similar.clusterName "Two words"
        _ -> Nothing
      cache = "metadata/listname.hs"
  hidden <- Similar.nameClustersWith noCall M.empty (take 2 groups)
  assert "skip naming invisible groups" (null hidden)
  doesFileExist cache >>= assert "unneeded cache" . not
  first <- Similar.nameClustersWith guess M.empty groups
  assert "merge equal names but keep failures separate"
    (first == [("",groups !! 3),("",groups !! 2),("Two words",concat (take 2 groups))])
  db <- Similar.readListName
  assert "only successful names persisted" (db == M.fromList [(["/a"],"Two words"),(["/b"],"Two words")])
  -- a new name is 1 appended row; the old format is converted, keeping its names, by the first addition
  before <- readFile cache
  _ <- length before `seq` Similar.nameClustersWith (\_ ts -> pure $ if ts == ["/c"] then Similar.clusterName "New" else Nothing) db groups
  after <- readFile cache
  assert "append names" (length after > length before && take (length before) after == before)
  writeFile cache "[ ( [ \"/a\" ] , \"Two words\" )\n, ( [ \"/b\" ] , \"Two words\" )\n]"
  Similar.readListName >>= assert "read the old format" . (== db)
  _ <- Similar.nameClustersWith (\_ ts -> pure $ if ts == ["/d"] then Similar.clusterName "Newer" else Nothing) db groups
  converted <- readFile cache
  assert "convert the old format" (take 11 converted == "ListNameV2\n" && length (lines converted) == 4)
  Similar.readListName >>= assert "no name lost in conversion" . (== M.insert ["/d"] "Newer" db)
  again <- Similar.nameClustersWith (\_ ts -> if ts == ["/a"] || ts == ["/b"] then fail "renamed" else pure Nothing) db groups
  assert "stable cached names" (first == again)
  result <- Similar.nameClustersWith noCall (M.insert ["/c"] "Other" db) (take 3 groups)
  assert "post-merge threshold" (not (Directory.enoughForAutoTags result))
  path <- getEnv "PATH"
  bracket_ (setEnv "PATH" dir) (setEnv "PATH" path) $
    forM_ ["exit 1","printf '  \\n'","printf 'A\\nB\\n'","echo .","echo '</final>'","echo " ++ replicate 60 'a'] $ \cmd -> do
      writeFile "python3" ("#!/bin/sh\n" ++ cmd ++ "\n")
      setFileMode "python3" 0o700
      Similar.processTitles "ai" [] ["Example"] >>= assert "bad tagger result" . (== Nothing)
  bracket_ (setEnv "PATH" dir) (setEnv "PATH" path) $
    forM_ [("ai-safety</final>","ai-safety"), ("vision research","vision-research"), ("debt-relief-**","debt-relief"), ("tDCS-effect","tDCS-effect")] $ \(raw,name) -> do
      writeFile "python3" ("#!/bin/sh\necho '" ++ raw ++ "'\n")
      setFileMode "python3" 0o700
      Similar.processTitles "ai" [] ["Example"] >>= assert ("cluster name not cleaned: " ++ raw) . (== Similar.clusterName name)

-- The real transclusion producer records sizes for local documents, so run in a scratch directory which has them.
main :: IO ()
main = withSystemTempDirectory "directory-sections" $ \directory -> do
  linkOrder
  clusterNames
  let aliases = ["doc/b/", "./doc/a/", "doc/a/index", "doc/b/index.md", "doc/./b/", "doc/b//"]
      firstJob = Directory.DirectoryJob Nothing "doc/a/" (Just "doc/b/")
      lastJob = Directory.DirectoryJob (Just "doc/a/") "doc/b/" Nothing
  unless (Directory.directoryPlan aliases == (False,[firstJob,lastJob])) $
    fail "aliases scheduled duplicate writers or changed navigation"
  unless (Directory.directoryPlan ["doc/newest/index.md","blog/"] == (True,[]) &&
          Directory.directoryPlan ["--fast"] == (True,[]) &&
          Directory.directoryPlan ["doc/newest-paper"] == (False,[Directory.DirectoryJob Nothing "doc/newest-paper/" Nothing])) $
    fail "special directory dispatch"
  let entry author abstract = ("Title",author,"2020","2020",[],[],abstract)
      newest = metadataMap [("/self",entry "Gwern" "text"), ("/other",entry "Anon" "text"), ("/link",entry "Anon" "")]
      chosen a b c = map keyText $ M.keys $ Directory.filterDbNewest (Directory.NewestLimits a b c) newest
      huge = fromIntegral (maxBound :: Int) + 1
  unless (null (chosen 0 0 0) && chosen 1 0 0 == ["/self"] && chosen 0 1 0 == ["/other"] &&
          chosen 0 0 huge == ["/link"]) $ error "newest quotas are independent"
  let subPages = metadataMap [("/style-guide",entry "Gwern" "text"), ("/style-guide-code",entry "Gwern" "text"), ("/lorem-code",entry "Gwern" "text")]
  unless (map keyText (M.keys $ Directory.filterDbNewest (Directory.NewestLimits 9 9 0) subPages) == ["/style-guide"]) $
    error "transcluded sub-pages are not new essays"
  unless (frequency "abb" == ([(1,'a'),(2,'b')] :: [(Natural,Char)])) $ error "frequency counts"
  let fixture = Directory.DirectoryHeader "doc/ai/" "/doc/index" "ai" Nothing Nothing "2020" "2020-01-01"
                  (Directory.DirectoryCounts 0 0 0) Nothing
      header a b c = Directory.generateYAMLHeader fixture { Directory.directoryCounts = Directory.DirectoryCounts a b c }
  forM_ [(a,b,c) | a <- [0,1], b <- [0,1], c <- [0,2]] $ \(a,b,c) -> do
    let raw = header a b c
    assert "nonzero counts only" (T.count "class='icon-not'" raw == length (filter (/=0) [a,b,c]))
    assert "no dangling delimiter" (not $ any (`T.isInfixOf` raw) ["first:  &", "first: &", "first: ,", "first:  ("])
    assert "valid generated YAML" $ case runPure $ readMarkdown def{readerExtensions=pandocExtensions} raw of
      Right (Pandoc meta []) -> isJust (lookupMeta "title" meta)
      _ -> False
  forM_ [("fiction/","fiction"), ("newsletter/","newsletter"), ("haskell/","haskell"),
         ("doc/",""), ("doc/ai/nn/","ai/nn")] $ \(dir,tag) -> do
    let raw = Directory.generateYAMLHeader fixture { Directory.directoryName = dir, Directory.directoryTag = tag,
                  Directory.directoryCounts = Directory.DirectoryCounts 1 2 3 }
    assert "all counts link to the generated index itself" $
      all (\anchor -> ("href='/" <> dir <> "index#" <> anchor <> "'") `T.isInfixOf` raw)
          ["see-alsos","links","miscellaneous"]
  let special = Directory.generateYAMLHeader fixture
        { Directory.directoryThumbnail = Just (Directory.DirectoryThumbnail "/foo: bar.png" "B's \\ path\nand \"text\"") -- O(n) OK: a string
        , Directory.nextPage = Just "/a #b" }
  assert "YAML escaping for paths and multiline caption" $
    all (`T.isInfixOf` special) ["thumbnail: \"/foo: bar.png\"","next: \"/a #b\"","B's \\\\ path\\nand \\\"text\\\""]
  assert "links only" ("first: 2 <a" `T.isInfixOf` header 0 0 2)
  unless (all (\piece -> piece `T.isInfixOf` header 0 1 2) ["1 <a","2 <a","annotation</a>","links</a>"]) $
    error "directory counts and plurals"
  -- a directory may be named with or without its trailing slash, './' or index page; only a final index component is removed
  forM_ [ ("doc/ai", "doc/ai/"), ("doc/ai/", "doc/ai/"), ("./doc/ai/", "doc/ai/"), ("doc/ai/index", "doc/ai/"), ("./doc/ai/index", "doc/ai/")
        , ("doc/ai/index.md", "doc/ai/"), ("doc/ai//nn", "doc/ai/nn/"), ("doc/ai/nn//", "doc/ai/nn/"), ("doc", "doc/"), ("doc/index", "doc/"), ("doc/index.md", "doc/")
        , ("doc/index.md/notes", "doc/index.md/notes/"), ("doc/index/notes/", "doc/index/notes/"), ("doc/reindex", "doc/reindex/"), ("doc/ai/myindex.md", "doc/ai/myindex.md/")
        , ("doc/newest", "doc/newest/"), ("blog/", "blog/"), ("doc/ai/index/index", "doc/ai/index/") ] $ \(argument, expected) ->
    assert ("directory argument " ++ show argument ++ " → " ++ show (Directory.directoryArgument argument) ++ ", expected " ++ show expected)
           (Directory.directoryArgument argument == expected)
  forM_ [law, wiki] $ \document -> do
    let file = directory </> drop 1 (T.unpack (pathText document))
    createDirectoryIfMissing True (takeDirectory file)
    writeFile file "Fixture document.\n"
  withCurrentDirectory directory test

test :: IO ()
test = do
  let later = "https://example.com/later"
      existing = item "Existing suffixed ID" "Later Author" "2026" [("id","gpt-62-et-al-2026-2")] []
      items = [(law,lawItem),(wiki,wikiItem),(later,existing)]
      metadata = metadataMap items
      sections = allocateSectionIDs metadata items
      expected = ["gpt-62-et-al-2026-section", "gpt-62-et-al-2026-3-section", "gpt-62-et-al-2026-2-section"]
      archives = M.fromList [(pathKey url, Right Nothing) | (url, _) <- items]
      blocks = Directory.generateSections' sections archives 2 items
      references = Directory.generateReferenceToPreviousSection sections ("Fixture", reverse items)
  forM_ [2,3,4] $ \n -> do
    let clusters = replicate n ("Topic", items)
        rendered = Directory.generateSections sections archives [] clusters []
    assert "minimum titled links" (Directory.enoughForAutoTags (replicate n (law,lawItem)) == (n >= 3))
    assert "minimum clusters" (not (null rendered) == (n >= 3))
  assert "actual Astra entries reproduce the global-ID collision"
    (generateID metadata law (second lawItem) (third lawItem) == "gpt-62-et-al-2026" &&
     generateID metadata wiki (second wikiItem) (third wikiItem) == "gpt-62-et-al-2026")
  assert "first ID survives and a later natural suffix is reserved" (map (sectionIDFor sections . fst) items == expected)
  assert "actual header producer uses assigned section IDs" (concatMap headers blocks == expected)
  assert "Sort By Magic references follow their own entry, even in another order"
    (filter (T.isPrefixOf "#") (query targets references) == map ("#" <>) (reverse expected))
  -- a tweet's section is titled `USER @ DATE` (the date as written: it once came out wrapped in Haskell string-literal quotes)
  let tweet date = ("https://x.com/exampleuser/status/123", item "A tweet" "exampleuser" date [] [])
      tweetTitles date = [ title | Header _ _ [RawInline (Format "html") title] <- Directory.generateSections' sections (M.fromList [(toKey (fst (tweet date)), Right Nothing)]) 2 [tweet date] ]
  assert "tweet section titles" (map tweetTitles ["2026-12-13", "2026", ""] == [["exampleuser @ 2026-12-13"], ["exampleuser @ 2026"], ["exampleuser"]])
  let markdown = either (error . show) id $ runPure $ writeMarkdown def{writerExtensions=pandocExtensions} (Pandoc nullMeta blocks)
      reparsed = either (error . show) id $ runPure $ readMarkdown def{readerExtensions=pandocExtensions} markdown
  assert "generated Markdown retains all section assignments" (query headers reparsed == expected)
  Right template <- compileTemplate "directory-fixture" "<nav id=\"TOC\">$toc$</nav>\n$body$"
  let html = either (error . show) id $ runPure $ writeHtml5String safeHtmlWriterOptions
        {writerTemplate=Just template, writerTableOfContents=True, writerSectionDivs=True} reparsed
      tags = parseTags html
      sectionIDs = [ident | TagOpen "section" attrs <- tags, Just ident <- [lookup "id" attrs]]
      toc = takeWhile (/= TagClose "nav") $ dropWhile (/= TagOpen "nav" [("id","TOC")]) tags
      tocTargets = [url | TagOpen "a" attrs <- toc, Just url <- [lookup "href" attrs]]
  assert "rendered section wrappers are unique and unchanged by Markdown roundtrip" (sectionIDs == expected)
  assert "rendered TOC targets each generated section exactly once"
    (sort tocTargets == sort (map ("#" <>) expected))
  let fixed = allocateSectionIDs (M.singleton (pathKey later) (item "Collision" "Author" "2026" [("id","link-bibliography")] []))
        [(later,item "Collision" "Author" "2026" [("id","link-bibliography")] [])]
  assert "fixed bibliography heading remains reserved" (sectionIDFor fixed later == "link-bibliography-2-section")
  -- The real Baker duplicate is an empty tagged base URL that resolves to the
  -- same full annotation as the separately tagged fragment URL.
  let base = "https://openai.com/research/emergent-tool-use"
      full = base <> "#surprisingbehaviors"
      tag = "reinforcement-learning/scaling"
      empty = ("","","","2020-06-07",[],[tag],"")
      baker = item "Emergent Tool Use from Multi-Agent Interaction § Surprising behavior"
        "Bowen Baker, Ingmar Kanitscheider, Todor Markov, Yi Wu, Glenn Powell, Bob McGrew, Igor Mordatch"
        "2019-09-17" [("id","baker-et-al-2019-1")] [tag]
      bakerMetadata = metadataMap [(base,empty),(full,baker)]
  let bare = "/paper.pdf"
      org = bare <> "#org"
      noisy = metadataMap [(bare,empty),(bare <> "-other",baker),(bare <> "?x",baker),
                          (bare <> "#empty",empty),("https://deepmind.google/about/",baker)]
      one = M.insert (pathKey org) baker noisy
      excerpts = M.insert (toKey (pathText bare <> "#org&page=4")) lawItem $ M.insert (toKey (pathText bare <> "#page=2")) lawItem noisy
      paged = M.union excerpts one
      many = M.insert (toKey (pathText bare <> "#org2")) lawItem one
  assert "no prefix or hostname guesses" $
    directoryMatch noisy bare == MissingItem && lookupFallback noisy bare == (bare,empty)
    && directoryMatch noisy "https://deepmind.google/" == MissingItem
  assert "only a single annotated fragment qualifies" $
    directoryMatch one bare == UniqueFragment org baker && lookupFallback one bare == (org,baker)
    && directoryMatch one (bare <> "#o") == MissingItem
  assert "a whole-file fragment outranks page excerpts, which are ambiguous alone" $
    directoryMatch paged bare == UniqueFragment org baker && lookupFallback paged bare == (org,baker)
    && directoryMatch excerpts bare == AmbiguousFragments
    && directoryMatch (M.insert (toKey (pathText bare <> "#org2")) lawItem paged) bare == AmbiguousFragments
  assert "preserve ambiguous original and exact matches" $
    directoryMatch many bare == AmbiguousFragments && lookupFallback many bare == (bare,empty)
    && directoryMatch (M.insert (pathKey bare) wikiItem many) bare == ExactItem wikiItem
  retained <- Directory.listTagged (const $ pure Nothing) False noisy ("doc/" <> tag)
  assert "cross-tagged empty record is not replaced by a sibling" ((bare,empty,Nothing) `elem` retained)
  let checkBib url = if url == pathKey full then pure Nothing else fail "bibliography key differs from selected annotation"
  tagged <- Directory.listTagged checkBib False bakerMetadata ("doc/" <> tag)
  assert "actual fallback lookup reproduces two entries for the same resolved URL"
    (map (\(url,_,_) -> url) tagged == [full,full])
  let unique = uniqueDirectoryEntries tagged
      bakerItems = [(url,metadataItem) | (url,metadataItem,_) <- unique]
      bakerSections = allocateSectionIDs bakerMetadata bakerItems
      bakerBlocks = Directory.generateSections' bakerSections (M.singleton (pathKey full) $ Right Nothing) 2 bakerItems
  assert "resolved annotation appears once with its existing ID"
    (length unique == 1 && concatMap headers bakerBlocks == ["baker-et-al-2019-1-section"])
  assert "stable URL deduplication retains the first bibliography value"
    (uniqueDirectoryEntries [(full,baker,Just ("first" :: T.Text)),(full,baker,Just ("second" :: T.Text))] == [(full,baker,Just ("first" :: T.Text))])
  assert "later nonempty bibliography fills only an empty first value"
    (uniqueDirectoryEntries [(full,baker,Nothing),(full,lawItem,Just ("second" :: T.Text)),(full,wikiItem,Just ("third" :: T.Text))] == [(full,baker,Just ("second" :: T.Text))])
  where
    second (_,a,_,_,_,_,_) = a
    third (_,_,d,_,_,_,_) = d
