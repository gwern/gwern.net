{-# LANGUAGE OverloadedStrings #-}
module LinkIDBoundaryTest (main) where

import Control.Exception (evaluate, try, ErrorCall)
import Control.Monad (forM_, unless, (>=>))
import Data.Either (isLeft)
import qualified Data.Map.Strict as M (empty, fromList, insert, lookup)
import qualified Data.Text as T (pack, replicate, singleton, unpack, Text)
import System.Directory (createDirectoryIfMissing, withCurrentDirectory)
import System.Environment (setEnv)

import System.IO.Temp (withSystemTempDirectory)

import Blog (blogPostPaths)
import LinkID (authorsToCite, generateID, generateURL, id2URLdb, isValidID, referenceIndex, referenceIndexWithMirrors, referenceShards, writeOutID2URLdb)
import LinkMetadataTypes (metadataMap)
import Metadata.LinkKey (toKey)
import Path (pathKey, pathText, toPath)
import PathLiteral ()

import qualified Config.Misc as Site (currentYear)

assert :: String -> Bool -> IO ()
assert label result = unless result $ error $ "LinkIDBoundaryTest: " ++ label

main :: IO ()
main = do
  checkIndex
  let current = T.pack (show Site.currentYear)
      future = T.pack (show (Site.currentYear + 1))
  forM_ ["gwern-2020-post","gwern-2020/post"] $ \ident ->
    assert "historic blog spelling" (blogPostPaths [ident] == Right ["blog/2020/post.md"])
  assert "both blog ID year bounds and Unicode" $
    blogPostPaths ["gwern-2009-a","gwern-" <> current <> "-café-2"] ==
      Right ["blog/2009/a.md","blog/" <> current <> "/café-2.md"]
  forM_ ["gwernX2020-post","gwern_2020-post","gwern-2008-post","gwern-" <> future <> "-a",
         "gwern-2020-","gwern-2020_/post","gwern-2020/a/b","gwern-2020-" <> T.replicate 37 "x"] $ \bad ->
    assert ("invalid blog ID " ++ T.unpack bad) (isLeft (blogPostPaths [bad]))
  assert "two IDs naming the same post" (isLeft (blogPostPaths ["gwern-2020/post","gwern-2020-post"]))
  forM_ [("/doc/café.pdf#page=2"," (page 2)"),("/doc/x%ZZ.pdf#page=4"," (page 4)"),
         ("/doc/paper-2.pdf#page=2","b (page 2)"),("/doc/paper-27.pdf#page=3-5","aa (page 3 5)"),
         ("/doc/paper-2.pdf?download=yes#page=7","b (page 7)"),("/doc/paper-0.pdf","a"),
         ("/doc/paper-2.pdf#lab","b"),("/doc/paper-100.pdf",""),("/doc/paper-12.pdf","l"),
         ("https://example.org/paper-2.pdf#page=3"," (page 3)")] $ \(path,suffix) ->
    assert ("citation locator " ++ show path) (authorsToCite path "Alice Smith" "2020" == "Smith 2020" <> suffix)
  -- an unknown date is left out, rather than cited as the current year:
  forM_ [("https://example.org/a","Alice Smith","Smith"),("https://example.org/a","Alice Smith, Bob Jones","Smith & Jones"),
         ("https://example.org/a","Alice Smith, Bob Jones, Carol Doe","Smith et al"),("/doc/paper-2.pdf#page=3","Alice Smith","Smith (page 3)")] $
    \(path,author,cite) -> assert ("undated citation " ++ show path) (authorsToCite path author "" == cite)
  assert "new page IDs include the filename disambiguator" $
    generateID M.empty "/doc/paper-2.pdf#page=2" "Alice Smith" "2020" == "smith-2020b-page-2"
  -- my own files get IDs from their filenames, as a series would otherwise all be 'gwern-YYYY'; but not PDF/HTML documents:
  forM_ [("/doc/ai/nn/gan/biggan/2019-06-03-gwern-biggan-256px-danbooru20181k-95160.tar.xz","2019-06-03","gwern-2019-biggan-256px-danbooru20181k-95160"),
         ("/doc/ai/nn/gan/biggan/2019-06-01-gwern-biggan-256px-danbooru20181k-92160.tar.xz","2019-06-01","gwern-2019-biggan-256px-danbooru20181k-92160"),
         ("/doc/zeo/2011-01-18-gwern-sleep.png","2011-01-18","gwern-2011-sleep"),
         ("/doc/personal/2012-gwern-personalityproject.html","2012","gwern-2012"),
         ("/doc/personal/2012-gwern-foo.pdf","2012","gwern-2012")] $ \(path,date,ident) ->
    assert ("own-file ID " ++ show path) (generateID M.empty path "Gwern" date == ident)
  assert "published page ID remains stable" $
    generateID M.empty "/doc/cs/programming-language/2019-hsu-3.pdf#page=33" "Hsu" "2019" == "hsu-2019-page-33"
  let metadata = ("Title", "Gwern", "2020", "", [], ["test"], "Abstract")
      roots = ["/", "https://gwern.net", "https://gwern.net/"]
      fragments = [("/blog/2025/example#section", "gwern-2025-example--section"),
                   ("https://gwern.net/blog/2025/example#section", "gwern-2025-example--section")]
  forM_ roots $ \url -> do
    let ident = generateID M.empty url "" ""
    assert ("homepage keeps its existing valid ID: " ++ T.unpack (pathText url)) $ ident == "gwern" && isValidID ident
    assert ("homepage /ref URL is usable: " ++ T.unpack (pathText url)) $
      generateURL M.empty url metadata == "https://gwern.net/ref/" <> ident
  forM_ fragments $ \(url, expected) -> do
    let ident = generateID M.empty url "Gwern" "2025"
    assert ("blog section ID matches essay convention: " ++ T.unpack (pathText url)) $ ident == expected && isValidID ident
    assert ("blog section /ref URL is usable: " ++ T.unpack (pathText url)) $
      generateURL M.empty url metadata == "https://gwern.net/ref/" <> expected
  assert "published ID database accepts root and blog section" $
    all (isValidID . fst) $ id2URLdb $ metadataMap [("/", metadata), ("/blog/2025/example#section", metadata)]
  forM_ [("/blog/2025/example", "Gwern", "2025", "gwern-2025-example"),
         ("/essay#section", "Gwern", "2020", "gwern-essay--section"),
         ("https://example.org/paper", "Jane Doe", "2020", "doe-2020")] $ \(url, author, date, expected) ->
    assert ("ordinary ID unchanged: " ++ T.unpack url) $ generateID M.empty (toPath url) author date == expected
  -- organizations cite by their short name from `Config.LinkID.authorCiteNames`, not their last word ('Research 2026');
  -- names merely *shaped* like organizations ('Ofir Press') still cite by their last word:
  forM_ [("Blue Rose Research", "2026-03-17", "brr-2026"),
         ("Long Now Foundation", "2019", "long-now-2019"),
         ("Alice Jones, The New York Times", "2020", "jones-nyt-2020"),
         ("Blue Rose Research, Bob Lee, Carol Wu", "2026", "brr-et-al-2026"),
         ("Ofir Press", "2023", "press-2023")] $ \(author, date, expected) ->
    assert ("organization short citation name: " ++ T.unpack author) $
      generateID M.empty "https://example.org/report" author date == expected
  let overridden = metadataMap [("/", ("Title", "Gwern", "2020", "", [("id", "custom-home")], ["test"], "Abstract"))]
  assert "manual homepage ID still takes precedence" $ generateID overridden "/" "" "" == "custom-home"
  let comic = "/doc/ai/2026-01-30-gwern-nanobananapro-comic-foo.jpg"
      annotated = metadataMap [(comic, ("Foo", "Gwern, Google Nano Banana Pro", "2026-01-30", "", [("id","gwern-2026-foo")], [], ""))]
  forM_ [comic, "https://gwern.net" <> comic] $ \url ->
    assert ("absolute & local URLs share the annotation's explicit ID: " ++ T.unpack (pathText url)) $
      generateID annotated url "Gwern, Google Nano Banana Pro" "2026-01-30" == "gwern-2026-foo"
  empty <- try $ evaluate $ generateID M.empty "" "" ""
  assert "empty input is still rejected" $ isLeft (empty :: Either ErrorCall T.Text)

checkIndex :: IO ()
checkIndex = do
  let item kv = ("Paper","First Author","2020","",kv,["test"],"")
      same kv = metadataMap [(url, item kv) | url <- ["https://example.org/a","https://example.org/b"]]
      manual = same [("id","duplicate")]
      ident c = "_" <> T.singleton c <> "1234567"
      allIDs = "ecole" : map ident "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-"
      unique = metadataMap [("/" <> toPath i,item [("id",i)]) | i <- allIDs]
  assert "generated ID collision" $ isLeft (referenceIndex (same []))
  assert "manual ID collision" $ isLeft (referenceIndex manual)
  assert "malformed ID" $ isLeft (referenceIndex (metadataMap [("/a", item [("id","bad/id")])]))
  index <- either (fail . show) pure (referenceIndex unique)
  let shards = referenceShards index
  assert "all 64 shards, and a structured ID under its first letter" $
    length shards == 64 && all (\(c,rows) -> lookup (ident c) rows == Just (toPath ("/" <> ident c))) shards &&
    (lookup 'e' shards >>= lookup "ecole") == Just "/ecole"
  -- IDs are ASCII `[a-z0-9-]` only (`Metadata.ID.isValidID`): a Unicode or underscored one is an invalid reference.
  assert "non-ASCII or underscored ID rejected" $
    all (\i -> isLeft (referenceIndex (metadataMap [("/x", item [("id",i)])]))) ["école", "images_ai-2022", "Smith-2020"]
  -- A terse tooltip can give a stub the same surname and year as
  -- a curated paper. The URL-specific override belongs only to the stub.
  let stub = ("", "Hsu", "2019", "", [], [], "")
      paper = ("Paper", "Alice Hsu", "2019", "", [], ["test"], "Full abstract")
      target = "/doc/cs/programming-language/2019-hsu-3.pdf#page=33"
      entries = metadataMap [(target,stub), ("/paper.pdf",paper)]
  resolved <- either (fail . show) pure (referenceIndex entries)
  let byID = M.fromList (concatMap snd (referenceShards resolved))
  assert "override scoped to stub" (M.lookup "hsu-2019-page-33" byID == Just target)
  assert "curated citation retained" (M.lookup "hsu-2019" byID == Just "/paper.pdf")
  assert "new unconfigured stub still rejected" $
    isLeft (referenceIndex (M.insert (toKey "https://example.org/third") stub entries))
  let i = "paper-2020"
      local = "/paper.pdf"
      remote = "https://example.org/paper"
      mirror d = item [("id",i),("doi",d)]
      owners = metadataMap [(local,mirror "10.1234/a"),(remote,mirror "10.1234/A")]
      declared = referenceIndexWithMirrors [(i,local,remote)]
  assert "matching DOI alone does not permit an ID collision" $ isLeft (referenceIndex owners)
  ok <- either (fail . show) pure (declared owners)
  assert "declared mirror keeps local destination" $
    concatMap snd (referenceShards ok) == [(i,local)]
  assert "no unrelated owner may join a mirror" $
    isLeft (declared (M.insert (toKey "/third") (mirror "10.1234/a") owners))
  assert "different paper at known URL" $
    isLeft (declared (M.insert (pathKey remote) (mirror "10.1234/b") owners))
  withSystemTempDirectory "reference-rejection" $ \home -> do
    setEnv "HOME" home
    let wiki = home ++ "/wiki"
        dir = "metadata/annotation/id/"
    createDirectoryIfMissing True (wiki ++ "/" ++ dir)
    withCurrentDirectory wiki $ do
      let files = [dir ++ "all.json",dir ++ "d.json"]
      mapM_ (`writeFile` "{}") files
      rejected <- try (writeOutID2URLdb manual) :: IO (Either IOError ())
      assert "reject before writing" (isLeft rejected)
      mapM_ (readFile >=> assert "old JSON was replaced" . (== "{}")) files
