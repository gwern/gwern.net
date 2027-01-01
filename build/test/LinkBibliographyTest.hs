module LinkBibliographyTest (main) where

import Control.Exception (bracket, bracket_)
import Control.Monad (forM_, unless)
import qualified Data.ByteString as BS (readFile)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M (empty, insert, singleton, unions)
import qualified Data.Text as T (empty, isInfixOf, pack, unpack)
import qualified Data.Text.IO as TIO (hGetContents, readFile)
import Data.Time.Clock (addUTCTime)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory (createDirectoryIfMissing, doesFileExist, getModificationTime, removeFile, setModificationTime, withCurrentDirectory)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hClose, hFlush, hSeek, stderr, SeekMode(AbsoluteSeek))
import System.IO.Error (tryIOError)

import System.IO.Temp (withSystemTempDirectory, withSystemTempFile)

import Network.HTTP (urlEncode)

import Text.Pandoc (PandocError(PandocAppError))

import LinkBacklink (fragmentFile, fragmentFor, FragmentKind(Bibliography))
import qualified LinkBibliography as Bib (checkEssayAnchors, essayReference, essaySourcePath, isEssaySelfLink, writeBibliographies, writeBibliographiesWith)
import LinkMetadataTypes (metadataMap)
import Metadata.LinkKey (toKey)
import Path (toPath)
import RepoFile (repoFilePath)

main :: IO ()
main = withSystemTempDirectory "bibliography" $ \dir -> withCurrentDirectory dir $ do
  let page = "/x/foo"
      item abstract = (T.empty, T.empty, T.empty, T.empty, [], [], T.pack abstract)
      single key abstract = M.singleton (toKey (T.pack key)) (item abstract)
      source = "x/foo.md"
      file = fragmentFile $ fragmentFor Bibliography $ toKey $ T.pack page
      run = Bib.writeBibliographies True M.empty
      md = single page ""
      self = ["#notes", "/x/foo#notes.1", "foo", "./foo", "../x/foo", "?v=2",
              "https://gwern.net/x/foo", "//gwern.net/x/foo#notes", "http://gwern.net:80/x/foo"]
      other = ["/x/foobar", "/x/foo/bar", "/x/file.pdf#part", "https://gwern.net.example/x/foo"]
      parser = Bib.isEssaySelfLink (Bib.essayReference (T.pack page)) . T.pack
      assert ok msg = unless ok (fail msg)
      checkFile path wanted = doesFileExist path >>= \v -> assert (v == wanted) path
  forM_ self $ \u -> assert (parser u) ("self: " ++ u)
  forM_ other $ \u -> assert (not (parser u)) ("distinct: " ++ u)
  forM_ ["/file.pdf#one", "https://example.org/foo"] $ \u ->
    assert (not (Bib.isEssaySelfLink (Bib.essayReference (T.pack u)) (T.pack (takeWhile (/= '#') u ++ "#two")))) u
  assert (repoFilePath (Bib.essaySourcePath (T.pack "https://gwern.net/x/café#section")) == "x/café.md") "Unicode source"
  createDirectoryIfMissing True (takeDirectory source)
  writeFile source $ unlines ["[a](/x/foobar) [b](foo/bar) [c](/x/file.pdf#part)",
                              "[s](./foo#notes) [s](https://gwern.net/x/foo#one)"]
  run md
  html <- T.unpack <$> TIO.readFile file
  forM_ (take 3 other) $ \u -> assert (("href=\"" ++ u ++ "\"") `isInfixOf` html) ("missing link " ++ u)
  assert (not ("foo#notes" `isInfixOf` html || "foo#one" `isInfixOf` html)) "retained self"
  let stamp = "_cache" </> "link-bibliography" </> takeFileName file
      withTitle t = M.insert (toKey (T.pack "/x/file.pdf#part")) (T.pack t,T.empty,T.empty,T.empty,[],[],T.empty) md
      warm db = Bib.writeBibliographies False M.empty db >> TIO.readFile file
      contains part = T.isInfixOf (T.pack part)
  original <- warm (withTitle "Original")
  -- A renderer error must reach the process and leave the last
  -- successful output and its stamp paired, even on a forced rebuild.
  priorStamp <- BS.readFile stamp
  let broken _ = Left (PandocAppError (T.pack "injected writer failure"))
  failed <- tryIOError (Bib.writeBibliographiesWith broken True M.empty (withTitle "Interrupted"))
  case failed of
    Left err -> assert (all (`isInfixOf` show err) [file,"injected writer failure"]) (show err)
    Right () -> fail "rendering failure was reported as success"
  TIO.readFile file >>= \output -> assert (output == original) "failed render changed HTML"
  BS.readFile stamp >>= \savedStamp -> assert (savedStamp == priorStamp) "failed render changed stamp"
  renamed <- warm (withTitle "Renamed")
  assert (contains "Original" original && contains "Renamed" renamed && original /= renamed) "cited title edit missed"
  let changed = M.insert (toKey (T.pack "/x/foobar"))
                  (T.pack "Section",T.empty,T.empty,T.empty,[(T.pack "id",T.pack "new-id")],[],T.pack "<p>New abstract</p>") md
  annotated <- warm changed
  assert (contains "foo#new-id" annotated && contains "include-annotation" annotated) "new ID or abstract missed"
  run changed
  TIO.readFile file >>= \clean -> assert (clean == annotated) "incremental output differs from rebuild"
  restored <- warm md
  assert (not (contains "foo#new-id" restored || contains "include-annotation" restored)) "removed annotation retained"
  old <- getModificationTime file
  setModificationTime file (addUTCTime (-86400) old)
  before <- getModificationTime file
  _ <- warm md
  getModificationTime file >>= \after -> assert (before == after) "warm rewrite"
  writeFile stamp "truncated"
  writeFile file "broken"
  warm md >>= \output -> assert (output == restored) "corrupt cache"
  writeFile file "restored old output"
  warm md >>= \output -> assert (output == restored) "stale output with fresh stamp"
  removeFile stamp
  warm (withTitle "Legacy") >>= \output -> assert (contains "Legacy" output) "legacy output without stamp"
  writeFile source "[a](/x/foobar)"
  modified <- getModificationTime source
  setModificationTime file (addUTCTime 86400 modified)
  Bib.writeBibliographies False M.empty md
  checkFile file False
  let pdf = "/file.pdf#one"
      pdfFile = fragmentFile $ fragmentFor Bibliography $ toKey $ T.pack pdf
      full = "<p><a href='/file.pdf#two'>a</a> <a href='/x/b'>b</a> <a href='/x/c'>c</a></p>"
  run (single pdf full)
  checkFile pdfFile True
  run (single pdf "")
  checkFile pdfFile False
  -- A link to the site by its full URL finds the annotation, which is stored under the local path.
  run $ M.insert (toKey (T.pack "/cited.pdf")) (T.pack "Cited Title",T.empty,T.empty,T.empty,[],[],T.pack "<p>Summary.</p>") $
    single pdf "<p><a href='https://gwern.net/cited.pdf'>a</a> <a href='/x/b'>b</a> <a href='/x/c'>c</a></p>"
  TIO.readFile pdfFile >>= \output -> assert (contains "Cited Title" output && contains "include-annotation" output) "a link by full URL missed its annotation"
  let section key = page ++ "#" ++ key
      pathFor = fragmentFile . fragmentFor Bibliography . toKey . T.pack . section
      sections keys = M.unions (md : [single (section key) "Summary" | key <- keys])
      citations name = unwords ["[x](/" ++ name ++ show n ++ ".pdf)" | n <- [1..3::Int]]
      grouped = sections ["first","child","other","box","short"]
      body = unlines ["# First {#first}", "", citations "first", "", "[s](#other) [r](child.pdf)", "",
                      "## Child {#child}", "", citations "child", "", "# Other {#other}", "", citations "other", "",
                      "::: {#box}", "", citations "box", "", ":::", "", "# Short {#short}", "", "[x](/only.pdf)"]
      verify key include exclude = do
        output <- TIO.readFile (pathFor key)
        assert (all (`contains` output) include && not (any (`contains` output) exclude)) ("scope: " ++ key)
  writeFile source body
  run grouped
  verify "first" ["/first1.pdf","/child2.pdf","/x/child.pdf"] ["/other1.pdf","/box1.pdf","foo#other"]
  verify "child" ["/child1.pdf"] ["/first1.pdf","/other1.pdf"]
  verify "other" ["/other1.pdf","/box2.pdf"] ["/child1.pdf","/only.pdf"]
  verify "box" ["/box1.pdf"] ["/other1.pdf","/only.pdf"]
  checkFile (pathFor "short") False
  writeFile source (body ++ "\n# Duplicate {#first}\n")
  warns "ambiguous anchor" (Bib.writeBibliographies False M.empty grouped)
  checkFile (pathFor "first") False
  writeFile source "# Removed\n"
  warns "missing anchor" (Bib.writeBibliographies False M.empty grouped)
  checkFile (pathFor "other") False
  -- An inline anchor runs from the start of its paragraph to the next heading, however either is nested; blocks are just themselves.
  let ranges = sections ["span","listed","quoted","figure"]
  writeFile source $ unlines ["# One", "", citations "early", "", citations "same" ++ " [some words]{#span}", "", citations "later", "",
    "## Two", "", citations "two", "", "- " ++ citations "item", "- []{#listed}" ++ citations "listed", "- " ++ citations "next", "",
    citations "after", "", "# Three", "", "> []{#quoted}" ++ citations "quoted", ">", "> # Inner", ">", "> " ++ citations "inner", "",
    "![Caption: " ++ citations "figure" ++ "](/x.png){#figure}", "", citations "last"]
  run ranges
  verify "span" ["/same1.pdf","/later3.pdf"] ["/early1.pdf","/two1.pdf"]
  verify "listed" ["/listed1.pdf","/next1.pdf","/after1.pdf"] ["/item1.pdf","/two1.pdf","/quoted1.pdf"]
  verify "quoted" ["/quoted1.pdf"] ["/inner1.pdf","/figure1.pdf"]
  -- The preflight accepts those, names every missing or repeated anchor, & ignores other sites, whole pages, & empty annotations.
  Bib.checkEssayAnchors "anchors" (M.unions [ranges, single "https://example.org/p#nope" "Summary", single (section "empty") "", single page "Summary"])
  let refused db wanted = tryIOError (Bib.checkEssayAnchors "anchors" db) >>= \result -> case result of
        Left err -> forM_ wanted $ \w -> assert (w `isInfixOf` show err) ("preflight does not say: " ++ w ++ " in: " ++ show err)
        Right () -> fail ("preflight accepted: " ++ unwords wanted)
  refused (sections ["span","gone","lost"]) ["missing anchor: /x/foo#gone", "missing anchor: /x/foo#lost"]
  refused (single "/x/nowhere#gone" "Summary") ["missing essay source: /x/nowhere#gone"]
  appendFile source "\n[again]{#span}\n"
  refused ranges ["ambiguous anchor: /x/foo#span"] -- although the page had passed before
  refused ranges ["ambiguous anchor: /x/foo#span"] -- & a failure is not remembered as a pass
  let remote = "https://example.org/p#part"
  run (single remote full)
  checkFile (fragmentFile $ fragmentFor Bibliography $ toKey $ T.pack remote) True
  writeFile file "last known bibliography"
  removeFile source
  warns "missing essay source" (run md)
  checkFile file True
  -- Two annotations collide under the old 246-character truncation.
  -- A leftover from that format has no recoverable owner.
  let prefix = "https://example.org/" ++ replicate 250 'q'
      keyA = prefix ++ "1"
      keyB = prefix ++ "2"
      fileA = fragmentFile $ fragmentFor Bibliography $ toKey $ T.pack keyA
      fileB = fragmentFile $ fragmentFor Bibliography $ toKey $ T.pack keyB
      legacy = takeDirectory fileA </> (take 246 (urlEncode keyA) ++ ".html")
      markerA = "/marker-a"
      markerB = "/marker-b"
      bibliography marker = item ("<p><a href='/x/b'>b</a> <a href='/x/c'>c</a> <a href='" ++ marker ++ "'>marker</a></p>")
      both = metadataMap [(toPath (T.pack keyA), bibliography markerA), (toPath (T.pack keyB), bibliography markerB)]
  writeFile legacy "ambiguous historical fragment"
  assert (fileA == legacy && fileB == legacy) "Expected the unchanged shared filename protocol"
  warns "ambiguous bibliography file" (run both)
  warns "ambiguous bibliography file" (run (M.insert (toKey (T.pack keyA)) (item "") both))
  saved <- readFile legacy
  assert (saved == "ambiguous historical fragment") "Modified an unowned, truncated output"

warns :: String -> IO () -> IO ()
warns message action = withSystemTempFile "bibliography-stderr" $ \_ handle ->
  bracket (hDuplicate stderr) hClose $ \original -> do
    bracket_ (hDuplicateTo handle stderr) (hFlush stderr >> hDuplicateTo original stderr) action
    hSeek handle AbsoluteSeek 0
    diagnostic <- TIO.hGetContents handle
    unless (T.pack message `T.isInfixOf` diagnostic) $ fail ("Missing diagnostic: " ++ message)
