{-# LANGUAGE OverloadedStrings #-}
-- `changeTag` on a link which is in no metadata file: the scraper may store the annotation under another key
-- than the one asked for (`http://arxiv.org/…` → `https://arxiv.org/…`). The edit must go to the stored key,
-- after exactly 1 scrape; and a success which left no record must fail, not scrape again.
module TagEditTest (main) where

import Control.Exception (evaluate, try, ErrorCall(ErrorCall))
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.Either (isLeft)
import Data.IORef (modifyIORef', newIORef, readIORef, IORef)
import Data.List (isInfixOf)
import Data.Maybe (isNothing)
import qualified Data.Text as T (null, replace, unlines, unpack, unwords, Text)
import qualified Data.Text.IO as TIO (readFile, writeFile)
import System.Directory (createDirectoryIfMissing, withCurrentDirectory)
import System.Environment (setEnv)
import System.IO.Error (tryIOError)

import System.IO.Temp (withSystemTempDirectory)

import Annotation.Probe (AnnotationOutcome(Available, NegativeRecorded, RetryLater))
import GTX (appendLinkMetadata, readGTXFast, runGTXTransaction, writeGTXIn)
import LinkMetadataTypes (Failure(..), MetadataItem, MetadataList)
import Metadata.Edit (parseDocument, renderDocument)
import Metadata.GTXLock (tryGTXLock)
import Metadata.Stores (Owner(Me))
import Metadata.TagEdit (editKnown, hasEdits, parseTagEdit, planTagEdits, readDatabases, resolveTagEdit, runTagEdits, Annotator, TagEdit)
import Path (mapPath, pathText, Path)
import PathLiteral ()

equal :: (Eq a, Show a) => String -> a -> a -> IO ()
equal label expected actual = unless (expected == actual) $ error ("FAIL: " ++ label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

record :: T.Text -> [T.Text] -> T.Text
record url tags = T.unlines ["---", url, "Title", "", "2020", "2021-01-01", "", T.unwords tags, "<p>Abstract.</p>"]

files :: [FilePath]
files = ["metadata/me.gtx", "metadata/full.gtx", "metadata/half.gtx", "metadata/auto.gtx"]

reset :: IO ()
reset = do TIO.writeFile "metadata/me.gtx"   (record "/me" ["a"])
           TIO.writeFile "metadata/full.gtx" (record "/full" ["a"])
           TIO.writeFile "metadata/half.gtx" (record "/half" ["a"])
           TIO.writeFile "metadata/auto.gtx" (record "/auto-1" [] <> record "/auto-2" [])

item :: MetadataItem
item = ("Scraped", "", "2024", "2024-06-01", [], [], "<p>Scraped abstract.</p>")

-- a scraper which counts its calls, and answers from a table of (requested key → result); a success is appended to auto.gtx
-- (as the annotation workflow does) unless listed in `vanishing`.
scraper :: IORef [Path] -> [(Path, Either Failure Path)] -> [Path] -> Annotator
scraper calls table vanishing p = do
  -- The network phase must run outside the GTX lock. Our simulated
  -- append below acquires that very same directory lock independently.
  tryGTXLock "metadata" (pure ())
  modifyIORef' calls (++ [p])
  case lookup p table of
    Nothing             -> error ("test scraper: unexpected request " ++ show p)
    -- (a permanent failure is recorded as an empty entry under the requested key, as the annotation workflow does)
    Just (Left Permanent) -> do unless (p `elem` vanishing) $ appendLinkMetadata p ("", "", "", "2024-06-01", [], [], "")
                                return (NegativeRecorded p)
    Just (Left Temporary) -> return RetryLater
    Just (Right stored) -> do unless (p `elem` vanishing) $ appendLinkMetadata stored item
                              return (Available stored item)

tagsOf :: Path -> MetadataList -> Maybe [T.Text]
tagsOf p ml = (\(_,_,_,_,_,ts,_) -> ts) <$> lookup p ml

run :: Annotator -> [(Path, T.Text)] -> IO ()
run annotate edits = runTagEdits annotate [(path, operation tag) | (path, tag) <- edits]

operation :: T.Text -> TagEdit
operation = either (error . T.unpack) id . parseTagEdit id

main :: IO ()
main = withSystemTempDirectory "gwernnet-tag-edit" $ \root -> withCurrentDirectory root $ do
  setEnv "XDG_CACHE_HOME" root
  createDirectoryIfMissing True "metadata"
  let http  = "http://arxiv.org/abs/2406.20053"
      https = "https://arxiv.org/abs/2406.20053"
      readAll = mapM readGTXFast files

  reset
  let plan = planTagEdits [] . map operation
  equal "two unsigned tags" (Right [("/doc/alpha/index",operation "beta"),("/doc/beta/index",operation "alpha")])
    (plan ["alpha","beta"])
  equal "explicit links retain operation order" (Right [("/me",operation "-a"),("/me",operation "b")])
    (planTagEdits ["/me"] (map operation ["-a","b"]))
  let catalog = ["left/zqx","right/zqx","left/alpha","ai/nn/transformer/gpt/3"]
      resolve = resolveTagEdit catalog
  equal "exact tag first" (Right (operation "zqx")) (resolveTagEdit ("zqx":catalog) "zqx")
  equal "configured shortcut" (Right (operation "-ai/nn/transformer/gpt/3")) (resolve "-gpt3")
  equal "unambiguous suffix" (Right (operation "left/alpha")) (resolve "alpha")
  equal "ambiguous segment or removal" True (all (isLeft . resolve) ["zqx","-zqx"])
  equal "whole-tag typo tie" True (isLeft (resolveTagEdit ["qzxwa","qzxwb"] "qzxwc"))
  equal "duplicate matches for one destination" (Right (operation "left/zqx"))
    (resolveTagEdit ["left/zqx","left/zqx"] "zqx")
  beforePair <- mapM TIO.readFile files
  pairCalls <- newIORef []
  case traverse resolve ["alpha","-zqx"] >>= planTagEdits ["/missing"] of
    Left _ -> pure ()
    Right edits -> runTagEdits (scraper pairCalls [] []) edits >> fail "ambiguous batch accepted"
  mapM_ (\args -> case plan args of
    Left _ -> pure ()
    Right edits -> runTagEdits (scraper pairCalls [] []) edits >> fail "accepted signed reciprocal tags")
    [["-alpha","beta"],["alpha","-beta"],["-alpha","-beta"]]
  equal "invalid pair left all stores unchanged" beforePair =<< mapM TIO.readFile files
  equal "invalid pair did not scrape" [] =<< readIORef pairCalls
  equal "malformed tag arguments" True (all (isLeft . parseTagEdit id) ["","-","--alpha","---","a b","../x"])

  -- 1. known links: no scrape; precedence me → full → half → auto; a tagged auto.gtx entry is promoted to the end of half.gtx
  reset
  calls1 <- newIORef []
  run (scraper calls1 [] []) [("/me", "b"), ("/full", "b"), ("/half", "-a"), ("/auto-1", "b"), ("/half", "a")]
  [me1, full1, half1, auto1] <- readAll
  equal "known links are not scraped" [] =<< readIORef calls1
  equal "me.gtx" (Just ["a","b"]) (tagsOf "/me" me1)
  equal "full.gtx" (Just ["a","b"]) (tagsOf "/full" full1)
  equal "half.gtx: removed, then added again" (Just ["a"]) (tagsOf "/half" half1)
  equal "half.gtx: promoted entry is last" ["/half", "/auto-1"] (map fst half1)
  equal "promoted entry is tagged" (Just ["b"]) (tagsOf "/auto-1" half1)
  equal "auto.gtx keeps the rest" ["/auto-2"] (map fst auto1)

  -- Repair a double paste before either a known-key lookup or an external scrape.
  reset
  pastedCalls <- newIORef []
  let pastedScraper = scraper pastedCalls [(https, Right https)] []
  run pastedScraper [("https://gwern.net/mehttps://gwern.net/me", "b")]
  equal "double-pasted site URL finds the curated record" (Just ["a","b"]) . tagsOf "/me" =<< readGTXFast "metadata/me.gtx"
  run pastedScraper [(mapPath (<> pathText https) https, "x"), (https, "y")]
  equal "only the repaired URL reaches the scraper" [https] =<< readIORef pastedCalls
  equal "both tags use the repaired key" (Just ["x","y"]) . tagsOf https =<< readGTXFast "metadata/half.gtx"

  -- 2. the scraper stores the annotation under another key: 1 scrape & 1 record, however many tags follow for the alias
  reset
  calls2 <- newIORef []
  run (scraper calls2 [(http, Right https)] []) [(http, "x"), (http, "y"), ("/me", "b"), (http, "-x"), (https, "z")]
  [me2, _, half2, auto2] <- readAll
  equal "1 scrape for an aliased link" [http] =<< readIORef calls2
  equal "stored key is promoted & carries every edit, in order" (Just ["y","z"]) (tagsOf https half2)
  equal "requested key was never stored" (Nothing, Nothing) (tagsOf http half2, tagsOf http auto2)
  equal "1 record under the stored key" (1, 0) (length (filter ((== https) . fst) half2), length (filter ((== https) . fst) auto2))
  equal "an edit queued behind the new link survives the refresh" (Just ["a","b"]) (tagsOf "/me" me2)
  equal "auto.gtx otherwise untouched" ["/auto-1", "/auto-2"] (map fst auto2)

  -- 3. edits made before the new link are written before the scraper runs, & are not lost by the re-read
  reset
  calls3 <- newIORef []
  run (scraper calls3 [("https://example.org/new", Right "https://example.org/new")] []) [("/full", "b"), ("https://example.org/new", "x")]
  [_, full3, half3, _] <- readAll
  equal "earlier edit kept" (Just ["a","b"]) (tagsOf "/full" full3)
  equal "new link tagged under its own key" (Just ["x"]) (tagsOf "https://example.org/new" half3)
  equal "1 scrape" 1 . length =<< readIORef calls3

  -- The scraper can run another writer on the very record the batch
  -- edits on both sides of the scrape. Neither writer may lose a tag.
  reset
  callsDuring <- newIORef []
  let intervening key = do
        tryGTXLock "metadata" (pure ())
        equal "flushed before scraping" (Just ["a","before"]) . tagsOf "/me" =<< readGTXFast "metadata/me.gtx"
        run (scraper callsDuring [] []) [("/me","during")]
        scraper callsDuring [(http, Right https)] [] key
  run intervening [("/me","before"), (http,"x"), ("/me","after"), (http,"y")]
  equal "reloaded after intervening writer" (Just ["a","before","during","after"]) . tagsOf "/me" =<< readGTXFast "metadata/me.gtx"
  equal "alias promoted after reload" (Just ["x","y"]) . tagsOf https =<< readGTXFast "metadata/half.gtx"
  equal "alias reused" [http] =<< readIORef callsDuring

  -- A transaction must hold the lock for the file it writes.
  busy <- runGTXTransaction "metadata" $ liftIO $ tryIOError $ tryGTXLock "metadata" (pure ())
  equal "exclusive lock held" True (isLeft busy)
  before <- TIO.readFile "metadata/me.gtx"
  wrong <- tryIOError $ runGTXTransaction "." $ writeGTXIn "metadata/me.gtx" []
  equal "wrong directory rejected" True (isLeft wrong)
  equal "no write on wrong lock" before =<< TIO.readFile "metadata/me.gtx"

  -- 4. a reported success with no record afterwards fails once, naming both keys; no second scrape
  reset
  calls4 <- newIORef []
  missing <- try (run (scraper calls4 [(http, Right https)] [http]) [(http, "x"), (http, "y")])
  case missing of
    Left (ErrorCall message) -> unless (T.unpack (pathText http) `isInfixOf` message && T.unpack (pathText https) `isInfixOf` message) $ error ("FAIL: the error does not name both keys: " ++ message)
    Right () -> error "FAIL: a success which stored nothing was accepted"
  equal "no retry after a success which stored nothing" [http] =<< readIORef calls4

  -- 5. a permanent failure is tagged like any other link (its empty entry is promoted), by the first tag as by later ones; a temporary failure is an error
  reset
  calls5 <- newIORef []
  run (scraper calls5 [("https://example.org/dead", Left Permanent)] []) [("https://example.org/dead", "x"), ("https://example.org/dead", "y")]
  [_, _, half5, auto5] <- readAll
  equal "permanent failure: every tag applied, in order" (Just ["x","y"]) (tagsOf "https://example.org/dead" half5)
  equal "permanent failure: entry promoted out of auto.gtx" ["/auto-1", "/auto-2"] (map fst auto5)
  equal "permanent failure: 1 scrape" 1 . length =<< readIORef calls5
  calls5b <- newIORef []
  lost <- try (run (scraper calls5b [("https://example.org/lost", Left Permanent)] ["https://example.org/lost"]) [("https://example.org/lost", "x")])
  case lost of
    Left (ErrorCall _) -> return ()
    Right ()           -> error "FAIL: a permanent failure which recorded nothing was accepted"
  temporary <- try (run (scraper calls5 [("https://example.org/flaky", Left Temporary)] []) [("https://example.org/flaky", "x")])
  case temporary of
    Left (ErrorCall _) -> return ()
    Right ()           -> error "FAIL: a temporary failure was accepted"

  -- 7. promoting the only automatic entry leaves an empty auto.gtx: written after half.gtx, readable by both GTX readers, & editable again
  reset
  TIO.writeFile "metadata/auto.gtx" (record "/auto-only" [])
  calls7 <- newIORef []
  run (scraper calls7 [] []) [("/auto-only", "b")]
  [_, _, half7, auto7] <- readAll
  equal "sole automatic entry promoted" (Just ["b"]) (tagsOf "/auto-only" half7)
  equal "auto.gtx is now 0 records" [] (map fst auto7)
  equal "auto.gtx is now 0 bytes" "" =<< TIO.readFile "metadata/auto.gtx"
  equal "the exact editor reads the emptied file as 0 records too" (Right "") . fmap renderDocument . parseDocument =<< TIO.readFile "metadata/auto.gtx"
  run (scraper calls7 [] []) [("/auto-only", "c"), ("/me", "c")]
  [me7, _, half7', auto7'] <- readAll
  equal "edits after the emptying" (Just ["b","c"], Just ["a","c"], 0) (tagsOf "/auto-only" half7', tagsOf "/me" me7, length auto7')

  -- 8. an edit which is undone within the run rewrites nothing: not even a file whose records the normalizing writer would alter (blank date-added)
  reset
  TIO.writeFile "metadata/full.gtx" (T.unlines ["---", "/full", "Title", "", "2020", "", "", "a", "<p>Abstract.</p>"] <> record "/full-2" ["a"])
  before8 <- mapM TIO.readFile files
  calls8 <- newIORef []
  run (scraper calls8 [] []) [("/auto-1", "-absent"), ("/auto-2", "zz"), ("/auto-2", "-zz"), ("/full", "zz"), ("/full-2", "a"), ("/full", "-zz"), ("/me", "-a"), ("/me", "a")]
  after8 <- mapM TIO.readFile files
  equal "edits which cancel out leave every file byte-identical" before8 after8
  run (scraper calls8 [] []) [("/full", "zz")]
  [_, full8, _, _] <- readAll
  equal "a real edit is still written" (Just ["a","zz"]) (tagsOf "/full" full8)

  -- 6. the ownership decision itself reports a miss, rather than guessing a file
  db <- runGTXTransaction "metadata" readDatabases
  missed <- evaluate (isNothing (editKnown db (operation "x") "/nowhere"))
  equal "editKnown: a link in no file is a miss" True missed
  equal "editKnown: a no-op does not dirty its file" (Just False) (hasEdits Me <$> editKnown db (operation "a") "/me")

  -- Single-link lookups must respect record boundaries, ownership and edit order.
  reset
  let noScrape = scraper calls1 [] []
      half = "metadata/half.gtx"
      sample ts = record "/first" ["a"] <> record "/half" ts <> record "/half-long" ["a"]
  TIO.writeFile half (sample ["a"])
  run noScrape [("/half", "b")]
  equal "normalizing writer" (sample ["a","b"]) =<< TIO.readFile half
  run noScrape [("/half", "-a"), ("/half", "c"), ("/half", "c")]
  equal "two tags on the middle record" (sample ["b","c"]) =<< TIO.readFile half
  run noScrape [("/half-long", "c")]
  equal "last record" (record "/first" ["a"] <> record "/half" ["b","c"] <> record "/half-long" ["a","c"]) =<< TIO.readFile half
  -- An outside edit invalidates normalization, including work in OTHER records.
  let raw = T.replace "2021-01-01" "" (record "/other" ["z"]) <> sample ["a"]
  TIO.writeFile half raw
  run noScrape [("/half", "a"), ("/half", "b"), ("/half", "-b")]
  equal "no-op preserves even blank dates" raw =<< TIO.readFile half
  run noScrape [("/half", "d")]
  other <- readGTXFast half
  equal "external edit invalidated" True (any (\(p,(_,_,_,added,_,_,_)) -> p == "/other" && not (T.null added)) other)
  let duplicate = record "/half" ["z"] <> record "/half" ["a"] <> record "/me" ["a"]
  TIO.writeFile half duplicate
  run noScrape [("/me", "d")]
  equal "me wins over half" duplicate =<< TIO.readFile half
  run noScrape [("/half", "b")]
  equal "duplicates use normal edits" (record "/half" ["z","b"] <> record "/half" ["a","b"] <> record "/me" ["a"]) =<< TIO.readFile half
  -- Reject before publishing any earlier edit in the same transaction.
  let firstRow = record "/duplicate" ["x"]
      secondRow = record "/duplicate" ["y"]
      rejectDuplicate rawAuto = do
        TIO.writeFile "metadata/auto.gtx" rawAuto
        originalFiles <- mapM TIO.readFile files
        result <- try $ run noScrape [("/me","new"), ("/duplicate","x"), ("/duplicate","z")]
        case result of
          Left err | "ambiguous auto.gtx" `isInfixOf` show (err :: ErrorCall) -> pure ()
          _ -> fail "expected ambiguous promotion"
        equal "no files changed on conflict" originalFiles =<< mapM TIO.readFile files
  mapM_ rejectDuplicate [firstRow <> secondRow, secondRow <> firstRow, firstRow <> firstRow]
  run noScrape [("/duplicate","x")]
  equal "duplicate no-op" (firstRow <> firstRow) =<< TIO.readFile "metadata/auto.gtx"
  equal "curated links never scraped" [] =<< readIORef calls1
