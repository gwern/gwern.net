module SimilarRankingsTest (main) where

import Control.Exception (bracket, bracket_, evaluate, try, ErrorCall)
import Control.Monad (forM, forM_, unless, void, when)
import qualified Data.Binary as DB (decodeFile, encode, encodeFile)
import Data.Bits (finiteBitSize)
import qualified Data.ByteString as BS (appendFile, hGetContents, isInfixOf, readFile, writeFile, ByteString)
import qualified Data.ByteString.Char8 as BSC (pack, unpack)
import qualified Data.ByteString.Lazy as BL (init, readFile, writeFile)
import qualified Data.ByteString.Lazy.Char8 as BLC (pack)
import Data.Either (isLeft)
import Data.List (sort)
import qualified Data.Map.Strict as M (adjust, empty, fromList, insert, keys, lookup, member, notMember, null, singleton, Map, (!))
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as S (fromList, singleton)
import qualified Data.Text as T (dropEnd, empty, isInfixOf, isSuffixOf, last, length, null, pack, snoc, unpack, Text)
import qualified Data.Text.Encoding as TE (decodeUtf8)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory (createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getModificationTime, listDirectory, removeFile,
                         setModificationTime, withCurrentDirectory)
import System.Exit (ExitCode(ExitSuccess))
import System.FilePath ((</>))
import System.IO (hClose, hFlush, hSeek, stderr, stdout, SeekMode(AbsoluteSeek))
import System.Posix.Process (forkProcess, getProcessStatus, ProcessStatus(Exited))

import qualified Data.Vector as V (fromList, singleton)
import System.IO.Temp (withSystemTempDirectory, withSystemTempFile)
import Text.Show.Pretty (ppShow)

import Count (countToInt, countValue, mkCount, one, queryLimit)
import GenerateSimilar (generateMatches, generateSimilarTestFailures, readSeriationCache, similarFragmentWorthWriting, storeSeriation, toyEmbedding, toyModel,
                        CorpusStamp, Neighbors)
import qualified GenerateSimilar as GS (corpusStamp, decodeEmbeddings, draft, embeddingInput, embeddings2Index, embedWith, emptyTopK, encodeEmbeddings, findN,
                                        incrementalLookups, insertTopK, lookupEmbeddingK, lookupPathK, missingEmbeddings, pairwiseDistance, prepareSeriation,
                                        pruneEmbeddings, readEmbeddingsPath, seriationInputs, sortNewestPrepared, sortPreparedWith, topKBy, toyA, toyB,
                                        toyIndex, validateEmbeddings, validEmbedding, writeEmbeddings, EmbeddingInput(EmbeddingInput))
import GenerateSimilar.Limits (minimumCount, minimumInt, mkRankingLimits, neighborCount, neighborInt, RankingLimits)
import GenerateSimilar.Rankings (refreshRankings, refreshRankingsWith)
import qualified GenerateSimilar.TagSuggestions as Tags (preparePool, queries, suggest, Evidence(Evidence))
import LinkBacklink (countSimilarLinks, fragmentFile, fragmentFor, keyBacklinks, FragmentKind(Similar))
import LinkMetadataTypes (metadataMap, metadataRows, Metadata)
import Metadata.LinkKey (toKey)
import Path (pathKey, pathText, toPath, Path)

-- An annotated fixture item: a path, its title, and a fixed abstract.
fixture :: [(FilePath, String)] -> Metadata
fixture items = metadataMap [(url p, (T.pack t, e, e, e, [], [], T.pack "Example abstract.")) | (p,t) <- items]
  where e = T.empty

check :: String -> Bool -> IO ()
check label ok = unless ok (error label)

main :: IO ()
main = quietStdout $ do
  testCounts
  testEmbeddingDimensions
  testReuse
  testTagSuggestions
  testBinaryRecords
  testInvalidDistances
  testInvalidNeighbors
  testSeriationRepair
  testCapacityChanges
  testBacklinkIdentities
  testNeighborCountChange
  testDiscardedSnapshotIsReplaced
  testMinimumIsADependency
  testCustomCapacity
  testPublishDecision
  testCollisions
  testRankings

url :: String -> Path
url = toPath . T.pack

limits :: Integer -> Integer -> RankingLimits
limits m k = either (error . show) id (mkRankingLimits m k)

-- No network. Only the exact request to the same model can reuse a row.
testReuse :: IO ()
testReuse = do
  let a = url "/doc/alpha/report.pdf"
      b = url "/doc/beta/report.pdf"
      md = fixture [("/doc/alpha/report.pdf","First"),("/doc/beta/report.pdf","Second")]
      item = md M.! pathKey b
      model = T.pack "text-embedding-3-large"
      vector = replicate 512 0.25
      fresh _ _ = pure (model,vector)
      never _ _ = fail "unexpected embedding request"
      run fetch rows = GS.embedWith fetch rows md M.empty (b,item)
  (_,_,doc,_,_) <- run fresh []
  let old = (a,1,doc,model,vector)
  let empty = (b,1,T.empty,model,[])
      good = (b,1,doc,model,vector)
      single = M.singleton (pathKey b) item
  check "placeholder schedules retry" (GS.missingEmbeddings single [empty] == [(b,item)])
  check "placeholder survives legacy round trip" (GS.pruneEmbeddings single [empty] == [empty])
  forM_ [[empty,good],[good,empty]] $ \rows -> do
    check "usable survives prune" (GS.pruneEmbeddings single rows == [good])
    check "usable suppresses retry" (null (GS.missingEmbeddings single rows))
    check "reuse ignores placeholder" . (== good) =<< run never rows
  let next = (b,2,doc,model,map negate vector)
  check "latest usable wins" (GS.pruneEmbeddings single [good,next,empty] == [next])
  check "orphan pruned" (null (GS.pruneEmbeddings single [old]))
  reused <- run never [old]
  check "same effective input at moved key" (reused == (b,1,doc,model,vector))
  first <- GS.embedWith fresh [] md M.empty (a,md M.! pathKey a)
  forM_ [first, (a,1,doc,T.pack "other",vector), (a,1,doc,model,[1])] $ \stale -> do
    (_,_,text,_,xs) <- run (\_ _ -> pure (model,map negate vector)) [stale]
    check "namesake, model or dimension changed" (text == doc && xs == map negate vector)
  let citations = keyBacklinks $ M.singleton (pathText b) [(pathText b,[pathText a])]
  (_,_,withRefs,_,_) <- GS.embedWith fresh [old] md citations (b,item)
  check "reverse citations affect reuse" (withRefs /= doc)
  let paper = url "/paper"
      section = url "/paper#s"
      context = fixture [("/caller","Parent"),("/caller#known","Exact"),("/other","Other"),
                         ("/file.pdf","File"),("https://example.org/","Site"),("/blank","")]
      refs = keyBacklinks $ M.singleton (pathText paper) [(pathText paper,[T.pack "/other"]),(pathText section,map T.pack
                ["/caller#known","/caller#one","/caller#two","/missing","/blank","/file.pdf#page=1","https://example.org/#a"])]
      html = T.pack "<a href='/paper'>A</a> <a href='/paper#s'>B</a> <a href='/paper#second'>C</a> <a href='/paper-other'>D</a>"
      content = (T.empty,T.empty,T.empty,T.empty,[],[],html)
      input path = let GS.EmbeddingInput _ _ docText = GS.embeddingInput context refs (path,content) in docText
      has part text = T.pack part `T.isInfixOf` text
  let dated modified = (T.pack "Title",T.empty,T.pack "1998",T.pack modified,[],[],T.pack "Text.")
      formatted page modified = let GS.EmbeddingInput _ _ txt = GS.embeddingInput M.empty M.empty (url page,dated modified) in txt
  forM_ ["/essay","/essay#part","https://gwern.net/essay#part"] $ \page -> do
    check "genuine partial essay revision" (has "updated 2025-06" (formatted page "2025-06"))
    forM_ ["","1998","1997","2025-02-29"] $ \dt ->
      check "no missing, fallback or invalid revision" (not (has "updated" (formatted page dt)))
  forM_ ["/blog/foo","/doc/www/example.org/x","https://example.org/post","/doc/a.pdf#page=2"] $ \page ->
    check "addition date described as an update" (not (has "updated" (formatted page "2025-06-03")))
  let cached = (b,1,T.pack "Title (1998; updated 2025-06-03)",model,vector)
      external = M.singleton (pathKey b) (dated "2025-06-03")
  check "wording change must not enqueue or discard existing vectors"
    (null (GS.missingEmbeddings external [cached]) && GS.pruneEmbeddings external [cached] == [cached])
  check "anonymous drafts retain all references without backlinks" $
    all (`has` input GS.draft) ["/paper#s ","/paper#second ","/paper-other "] && not (has "Reverse citations" (input GS.draft))
  check "whole page omits its own fragments and retains siblings" $
    has "/paper-other " (input paper) && not (has "/paper#" (input paper)) && has "Other" (input paper)
  check "section uses exact target, then exact or parent callers, once each" $
    T.pack "Reverse citations:\n\n- \"Exact\"\n- \"Parent\"" `T.isSuffixOf` input section &&
    has "/paper#second " (input section) && not (has "/paper#s " (input section))
  let missing = keyBacklinks $ M.singleton (pathText paper) [(pathText section,[T.pack "/missing"])]
      GS.EmbeddingInput _ _ nothingResolved = GS.embeddingInput context missing (section,content)
  check "never append empty citations" (not (has "Reverse citations" nothingResolved))
  (_,_,retrieved,_,_) <- GS.embedWith fresh [] context refs (section,content)
  check "offline request uses the section document" (retrieved == input section)
  let modified = fixture [("/doc/beta/report.pdf","Changed")] M.! pathKey b
  (_,_,changed,_,_) <- GS.embedWith fresh [old] md M.empty (b,modified)
  check "title affects reuse" (changed /= doc)

testCounts :: IO ()
testCounts = do
  let b = toInteger (maxBound :: Int)
      w = finiteBitSize (0 :: Int)
      hits = GS.lookupPathK GS.toyIndex (neighborCount (limits 3 20)) GS.toyA
  check "zero or negative count" (all (isNothing . mkCount) [-1, 0])
  check "one neighbor" (GS.lookupPathK GS.toyIndex one GS.toyA == take 1 hits)
  forM_ [1, 20, b, b+1, 2^w+1, 2^(1024 :: Int)] $ \n -> do
    Just count <- return (mkCount n)
    check "count did not round-trip" (toInteger (countValue count) == n)
    check "capped query" (toInteger (queryLimit count) == min b n)
    check "exact conversion" (countToInt count == if n > b then Nothing else Just (fromInteger n))
    when (n >= b) $ do
      check "large query wrapped" (GS.lookupPathK GS.toyIndex count GS.toyA == hits)
      let es = [toyEmbedding (url (show i)) toyModel [1,0] | i <- [1..23 :: Int]]
          (_, found) = GS.findN (GS.embeddings2Index es) count one Nothing (toyEmbedding GS.draft toyModel [1,0])
      check "findN lost its independent cap" (length found == 20)
  forM_ [(1,1), (b,b), (3,20)] $ \(m,k) -> do
    let pair = limits m k
    check "limit projections disagree" (toInteger (minimumInt pair) == m && toInteger (neighborInt pair) == k &&
      countToInt (minimumCount pair) == Just (minimumInt pair) && countToInt (neighborCount pair) == Just (neighborInt pair))
  forM_ [(0,3), (-1,20), (4,3), (22,21), (1,0), (1,-1), (1,b+1), (b+1,b+1)] $ \pair ->
    check ("invalid settings " ++ show pair) (isLeft (uncurry mkRankingLimits pair))
  -- A previously eligible winner is blacklisted in the new corpus.
  let blocked = url "/index"
      ix = GS.embeddings2Index [toyEmbedding p toyModel [1,0] | p <- [blocked, GS.toyA, GS.toyB]]
      now = GS.corpusStamp ix
      before = M.insert blocked T.empty now
      update = GS.incrementalLookups one ix before now
  check "eligibility change" (update GS.toyA (Just [(blocked,0)]) == [(GS.toyB,0)])
  check "global tie order" (map fst (GS.lookupEmbeddingK ix (neighborCount (limits 1 2)) (toyEmbedding GS.draft toyModel [1,0])) == [GS.toyA, GS.toyB])
  let invalid label action = do
        result <- try (void action) :: IO (Either ErrorCall ())
        check label (isLeft result)
      query xs = evaluate $ length $ GS.lookupEmbeddingK GS.toyIndex one (toyEmbedding GS.draft toyModel xs)
  invalid "empty index accepted" (evaluate $ GS.embeddings2Index [])
  invalid "dimension mismatch accepted" (query [1])
  invalid "zero vector accepted" (query [0,0])
  check "valid service result" (GS.validEmbedding [1,-1])
  check "empty service result" (not $ GS.validEmbedding [])
  forM_ [0,0/0,1/0,-1/0,1e200,1e-200,1.6e-162] $ \x -> do
    let xs = [x,0]
    check "unusable service result" (not $ GS.validEmbedding xs)
    invalid "bad vector in database" (evaluate $ GS.validateEmbeddings "fixture" [toyEmbedding GS.toyA toyModel xs])
    invalid "invalid query norm accepted" (query xs)
    invalid "invalid pairwise norm accepted" (evaluate $ GS.pairwiseDistance xs [1,0])
  let tiny = [1.6e-153,0]
  check "small normal squared norm" (GS.validEmbedding tiny && abs (GS.pairwiseDistance tiny tiny) < 1e-14)
  check "generic scores need not be cosine distances" $
    GS.topKBy one Just (V.fromList [(GS.toyA,3),(GS.toyB,-1)]) == [(GS.toyB,-1)]
  forM_ [0/0,1/0,-1/0] $ \x -> do
    invalid "non-finite bulk score" (evaluate $ GS.topKBy one Just (V.singleton (GS.toyA,x)))
    invalid "non-finite losing score" (evaluate $ GS.topKBy one Just (V.fromList [(GS.toyA,0),(GS.toyB,x)]))
    invalid "non-finite top-k score" (evaluate $ GS.insertTopK one (GS.toyA,x) GS.emptyTopK)
  forM_ [-0.1,2.1,0/0,1/0,-1/0] $ \x ->
    invalid "invalid cosine cutoff" (evaluate $ GS.findN ix one one (Just x) (toyEmbedding GS.toyA toyModel [1,0]))
  check "zero cutoff excludes exact matches" $
    null $ snd $ GS.findN ix one one (Just 0) (toyEmbedding GS.toyA toyModel [1,0])

-- Keep both encodings byte-compatible. Neither an extra value nor an
-- arbitrary suffix may disappear during a subsequent normalizing write.
testBinaryRecords :: IO ()
testBinaryRecords = withSystemTempDirectory "gwern-binary" $ \tmp -> do
  let legacy = [("/café",1,"text","m",[1,2])] :: [(String,Integer,String,String,[Double])]
      rows = [(url p,n,T.pack t,T.pack m,xs) | (p,n,t,m,xs) <- legacy]
      path = tmp </> "embeddings.bin"
  forM_ [DB.encode legacy, GS.encodeEmbeddings rows] $ \bytes -> do
    check "valid embedding encoding rejected" (GS.decodeEmbeddings bytes == Right rows)
    forM_ [BL.init bytes, bytes <> BLC.pack "junk", bytes <> bytes] $ \bad -> do
      check "partial embedding decode" (isLeft (GS.decodeEmbeddings bad))
      BL.writeFile path bad
      result <- try (void $ GS.readEmbeddingsPath path) :: IO (Either ErrorCall ())
      intact <- BL.readFile path
      check "invalid embedding database accepted or changed" (isLeft result && intact == bad)
  check "unknown embedding version" $ isLeft $
    GS.decodeEmbeddings (BLC.pack "GwernNetEmbeddingsV99\n" <> DB.encode legacy)

testEmbeddingDimensions :: IO ()
testEmbeddingDimensions = withSystemTempDirectory "gwern-dimensions" $ \tmp -> withCurrentDirectory tmp $ do
  let file = "metadata/embeddings.bin"
      row = toyEmbedding GS.toyA toyModel [1,0]
      legacy = toyEmbedding (url "/legacy") toyModel []
      other = toyEmbedding GS.toyB (T.pack "another-model") [1]
      mixed = [row, toyEmbedding GS.toyB toyModel [1]]
      valid = [legacy,row,other]
  createDirectory "metadata"
  GS.writeEmbeddings valid
  before <- BS.readFile file
  restored <- GS.readEmbeddingsPath file
  check "legacy empties and independent model dimensions" (restored == valid)
  result <- try (GS.writeEmbeddings mixed) :: IO (Either ErrorCall ())
  check "mixed dimensions accepted for one model" (isLeft result)
  after <- BS.readFile file
  check "failed merge changed embeddings" (before == after)

testInvalidDistances :: IO ()
testInvalidDistances = withSystemTempDirectory "gwern-scores" $ \tmp -> withCurrentDirectory tmp $ do
  let a = GS.toyA
      b = GS.toyB
      corpus = [toyEmbedding a toyModel [1,0], toyEmbedding b toyModel [0,1]]
      run force = refreshRankings force M.empty M.empty corpus [a]
      file = ".similar-rankings/rankings.bin"
      decode = DB.decodeFile file :: IO (Int, Int, CorpusStamp, M.Map Path (Neighbors, T.Text))
      ix = GS.embeddings2Index corpus
      stamps = GS.corpusStamp ix
      reuse d = GS.incrementalLookups one ix stamps stamps a (Just [(b,d)])
  run True
  expected@(version,k,hashes,rows) <- decode
  check "orthogonal pair" (fst (rows M.! a) == [(b,1)])
  forM_ [0,2] $ \d -> check "valid distance endpoint" (reuse d == [(b,d)])
  forM_ [-1,3,0/0,1/0,-1/0] $ \d -> do
    check "recompute invalid score" (reuse d == [(b,1)])
    DB.encodeFile file (version,k,hashes,M.adjust (\(_,stamp) -> ([(b,d)],stamp)) a rows)
    run False
    repaired <- decode
    check "corrupt cache repair disagrees with a full refresh" (repaired == expected)

-- All scores here are individually plausible. Recompute the complete row,
-- including any displaced winner, without losing the other snapshot owner.
testInvalidNeighbors :: IO ()
testInvalidNeighbors = withSystemTempDirectory "gwern-neighbors" $ \tmp -> withCurrentDirectory tmp $ do
  let a = GS.toyA
      b = GS.toyB
      c = url "/c"
      d = url "/d"
      blocked = url "/index"
      foreignModel = url "/other"
      corpus = [toyEmbedding p toyModel [1,0] | p <- [a,b,c,d,blocked]] ++
               [toyEmbedding foreignModel (T.pack "elsewhere") [1]]
      file = ".similar-rankings/rankings.bin"
      decode = DB.decodeFile file :: IO (Int,Int,CorpusStamp,M.Map Path (Neighbors,T.Text))
      run force = refreshRankingsWith (limits 1 2) force M.empty M.empty corpus [a,b]
      malformed = [ [], [(b,0)], [(b,0),(c,0.2),(d,0.3)]
                  , [(b,0),(b,0)]
                  , [(a,0)]
                  , [(url "/missing",0)]
                  , [(blocked,0)]
                  , [(foreignModel,0)] ]
  run True
  expected@(version,k,hashes,rows) <- decode
  check "two distinct winners" (length (fst $ rows M.! a) == 2)
  forM_ malformed $ \hits -> do
    DB.encodeFile file (version,k,hashes,M.adjust (\(_,stamp) -> (hits,stamp)) a rows)
    run False
    repaired <- decode
    check ("bad cached neighbors survived refresh: " ++ show hits) (repaired == expected)

  DB.encodeFile file (version,k,hashes,M.adjust (\(hits,stamp) -> (hits,T.snoc (T.dropEnd 1 stamp) '?')) a rows)
  run False
  decoded <- decode
  check "unknown publication decision was silently treated as suppression" (decoded == expected)
  let small = GS.embeddings2Index (take 2 corpus)
      large = GS.embeddings2Index corpus
      cap = neighborCount (limits 1 3)
      refresh old new = GS.incrementalLookups cap new (GS.corpusStamp old) (GS.corpusStamp new) a
  check "short row with additions lost an unchanged candidate"
    (refresh small large (Just []) == GS.lookupPathK large cap a)
  check "short row after removal disagrees with fresh search"
    (refresh large small (Just (GS.lookupPathK large cap a)) == GS.lookupPathK small cap a)
  check "legitimate short row was not reusable" (refresh small small (Just [(b,0.25)]) == [(b,0.25)])

testSeriationRepair :: IO ()
testSeriationRepair = withSystemTempDirectory "gwern-orders" $ \tmp -> withCurrentDirectory tmp $ do
  createDirectory "metadata"
  let a = GS.toyA
      b = GS.toyB
      c = url "/c"
      outsider = url "/alien"
      row p = toyEmbedding p toyModel
      good = [row a [1,0],row b [0,1],row c [-1,0]]
      index = GS.prepareSeriation (good ++ [row a []])
      empty = GS.prepareSeriation [row a [],row b [0,1],row c [-1,0]]
      mixed = GS.prepareSeriation (good ++ [toyEmbedding c (T.pack "other") [1]])
      request = [a,b,c]
      (key,_) = GS.seriationInputs index a [b,c]
      order ix db = GS.sortPreparedWith (pure ()) ix db a request
      file = "metadata/listsortedmagic.hs"
      writeBad bad = writeFile file ("SeriationCacheV3\n" ++ show (key,bad) ++ "\n")
  check "legacy empty shadowed valid duplicate" (M.member a index && not (M.member a empty))
  check "all-empty request" . (== request) =<< order (GS.prepareSeriation [row a []]) M.empty
  check "mixed models must not compare" . (== request) =<< order mixed M.empty
  check "empty newest seed" . (== [b,c,a]) =<< order empty M.empty
  forM_ [[],[a,b],[a,a,b],[a,b,outsider],[b,c,a]] $ \bad -> do
    writeBad bad
    actual <- order index (M.singleton key bad)
    check "malformed cache hit survived" (actual == request)
    disk <- readSeriationCache
    check "repair lost to existing bad row under lock" (M.lookup key disk == Just request)
    check "bad row was appended to rather than replaced" . (== 2) . length . lines =<< readFile file
    check "second read differed" . (== request) =<< order index disk
  let md = fixture [(T.unpack (pathText p),"Title") | p <- request]
  noSeeds <- GS.sortNewestPrepared M.empty md M.empty (metadataRows md)
  check "a directory without usable seeds tried to sort" (null noSeeds)

-- Vary both settings against a single snapshot. A suppressed fragment still owns its raw ranking.
testCapacityChanges :: IO ()
testCapacityChanges = withSystemTempDirectory "gwern-similar-limits" $ \tmp -> withCurrentDirectory tmp $ do
  let ps = [url ("/check/" ++ show i) | i <- [1..23 :: Int]]
      target = head ps
      md = metadataMap [(p, (pathText p, T.empty, T.empty, T.empty, [], [], T.pack "Abstract.")) | p <- ps]
      corpus = [toyEmbedding p toyModel [1,0] | p <- ps]
      file = fragmentFile $ fragmentFor Similar $ pathKey target
      snap = ".similar-rankings/rankings.bin"
      capture = (,) <$> BS.readFile snap <*> readIfExists file
      order = [(3,20), (21,21), (3,21), (21,22), (22,22), (23,23), (1,1), (3,3), (20,20), (3,20)]
  forM_ order $ \(m,k) -> do
    let pair = limits m k
        run force = do
          refreshRankingsWith pair force md M.empty corpus [target]
          pending <- doesFileExist (snap ++ ".pending")
          check "left pending snapshot" (not pending)
          capture
        n = min 22 (neighborInt pair)
        publish = n >= minimumInt pair
        files = snap : [file | publish]
    first@(_,html) <- run False
    (v,capacity,_,rows) <- DB.decodeFile snap :: IO (Int, Int, CorpusStamp, M.Map Path (Neighbors, T.Text))
    let (hits,stamp) = rows M.! target
    check "snapshot header" (v == 2 && capacity == neighborInt pair)
    check "raw winners" (hits == [(p,0) | p <- take n (sort $ tail ps)])
    check "decision stamp" (T.length stamp == 65 && T.last stamp == if publish then '+' else '-')
    check "publication count" ((countSimilarLinks . TE.decodeUtf8 <$> html) == if publish then Just (fromIntegral n) else Nothing)
    mapM_ (\f -> setModificationTime f (posixSecondsToUTCTime 1600000000)) files
    times <- mapM getModificationTime files
    warm <- run False
    times' <- mapM getModificationTime files
    check "warm refresh rewrote a snapshot or fragment" (first == warm && times == times')
    forced <- run True
    check "forced refresh changed bytes" (first == forced)

-- The production writer reports each fixture it changes; failures still reach
-- stderr after stdout is restored, and compiler diagnostics remain visible.
quietStdout :: IO a -> IO a
quietStdout action = withSystemTempFile "similar-rankings-stdout" $ \_ handle ->
  bracket (hDuplicate stdout) hClose $ \saved ->
    bracket_ (hFlush stdout >> hDuplicateTo handle stdout)
             (hFlush stdout >> hDuplicateTo saved stdout) action

captureStderr :: IO a -> IO (a, BS.ByteString)
captureStderr action = withSystemTempFile "similar-rankings-stderr" $ \_ handle ->
  bracket (hDuplicate stderr) hClose $ \saved -> do
    result <- bracket_ (hFlush stderr >> hDuplicateTo handle stderr)
                       (hFlush stderr >> hDuplicateTo saved stderr) action
    hSeek handle AbsoluteSeek 0
    output <- BS.hGetContents handle
    return (result, output)

testCollisions :: IO ()
testCollisions = withSystemTempDirectory "gwern-similar-collisions" $ \tmp -> withCurrentDirectory tmp $ do
  let short = "/doc/" ++ replicate 232 'x'
      first = short ++ ".html#first"
      second = short ++ ".html#second"
      ordinary = ["/unique-" ++ show i | i <- [0..3 :: Int]]
      colliders = [first, second, short]
      file = fragmentFile . fragmentFor Similar . toKey . T.pack
      shared = file first
      alias = file short
      sentinel = BSC.pack "Existing shared similarity fragment"
      aliasSentinel = BSC.pack "Existing legacy alias fragment"
      md suffix ps = fixture [(p, p ++ suffix) | p <- ps]
      build suffix ps = refreshRankings False (md suffix ps) M.empty
        [toyEmbedding (url p) toyModel [1,0] | p <- ps] (map url ps)
      preserved = do
        actual <- BS.readFile shared
        actualAlias <- BS.readFile alias
        check "shared collision file changed" (actual == sentinel)
        check "legacy alias collision file changed" (actualAlias == aliasSentinel)
      withCollision ps = do
        (_, diagnostics) <- captureStderr $ build " changed" ps
        check "collisions were not reported" (BSC.pack "ambiguous similarity files" `BS.isInfixOf` diagnostics)
        forM_ colliders $ \p ->
          check "collision report omitted an owner" (BSC.pack p `BS.isInfixOf` diagnostics)
  check "fixture has canonical collision" (shared == file second)
  build "" (first : ordinary)
  oldUnique <- BS.readFile (file $ head ordinary)
  BS.writeFile shared sentinel
  BS.writeFile alias aliasSentinel
  withCollision (colliders ++ ordinary)
  preserved
  newUnique <- BS.readFile (file $ head ordinary)
  check "collision prevented an unrelated refresh" (newUnique /= oldUnique)
  (_,_,_,rows) <- DB.decodeFile ".similar-rankings/rankings.bin" ::
    IO (Int, Int, CorpusStamp, M.Map Path (Neighbors, T.Text))
  check "colliding owners retained ranking rows" (all ((`M.notMember` rows) . url) colliders)
  check "unique owners lost ranking rows" (all ((`M.member` rows) . url) ordinary)
  withCollision (colliders ++ take 3 ordinary)
  preserved
  retired <- doesFileExist (file $ last ordinary)
  check "collision prevented unrelated retirement" (not retired)
  -- Removing every colliding target cannot make the old shared files safe to
  -- delete. Nor can a reintroduced sole owner below the rendering threshold.
  build "" (take 3 ordinary)
  preserved
  build "" [first]
  preserved
  -- A sole owner can regenerate its current file. Historical collision
  -- protection still forbids deleting it during a later retirement.
  build "" (first : ordinary)
  regenerated <- BS.readFile shared
  check "sole surviving owner failed to regenerate" (regenerated /= sentinel)
  build "" []
  retiredShared <- BS.readFile shared
  retiredAlias <- BS.readFile alias
  check "retirement deleted regenerated protected content" (retiredShared == regenerated)
  check "retirement deleted the protected legacy alias" (retiredAlias == aliasSentinel)
  forM_ ordinary $ \p -> do
    exists <- doesFileExist (file p)
    check "protected paths prevented unrelated cleanup" (not exists)
  dirty <- doesFileExist ".similar-rankings/rankings.bin.pending"
  check "successful collision refresh left a pending journal" (not dirty)

readIfExists :: FilePath -> IO (Maybe BS.ByteString)
readIfExists f = do
  exists <- doesFileExist f
  if exists then Just <$> BS.readFile f else return Nothing

-- A snapshot for another number of neighbors has useless rankings, but still says whose fragments are on disk.
testNeighborCountChange :: IO ()
testNeighborCountChange = withSystemTempDirectory "gwern-similar-k" $ \tmp -> withCurrentDirectory tmp $ do
  let paths = ["/k/" ++ show i | i <- [0..5 :: Int]]
      removed = last paths
      guarded = paths !! 4
      kept = take 4 paths
      file = fragmentFile . fragmentFor Similar . toKey . T.pack
      snapshotFile = ".similar-rankings/rankings.bin"
      build full ps = refreshRankings full (fixture [(p,p) | p <- ps]) M.empty [toyEmbedding (url p) toyModel [1,0] | p <- ps] (map url ps)
      fragments = mapM (readIfExists . file)
      decode = DB.decodeFile snapshotFile :: IO (Int, Int, CorpusStamp, M.Map Path (Neighbors, T.Text))
  build False paths
  written <- fragments paths
  check "k fixture: every target has a fragment" (all isJust written)
  -- the same format, saved under another k; 2 targets disappear in the same refresh, 1 of them with a protected file:
  (format, k, stamps, rows) <- decode
  DB.encodeFile snapshotFile (format, k - 1, stamps, rows)
  DB.encodeFile (snapshotFile ++ ".protected") (S.singleton (file guarded))
  build False kept
  (_, k', _, rows') <- decode
  check "snapshot not rebuilt for the configured k" (k' == k)
  check "snapshot rows are not exactly the current targets" (M.keys rows' == map url kept)
  orphan <- doesFileExist (file removed)
  check "a target removed together with a change of k kept its fragment" (not orphan)
  protected <- doesFileExist (file guarded)
  check "a change of k deleted a protected file" protected
  afterChange <- fragments kept
  check "a change of k lost a current fragment" (all isJust afterChange)
  build False kept
  unchanged <- fragments kept
  check "second refresh after a change of k altered fragments" (unchanged == afterChange)
  build True kept
  full <- fragments kept
  check "fragments after a change of k differ from a full refresh" (full == afterChange)
  DB.encodeFile snapshotFile (format, -1 :: Int, stamps, rows)
  build False kept
  (_, repaired, _, _) <- decode
  check "negative capacity was not rebuilt" (repaired == k)
  -- A decodable prefix must never authorize retirement. A broken
  -- snapshot is rebuilt, whereas a corrupt journal stops before cleanup.
  build False paths
  BS.appendFile snapshotFile (BSC.pack "junk")
  build False kept
  preserved <- doesFileExist (file removed)
  check "trailing snapshot bytes authorized removal" preserved
  build False paths
  let dirty = snapshotFile ++ ".pending"
      protection = snapshotFile ++ ".protected"
  forM_ [(dirty,DB.encode [T.pack removed]),(protection,DB.encode (S.singleton (file guarded)))] $ \(journal,good) -> do
    let bad = good <> BLC.pack "junk"
    BL.writeFile journal bad
    before <- BS.readFile snapshotFile
    rejected <- try (build False kept) :: IO (Either IOError ())
    after <- BS.readFile snapshotFile
    intact <- BL.readFile journal
    retained <- doesFileExist (file removed)
    check "invalid journal used or overwritten" (isLeft rejected && retained && before == after && intact == bad)
    if journal == dirty then removeFile journal else BL.writeFile journal good
  -- nothing is inferred from a snapshot which cannot be read: its fragments stay.
  build False paths
  BS.writeFile snapshotFile (BSC.pack "not a snapshot")
  build False kept
  uninferred <- doesFileExist (file removed)
  check "ownership was inferred from a corrupt snapshot" uninferred

-- A discarded snapshot must be replaced even when the new one is empty: otherwise its owners are retired again by every
-- later refresh, which deletes whatever another owner has since put at their paths.
testDiscardedSnapshotIsReplaced :: IO ()
testDiscardedSnapshotIsReplaced = withSystemTempDirectory "gwern-similar-discarded" $ \tmp -> withCurrentDirectory tmp $ do
  let paths = ["/discarded/" ++ show i | i <- [0..4 :: Int]]
      file = fragmentFile . fragmentFor Similar . toKey . T.pack
      snapshotFile = ".similar-rankings/rankings.bin"
      refresh k ps = refreshRankingsWith (limits 3 k) False (fixture [(p,p) | p <- ps]) M.empty [toyEmbedding (url p) toyModel [1,0] | p <- ps] (map url ps)
      decode = DB.decodeFile snapshotFile :: IO (Int, Int, CorpusStamp, M.Map Path (Neighbors, T.Text))
  refresh 20 paths
  written <- mapM (doesFileExist . file) paths
  check "discarded-snapshot fixture: every target has a fragment" (and written)
  -- k changes, and every target is removed, in the same refresh:
  refresh 19 []
  retired <- mapM (doesFileExist . file) paths
  check "fragments of removed targets survived a change of k" (not (or retired))
  (_, k, _, rows) <- decode
  check "an obsolete snapshot was left on disk after an empty refresh" (k == 19 && M.null rows)
  -- a file at a retired path now belongs to someone else:
  let replacement = BSC.pack "someone else's file"
  BS.writeFile (file (head paths)) replacement
  refresh 19 []
  kept <- readIfExists (file (head paths))
  check "a later refresh deleted a replacement file at a retired path" (kept == Just replacement)
  -- likewise for a snapshot which cannot be read:
  BS.writeFile snapshotFile (BSC.pack "not a snapshot")
  refresh 19 []
  (_, k', _, rows') <- decode
  check "an unreadable snapshot was left on disk after an empty refresh" (k' == 19 && M.null rows')

-- The minimum number of suggestions is an input of the cached decision to publish: changing it must take effect on a warm
-- refresh, as it does on a full one.
testMinimumIsADependency :: IO ()
testMinimumIsADependency = withSystemTempDirectory "gwern-similar-minimum" $ \tmp -> withCurrentDirectory tmp $ do
  let target = "/minimum/target"
      paths = target : ["/minimum/" ++ [c] | c <- "abc"] -- 3 suggestions survive
      pathsT = map url paths
      md = fixture [(p,p) | p <- paths]
      corpus = [toyEmbedding p toyModel [1,0] | p <- pathsT]
      file = fragmentFile $ fragmentFor Similar $ toKey $ T.pack target
      refresh full minSuggestions = refreshRankingsWith (limits minSuggestions 20) full md M.empty corpus pathsT >> readIfExists file
  three <- refresh False 3
  check "minimum 3, 3 suggestions: no fragment" (isJust three)
  four <- refresh False 4
  check "raising the minimum to 4 left a cached decision to publish" (isNothing four)
  fullFour <- refresh True 4
  check "full refresh disagrees with the warm one at minimum 4" (fullFour == four)
  back <- refresh False 3
  check "lowering the minimum to 3 left a cached decision not to publish" (back == three)
  fullThree <- refresh True 3
  check "full refresh disagrees with the warm one at minimum 3" (fullThree == three)

-- A refresh uses the minimum & number of neighbors it was given throughout, also above the configured 20: the writer
-- must not check the minimum against the configured capacity. An invalid pair is rejected before anything is written.
testCustomCapacity :: IO ()
testCustomCapacity = do
  let target = "/capacity/target"
      paths = target : ["/capacity/" ++ show i | i <- [1..22 :: Int]] -- 22 suggestions survive: ≥21, so the writer runs
      pathsT = map url paths
      md = fixture [(p,p) | p <- paths]
      corpus = [toyEmbedding p toyModel [1,0] | p <- pathsT]
      file = fragmentFile $ fragmentFor Similar $ toKey $ T.pack target
      pendingFile = ".similar-rankings/rankings.bin.pending"
      inFresh label action = withSystemTempDirectory "gwern-similar-capacity" $ \tmp -> withCurrentDirectory tmp (action (\what -> label ++ ": " ++ what))
      refresh full pair = refreshRankingsWith (uncurry limits pair) full md M.empty corpus [url target]
  results <- forM [(1,1), (3,3), (3,20), (20,20), (3,21), (21,21), (21,22)] $ \pair -> inFresh (show pair) $ \label -> do
    refresh False pair
    warm <- readIfExists file
    check (label "valid pair published no fragment") (isJust warm)
    pending <- doesFileExist pendingFile
    check (label "left a pending journal") (not pending)
    refresh False pair
    second <- readIfExists file
    pendingAgain <- doesFileExist pendingFile
    check (label "second pass changed the fragment or left a pending journal") (second == warm && not pendingAgain)
    refresh True pair
    full <- readIfExists file
    check (label "full refresh disagrees with the warm one") (full == warm)
    return (pair, warm)
  -- the same number of neighbors gives the same fragment, whatever the (satisfied) minimum:
  check "fragments differ between minimums at one capacity" (lookup (21,21) results == lookup (3,21) results && lookup (3,20) results == lookup (20,20) results)
  forM_ [(0,3), (4,3), (-1,20), (22,21)] $ \pair -> inFresh (show pair) $ \label -> do
    rejected <- try (refresh False pair) :: IO (Either ErrorCall ())
    check (label "invalid pair accepted") (either (const True) (const False) rejected)
    written <- (||) <$> doesFileExist file <*> doesDirectoryExist ".similar-rankings"
    check (label "invalid pair wrote something before being rejected") (not written)

-- A fragment is published only if enough suggestions survive the exclusions; and retired & restored as that changes.
testPublishDecision :: IO ()
testPublishDecision = forM_ [False, True] $ \full ->
  withSystemTempDirectory "gwern-similar-publish" $ \tmp -> withCurrentDirectory tmp $ do
    let target = "/publish/target#s"
        others = ["/publish/" ++ [c] | c <- "abc"]
        paths = target : others
        pathsT = map url paths
        md = fixture [(p,p) | p <- paths]
        corpus = [toyEmbedding p toyModel [1,0] | p <- pathsT]
        file = fragmentFile $ fragmentFor Similar $ toKey $ T.pack target
        callers n = if n == 0 then M.empty else keyBacklinks $ M.singleton (T.pack "/publish/target") [(T.pack target, map T.pack (take n others))]
        -- `n` of the 3 candidates link the target, so 3 - n suggestions survive
        refresh n = refreshRankings full md (callers n) corpus pathsT >> readIfExists file
        label what = what ++ (if full then " (full refresh)" else " (warm refresh)")
    three <- refresh 0
    check (label "3 surviving suggestions: no fragment") (isJust three)
    two <- refresh 1
    check (label "2 surviving suggestions: fragment published") (isNothing two)
    none <- refresh 3
    check (label "0 surviving suggestions: search-only fragment published") (isNothing none)
    again <- refresh 3
    check (label "unchanged refresh republished a retired fragment") (isNothing again)
    restored <- refresh 0
    check (label "returning suggestions did not restore the fragment") (restored == three)
    -- a candidate without an abstract is not listed, so does not count:
    let stub = M.adjust (\(t,a,b,c,d,e,_) -> (t,a,b,c,d,e,T.empty)) (toKey (T.pack (head others))) md
    refreshRankings full stub M.empty corpus pathsT
    unlisted <- doesFileExist file
    check (label "an unlistable candidate was counted as a suggestion") (not unlisted)
    check (label "direct & cached writers disagree") (not (similarFragmentWorthWriting stub (const False) (url target) pathsT)
                                                     && similarFragmentWorthWriting md (const False) (url target) pathsT
                                                     && not (similarFragmentWorthWriting md (== url (head others)) (url target) pathsT))

testBacklinkIdentities :: IO ()
testBacklinkIdentities = forM_ cases $ \(label, caller, owner, ownerLinked) ->
  withSystemTempDirectory "gwern-similar-backlinks" $ \tmp -> withCurrentDirectory tmp $ do
    let base = case label of
          "PDF fragment" -> "/doc/target.pdf"
          "external fragment" -> "https://example.org/target"
          _ -> "/target"
        target = base ++ "#first"
        sibling = base ++ "#second"
        paths = [base, target, sibling, caller, owner, "/unrelated-a", "/unrelated-b", "/unrelated-c"] -- 3 unrelated: the minimum which survive every exclusion
        md = fixture [(p,p) | p <- paths]
        corpus = [toyEmbedding p toyModel [1,0] | p <- pathsT]
        pathsT = map url paths
        bdb = keyBacklinks $ M.singleton (T.pack base) [(T.pack target, [T.pack caller])]
        hasLink candidate = T.isInfixOf (T.pack $ "href=\"" ++ candidate ++ "\"")
        direct p = generateMatches md bdb True (url p) (T.pack "Example abstract.") pathsT
        checks = [(target, owner, not ownerLinked), (owner, target, not ownerLinked),
                  (target, caller, False), (caller, target, False),
                  (base,caller,False), (caller,base,False),
                  (caller,sibling,True), (sibling,caller,True),
                  (target, "/unrelated-a", True)]
        checkLinks source render = forM_ checks $ \(p, candidate, expected) -> do
          html <- render p
          check (label ++ ": " ++ source ++ " link " ++ show (p,candidate))
                (hasLink candidate html == expected)
        readFragment p = T.pack . BSC.unpack <$> BS.readFile (fragmentFile $ fragmentFor Similar $ toKey $ T.pack p)
    checkLinks "direct" (return . direct)
    refreshRankings False md M.empty corpus pathsT
    original <- mapM readFragment paths
    -- The backlink-only edit must invalidate a warm ranking in both directions.
    refreshRankings False md bdb corpus pathsT
    checkLinks "cached" readFragment
    warm <- mapM readFragment paths
    refreshRankings True md bdb corpus pathsT
    checkLinks "full" readFragment
    mapM readFragment paths >>= check (label ++ ": cached and full HTML differ") . (== warm)
    refreshRankings False md M.empty corpus pathsT
    restored <- mapM readFragment paths
    check (label ++ ": removing backlinks restores all fragments") (restored == original)
 where
  cases = [("local essay", "/essay#citation", "/essay", True),
           ("PDF fragment", "/doc/paper.pdf#page=2", "/doc/paper.pdf", False),
           ("external fragment", "https://example.org/article#section", "https://example.org/article", False)]

testRankings :: IO ()
testRankings = withSystemTempDirectory "gwern-similar-test" $ \tmp -> withCurrentDirectory tmp $ do
  check (show generateSimilarTestFailures) (null generateSimilarTestFailures)
  createDirectory "metadata"
  -- Independent processes populate an initially absent cache concurrently.
  let keys = map show [1..12 :: Int]
  workers <- forM keys $ \k -> forkProcess (void (storeSeriation (T.pack k) [url k]))
  statuses <- mapM (getProcessStatus True False) workers
  check "concurrent seriation worker failed" (all (== Just (Exited ExitSuccess)) statuses)
  cache <- readSeriationCache
  check "lost a concurrent seriation update" (cache == M.fromList [(T.pack k,[url k]) | k <- keys])
  let store k ps = storeSeriation (T.pack k) (map url ps)
      rows = M.fromList . map (\(k,ps) -> (T.pack k, map url ps))
  -- This process then appends twice more (the 2nd time without the file having changed under it), & never replaces an entry:
  _ <- store "13" ["a \"quoted\"\npath"]
  _ <- store "14" []
  kept <- store "13" ["replacement"]
  check "an existing seriation was replaced" (kept == [url "a \"quoted\"\npath"])
  cache' <- readSeriationCache
  check "lost an appended seriation" (cache' == rows ([(k,[k]) | k <- keys] ++ [("13",["a \"quoted\"\npath"]), ("14",[])]))
  onDisk <- readFile "metadata/listsortedmagic.hs"
  check "seriation cache is not 1 row per line" (length (lines onDisk) == 1 + 14 && head (lines onDisk) == "SeriationCacheV3")
  -- A V2 cache (1 pretty-printed list) is read, & converted when next stored to; a V1 cache is ignored & replaced:
  writeFile "metadata/listsortedmagic.hs" ("SeriationCacheV2\n" ++ ppShow [("old" :: String, ["/x" :: String, "/y"])])
  _ <- store "new" ["/z"]
  migrated <- readSeriationCache
  check "V2 seriation cache was not migrated" (migrated == rows [("old",["/x","/y"]), ("new",["/z"])])
  writeFile "metadata/listsortedmagic.hs" (ppShow [(S.fromList ["/x" :: String, "/y"], ["/y" :: String, "/x"])])
  ignored <- readSeriationCache
  _ <- store "fresh" ["/q"]
  replaced <- readSeriationCache
  check "V1 seriation cache was not ignored & replaced" (M.null ignored && replaced == rows [("fresh",["/q"])])
  let directory = "metadata/annotation/similar"
      path i = "/test/" ++ show (i :: Int)
      base = map path [0..24]
      new = path 25
      allPaths = base ++ [new]
      -- More than k candidates. The newcomer becomes /test/0's first hit.
      vec p | p == new = [1,0.00001]
            | otherwise = [1, read (drop 6 p) / 100]
      es ps = [toyEmbedding (url p) toyModel (vec p) | p <- ps]
      md ps = fixture [(p,p) | p <- ps]
      build full ps = refreshRankings full (md ps) M.empty (es ps) (map url ps)
      files = do
        names <- sort <$> listDirectory directory
        forM names $ \n -> (,) n <$> BS.readFile (directory </> n)
      equalToFull ps = do
        incremental <- files
        build True ps
        clean <- files
        check "incremental fragments differ from clean results" (incremental == clean)
      sample = fragmentFile $ fragmentFor Similar $ toKey $ T.pack $ head base
  createDirectoryIfMissing True directory
  writeFile sample "legacy stale fragment without a ranking snapshot"
  build False base
  equalToFull base
  build False allPaths -- catches inserts from separate --only-embed invocations
  inserted <- BS.readFile sample
  check "new nearest candidate missing from existing fragment" (BSC.pack new `BS.isInfixOf` inserted)
  equalToFull allPaths
  -- Explicit per-link IDs in a local page still suppress its forward links.
  -- Updating only backlink state must update the file, even on a ranking hit.
  let bdb = keyBacklinks $ M.singleton (T.pack new) [(T.pack new,[T.pack $ head base ++ "#citation"])]
  refreshRankings False (md allPaths) bdb (es allPaths) (map url allPaths)
  suppressed <- BS.readFile sample
  check "explicit-ID backlink edit left a stale recommendation"
        (not $ BSC.pack ("href=\"" ++ new ++ "\"") `BS.isInfixOf` suppressed)
  -- Take the inverse edit through the same incremental entry point.
  build False allPaths
  recovered <- BS.readFile sample
  check "removed backlink failed to restore the recommendation" (recovered == inserted)
  let titles = M.adjust (\(_,a,b,c,d,e,f) -> (T.pack "Changed candidate title",a,b,c,d,e,f)) (toKey (T.pack new)) (md allPaths)
  refreshRankings False titles M.empty (es allPaths) (map url allPaths)
  updated <- BS.readFile sample
  check "candidate title edit failed to invalidate renderer" (BSC.pack "Changed candidate title" `BS.isInfixOf` updated)
  build False allPaths
  before <- getModificationTime sample
  build False allPaths
  after <- getModificationTime sample
  check "warm no-change altered the fragment" (after == before)
  writeFile sample "unfinished rewrite"
  DB.encodeFile ".similar-rankings/rankings.bin.pending" (map url allPaths)
  build False allPaths
  equalToFull allPaths
  let surviving = take 2 base
  build False surviving
  equalToFull surviving
  remains <- doesFileExist sample
  check "retained an old fragment below the minimum suggestion count" (not remains)
  names <- listDirectory directory
  check "retained fragments for deleted targets" (null names)
  build False []

testTagSuggestions :: IO ()
testTagSuggestions = do
  let row p doc x tags doi =
        ((p,(pathText p,T.empty,T.empty,T.empty,[(T.pack "doi",doi) | not (T.null doi)],map T.pack tags,T.empty)),
         (p,0,T.pack doc,toyModel,[1,x]))
      rows = [row (url p) doc x tags (T.pack doi) | (p,doc,x,tags,doi) <-
        [("/q","plain",0,[],"10.1000/Q"),("/empty","",0,[],""),
         ("/old","Title. Keywords: cs.",0,[],""),("/bad","title\nKEYWORDS: tag",0,[],""),
         ("/a","first",0.1,["cs","cs","math"],"10.1000/a"),
         ("/b","other",0.2,["cs"],""),("/c","first",0.3,["dup"],""),
         ("/mirror","mirror",0.05,["dup"],"10.1000/A"),("/sibling","q mirror",0.02,["skip"],"10.1000/q"),
         ("/same","plain",0.01,["skip"],"")]]
      es = map snd rows
      md = metadataMap (map fst rows)
      legacy = DB.encode [(T.unpack (pathText p),age,T.unpack doc,T.unpack m,xs) | (p,age,doc,m,xs) <- es]
      checkPool input = do
        let pool = Tags.preparePool md input
        check "query labels or no saved input" (M.keys (Tags.queries pool) == [url "/q"])
        let q = Tags.queries pool M.! url "/q"
        check "duplicate or mirror votes" $
          [(T.unpack tag,map (T.unpack . pathText . fst) hits) | Tags.Evidence tag hits <- Tags.suggest pool q] ==
          [("cs",["/a","/b"]),("math",["/a"])]
  checkPool (es ++ reverse es)
  either fail checkPool (GS.decodeEmbeddings legacy)
  let empty = Tags.preparePool md (take 1 es)
  check "no supported tags" (null $ Tags.suggest empty (Tags.queries empty M.! url "/q"))
