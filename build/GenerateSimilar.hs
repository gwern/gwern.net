{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

{-|
Module: GenerateSimilar: exact-scan k-nearest neighbors lookup & seriation of annotations (Embedding-based similar-link generation).
Author: gwern
Date: 2021-12-05
When: Time-stamp: "2026-04-20 11:05:21 gwern"
License: CC-0

dependencies: pandoc, filestore, vector

The goal of this module is to turn Gwern.net annotations into vector embeddings,
and then use those embeddings for three related tasks:

1. Generate “Similar Links” recommendations for an annotated URL or file.
2. Generate one-shot “See Also” recommendations for anonymous draft text.
3. Seriate lists of related URLs into a topic-contiguous browsing order for
   tag directories and other machine-sorted lists.

The central distance primitive is exact cosine distance over normalized vectors:

@
distance a b = 1 − dot (normalize a) (normalize b)
@

Smaller distances are better.

All vectors are normalized once when converted from the serialized embedding
database into an 'EmbeddingIndex'. This makes later lookups use a single dot
product per candidate.

The module deliberately keeps the serialized embedding type simple:

@
type Embedding =
  ( Path
  , Integer
  , Text
  , Text
  , [Double]
  )
@

The fields are:

* URL/path.
* Modified Julian Day, used as embedding age.
* The exact text sent to the embedding API.
* The embedding model/version.
* The vector itself.

The in-memory search representation is different:

@
data EmbeddingIndex = EmbeddingIndex
  { eiRows   :: Vector EmbeddingRow
  , eiByPath :: Map Path Int
  }
@

Each 'EmbeddingRow' stores a path, date, model ID, and a normalized unboxed
@Vector Double@.

The distinction matters.

The serialized format is optimized for compatibility and debuggability.

The in-memory index is optimized for repeated numeric search.

== Why this is not just “flat linear scans”

Nearest-neighbor lookup does use an exact linear scan over the corpus.

That is the right baseline here: the corpus is modest, exact results are useful,
and the implementation is easy to inspect.

But the module is not merely a naive “scan everything and sort everything”
implementation.

There are three different lookup problems, with different data structures:

* 'EmbeddingIndex' stores the full corpus vectors once.
* 'Distances' stores a global top-𝑘 neighbor cache when pre-computation is useful.
* 'LocalDistances' stores a complete local pairwise cache for one seriation
  problem.

Those are separate because they have different size and correctness constraints.

A global all-pairs distance matrix would be too large and mostly wasted.

A global top-𝑘 cache is compact and useful for ordinary recommendation lookup,
but it is not sufficient for seriation: two URLs in a small tag/list may be far
apart globally and therefore absent from each other’s global top-𝑘 neighbors.

For seriation, the module builds a complete local graph over only the candidate
URLs.

That local graph is small, exact, and complete.

== Why top-𝑘 is maintained during scan

A single nearest-neighbor query conceptually scores every candidate in the index.

The naive version would allocate all @(Path, Double)@ scores, sort the entire
corpus, and then keep only the first @k@.

That is unnecessary.

The hot lookup path uses 'TopK', a small sorted accumulator.

During a corpus scan, only the best @k@ candidates seen so far are retained.

Once the accumulator is full, a candidate worse than the current worst retained
candidate is rejected immediately.

This changes the lookup memory profile from:

@
O(n) scored candidates + O(n log n) sort
@

to:

@
O(k) retained candidates + O(n ⋅ k) tiny-list insertion
@

[NOTE: if updated to a heap, this would be 'O(k) retained candidates + O(n log k)']

For the intended small values of @k@, this is substantially cheaper and simpler
than sorting the corpus for every query.

The implementation still performs exact search.

The optimization only changes how many intermediate candidates are retained.

== Distance semantics

Public lookup functions return distances, not similarities.

The convention is:

@
0 = identical direction
1 = orthogonal
2 = opposite direction
@

In practice, normalized text embeddings usually occupy a much narrower range.

Results are sorted ascending by distance.

The comparison tiebreaker is path order, making results deterministic when
distances are equal.

Embeddings from different model IDs are not compared.

The model ID is preserved by 'stripEmbedding' because comparing embeddings from
different models is meaningless.

== Core lookup API

Use 'readEmbeddings' to load the serialized database.

Use 'embeddings2Index' to build a compact normalized in-memory index.

Use 'lookupPathK' when the query URL/path is already in the index:

@
lookupPathK :: EmbeddingIndex -> Int -> Path -> [(Path, Double)]
@

Use 'lookupEmbeddingK' when the query is an anonymous or newly generated
embedding that may not be in the index:

@
lookupEmbeddingK :: EmbeddingIndex -> Int -> Embedding -> [(Path, Double)]
@

Use 'distancesK' or 'distancesIndexK' only when a reusable top-𝑘 cache is wanted:

@
distancesK      :: Int -> Embeddings -> Distances
distancesIndexK :: Int -> EmbeddingIndex -> Distances
lookupK         :: Distances -> Int -> String -> [(String, Double)]
@

A 'Distances' value is a top-𝑘 cache, not a full global pairwise matrix.

== Seriation

Seriation sorts a list of URLs into a locally coherent walk.

The intended use is “sort by topic” browsing: start at a seed URL, repeatedly
choose the nearest unvisited URL, and continue until every embedded item has
been emitted.

@
seriateGreedy :: EmbeddingIndex -> [Path] -> Path -> [Path]
@

The seed is always first.

Embedded items are emitted once.

Unembedded items are appended afterward in input order.

The default 'seriateGreedy' implementation does not build a complete local
distance matrix.

It performs the greedy walk directly: at each step it scans only the remaining
embedded candidates, chooses the nearest one, removes it, and repeats.

This keeps memory roughly linear in the candidate list size while preserving the
same exact greedy heuristic.

'LocalDistances' remains available for small complete local caches, tests, and
debugging, but it is not used by the default seriation path.

For @m@ local URLs, each row stores up to @m − 1@ local neighbors.

This is intentionally different from the global top-𝑘 cache.

The global cache answers “what is close to this URL in the whole corpus?”

The local cache answers “among this specific candidate set, what is closest to
the current item?”

That distinction is necessary for correct greedy seriation.

== Similar-link generation

The batch similar-link path should normally be:

@
readEmbeddings
embeddings2Index
lookupPathK
seriateGreedy
writeOutMatch
@

'writeOutMatch' renders and writes the HTML fragment for an item’s similar links.

'generateMatches' performs the final pruning/rendering step:

* It removes links already present in the annotation body.
* It removes forward links and backlinks already associated with the page.
* It turns surviving candidates into annotated links.
* It adds search helpers for scholarly items when metadata supports them.

'generateItem' converts one metadata-backed URL/path into a Pandoc block.

== Single-shot recommendations

'singleShotRecommendations' handles anonymous draft text.

It embeds the supplied HTML/text as a temporary query, scans the existing index,
seriates the resulting hits, and renders a compact “See Also” list.

The anonymous query has no stable path and no known backlink context, so it uses
the query-embedding path rather than 'lookupPathK'.

== Sort-by-magic tag/list support

The sort-by-magic functions are higher-level directory helpers.

They use embeddings to turn a flat tag/list into a topic-contiguous sequence,
then split that sequence into adjacent-distance clusters, and finally ask
@tagguesser.py@ to suggest short labels for the clusters.

The important functions are:

@
sortSimilarsStartingWithNewestWithTag
sortSimilarsStartingWithNewestWithTagEdb
sortSimilarsStartingWithNewest
sortSimilarsStartingWithNewestEdb
sortSimilars
clusterIntoSublist
@

The @...Edb@ variants accept a caller-supplied embedding database.

Prefer those in callers that already loaded embeddings, to avoid re-reading
@embeddings.bin@.

'ListSortedMagic' caches seriated URL sets.

'ListName' caches generated short names for clusters.

These caches are convenience caches, not semantic ground truth.

== Clustering

'clusterIntoSublist' assumes its input is already seriated.

It computes adjacent distances along the sequence, selects the largest gaps,
splits the sequence at those gaps, and merges singleton fragments.

This is not general clustering.

It is a display heuristic for turning a long one-dimensional topic walk into a
small number of browseable sections.

== Embedding generation

'formatDoc' turns a metadata item into the plaintext sent to the embedding API.

It includes title, URL/path, authors, year, modified date, tags, abstract text,
and extracted references.

'embed' reuses an existing embedding when it appears to match the same basename,
otherwise it calls 'oaAPIEmbed'.

'oaAPIEmbed' shells out to @static/build/embed.sh@, which handles API access and
JSON processing.

== Persistence and pruning

'readEmbeddings' and 'writeEmbeddings' read and write the serialized embedding
database.

'writeEmbeddings' writes to a temporary file, reads the temporary file back, and
only then renames it into place.

'pruneEmbeddings' removes embeddings whose paths no longer exist in metadata.

'missingEmbeddings' returns metadata entries with nonempty abstracts but no
stored embedding.

== Complexity

Let:

* @n@ = number of corpus embeddings.
* @d@ = embedding dimension.
* @k@ = requested nearest neighbors.
* @m@ = size of a local seriation set.

Approximate costs:

@
Build EmbeddingIndex:       O(n ⋅ d) memory and time
Single exact lookup:        O(n ⋅ d) time, O(k) retained hits
Global top-𝑘 cache:         O(n² ⋅ d) time, O(n ⋅ k) storage
Greedy seriation walk:      O(m² ⋅ d) time, O(m) working storage
Local seriation cache:      O(m² ⋅ d) time, O(m²) storage

@

The design avoids a global all-pairs distance matrix.

It uses exact scans where exact scans are cheap and transparent, bounded top-𝑘
retention where sorting all candidates would be wasteful, and complete local
distance caches where correctness requires all local pairwise distances.
-}

module GenerateSimilar where

import Text.Pandoc (Block(BulletList, Para), Format(..), Inline(Link, RawInline, Span, Str, Strong), Pandoc(..), def, nullMeta, pandocExtensions, readerExtensions, readHtml, runPure, writeHtml5String)
import Text.Pandoc.Walk (walk)

import qualified Data.Text as T (Text, append, concat, head, intercalate, isPrefixOf, isSuffixOf, length, lines, null, pack, strip, stripPrefix, take, uncons, unlines, unpack, unwords, replace)
import qualified Data.Text.Encoding as TE (decodeLatin1)
import qualified Data.Text.IO as TIO (appendFile, hPutStr, readFile)

import Control.Monad (foldM)
import qualified Crypto.Hash.SHA256 as SHA256 (hashlazy)
import qualified Data.ByteString.Base16 as Base16 (encode)
import GHC.Float (castDoubleToWord64)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Binary as DB (Binary, decodeOrFail, encode)
import qualified Data.ByteString.Lazy as BL (ByteString, readFile, stripPrefix, writeFile)
import qualified Data.ByteString.Lazy.UTF8 as U (toString)
import Data.List (foldl', intercalate, sort, sortBy, sortOn)
import qualified Data.Map.Strict as M (null, fromListWith, keysSet, differenceWith, difference, elems, empty, filter, insert, keys, lookup, fromList, member, restrictKeys, toList, withoutKeys, Map)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (catMaybes, fromJust, fromMaybe, isJust, isNothing, mapMaybe)
import Data.Time.Clock (UTCTime)
import Data.Ord (Down(..))
import qualified Data.Set as S (fromList, member, notMember, Set, union)
import qualified Data.Vector as V (empty, foldl', fromList, imap, length, null, toList, (!), Vector)
import qualified Data.Vector.Unboxed as VU (toList, ifoldl', fromList, length, map, null, unsafeIndex, Vector)
import Network.HTTP (urlEncode)
import GHC.IO.Handle.Lock (LockMode(ExclusiveLock), hLock)
import System.Directory (createDirectoryIfMissing, doesFileExist, getFileSize, getModificationTime, makeAbsolute, removeFile, renameFile)
import System.Exit (ExitCode(ExitFailure))
import System.FilePath (takeBaseName, (</>))
import System.IO (IOMode(AppendMode), hClose, withFile)
import System.IO.Temp (emptySystemTempFile, withTempFile)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)
import Text.Show.Pretty (ppShow)

import Data.FileStore.Utils (runShellCommand)
import System.GlobalLock as GL (lock)

import qualified ShowParser as SP (parseAll, list, pair, string, symbol, word, ppValue, vText, Value(List, Tuple))
import LinkBacklink (Backlinks, forwardCallerKeys, getForwardLinks, getSimilarLink)
import qualified Columns as CL (listLength)
import LinkMetadata (readLinkMetadata)
import qualified LinkMetadata
import LinkMetadataTypes (Metadata, MetadataItem, Path)
import Metadata.Author (authorsTruncateString)
import Query (extractLinks, extractURLsAndAnchorTooltips)
import Typography (typographyTransformTemporary)
import Utils (anyPrefixT, deleteMany, differenceOrd, kvDOI, printRed, safeHtmlWriterOptions, sed, simplifiedDoc, simplifiedString, trim, writeUpdatedFile, printGreen)

import qualified Config.GenerateSimilar as C (cacheDirectory, bestNEmbeddings, blackList, embeddingsPath, maxDistance, maxTitlesForTagGuessing, maximumLength, minimumSuggestions)
import qualified Config.Misc as CM (cd, todayDay)

--------------------------------------------------------------------------------
-- Public embedding storage type

-- | Serialized embedding record.
type Embedding =
  ( Path     -- URL/path
  , Integer  -- ModifiedJulianDay
  , T.Text   -- text as embedded
  , T.Text   -- embedding model/version
  , [Double] -- embedding vector
  )

type Embeddings = [Embedding]

-- | Drop bulky/debug metadata, but keep the model ID: cross-model distances are
-- meaningless, and preserving the model lets the exact-scan code enforce that.
stripEmbedding :: Embedding -> Embedding
stripEmbedding (url, _, _, model, vec) = (url, 0, "", model, vec)

last5 :: (a, b, c, d, e) -> e
last5 (_, _, _, _, e) = e

last4 :: (a, b, c, d) -> d
last4 (_, _, _, d) = d

--------------------------------------------------------------------------------
-- Reading/writing the serialized embedding DB

readEmbeddings :: IO Embeddings
readEmbeddings = CM.cd >> readEmbeddingsPath C.embeddingsPath

readEmbeddingsPath :: FilePath -> IO Embeddings
readEmbeddingsPath p = do
  exists <- doesFileExist p
  if not exists
    then return []
    else do
      eE <- decodeEmbeddings <$> BL.readFile p
      case eE of
        Right e  -> return (validateEmbeddings p e)
        Left err -> error $ "GenerateSimilar.readEmbeddingsPath: could not decode " ++ show p ++ ": " ++ err

-- | The on-disk format: a magic line, then the `Data.Binary` encoding of 'Embeddings'.
--
-- Until 2026-12 (#24) the file was the bare `Data.Binary` encoding of the same tuple with
-- `String` fields, which is *not* the encoding of `Text` (a `String` is prefixed by its length
-- in characters, a `Text` by its length in UTF-8 bytes), hence the explicit version marker.
-- A file without the marker is read as the old format, and becomes the new one whenever it is
-- next written. (The marker also makes a pre-migration reader fail outright on a new file,
-- rather than misread it: its first 8 bytes decode as an absurd list length.)
embeddingsMagic :: BL.ByteString
embeddingsMagic = "GwernNetEmbeddingsV2\n"

encodeEmbeddings :: Embeddings -> BL.ByteString
encodeEmbeddings es = embeddingsMagic <> DB.encode es

decodeEmbeddings :: BL.ByteString -> Either String Embeddings
decodeEmbeddings bs = case BL.stripPrefix embeddingsMagic bs of
  Just body -> whole $ DB.decodeOrFail body
  Nothing   -> map fromLegacy <$> whole (DB.decodeOrFail bs)
 where
  whole :: Either (BL.ByteString, a, String) (BL.ByteString, b, c) -> Either String c
  whole (Left (_, _, err)) = Left err
  whole (Right (_, _, x))  = Right x
  fromLegacy :: (String, Integer, String, String, [Double]) -> Embedding
  fromLegacy (p, age, doc, model, vec) = (T.pack p, age, T.pack doc, T.pack model, vec)

validateEmbeddings :: FilePath -> Embeddings -> Embeddings
validateEmbeddings source es =
  case bad of
    [] -> es
    xs ->
      error $
        "GenerateSimilar.validateEmbeddings: invalid embeddings in " ++
        show source ++ ":\n" ++
        unlines (map show (take 20 xs))
 where
  bad =
    [ (i, p)
    | (i, (p, _, _, _, _)) <- zip [(0::Int)..] es
    , T.null p
    ]

-- called in 'app/generateSimilar.hs'
writeEmbeddings :: Embeddings -> IO ()
writeEmbeddings es = do
   let !es'checked = validateEmbeddings "<writeEmbeddings>" es
   tempf <- emptySystemTempFile "hakyll-embeddings"
   BL.writeFile tempf (encodeEmbeddings es'checked)
   es' <- readEmbeddingsPath tempf
   if length es' /= length es'checked
     then error "Embeddings corrupted! Not writing out."
     else renameFile tempf C.embeddingsPath

-- | Remove embeddings without a corresponding metadata entry.
-- This generally means that it is a 'stale' embedding, corresponding to an outdated
-- URL, and so is a false positive or bloating the embeddings database.
pruneEmbeddings :: Metadata -> Embeddings -> Embeddings
pruneEmbeddings md edb =
  let edbDB = M.fromList $ map (\(a, b, c, d, e) -> (a, (b, c, d, e))) edb
      invalidEmbeddings = S.fromList $ filter (\k -> not (M.member k md)) $ M.keys edbDB
      validEdbDB = M.withoutKeys edbDB invalidEmbeddings
  in map (\(a, (b, c, d, e)) -> (a, b, c, d, e)) $ M.toList validEdbDB

missingEmbeddings :: Metadata -> Embeddings -> [(Path, MetadataItem)]
missingEmbeddings md edb =
  let urlsToCheck = M.keys $ M.filter (\(_, _, _, _, _, _, abst) -> abst /= "") md
      urlsEmbedded = map (\(u, _, _, _, _) -> u) edb
      missing = urlsToCheck `differenceOrd` urlsEmbedded -- NOTE: `\\` here was quadratic in the number of annotations
  in map (\u -> (u, fromJust $ M.lookup u md)) missing

--------------------------------------------------------------------------------
-- Embedding text generation and OpenAI API shell-out

-- | Convert an annotated item into a single text string.
-- convert an annotated item into a single text string: concatenate the useful metadata in an OA API-aware way.
-- We need to avoid HTML, and try to write everything in an 'obvious' way that a NN model will understand 'out of the box' without finetuning.
-- Example of a processed text string for embedding:
--
-- > ‘Littlewood’s Law and the Global Media’, by Gwern Branwen (2018; updated 2020-01-01). Keywords: insight-porn, philosophy/epistemology, politics, psychology/cognitive-bias, psychology/personality/psychopathy, sociology/technology, statistics/bias.
-- >
-- > Selection effects in media become increasingly strong as populations and media increase, meaning that rare datapoints driven by unusual processes such as the mentally ill or hoaxers are increasingly unreliable as evidence of anything at all and must be ignored. At scale, anything that can happen will happen a small but nonzero times.
-- >
-- > Online & mainstream media and social networking have become increasingly misleading as to the state of the world by focusing on ‘stories’ and ‘events’ rather than trends and averages. This is because as the global population increases and the scope of media increases, media’s urge for narrative focuses on the most extreme outlier datapoints—but such datapoints are, at a global scale, deeply misleading as they are driven by unusual processes such as the mentally ill or hoaxers.
-- >
-- > At a global scale, anything that can happen will happen a small but nonzero times: this has been epitomized as “Littlewood’s Law: in the course of any normal person’s life, miracles happen at a rate of roughly one per month.” This must now be extended to a global scale for a hyper-networked global media covering anomalies from 8 billion people—all coincidences, hoaxes, mental illnesses, psychological oddities, extremes of continuums, mistakes, misunderstandings, terrorism, unexplained phenomena etc. Hence, there will be enough ‘miracles’ that all media coverage of events can potentially be composed of nothing but extreme outliers, even though it would seem like an ‘extraordinary’ claim to say that all media-reported events may be flukes.
-- >
-- > This creates an epistemic environment deeply hostile to understanding reality, one which is dedicated to finding arbitrary amounts of and amplifying the least representative datapoints.
-- >
-- > Given this, it is important to maintain extreme skepticism of any individual anecdotes or stories which are selectively reported but still claimed (often implicitly) to be representative of a general trend or fact about the world. Standard techniques like critical thinking, emphasizing trends & averages, and demanding original sources can help fight the biasing effect of news.
-- >
-- > -   Littlewood’s Law
-- >     -   Politics
-- >     -   Technology
-- >     -   Science
-- >     -   Media
-- >     -   Tails at Scales
-- > -   Epistemological Implications
-- > -   Coping
-- > -   See Also
-- > -   External Links
-- > -   Appendix
-- >     -   Origin Of “Littlewood’s Law of Miracles”
-- >
-- > Reverse citations:
-- >
-- > - "Blackmail fail", Gwern Branwen (2013)
-- > - "Hydrocephalus and Intelligence: The Hollow Men", Gwern Branwen (2015)
-- > - "Leprechaun Hunting & Citogenesis", Gwern Branwen (2014)
-- > - "Origin of ‘Littlewood’s Law of Miracles’", Gwern Branwen (2019)
-- > - "One Man’s Modus Ponens", Gwern Branwen (2012)
-- > - "How Should We Critique Research?", Gwern Branwen (2019)
-- > - "On Seeing Through and Unseeing: The Hacker Mindset", Gwern Branwen (2012)
-- > - "Lizardman Constant in Surveys", Gwern Branwen (2013)
-- > - "Book Reviews", Gwern Branwen (2013)
formatDoc :: (Path, MetadataItem) -> T.Text
formatDoc (path, mi@(t, aut, dt, dtM, _, tags, abst)) =
  let dateModified = if dtM == "" then "" else "; updated " <> dtM
      document = T.replace "\n" "\n\n" $ T.unlines
        [ (if t == "" then "" else "'" <> t <> "'" <>
             if path == "" || T.head path == '/'
               then " (https://gwern.net" <> path <> ")"
               else " (" <> path <> ")") <>
          (if aut == "" || aut == "N/A" then "" else ", by " <> authorsTruncateString aut) <>
          (if dt == "" then "." else " (" <> T.take 4 dt <> dateModified <> ").")
        , if null tags then "" else "Keywords: " <> T.intercalate ", " tags <> "."
        , deleteMany ["\n[]\n", "<hr>"] abst
        ]
      parsedEither =
        let parsed = runPure $ readHtml def{readerExtensions = pandocExtensions} document
        in case parsed of
             Left e -> error $ "Failed to parse HTML document into Pandoc AST: error: " ++ show e ++
                               " : " ++ show mi ++ " : " ++ T.unpack document
             Right p -> p
      documentURLs = filter
        (\(u, _) -> not (path `T.isPrefixOf` u) && anyPrefixT u ["/", "http"])
        $ extractURLsAndAnchorTooltips parsedEither
      documentURLsText =
        if null documentURLs
          then ""
          else "\nReferences:\n\n" `T.append` T.unlines
            (map
              (\(n, (url, titles)) ->
                 T.pack n `T.append` ". " `T.append` url `T.append` " " `T.append` T.intercalate ", " titles)
              $ zip (map show [(1 :: Int)..]) documentURLs)
      plainText = simplifiedDoc parsedEither `T.append` documentURLsText
      gptPlainText = T.take C.maximumLength $ T.strip plainText
  in gptPlainText

embed :: Embeddings -> Metadata -> Backlinks -> (Path, MetadataItem) -> IO Embedding
embed edb mdb bdb i@(path, _) =
  if not (null olds)
    then let (_, b, c, d, e) = head olds in return (path, b, c, d, e)
    else do
      let backlinks = case M.lookup path bdb of
                        Nothing -> []
                        Just bl -> concatMap snd bl
          backlinksMetadata =
            if null backlinks
              then ""
              else "\n\nReverse citations:\n\n- " <> T.intercalate "\n- "
                (nubOrd $ map
                  (\b -> case M.lookup b mdb of
                           Nothing -> ""
                           Just (t, a, d, _, _, _, _) ->
                             "\"" <> t <> "\", " <> authorsTruncateString a <>
                             (if d == "" then "" else " (" <> T.take 4 d <> ")"))
                  backlinks)
          doc = formatDoc i `T.append` backlinksMetadata
      (modelType, embedding) <- oaAPIEmbed path doc
      today <- CM.todayDay
      return (path, today, doc, modelType, embedding)
 where
  new = takeBaseName (T.unpack path)
  olds = filter
   (\(pold, _, _, _, _) ->
     case T.uncons pold of
       Nothing       -> False
       Just ('/', _) -> new == takeBaseName (T.unpack pold)
       _             -> dehttp (T.pack new) == dehttp pold)
   edb
  dehttp = deleteMany ["http://", "https://"]

-- | Shell out to static/build/embed.sh for curl + JSON processing.
oaAPIEmbed :: Path -> T.Text -> IO (T.Text, [Double])
oaAPIEmbed p doc = do
  let args =
        [ "static/build/embed.sh"
        , T.unpack $ T.replace "\"" "\\\"" $ T.replace "\n" "\\n" doc
        ]
  (status, stderr, mb) <- runShellCommand "./" Nothing "bash" args
  case status of
    ExitFailure err ->
      error $ "Exit Failure: " ++ intercalate " ::: "
        [ show (T.length doc)
        , T.unpack doc
        , ppShow status
        , ppShow err
        , ppShow mb
        , show stderr
        ]
    _ -> do
      let results = lines $ U.toString mb
      case results of
        [] -> error $ "Failed to read any embed.sh output at all for the path: " ++ T.unpack p ++
                      "\n" ++ show (T.length doc) ++ "\n" ++ T.unpack doc ++
                      "\n" ++ U.toString mb ++ "\n" ++ show stderr
        (modelType:latents) ->
          case readMaybe (unlines latents) :: Maybe [Double] of
            Nothing -> error $ "Failed to read embed.sh's generated embeddings? " ++
                               "\n" ++ show (T.length doc) ++ "\n" ++ T.unpack doc ++
                               "\n" ++ U.toString mb ++ "\n" ++ show stderr
            Just embedding -> return (T.pack modelType, embedding)

--------------------------------------------------------------------------------
-- Exact vector index and distance primitive

data EmbeddingRow = EmbeddingRow
  { erPath  :: !Path
  , erAge   :: !Integer
  , erModel :: !T.Text
  , erVec   :: !(VU.Vector Double) -- normalized
  } deriving (Eq, Show)

data EmbeddingIndex = EmbeddingIndex
  { eiRows   :: !(V.Vector EmbeddingRow)
  , eiByPath :: !(M.Map Path Int)
  } deriving (Eq, Show)

-- | Compatibility alias for callers that still use the older search-index name.
type Forest = EmbeddingIndex

embeddings2Forest :: Embeddings -> IO Forest
embeddings2Forest []  = error "GenerateSimilar.embeddings2Forest: called with no arguments."
embeddings2Forest [_] = error "GenerateSimilar.embeddings2Forest: called with only 1 argument."
embeddings2Forest es  = return $ embeddings2Index es

-- | Build the normalized in-memory vector index used by all exact lookup code.
--
-- Duplicate paths are collapsed by 'Map' insertion. Empty paths and empty
-- vectors are ignored. Each retained vector is normalized exactly once.
embeddings2Index :: Embeddings -> EmbeddingIndex
embeddings2Index es =
  let deduped = M.elems $ M.fromList [(p, e) | e@(p, _, _, _, vec) <- es, p /= "", not (null vec)]
      rows = V.fromList $ map embeddingToRow deduped
      byPath = M.fromList $ zip (map erPath $ V.toList rows) [0..]
  in if V.null rows
       then error "GenerateSimilar.embeddings2Index: no non-empty embeddings."
       else EmbeddingIndex rows byPath

embeddingToRow :: Embedding -> EmbeddingRow
embeddingToRow (p, age, _, model, xs) =
  let v = VU.fromList xs
  in EmbeddingRow p age model (normalizeVector p v)

indexSize :: EmbeddingIndex -> Int
indexSize = V.length . eiRows

rowByPath :: EmbeddingIndex -> Path -> Maybe EmbeddingRow
rowByPath ix p = do
  i <- M.lookup p (eiByPath ix)
  let rows = eiRows ix
  if i < 0 || i >= V.length rows then Nothing else Just (rows V.! i)

rowDistance :: EmbeddingRow -> EmbeddingRow -> Maybe Double
rowDistance a b
  | erModel a /= erModel b = Nothing
  | VU.length (erVec a) /= VU.length (erVec b) =
      error $ "GenerateSimilar.rowDistance: dimension mismatch for " ++ T.unpack (erPath a) ++
              " and " ++ T.unpack (erPath b) ++ ": " ++ show (VU.length $ erVec a) ++
              " /= " ++ show (VU.length $ erVec b)
  | otherwise =
      let !d = cosineDistance (erVec a) (erVec b)
      in Just d

-- | Look up the nearest embedded corpus items to an existing path.
--
-- Returns ascending cosine distances. Missing query paths return the empty list.
-- Candidates blacklisted by 'C.blackList' are excluded.
lookupPathK :: EmbeddingIndex -> Int -> Path -> [(Path, Double)]
lookupPathK ix k p
  | k <= 0 = []
  | otherwise =
      case rowByPath ix p of
        Nothing -> []
        Just q  -> nearestRowKWith (not . C.blackList) ix k q

embeddingQueryVector :: Embedding -> (Path, T.Text, VU.Vector Double)
embeddingQueryVector (p, _, _, model, xs) = (p, model, normalizeVector p $ VU.fromList xs)

normalizeVector :: Path -> VU.Vector Double -> VU.Vector Double
normalizeVector p v
  | VU.null v = error $ "GenerateSimilar.normalizeVector: empty vector for " ++ show p
  | n2 <= 0   = error $ "GenerateSimilar.normalizeVector: zero vector for " ++ show p
  | otherwise = let !n = sqrt n2 in VU.map (/ n) v
 where
  !n2 = dotRaw v v

dotRaw :: VU.Vector Double -> VU.Vector Double -> Double
dotRaw a b
  | VU.length a /= VU.length b =
      error $ "GenerateSimilar.dotRaw: dimension mismatch: " ++ show (VU.length a) ++
              " /= " ++ show (VU.length b)
  | otherwise = VU.ifoldl' step 0 a
 where
  step !acc !i !x = acc + x * VU.unsafeIndex b i

cosineDistance :: VU.Vector Double -> VU.Vector Double -> Double
cosineDistance a b = 1 - clamp (-1) 1 (dotRaw a b)
 where
  clamp lo hi x = max lo (min hi x)

--------------------------------------------------------------------------------
-- Global top-𝑘 cache and exact lookup

-- | Map from query path to sorted nearest neighbors with distances.
-- Values are ascending by distance: smaller is better.
newtype Distances = Distances
  { unDistances :: M.Map Path (V.Vector (Path, Double))
  } deriving (Eq, Show)

-- | Build the default global top-𝑘 cache from serialized embeddings.
distances :: Embeddings -> Distances
distances = distancesK C.bestNEmbeddings

-- | Build a global top-𝑘 cache from serialized embeddings.
distancesK :: Int -> Embeddings -> Distances
distancesK k = distancesIndexK k . embeddings2Index

-- | Build a reusable global top-𝑘 cache from an in-memory index.
--
-- This stores only the nearest @k@ neighbors per path. It is not a full
-- pairwise distance matrix and should not be used when a complete local graph
-- is required.
distancesIndexK :: Int -> EmbeddingIndex -> Distances
distancesIndexK k ix
  | k <= 0 = Distances M.empty
  | otherwise = Distances $ M.fromList $ map oneRow [0 .. indexSize ix - 1]
 where
  rows = eiRows ix
  oneRow i =
    let q = rows V.! i
        ns = V.fromList $ nearestRowKWith (not . C.blackList) ix k q
    in (erPath q, ns)

lookupK :: Distances -> Int -> Path -> [(Path, Double)]
lookupK (Distances m) k p
  | k <= 0 = []
  | otherwise = maybe [] (take k . V.toList) $ M.lookup p m

-- | Exact k-NN lookup for a query embedding, which need not already be in the index.
-- Look up the nearest embedded corpus items to an arbitrary query embedding.
--
-- Use this for anonymous text, fresh embeddings, or other queries not already
-- present in the index.
lookupEmbeddingK :: EmbeddingIndex -> Int -> Embedding -> [(Path, Double)]
lookupEmbeddingK ix k e
  | k <= 0 = []
  | otherwise = topKToList $ V.foldl' step emptyTopK (eiRows ix)
 where
  (qPath, qModel, qVec) = embeddingQueryVector e

  step !acc r =
    case scoreRow r of
      Nothing  -> acc
      Just hit -> insertTopK k hit acc

  scoreRow r
    | erPath r == "" = Nothing
    | erPath r == qPath = Nothing
    | C.blackList (erPath r) = Nothing
    | erModel r /= qModel = Nothing
    | VU.length (erVec r) /= VU.length qVec =
        error $ "GenerateSimilar.lookupEmbeddingK: dimension mismatch for query " ++ show qPath ++
                " and candidate " ++ show (erPath r)
    | otherwise =
        let !d = cosineDistance qVec (erVec r)
        in Just (erPath r, d)


nearestRowKWith :: (Path -> Bool) -> EmbeddingIndex -> Int -> EmbeddingRow -> [(Path, Double)]
nearestRowKWith pathOK ix k q
  | k <= 0 = []
  | otherwise = topKToList $ V.foldl' step emptyTopK (eiRows ix)
 where
  step !acc r = maybe acc (\hit -> insertTopK k hit acc) (scoreNeighbor pathOK q r)

scoreNeighbor :: (Path -> Bool) -> EmbeddingRow -> EmbeddingRow -> Maybe (Path, Double)
scoreNeighbor pathOK q r
  | erPath r == erPath q || not (pathOK $ erPath r) = Nothing
  | otherwise = (erPath r,) <$> rowDistance q r

type Neighbors = [(Path, Double)]
type CorpusStamp = M.Map Path T.Text

-- Track exactly the normalized vector, model and candidate eligibility used
-- in scoring. An embedding edited by a separate --only-embed run is visible.
corpusStamp :: EmbeddingIndex -> CorpusStamp
corpusStamp ix = M.fromList
  [(erPath r, sha256 (erModel r, C.blackList (erPath r), map castDoubleToWord64 (VU.toList $ erVec r)))
  | r <- V.toList $ eiRows ix]

-- Prepare the changes once for the whole batch. A changed winner may reveal
-- any previously discarded runner-up. If every old winner is intact, only
-- added/modified candidates can displace one of them. Symmetric distances
-- do not imply symmetric top-k membership.
incrementalLookups :: Int -> EmbeddingIndex -> CorpusStamp -> CorpusStamp
                   -> Path -> Maybe Neighbors -> Neighbors
incrementalLookups k ix old new = lookupOne
 where
  additions = M.keysSet $ M.differenceWith changed new old
  affected = S.union additions (M.keysSet $ M.difference old new)
  changed a b = if a == b then Nothing else Just a
  candidates = filter (\r -> S.member (erPath r) additions) (V.toList $ eiRows ix)
  lookupOne p (Just prev)
    | S.notMember p affected && all ((`S.notMember` affected) . fst) prev =
      case rowByPath ix p of
        Nothing -> []
        Just q -> let added = mapMaybe (scoreNeighbor (not . C.blackList) q) candidates
                  in take k (sortNeighbors $ prev ++ added)
  lookupOne p _ = lookupPathK ix k p

data TopK = TopK
  { tkSize  :: !Int
  , tkHits  :: ![(Path, Double)]              -- ascending, best first
  , tkWorst :: !(Maybe (Path, Double))        -- last item in tkHits
  } deriving (Eq, Show)

emptyTopK :: TopK
emptyTopK = TopK 0 [] Nothing

topKToList :: TopK -> [(Path, Double)]
topKToList (TopK _ xs _) = xs

insertTopK :: Int -> (Path, Double) -> TopK -> TopK
insertTopK !k !x tk@(TopK !len !xs !worst)
  | k <= 0 = emptyTopK
  -- An accumulator built under a larger limit is cut down first: otherwise a candidate which loses left it
  -- untouched, with more than `k` hits. (Production scans use 1 fixed limit, so this is only a guard.)
  | len > k = let kept = take k xs in insertTopK k x (TopK k kept (lastMaybe kept))
  | len >= k
  , Just w <- worst
  , compareNeighbor x w /= LT = tk
  | otherwise =
      let xsInserted = insertSortedNeighbor x xs
          xsKept     = take k xsInserted
          !len'      = min k (len + 1)
          !worst'    = lastMaybe xsKept
      in TopK len' xsKept worst'

insertSortedNeighbor :: (Path, Double) -> [(Path, Double)] -> [(Path, Double)]
insertSortedNeighbor !x [] = [x]
insertSortedNeighbor !x ys@(y:ys')
  | compareNeighbor x y /= GT = x : ys
  | otherwise                 = y : insertSortedNeighbor x ys'

lastMaybe :: [a] -> Maybe a
lastMaybe [] = Nothing
lastMaybe xs = Just $ last xs

sortNeighbors :: [(Path, Double)] -> [(Path, Double)]
sortNeighbors = sortBy compareNeighbor

compareNeighbor :: Ord a => (a, Double) -> (a, Double) -> Ordering
compareNeighbor (p1, d1) (p2, d2) = compare d1 d2 <> compare p1 p2

-- Compatibility wrapper. The old iteration limit is obsolete under exact scan.
findN :: Forest -> Int -> Int -> Maybe Double -> Embedding -> (Path, [Path])
findN _  k iter _ e | k <= 0    = error $ "findN called for k<=0 (" ++ show k ++ "); embedding target: " ++ show e
                    | iter <= 0 = error $ "findN called with iteration limit <=0 (" ++ show iter ++ "); embedding target: " ++ show e
findN ix k _iter Nothing e = findN ix k 1 (Just C.maxDistance) e
findN ix k _iter (Just mx) e@(p1, _, _, _, _) =
  let hits = map fst $ filter ((< mx) . snd) $ lookupEmbeddingK ix k e
  in (p1, take C.bestNEmbeddings $ nubOrd hits)

findNearest :: Forest -> Int -> Double -> Embedding -> [Path]
findNearest ix k maxDist e = map fst $ filter ((< maxDist) . snd) $ lookupEmbeddingK ix k e

--------------------------------------------------------------------------------
-- Complete local distance cache for greedy seriation

data LocalDistances = LocalDistances
  { ldPaths  :: !(V.Vector Path)
  , ldByPath :: !(M.Map Path Int)
  , ldRows   :: !(V.Vector (V.Vector (Int, Double)))
  } deriving (Eq, Show)

-- | Build a complete pairwise distance cache for a specific candidate set
-- (the embedded subset of the supplied paths). All included embeddings must have the same model ID.
--
-- Missing paths are dropped. Mixed embedding model IDs are rejected.
-- This is intended for seriation, where global top-𝑘 neighbors are not enough.
distancesLocal :: EmbeddingIndex -> [Path] -> LocalDistances
distancesLocal ix paths =
  let uniquePaths = nubOrd paths
      indexed = mapMaybe (\p -> (p,) <$> M.lookup p (eiByPath ix)) uniquePaths
      rows0 = map (\(p, i) -> (p, eiRows ix V.! i)) indexed
  in case rows0 of
       [] -> LocalDistances V.empty M.empty V.empty
       _  ->
         let models = nubOrd $ map (erModel . snd) rows0
             modelCheck = if length models > 1
                   then error $ "GenerateSimilar.distancesLocal: mixed embedding models in local seriation set: " ++ show models
                   else ()
             pathsV = V.fromList $ map fst rows0
             rowsV = V.fromList $ map snd rows0
             byPath = M.fromList $ zip (V.toList pathsV) [0..]
             localRows = V.imap (oneRow rowsV) rowsV
         in modelCheck `seq` LocalDistances pathsV byPath localRows
 where
  oneRow rowsV i q =
    V.fromList $ sortBy compareNeighbor
      [ (j, d)
      | j <- [0 .. V.length rowsV - 1]
      , j /= i
      , Just d <- [rowDistance q (rowsV V.! j)]
      ]

lookupLocalK :: LocalDistances -> Int -> Path -> [(Path, Double)]
lookupLocalK ld k p
  | k <= 0 = []
  | otherwise =
      case M.lookup p (ldByPath ld) of
        Nothing -> []
        Just i  -> map resolve $ take k $ V.toList $ ldRows ld V.! i
 where
  resolve (j, d) = (ldPaths ld V.! j, d)

-- | Greedily seriate a candidate list by nearest local neighbor.
--
-- The output starts with the seed, then repeatedly scans only the remaining
-- embedded candidates and appends the nearest one. Unembedded candidates are
-- appended afterward in input order.
--
-- This deliberately does not build a complete local distance matrix. Exact
-- greedy seriation still performs O(n^2) dot products, but it only retains the
-- current remaining list, not all pairwise distances.
seriateGreedy :: EmbeddingIndex -> [Path] -> Path -> [Path]
seriateGreedy ix paths seed
  | seed == "" = error "GenerateSimilar.seriateGreedy: empty seed."
  | otherwise =
      case rowByPath ix seed of
        Nothing ->
          error $ "GenerateSimilar.seriateGreedy: seed has no embedding: " ++ T.unpack seed

        Just seedRow ->
          let requested = nubOrd (seed : filter (/= seed) paths)
              (embedded, unembedded) = splitEmbedded ix requested
              models = nubOrd $ map (erModel . snd) embedded
              modelCheck =
                if length models > 1
                  then error $
                    "GenerateSimilar.seriateGreedy: mixed embedding models in local seriation set: " ++
                    show models
                  else ()
              remaining0 = filter ((/= seed) . fst) embedded
              embeddedOrder = seed : go seedRow remaining0
          in modelCheck `seq` embeddedOrder ++ unembedded
 where
  go :: EmbeddingRow -> [(Path, EmbeddingRow)] -> [Path]
  go !_ [] = []
  go !current remaining =
    let (!nextPath, !nextRow, !remaining') = nearestAndRest current remaining
    in nextPath : go nextRow remaining'
splitEmbedded :: EmbeddingIndex -> [Path] -> ([(Path, EmbeddingRow)], [Path])
splitEmbedded ix = foldr step ([], [])
 where
  step p (embedded, unembedded) =
    case rowByPath ix p of
      Just r  -> ((p, r) : embedded, unembedded)
      Nothing -> (embedded, p : unembedded)

nearestAndRest
  :: EmbeddingRow
  -> [(Path, EmbeddingRow)]
  -> (Path, EmbeddingRow, [(Path, EmbeddingRow)])
nearestAndRest _ [] =
  error "GenerateSimilar.nearestAndRest: empty candidate list."
nearestAndRest current ((p0, r0) : rs) =
  let !d0 = distanceOrError current r0
      (!bestP, !bestR, !_bestD, !restRev) =
        foldl' step (p0, r0, d0, []) rs
  in (bestP, bestR, reverse restRev)
 where
  step
    :: (Path, EmbeddingRow, Double, [(Path, EmbeddingRow)])
    -> (Path, EmbeddingRow)
    -> (Path, EmbeddingRow, Double, [(Path, EmbeddingRow)])
  step (!bestP, !bestR, !bestD, !restRev) candidate@(p, r) =
    let !d = distanceOrError current r
    in case compareNeighbor (p, d) (bestP, bestD) of
         LT -> (p, r, d, (bestP, bestR) : restRev)
         _  -> (bestP, bestR, bestD, candidate : restRev)

distanceOrError :: EmbeddingRow -> EmbeddingRow -> Double
distanceOrError a b =
  case rowDistance a b of
    Just d  -> d
    Nothing ->
      error $
        "GenerateSimilar.distanceOrError: mixed embedding models: " ++
        show (erPath a, erModel a) ++ " vs " ++ show (erPath b, erModel b)

--------------------------------------------------------------------------------
-- Similar-link generation

singleShotMaxDistance :: Double
singleShotMaxDistance = 1

-- | Generate a transient “See Also” list for anonymous HTML/text.
--
-- This embeds the supplied text, scans the stored corpus, seriates the hits, and
-- renders a compact list without writing a persistent similar-link fragment.
--
-- Make it easy to generate a HTML list of recommendations for an arbitrary piece of text. This is useful for eg. getting the list of recommendations while writing an annotation, to whitelist links or incorporate into the annotation directly (freeing up slots in the 'similar' tab for additional links). Used in `preprocessMarkdown.hs`.
singleShotRecommendations :: T.Text -> IO T.Text
singleShotRecommendations html = do
  let emptyMetadata  = M.empty :: Metadata
      emptyBacklinks = M.empty :: Backlinks

  -- This is an anonymous query, not a corpus item.
  -- It does not need Metadata or Backlinks context.
  newEmbedding <- embed [] emptyMetadata emptyBacklinks ("", ("", "", "", "", [], [], html))

  edb <- readEmbeddings

  let !ix =
        embeddings2Index $
        map stripEmbedding edb

      hits =
        map fst $
        filter ((< singleShotMaxDistance) . snd) $
        lookupEmbeddingK ix C.bestNEmbeddings newEmbedding

      hitsSorted =
        case hits of
          []    -> []
          h : _ -> seriateGreedy ix hits h

  if null hitsSorted
    then return ""
    else do
      md <- readLinkMetadata
      return (generateMatches md emptyBacklinks True "" html hitsSorted)

similaritemExistsP :: Path -> IO Bool
similaritemExistsP = doesFileExist . fst . getSimilarLink

-- Explicitly drop the named fragments; the next ranking run restores eligible outputs.
expireMatches :: [Path] -> IO ()
expireMatches = mapM_ (removeFile . fst . getSimilarLink)

-- | Render and write the on-disk similar-link fragment for one annotated item.
--
-- The input paths should already be selected and, if desired, seriated.
-- NOTE: for one item at a time: `linkedCandidate` scans the whole backlinks database (`getForwardLinks`). The bulk path
-- (`GenerateSimilar.Rankings`) builds an index once and calls `writeOutMatchWithLinks` directly.
writeOutMatch :: Metadata -> Backlinks -> (Path, [Path]) -> IO ()
writeOutMatch md bdb row@(p, _) = writeOutMatchWithLinks md (linkedCandidate bdb p) row

writeOutMatchWithLinks :: Metadata -> (Path -> Bool) -> (Path, [Path]) -> IO ()
writeOutMatchWithLinks md linked (p, matches) = checkSimilarConfig `seq`
  case M.lookup p md of
      Nothing                  -> return ()
      Just (_, _, _, _, _, _, "") -> return ()
      Just ("", _, _, _, _, _, _) -> return ()
      Just (_, _, _, _, _, _, abst)
        | not (similarFragmentWorthWriting md linked p matches) -> printGreen ("GS.writeOutMatch: skipping " ++ T.unpack p)
        | otherwise -> do
        let similarLinksHtmlFragment = generateMatchesWithLinks md linked False p abst matches
            f = fst $ getSimilarLink p
        writeUpdatedFile "similar" f similarLinksHtmlFragment
        putStrLn $ "Wrote: " ++ T.unpack p ++ " (" ++ f ++ ")"

-- The candidates which will actually be listed for `p`: not itself, not something it links or is linked by, not something its
-- abstract already links, and only annotations with a title & an abstract (the others render as nothing; cf. `generateItem`).
-- Order is kept.
displayedMatches :: Metadata -> (Path -> Bool) -> Path -> T.Text -> [Path] -> [Path]
displayedMatches md linked p abst matches = filter (not . null . generateItem md) (prunedMatches linked p abst matches)

prunedMatches :: (Path -> Bool) -> Path -> T.Text -> [Path] -> [Path]
prunedMatches linked p abst matches = let inAbstract = S.fromList $ extractLinks False abst
                                      in [h | h <- matches, h /= p, not (linked h), S.notMember h inAbstract]

-- Is a 'Similar Links' fragment worth publishing for `p`? The 1 decision shared by the cached writer (`GenerateSimilar.Rankings`)
-- & the direct one (`writeOutMatch`): `p` is a full annotation, and at least `C.minimumSuggestions` suggestions *survive* the
-- exclusions above. (The minimum used to be checked on the candidates before the exclusions, so a fragment could be written
-- with 2, 1 or 0 suggestions: just the heading & the search links.)
similarFragmentWorthWriting :: Metadata -> (Path -> Bool) -> Path -> [Path] -> Bool
similarFragmentWorthWriting md linked p matches = case M.lookup p md of
  Just (title, _, _, _, _, _, abst) | not (T.null title || T.null abst) -> length (displayedMatches md linked p abst matches) >= C.minimumSuggestions
  _ -> False

-- An invalid configuration must stop us before anything is written or cleaned up: eg. with a minimum above the number of
-- neighbors we look up, every output would look ineligible, & be retired.
checkSimilarConfig :: ()
checkSimilarConfig
  | 0 < C.minimumSuggestions && C.minimumSuggestions <= C.bestNEmbeddings = ()
  | otherwise = error $ "GenerateSimilar: invalid configuration: need 0 < minimumSuggestions <= bestNEmbeddings, but they are " ++ show (C.minimumSuggestions, C.bestNEmbeddings)

generateMatches :: Metadata -> Backlinks -> Bool -> Path -> T.Text -> [Path] -> T.Text
generateMatches md bdb singleShot p = generateMatchesWithLinks md (linkedCandidate bdb p) singleShot p

linkedCandidate :: Backlinks -> Path -> Path -> Bool
linkedCandidate bdb target = (`S.member` linked)
 where
  forward = if T.null target then [] else getForwardLinks bdb target
  -- Local essay anchors also identify their source page; external/file
  -- fragments retain their separate annotation identities.
  reverseLinks = maybe [] (concatMap (concatMap forwardCallerKeys . snd)) (M.lookup target bdb)
  linked = S.fromList (forward ++ reverseLinks)

generateMatchesWithLinks :: Metadata -> (Path -> Bool) -> Bool -> Path -> T.Text -> [Path] -> T.Text
generateMatchesWithLinks _ _ _ _ _ [] = ""
generateMatchesWithLinks md linked singleShot p abst matches =
  let matchesPruned = prunedMatches linked p abst matches

      similarItems = filter (not . null) $ map (generateItem md) matchesPruned
      googleScholar = case M.lookup p md of
        Nothing -> []
        Just ("", _, _, _, _, _, _) -> []
        Just (_, _, _, _, _, _, "") -> []
        Just (title, _, _, _, kvs, _, _) ->
          let doi = T.unpack (kvDOI kvs)
              doiEscaped = urlEncode doi
              doiQuery = "doi:" ++ doiEscaped
              title' = T.unpack (simplifiedString title)
              titleQuery = urlEncode $ "\"" ++ title' ++ "\""
              query
                | null title' && not (null doi) = doiQuery
                | null doi && not (T.null title) = titleQuery
                | otherwise = doiQuery ++ "+OR+" ++ titleQuery
              linkMetadataG  = ("", ["backlink-not", "id-not", "link-live-not", "archive-not"], [("link-icon", "alphabet"), ("link-icon-type", "svg")])
              linkMetadataGS = ("", ["backlink-not", "id-not", "link-live-not", "archive-not"], [("link-icon", "google-scholar"), ("link-icon-type", "svg")])
              linkMetadataCP = ("", ["backlink-not", "id-not", "link-live-not", "archive-not"], [("link-icon", "connected-papers"), ("link-icon-type", "svg")])
          in [[Para [Span ("", ["similar-links-search"], [])
                ([ Strong [Str "Search"], Str ": "
                 , Link linkMetadataGS [Str "GS"]
                     (T.pack ("https://scholar.google.com/scholar?q=" ++ query),
                      T.pack "Reverse citations of this paper in Google Scholar")
                 , Str "; "
                 ] ++
                 (if null doi then [] else
                   [ Link linkMetadataCP [Str "CP"]
                       (T.pack ("https://www.connectedpapers.com/api/redirect/doi/" ++ doiEscaped),
                        T.pack ("Connected Papers lookup for DOI ‘" ++ doiEscaped ++ "’."))
                   , Str "; "
                   ]) ++
                 [ Link linkMetadataG [Str "Google"]
                     (T.pack ("https://www.google.com/search?q=" ++ titleQuery),
                      T.pack ("Google search engine hits for ‘" ++ title' ++ "’."))
                 , Str "; "
                 , Link linkMetadataG [Str "site"]
                     (T.pack ("https://www.google.com/search?q=site:gwern.net+-site:gwern.net/metadata/" ++ urlEncode title'),
                      T.pack ("Gwern.net site-wide search hits for ‘" ++ title' ++ "’."))
                 ])]]]

      preface = if singleShot then [] else [Para [Link ("", ["icon-special"], []) [Strong [Str "Similar Links:"]] ("/design#similar-links", "")]]
      linkList = BulletList $ similarItems ++ googleScholar
      pandoc = (if singleShot then id else walk typographyTransformTemporary) $ Pandoc nullMeta $ preface ++ [linkList]
      html = case runPure $ writeHtml5String safeHtmlWriterOptions pandoc of
               Left e -> error $ show e ++ ":" ++ show p ++ ":" ++ show matches ++ ":" ++ show similarItems
               Right output -> output
      similarLinksHtmlFragment =
        if CL.listLength (BulletList similarItems) > 60 || length matchesPruned < 4
          then html
          else "<div class=\"columns\">\n" `T.append` html `T.append` "\n</div>"
  in similarLinksHtmlFragment

generateItem :: Metadata -> Path -> [Block]
generateItem md p2 = case M.lookup p2 md of
  Nothing -> []
  Just ("", _, _, _, _, _, _) -> []
  Just (_, _, _, _, _, _, "") -> []
  Just (t, _, _, _, _, _, _) ->
    [Para
      [Link ("", ["link-annotated", "id-not", "backlink-not"], [])
        [RawInline (Format "html") t] (p2, "")]
    ]

--------------------------------------------------------------------------------
-- Sort-by-magic lists and tags

-- what was the short name suggested for a list of URLs? quick DB letting us look up cached short names:
type ListName = M.Map [Path] T.Text

readListName :: IO ListName
readListName = do
  let p = "metadata/listname.hs"
  exists <- doesFileExist p
  if not exists
    then return M.empty
    else do
      ls <- TIO.readFile p
      -- (`ShowParser`: `read` took minutes & gigabytes on this ~60MB file; it remains the fallback for any other layout)
      return $ if T.null ls then M.empty else M.fromList $ validateListName $
        fromMaybe (read (T.unpack ls) :: [([Path], T.Text)]) (SP.parseAll (SP.list (SP.pair (SP.list SP.string) SP.string)) ls) -- OK: `read` is a `String` API
 where
  validateListName :: [([Path], T.Text)] -> [([Path], T.Text)]
  validateListName l =
    let errors = filter (\(f, g) -> T.null g || null f || any T.null f) l
    in if null errors then l else error ("validateListName: read file failed sanity check: " ++ show errors)

writeListName :: ListName -> IO ()
writeListName = writeUpdatedFile "listname" "metadata/listname.hs" . listNameText

-- | The text of metadata/listname.hs: the same bytes as `ppShow` of the `[([String], String)]` rows, without the detour
-- through `show` & a re-parse (see `ShowParser`).
listNameText :: ListName -> T.Text
listNameText =
  SP.ppValue . SP.List . map (\(fs, nick) -> SP.Tuple [SP.List (map SP.vText (sort fs)), SP.vText nick]) . filter (\(_, nick) -> nick /= "") . M.toList

-- A seriation depends on the seed, the order of unembedded URLs, and the
-- actual vectors of all embedded candidates. Dates and embedded prose do not
-- enter the distance calculation. Invalidate on algorithm changes via version.
type ListSortedMagic = M.Map T.Text [Path]

-- NOTE: the hash is of the `Data.Binary` encoding. For a `Text` that is the same bytes as for the equal `String`
-- when it is pure ASCII (length prefix + UTF-8), so hashes made before #24 stay valid except for the rare
-- non-ASCII path, which is merely a cache miss.
sha256 :: DB.Binary a => a -> T.Text
sha256 = TE.decodeLatin1 . Base16.encode . SHA256.hashlazy . DB.encode

-- Share model/vector fingerprints and path lookup across directory workers.
-- Tuple fields stay lazy, so vectors unused by every request are not hashed.
type SeriationIndex = M.Map Path (Embedding, T.Text)

prepareSeriation :: Embeddings -> SeriationIndex
prepareSeriation es = M.fromList
  [(p, (e, sha256 (model, map castDoubleToWord64 xs))) | e@(p,_,_,model,xs) <- es]

seriationInputs :: SeriationIndex -> Path -> [Path] -> (T.Text, Embeddings)
seriationInputs index seed paths = (key, local)
 where
  ordered = nubOrd (seed : paths)
  found = [(p, M.lookup p index) | p <- ordered]
  key = sha256 [(p, snd <$> entry) | (p,entry) <- found]
  local = [e | (_,Just (e,_)) <- found]

-- The seriation cache, metadata/listsortedmagic.hs: the current format (V3) is a header line, then 1 `show`n `(key, paths)` per line.
-- It is append-only, because a tag-directory run stores thousands of new seriations: V2 (the header, then 1 pretty-printed list)
-- re-read & rewrote the whole cache, ~100MB+ when full, for every single one of them. Still read: V2.
-- Recognized & ignored: V1 (no header; keyed by the unordered set of paths, so it has no safe hits to migrate).
seriationVersion, seriationVersionV2 :: T.Text
seriationVersion   = "SeriationCacheV3\n"
seriationVersionV2 = "SeriationCacheV2\n"

decodeListSortedMagic :: T.Text -> ListSortedMagic
decodeListSortedMagic ls
  | T.null ls = M.empty
  -- 1 entry per line; the first entry for a key wins (as `storeSeriation` never replaces one); a torn final line is skipped:
  | Just rows <- T.stripPrefix seriationVersion ls   = M.fromListWith (\_ old -> old) $ mapMaybe (SP.parseAll seriationRow) (T.lines rows)
  | Just rows <- T.stripPrefix seriationVersionV2 ls = M.fromList $ fromMaybe (read (T.unpack rows)) (SP.parseAll (SP.list seriationRow) rows) -- OK: `read` is a `String` API
  -- V1 begins `[ ( fromList [`: recognize it by that, instead of `read`ing all of a 200MB file to learn that it is of no use:
  | isJust (SP.word "fromList" =<< SP.symbol '(' =<< SP.symbol '[' ls) = M.empty
  | otherwise = case readMaybe (T.unpack ls) :: Maybe [(S.Set Path, [Path])] of -- OK: `read` is a `String` API
      Just _  -> M.empty
      Nothing -> error "GenerateSimilar.readListSortedMagic: unrecognized cache format"
  where seriationRow = SP.pair SP.string (SP.list SP.string)

readListSortedMagic :: IO ListSortedMagic
readListSortedMagic = CM.cd >> readSeriationCache

-- Relative to the site's root. Keep paths relative here so independent
-- processes can exercise the real read/merge/replace protocol in a fixture.
seriationCachePath :: FilePath
seriationCachePath = "metadata/listsortedmagic.hs"

-- What this process last saw of the cache file: (absolute path, size, modification time), whether it can be appended to
-- (ie. is V3 & ends in a newline), & its parsed contents. While the file still matches, `storeSeriation` need not read it again.
seriationCacheSeen :: IORef (Maybe ((FilePath, Integer, UTCTime), Bool, ListSortedMagic))
seriationCacheSeen = unsafePerformIO (newIORef Nothing)
{-# NOINLINE seriationCacheSeen #-}

seriationCacheStamp :: IO (Maybe (FilePath, Integer, UTCTime))
seriationCacheStamp = do
  exists <- doesFileExist seriationCachePath
  if not exists then return Nothing else do
    absolute <- makeAbsolute seriationCachePath
    size     <- getFileSize seriationCachePath
    modified <- getModificationTime seriationCachePath
    return (Just (absolute, size, modified))

readSeriationCache :: IO ListSortedMagic
readSeriationCache = snd <$> readSeriationCacheAppendable

readSeriationCacheAppendable :: IO (Bool, ListSortedMagic)
readSeriationCacheAppendable = do
  stamp <- seriationCacheStamp
  seen  <- readIORef seriationCacheSeen
  case (stamp, seen) of
    (Nothing, _) -> return (False, M.empty)
    (Just now, Just (before, appendable, cache)) | now == before -> return (appendable, cache)
    (Just now, _) -> do
      text <- TIO.readFile seriationCachePath
      let cache      = decodeListSortedMagic text
          appendable = seriationVersion `T.isPrefixOf` text && "\n" `T.isSuffixOf` text
      cache `seq` writeIORef seriationCacheSeen (Just (now, appendable, cache))
      return (appendable, cache)

storeSeriation :: T.Text -> [Path] -> IO [Path]
storeSeriation key paths = withCacheLock $ do
  createDirectoryIfMissing True C.cacheDirectory
  withFile (C.cacheDirectory </> "seriation.lock") AppendMode $ \lockHandle -> do
    hLock lockHandle ExclusiveLock
    (appendable, cache) <- readSeriationCacheAppendable
    case M.lookup key cache of
      Just cached -> return cached
      Nothing -> do
        let row (k, ps) = T.pack (show (k, ps)) `T.append` "\n" -- OK: `show` is a `String` API
            updated     = M.insert key paths cache
        if appendable then TIO.appendFile seriationCachePath (row (key, paths))
          else withTempFile "metadata" "listsortedmagic.tmp" $ \tmp handle -> do -- absent, V1/V2, or torn: write it out afresh as V3
                 TIO.hPutStr handle (T.concat (seriationVersion : map row (M.toList updated)))
                 hClose handle
                 renameFile tmp seriationCachePath
        stamp <- seriationCacheStamp
        writeIORef seriationCacheSeen (fmap (\now -> (now, True, updated)) stamp)
        return paths

sortTagByTopic :: Metadata -> T.Text -> IO [Path]
sortTagByTopic md tag = do
  edb <- readEmbeddings
  let edbDB = M.fromList $ map ((\ (a, b, c, d, e) -> (a, (b, c, d, e))) . stripEmbedding) edb
      mdl = M.filter (\(_, _, _, _, _, tags, abstract) -> tag `elem` tags && abstract /= "") md -- O(n) OK: 1 item's tags
      paths = M.keys mdl
      mdlSorted = filter (\(f, _) -> M.member f edbDB) $
        LinkMetadata.sortItemPathDate $ map (\(f, i) -> (f, (i, ()))) $ M.toList mdl
      newest = fst $ head mdlSorted
  sortDB <- readListSortedMagic
  sortSimilars edb sortDB newest paths

sortSimilarsStartingWithNewestWithTag
  :: ListName
  -> ListSortedMagic
  -> Metadata
  -> T.Text
  -> [(Path, MetadataItem)]
  -> IO [(T.Text, [(Path, MetadataItem)])]
sortSimilarsStartingWithNewestWithTag ldb sortDB md parentTag items = do
  edb <- readEmbeddings
  sortSimilarsStartingWithNewestWithTagEdb edb ldb sortDB md parentTag items


sortSimilarsStartingWithNewestWithTagEdb
  :: Embeddings
  -> ListName
  -> ListSortedMagic
  -> Metadata
  -> T.Text
  -> [(Path, MetadataItem)]
  -> IO [(T.Text, [(Path, MetadataItem)])]
sortSimilarsStartingWithNewestWithTagEdb = sortWithTagPrepared . prepareSeriation

sortWithTagPrepared :: SeriationIndex -> ListName -> ListSortedMagic -> Metadata -> T.Text
                    -> [(Path, MetadataItem)] -> IO [(T.Text, [(Path, MetadataItem)])]
sortWithTagPrepared _ _ _ _ _ [] = return []
sortWithTagPrepared _ _ _ _ _ [a] = return [("", [a])]
sortWithTagPrepared _ _ _ _ _ [a, b] = return [("", [a]), ("", [b])]
sortWithTagPrepared index ldb sortDB md parentTag items = do
  lists <- sortNewestPrepared index md sortDB items
  (result, _) <- foldM (processWithBlacklistAccumulator ldb) ([], []) lists
  return result
 where
  processWithBlacklistAccumulator
    :: ListName
    -> ([(T.Text, [(Path, MetadataItem)])], [T.Text])
    -> [(Path, MetadataItem)]
    -> IO ([(T.Text, [(Path, MetadataItem)])], [T.Text])
  processWithBlacklistAccumulator ldb' (acc, blacklist) fs = do
    let urlList = map fst fs
    suggestion <- case M.lookup (sort urlList) ldb' of
      Just nickname ->
        return nickname

      Nothing -> do
        nicknameNew <- processTitles parentTag blacklist $
          map (\(_, (t, _, _, _, _, _, _)) -> t) fs

        withCacheLock $ do
          ldb'' <- readListName
          case M.lookup (sort urlList) ldb'' of
            Just nickname ->
              return nickname

            Nothing -> do
              let ldb''' = M.insert (sort urlList) nicknameNew ldb''
              writeListName ldb'''
              return nicknameNew

    let newAcc = mergeIntoAccumulator acc (suggestion, fs)
    return (newAcc, blacklist ++ [suggestion])

  mergeIntoAccumulator
    :: [(T.Text, [(Path, MetadataItem)])]
    -> (T.Text, [(Path, MetadataItem)])
    -> [(T.Text, [(Path, MetadataItem)])]
  mergeIntoAccumulator accum (tag, fls) =
    case lookup tag accum of
      Just oldFls -> (tag, oldFls ++ fls) : filter ((/= tag) . fst) accum
      Nothing     -> (tag, fls) : accum

sortSimilarsStartingWithNewest :: Metadata -> ListSortedMagic -> [(Path, MetadataItem)] -> IO [[(Path, MetadataItem)]]
sortSimilarsStartingWithNewest md sortDB items = do
  edb <- readEmbeddings
  sortSimilarsStartingWithNewestEdb edb md sortDB items

sortSimilarsStartingWithNewestEdb
  :: Embeddings
  -> Metadata
  -> ListSortedMagic
  -> [(Path, MetadataItem)]
  -> IO [[(Path, MetadataItem)]]
sortSimilarsStartingWithNewestEdb = sortNewestPrepared . prepareSeriation

sortNewestPrepared :: SeriationIndex -> Metadata -> ListSortedMagic -> [(Path, MetadataItem)]
                   -> IO [[(Path, MetadataItem)]]
sortNewestPrepared _ _ _ [] = return []
sortNewestPrepared _ _ _ [a] = return [[a]]
sortNewestPrepared _ _ _ [a,b] = return [[a,b]]
sortNewestPrepared index md sortDB items = do
  let md' = M.restrictKeys md $ S.fromList [p | (p,_) <- items, M.member p index]
      mdlSorted =
        LinkMetadata.sortItemPathDate $
        map (\(f, i) -> (f, (i, ()))) $
        M.toList md'

  if null mdlSorted
    then return []
    else do
      let paths = M.keys md'
          newest = fst $ head mdlSorted
      pathsSorted <- sortPrepared index sortDB newest paths
      let local = [e | p <- pathsSorted, Just (e,_) <- [M.lookup p index]]
          pathsSorted' = clusterIntoSublist local pathsSorted
      return $ map (`restoreAssoc` items) pathsSorted'
 where
  restoreAssoc :: Eq a => [a] -> [(a, b)] -> [(a, b)]
  restoreAssoc keys list = map (\k -> (k, fromJust $ lookup k list)) keys

processTitles :: T.Text -> [T.Text] -> [T.Text] -> IO T.Text
processTitles _ _ [] = return ""
processTitles parentTag blacklistTags a = do
  let a' = T.take (4096 * 3) $ T.unlines $ [parentTag, T.unwords blacklistTags] ++ take C.maxTitlesForTagGuessing a
  (status, _, mb) <- runShellCommand "./" Nothing "python3" ["static/build/tagguesser.py", T.unpack a']
  case status of
    ExitFailure err -> printRed "tagguesser.py failed!" >> printRed (show err) >> print a' >> return ""
    _ -> return $ (last . T.lines . deleteMany ["'", ".", "The suggested tag is ", "The best tag suggestion is: ", "Best tag: "] .
                   sed "[a-z0-9]\\) " "" . trim . T.pack . U.toString) mb

withCacheLock :: IO a -> IO a
withCacheLock = GL.lock

sortSimilars :: Embeddings -> ListSortedMagic -> Path -> [Path] -> IO [Path]
sortSimilars = sortPrepared . prepareSeriation

sortPrepared :: SeriationIndex -> ListSortedMagic -> Path -> [Path] -> IO [Path]
sortPrepared _ _ _ []    = return []
sortPrepared _ _ _ [a]   = return [a]
sortPrepared _ _ "" _    = error "sortSimilars given an invalid seed!"
sortPrepared index _ _ _ | M.null index = error "sortSimilars given empty embeddings database!"
sortPrepared index sortDB seed paths = do
  let paths' = filter (/= seed) paths
      (newKey, edbLocal) = seriationInputs index seed paths'

  case M.lookup newKey sortDB of
    Just cached ->
      return cached

    Nothing -> do
      let ix = embeddings2Index edbLocal
          paths'' = seriateGreedy ix paths' seed

      CM.cd >> storeSeriation newKey paths''

-- | Some lists, like backlinks, may contain URLs without embeddings. Sort only
-- embedded hits; append unembedded hits in their input order. The seed/target is
-- an anchor and is not returned unless it was already one of the hits.
sortListPossiblyUnembedded :: Embeddings -> ListSortedMagic -> (Path, [Path]) -> IO (Path, [Path])
sortListPossiblyUnembedded [] _ list = error $ "GS.sortListPossiblyUnembedded: passed an empty embedding database; tuple of URLs: " ++ show list
sortListPossiblyUnembedded _ _ x@(_, [_])   = return x
sortListPossiblyUnembedded _ _ x@(_, [_,_]) = return x
sortListPossiblyUnembedded _ _ list@("", _) = error $ "GS.sortListPossiblyUnembedded: passed an empty target URL; tuple of URLs: " ++ show list
sortListPossiblyUnembedded _ _ list@(_, []) = error $ "GS.sortListPossiblyUnembedded: passed an empty relevant-URL list; tuple of URLs: " ++ show list
sortListPossiblyUnembedded edb sortDB x@(seed, hits) =
  let urlsEmbedded = S.fromList $ map (\(u, _, _, _, _) -> u) edb
      hitsEmbedded = filter (`S.member` urlsEmbedded) hits
      hitsUnembedded = filter (`S.notMember` urlsEmbedded) hits
  in if length hitsEmbedded < 4 || seed `S.notMember` urlsEmbedded
       then return x
       else do
         sortedWithSeed <- sortSimilars edb sortDB seed hitsEmbedded
         let sortedHits = filter (/= seed) sortedWithSeed
         return (seed, sortedHits ++ hitsUnembedded)

--------------------------------------------------------------------------------
-- Adjacent-distance clustering of already-seriated lists

pairwiseDistance :: [Double] -> [Double] -> Double
pairwiseDistance [] _ = error "Empty list passed to pairwiseDistance"
pairwiseDistance _ [] = error "Empty list passed to pairwiseDistance"
pairwiseDistance a b = cosineDistance (normalizeVector "pairwiseDistance/a" $ VU.fromList a)
                                      (normalizeVector "pairwiseDistance/b" $ VU.fromList b)

pairwiseDistanceEmbedding :: Embedding -> Embedding -> Double
pairwiseDistanceEmbedding a b = pairwiseDistance (last5 a) (last5 b)

-- | Adjacent distances in a seriated list. The Int is the split position after
-- the left item of the adjacent pair.
adjacentDistances :: EmbeddingIndex -> [Path] -> [(Double, Int)]
adjacentDistances ix ps = catMaybes $ zipWith gap [1..] (zip ps (drop 1 ps))
 where
  gap splitAtIndex (a, b) = do
    ra <- rowByPath ix a
    rb <- rowByPath ix b
    d <- rowDistance ra rb
    return (d, splitAtIndex)

-- Backwards-compatible name. It now reports adjacent, not all-pairs, distances.
pairwiseDistances :: [(Path, Embedding)] -> [(Double, Path)]
pairwiseDistances xs = catMaybes $ zipWith f xs (drop 1 xs)
 where
  f (fp1, e1) (_, e2) = Just (pairwiseDistanceEmbedding e1 e2, fp1)

splitAtIndices :: [Int] -> [a] -> [[a]]
splitAtIndices [] xs = [xs]
splitAtIndices (i:is) xs = firstPart : splitAtIndices (map (subtract i) is) remaining
 where
  (firstPart, remaining) = splitAt i xs

mergeSingletons :: [[a]] -> [[a]]
mergeSingletons []   = []
mergeSingletons [[]] = []
mergeSingletons [x]  = [x]
mergeSingletons (x:y:xs)
  | length x < 2 = mergeSingletons ((x ++ y) : xs)
  | otherwise    = x : mergeSingletons (y : xs)

clusterIntoSublist :: Embeddings -> [Path] -> [[Path]]
clusterIntoSublist [] x  = error $ "clusterIntoSubList: passed empty embedding database for arguments " ++ show x
clusterIntoSublist _ []  = [[]]
clusterIntoSublist _ [a] = [[a]]
clusterIntoSublist es list =
  let k = 1 `max` (round (sqrt (fromIntegral $ length list :: Double)) - 1)
  in if k == 1
       then [list]
       else
         let wanted = S.fromList list
             edbLocal = filter (\(p, _, _, _, _) -> p `S.member` wanted) es
             ix = embeddings2Index edbLocal
             gapsDescending = sortOn (Down . fst) $ adjacentDistances ix list
             splitPoints = sort $ map snd $ take k gapsDescending
         in mergeSingletons $ splitAtIndices splitPoints list

--------------------------------------------------------------------------------
-- Tests

-- testing: run in Test.hs. 'generateSimilarTestSuite' does simple toy checks of
-- exact nearest-neighbor ordering, model separation, bounded top-𝑘 retention,
-- global top-𝑘 cache lookup, complete local distance caches, and greedy seriation
-- on a tiny deterministic embedding database.
-- It deliberately avoids '/metadata/embeddings.bin', metadata IO, backlink IO,
-- OpenAI API calls, and HTML rendering.
--
-- Fatally errors out if any tests fail.
generateSimilarTestSuite :: IO ()
generateSimilarTestSuite = do
  let failures = generateSimilarTestFailures
  if null failures
    then printGreen "GenerateSimilar: all tests passed."
    else error  $ "GenerateSimilar tests failed:\n" ++ unlines (map ("- " ++) failures)

generateSimilarTestFailures :: [String]
generateSimilarTestFailures =
  [ name
  | (name, ok) <- generateSimilarTest
  , not ok
  ]

generateSimilarTest :: [(String, Bool)]
generateSimilarTest =
  [ ("toy test paths are not blacklisted",
      all (not . C.blackList) [toyA, toyB, toyC, toyD, toyOtherModel])

  , ("'embeddings2Index' drops empty paths and empty vectors",
      indexSize toyIndex == 4)

  , ("'lookupPathK' excludes self and returns ascending cosine distances",
      neighborsNear
        (lookupPathK toyIndex 10 toyA)
        [(toyB, 0.2), (toyC, 1.0), (toyD, 2.0)])

  , ("'lookupPathK' respects 𝑘",
      neighborsNear
        (lookupPathK toyIndex 2 toyA)
        [(toyB, 0.2), (toyC, 1.0)])

  , ("'lookupPathK' with 𝑘 ≤ 0 returns no results",
      null (lookupPathK toyIndex 0 toyA))

  , ("'lookupPathK' missing query path returns no results",
      null (lookupPathK toyIndex 10 toyMissing))

  , ("'lookupEmbeddingK' supports anonymous query embeddings",
      neighborsNear
        (lookupEmbeddingK toyIndex 10 (toyEmbedding toyQuery toyModel [1, 0]))
        [(toyA, 0.0), (toyB, 0.2), (toyC, 1.0), (toyD, 2.0)])

  , ("'lookupEmbeddingK' excludes same-path candidate",
      neighborsNear
        (lookupEmbeddingK toyIndex 10 (toyEmbedding toyA toyModel [1, 0]))
        [(toyB, 0.2), (toyC, 1.0), (toyD, 2.0)])

  , ("'findN' applies distance threshold",
      findN toyIndex 10 1 (Just 0.5) (toyEmbedding toyA toyModel [1, 0]) ==
        (toyA, [toyB]))

  , ("'distancesIndexK' and 'lookupK' agree with 'lookupPathK'",
      neighborsNear
        (lookupK (distancesIndexK 2 toyIndex) 10 toyA)
        [(toyB, 0.2), (toyC, 1.0)])

  , ("'distancesK' works from serialized embeddings",
      neighborsNear
        (lookupK (distancesK 2 toyEmbeddingsWithInvalid) 10 toyA)
        [(toyB, 0.2), (toyC, 1.0)])

  , ("TopK keeps only the best 𝑘 candidates",
      topKToList
        (insertTopK 2 (toyC, 3.0) $
         insertTopK 2 (toyA, 1.0) $
         insertTopK 2 (toyB, 2.0)
         emptyTopK)
      == [(toyA, 1.0), (toyB, 2.0)])

  , ("TopK keeps at most 𝑘 when the limit is lowered & the new candidate loses",
      map (\k -> topKToList (insertTopK k (toyC, 9.0) $ insertTopK 3 (toyC, 3.0) $ insertTopK 3 (toyA, 1.0) $ insertTopK 3 (toyB, 2.0) emptyTopK)) [3, 2, 1, 0, -1]
      == [[(toyA, 1.0), (toyB, 2.0), (toyC, 3.0)], [(toyA, 1.0), (toyB, 2.0)], [(toyA, 1.0)], [], []])

  , ("TopK keeps at most 𝑘 when the limit is lowered & the new candidate wins",
      topKToList (insertTopK 2 (toyC, 0.5) $ insertTopK 3 (toyC, 3.0) $ insertTopK 3 (toyA, 1.0) $ insertTopK 3 (toyB, 2.0) emptyTopK)
      == [(toyC, 0.5), (toyA, 1.0)])

  , ("TopK tie-breaks deterministically by path",
      topKToList
        (insertTopK 2 (toyB, 1.0) $
         insertTopK 2 (toyA, 1.0)
         emptyTopK)
      == [(toyA, 1.0), (toyB, 1.0)])

  , ("mixed model rows are not compared",
      case (rowByPath toyMixedModelIndex toyA, rowByPath toyMixedModelIndex toyOtherModel) of
        (Just a, Just b) -> isNothing (rowDistance a b)
        _                -> False)

  , ("'lookupPathK' excludes candidates from other embedding models",
      toyOtherModel `notElem` map fst (lookupPathK toyMixedModelIndex 10 toyA))

  , ("'distancesLocal' drops missing paths and is complete over local embedded paths",
      neighborsNear
        (lookupLocalK toyLocalDistances 10 toyA)
        [(toyB, 0.2), (toyC, 1.0), (toyD, 2.0)])

  , ("'lookupLocalK' respects 𝑘",
      neighborsNear
        (lookupLocalK toyLocalDistances 1 toyA)
        [(toyB, 0.2)])

  , ("'lookupLocalK' missing local path returns no results",
      null (lookupLocalK toyLocalDistances 10 toyMissing))

  , ("seriation key distinguishes seeds and unembedded input order",
      let key seed ps = fst $ seriationInputs (prepareSeriation toyEmbeddings) seed ps
      in key toyA [toyB, toyMissing, toyQuery] /= key toyB [toyA, toyMissing, toyQuery]
         && key toyA [toyB, toyMissing, toyQuery] /= key toyA [toyB, toyQuery, toyMissing])

  , ("seriation key includes model, vector changes and newly embedded candidates",
      let key extra = fst $ seriationInputs (prepareSeriation $ toyEmbeddings ++ extra) toyA [toyB, toyMissing]
          row p m xs = [toyEmbedding p m xs]
      in all ((/= key []) . key) [row toyB toyOtherModelName [0.8,0.6],
                                  row toyB toyModel [0.1,0.9], row toyMissing toyModel [1,0]]
         && key [] == key (row toyQuery toyModel [1,0]))

  , ("legacy seriation keys are cold; current keys round-trip",
      M.null (decodeListSortedMagic $ T.pack $ show [(S.fromList [toyA,toyB], [toyB,toyA])]) && -- OK: `show`n test fixture
      M.null (decodeListSortedMagic $ T.pack $ ppShow [(S.fromList [toyA,toyB], [toyB,toyA])]) && -- OK: `show`n test fixture
      decodeListSortedMagic (seriationVersionV2 `T.append` T.pack (ppShow [("abc" :: String, [toyB,toyA])])) -- OK: `show`n test fixture
        == M.fromList [("abc", [toyB,toyA])] &&
      -- V3: 1 row per line; the first row for a key wins; a torn final row is skipped
      decodeListSortedMagic (seriationVersion `T.append` T.pack (unlines [show ("abc" :: String, [toyB,toyA]), show ("d\"e\n" :: String, [toyA]), show ("abc" :: String, [toyA])] ++ "(\"torn\",[\"/a")) -- OK: `show`n test fixture
        == M.fromList [("abc", [toyB,toyA]), ("d\"e\n", [toyA])])

  , ("embeddings database round-trips, and the pre-#24 `String` encoding is still read (non-ASCII included)",
      let es = toyEmbedding "https://example.com/Erdős–Rényi" "modèle" [0.5, -1] : toyEmbeddings
          legacy = [(T.unpack p, age, T.unpack doc, T.unpack model, xs) | (p, age, doc, model, xs) <- es]
      in decodeEmbeddings (encodeEmbeddings es) == Right es
         && decodeEmbeddings (DB.encode legacy) == Right es
         && decodeEmbeddings (encodeEmbeddings []) == Right [])

  , ("incremental top-k equals full lookup after non-reciprocal insert, move, delete and model change",
      let unit deg = [cos (deg*pi/180), sin (deg*pi/180)]
          base = [toyEmbedding p toyModel (unit d) | (p,d) <- [(toyA,22),(toyB,-1),(toyD,90)]]
          insert = toyEmbedding toyC toyModel (unit 0) : base
          moved = insert ++ [toyEmbedding toyC toyModel (unit 89)]
          removed = filter (\(p,_,_,_,_) -> p /= toyB) insert
          otherModel = insert ++ [toyEmbedding toyC toyOtherModelName (unit 0)]
          compareBatch (prev, next) =
            let ix = embeddings2Index prev
                ix' = embeddings2Index next
                refresh = incrementalLookups 1 ix' (corpusStamp ix) (corpusStamp ix')
            in all (\q -> refresh q (lookupPathK ix 1 q <$ rowByPath ix q) == lookupPathK ix' 1 q)
                   (M.keys $ eiByPath ix')
          fresh = embeddings2Index insert
      in map fst (lookupPathK fresh 1 toyA) == [toyC] && map fst (lookupPathK fresh 1 toyC) == [toyB]
          && all compareBatch [(base,insert), (insert,moved), (insert,removed), (insert,otherModel)])

  , ("'seriateGreedy' starts with seed, walks nearest local neighbors, deduplicates, and appends unembedded paths",
      seriateGreedy toyIndex [toyD, toyMissing, toyC, toyB, toyA, toyB] toyA ==
        [toyA, toyB, toyC, toyD, toyMissing])
  ]

toyModel, toyOtherModelName :: T.Text
toyModel          = "generate-similar-test-model"
toyOtherModelName = "generate-similar-test-other-model"

toyA, toyB, toyC, toyD :: Path
toyA = "/doc/unit-test/generate-similar/a"
toyB = "/doc/unit-test/generate-similar/b"
toyC = "/doc/unit-test/generate-similar/c"
toyD = "/doc/unit-test/generate-similar/d"

toyOtherModel, toyMissing, toyQuery, toyEmptyVector :: Path
toyOtherModel = "/doc/unit-test/generate-similar/other-model"
toyMissing    = "/doc/unit-test/generate-similar/missing"
toyQuery       = "/doc/unit-test/generate-similar/query"
toyEmptyVector = "/doc/unit-test/generate-similar/empty-vector"

toyEmbedding :: Path -> T.Text -> [Double] -> Embedding
toyEmbedding p model xs = (p, 0, "", model, xs)

-- Geometry:
--
-- toyA = ( 1.0, 0.0)
-- toyB = ( 0.8, 0.6), already unit length
-- toyC = ( 0.0, 1.0)
-- toyD = (−1.0, 0.0)
--
-- So distances from toyA are:
--
-- toyB: 1 − 0.8 = 0.2
-- toyC: 1 − 0.0 = 1.0
-- toyD: 1 − (−1) = 2.0
toyEmbeddings, toyEmbeddingsWithInvalid :: Embeddings
toyEmbeddings =
  [ toyEmbedding toyA toyModel [1.0, 0.0]
  , toyEmbedding toyB toyModel [0.8, 0.6]
  , toyEmbedding toyC toyModel [0.0, 1.0]
  , toyEmbedding toyD toyModel [-1.0, 0.0]
  ]
toyEmbeddingsWithInvalid =
  toyEmbeddings ++
  [ toyEmbedding "" toyModel [1.0, 0.0]
  , toyEmbedding toyEmptyVector toyModel []
  ]

toyIndex, toyMixedModelIndex :: EmbeddingIndex
toyIndex =
  embeddings2Index toyEmbeddingsWithInvalid
toyMixedModelIndex =
  embeddings2Index $
    toyEmbeddings ++
    [ toyEmbedding toyOtherModel toyOtherModelName [1.0, 0.0] ]

toyLocalDistances :: LocalDistances
toyLocalDistances =
  distancesLocal toyIndex [toyA, toyC, toyMissing, toyB, toyD]

neighborsNear :: [(Path, Double)] -> [(Path, Double)] -> Bool
neighborsNear observed expected =
  map fst observed == map fst expected &&
  length observed == length expected &&
  and (zipWith near (map snd observed) (map snd expected))

near :: Double -> Double -> Bool
near a b =
  abs (a - b) <= 1e-12

