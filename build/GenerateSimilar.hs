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

A 'Count' requests at least one neighbor. Use 'mkCount' to check a signed
input. A query can return fewer neighbors, including none. 'indexSize'
and 'tkSize' therefore return 'Natural'.

Use 'lookupPathK' when the query URL/path is already in the index:

@
lookupPathK :: EmbeddingIndex -> Count -> Path -> [(Path, Double)]
@

Use 'lookupEmbeddingK' when the query is an anonymous or newly generated
embedding that may not be in the index:

@
lookupEmbeddingK :: EmbeddingIndex -> Count -> Embedding -> [(Path, Double)]
@

Use 'distancesK' or 'distancesIndexK' only when a reusable top-𝑘 cache is wanted:

@
distancesK      :: Count -> Embeddings -> Distances
distancesIndexK :: Count -> EmbeddingIndex -> Distances
lookupK         :: Distances -> Count -> Path -> [(Path, Double)]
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
prepareSeriation
sortWithTagPrepared
sortNewestPrepared
sortPrepared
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

'embed' reuses an existing embedding only for the same model, dimensions and complete input,
otherwise it calls 'oaAPIEmbed'.

'oaAPIEmbed' shells out to @static/build/embed.py@, which handles API access and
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

module GenerateSimilar (module GenerateSimilar, module GenerateSimilar.TopK) where

import Text.Pandoc (Block(BulletList, Para), Format(..), Inline(Link, RawInline, Span, Str, Strong), Pandoc(..), def, nullMeta, pandocExtensions, readerExtensions, readHtml, runPure, writeHtml5String)
import Text.Pandoc.Walk (walk)

import qualified Data.Text as T (Text, append, concat, intercalate, isPrefixOf, isSuffixOf, length, lines, null, pack, strip, stripPrefix, take, unlines, unpack, unwords, replace)
import qualified Data.Text.Encoding as TE (decodeLatin1)
import qualified Data.Text.IO as TIO (putStrLn, appendFile, hPutStr, readFile)

import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (unless, foldM)
import qualified Crypto.Hash.SHA256 as SHA256 (hashlazy)
import qualified Data.ByteString.Base16 as Base16 (encode)
import GHC.Float (castDoubleToWord64)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Binary as DB (Binary, encode)
import BinaryCache (decodeExact, readUsing)
import qualified Data.ByteString.Lazy as BL (ByteString, isPrefixOf, stripPrefix, hPut)
import Data.List (foldl', sort, sortBy, sortOn)
import qualified Data.Map.Strict as M (null, findWithDefault, fromListWith, keysSet, differenceWith, difference, elems, empty, filter, insert, keys, lookup, fromList, member, restrictKeys, toList, Map, filterWithKey, withoutKeys)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (listToMaybe, catMaybes, fromMaybe, isJust, isNothing, mapMaybe, maybeToList)
import Data.Time.Clock (UTCTime)
import Data.Ord (Down(..))
import qualified Data.Set as S (empty, insert, fromList, member, notMember, Set, union, map)
import qualified Data.Vector as V (empty, fromList, imap, length, null, toList, (!), Vector)
import qualified Data.Vector.Unboxed as VU (toList, ifoldl', fromList, length, map, null, unsafeIndex, Vector)
import GHC.IO.Handle.Lock (LockMode(ExclusiveLock), hLock)
import Numeric.Natural (Natural)
import System.Directory (createDirectoryIfMissing, doesFileExist, getFileSize, getModificationTime, makeAbsolute)
import System.Exit (ExitCode(ExitFailure))
import System.FilePath ((</>), takeBaseName)
import System.IO (IOMode(AppendMode), withFile)
import System.IO.Unsafe (unsafePerformIO)

import System.GlobalLock as GL (lock)

import Count (Count, countValue, mkCount, nextCount, one, queryLimit)
import GenerateSimilar.Limits (RankingLimits, minimumCount, validDistance, distanceCutoff)
import qualified GenerateSimilar.Checked as Checked
import GenerateSimilar.TopK (TopK, compareNeighbor, emptyTopK, insertTopK, tkSize, tkWorst, topKBy, topKToList)
import qualified GenerateSimilar.TopK as TK (scanTopK)
import qualified ShowParser as SP (parseAll, list, pair, string, symbol, word)
import LinkBacklink (Backlinks, callersOf, forwardCallerKeys, FragmentKind(Similar), fragmentFile, fragmentFor)
import qualified Columns as CL (listLength)
import LinkMetadata (readLinkMetadata)
import qualified LinkMetadata
import LinkMetadataTypes (Metadata, MetadataItem, Path, Recency(..), hasAbstract, metadataRecency, metadataRows)
import qualified Metadata.Calendar as Calendar (renderDate, parseDate, startOfPeriod)
import Metadata.Author (authorsTruncateString)
import Query (extractLinks, extractURLsAndAnchorTooltips)
import Typography (typographyTransformTemporary)
import URLParts (dropFragment, splitFragment)
import Utils (publishFile, escapeBareAmpersands, urlEncodeT, tshowPretty, runShell, readMaybeT, errorT, tshow, outputText, anyPrefixT, deleteMany, kvDOI, printRed, safeHtmlWriterOptions, sed, simplifiedDoc, simplifiedString, trim, writeUpdatedFile, printGreen)

import qualified Config.GenerateSimilar as C (minTagAuto, cacheDirectory, bestNEmbeddings, blackList, embeddingsPath, maxDistance, maxTitlesForTagGuessing, maximumLength, minimumSuggestions, rankingLimits)
import qualified Config.Misc as CM (cd, todayDay)
import Boundary (fileT, readT)
import Annotation.Probe (ProbeResult(..), runProbe)
import Metadata.LinkKey (LinkKey, pageKey, toKey)

--------------------------------------------------------------------------------
-- Public embedding storage type

-- | Serialized embedding record.
type Embedding = Checked.Embedding
type Embeddings = [Embedding]

-- | Drop bulky/debug metadata, but keep the model ID: cross-model distances are
-- meaningless, and preserving the model lets the exact-scan code enforce that.
stripEmbedding :: Embedding -> Embedding
stripEmbedding (url, _, _, model, vec) = (url, 0, "", model, vec)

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
      eE <- readUsing decodeEmbeddings p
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
  Just body -> decodeExact body
  Nothing | "GwernNetEmbeddings" `BL.isPrefixOf` bs -> Left "unknown embeddings format"
          | otherwise -> map fromLegacy <$> decodeExact bs
 where
  fromLegacy :: (String, Integer, String, String, [Double]) -> Embedding
  fromLegacy (p, age, doc, model, vec) = (T.pack p, age, T.pack doc, T.pack model, vec) -- OK: the legacy on-disk format is `String`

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
  -- Remember the first nonempty dimension per model. A malformed merge
  -- must fail before writeEmbeddings replaces a usable database.
  bad = check M.empty (0 :: Int) es
  check _ _ [] = []
  check dims !i ((p, _, _, model, xs):rest)
    | T.null p = problem "empty path"
    | null xs = next dims
    | not (validEmbedding xs) = problem "invalid squared norm"
    | otherwise = case M.lookup model dims of
        Nothing -> next (M.insert model n dims)
        Just expected
          | n == expected -> next dims
          | otherwise -> problem $ "dimension mismatch for " ++ show model ++
                                   ": expected " ++ show expected ++ ", got " ++ show n
   where
    n = length xs
    next d = check d (i+1) rest
    problem reason = (i,p,reason) : next dims

-- Empty legacy rows are ignored by embeddings2Index. Fresh service results
-- must be usable. Finite components alone do not rule out norm overflow.
validEmbedding :: [Double] -> Bool
validEmbedding = Checked.validEmbedding

validSquaredNorm :: Double -> Bool
validSquaredNorm = Checked.validSquaredNorm

-- called in 'app/Command/GenerateSimilarLinks.hs'
writeEmbeddings :: Embeddings -> IO ()
writeEmbeddings es = do
   let !es'checked = validateEmbeddings "<writeEmbeddings>" es
   publishFile "hakyll-embeddings" C.embeddingsPath
     (\h -> BL.hPut h (encodeEmbeddings es'checked)) $ \tmp -> do
       rows <- readEmbeddingsPath tmp
       unless (rows == es'checked) $ error "Embeddings corrupted! Not writing out."

-- | Remove embeddings without a corresponding metadata entry.
-- This generally means that it is a 'stale' embedding, corresponding to an outdated
-- URL, and so is a false positive or bloating the embeddings database.
pruneEmbeddings :: Metadata -> Embeddings -> Embeddings
pruneEmbeddings md edb = M.elems (M.filterWithKey (\p _ -> toKey p `M.member` md) (Checked.mergedByPath edb))

missingEmbeddings :: Metadata -> Embeddings -> [(Path, MetadataItem)]
missingEmbeddings md edb =
  metadataRows $ M.withoutKeys (M.filter (\(_, _, _, _, _, _, abst) -> hasAbstract abst) md) embedded
  where embedded = S.map toKey $ M.keysSet $ Checked.usableByPath edb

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
-- Classify once at the metadata boundary. An empty key represents an
-- anonymous draft and must never act as a prefix matching every link.
data EmbeddingSubject = AnonymousDraft | WholeDocument Path | SectionTarget Path T.Text

embeddingSubject :: Path -> EmbeddingSubject
embeddingSubject "" = AnonymousDraft
embeddingSubject url = case splitFragment url of
  (base,"") -> WholeDocument base
  (base,fragment) -> SectionTarget base fragment

selfReference :: EmbeddingSubject -> Path -> Bool
selfReference AnonymousDraft _ = False
selfReference (WholeDocument base) u = dropFragment u == base
selfReference (SectionTarget base fragment) u = u == base <> fragment

-- Whole documents aggregate their target groups. A section receives only
-- citations to that exact fragment, even when other sections share its base.
subjectCallers :: Backlinks -> EmbeddingSubject -> [LinkKey]
subjectCallers _ AnonymousDraft = []
subjectCallers db (WholeDocument base) = callersOf db (toKey base)
subjectCallers db (SectionTarget base fragment) = callersOf db (toKey (base <> fragment))

formatDoc :: (Path, MetadataItem) -> T.Text
formatDoc (path,mi) = formatSubject (embeddingSubject path) mi

formatSubject :: EmbeddingSubject -> MetadataItem -> T.Text
formatSubject subject mi@(t, aut, dt, _, _, tags, abst) =
  let path = case subject of
        AnonymousDraft -> ""
        WholeDocument base -> base
        SectionTarget base fragment -> base <> fragment
      -- A missing modification date falls back to the issued date on
      -- scraped pages. Do not describe that fallback as an update.
      dateModified = case metadataRecency path mi of
        Just (EssayModified day) | Right issued <- Calendar.parseDate dt
                                 , Calendar.startOfPeriod day > Calendar.startOfPeriod issued ->
          "; updated " <> Calendar.renderDate day
        _ -> ""
      document = T.replace "\n" "\n\n" $ T.unlines
        [ (if t == "" then "" else "'" <> t <> "'" <>
             case subject of
               AnonymousDraft -> ""
               _ | "/" `T.isPrefixOf` path -> " (https://gwern.net" <> path <> ")"
                 | otherwise -> " (" <> path <> ")") <>
          (if aut == "" || aut == "N/A" then "" else ", by " <> authorsTruncateString aut) <>
          (if dt == "" then "." else " (" <> T.take 4 dt <> dateModified <> ").")
        , if null tags then "" else "Keywords: " <> T.intercalate ", " tags <> "."
        , deleteMany ["\n[]\n", "<hr>"] abst
        ]
      parsedEither =
        let parsed = runPure $ readHtml def{readerExtensions = pandocExtensions} document
        in case parsed of
             Left e -> errorT $ "Failed to parse HTML document into Pandoc AST: error: " <> tshow e <>
                               " : " <> tshow mi <> " : " <> document
             Right p -> p
      documentURLs = filter
        (\(u, _) -> not (selfReference subject u) && anyPrefixT u ["/", "http"])
        $ extractURLsAndAnchorTooltips parsedEither
      documentURLsText =
        if null documentURLs
          then ""
          else "\nReferences:\n\n" `T.append` T.unlines
            (map
              (\(n, (url, titles)) ->
                 tshow (countValue n) `T.append` ". " `T.append` url `T.append` " " `T.append` T.intercalate ", " titles)
              $ zip (iterate nextCount one) documentURLs)
      plainText = simplifiedDoc parsedEither `T.append` documentURLsText
      gptPlainText = T.take (queryLimit C.maximumLength) $ T.strip plainText
  in gptPlainText

-- Match the request made by embed.py. The URL, when present in formatDoc,
-- and reverse citations are part of the input. Renames alone prove nothing.
data EmbeddingInput = EmbeddingInput T.Text Int T.Text

embeddingInput :: Metadata -> Backlinks -> (Path, MetadataItem) -> EmbeddingInput
embeddingInput mdb bdb (path,mi) =
  let subject = embeddingSubject path
      citation caller = listToMaybe
        ["\"" <> title <> "\"" <> (if T.null author then "" else ", " <> authorsTruncateString author)
         <> (if T.null date then "" else " (" <> T.take 4 date <> ")")
        | key <- forwardCallerKeys caller
        , Just (title,author,date,_,_,_,_) <- [M.lookup key mdb]
        , not (T.null (T.strip title))]
      citations = nubOrd $ mapMaybe citation $ subjectCallers bdb subject
      suffix = case citations of
        [] -> ""
        _ -> "\n\nReverse citations:\n\n- " <> T.intercalate "\n- " citations
  in EmbeddingInput "text-embedding-3-large" 512 (formatSubject subject mi <> suffix)

embed :: Embeddings -> Metadata -> Backlinks -> (Path, MetadataItem) -> IO Embedding
embed = embedWith oaAPIEmbed

embedWith :: (Path -> T.Text -> IO (T.Text, [Double]))
          -> Embeddings -> Metadata -> Backlinks -> (Path, MetadataItem) -> IO Embedding
embedWith fetch edb mdb bdb i@(path, _) =
  case [ (path,day,doc,model,xs) | (_,day,text,m,xs) <- edb,
         m == model, text == doc, usable xs ] of
    old:_ -> pure old
    [] -> do
      (actual, vector) <- fetch path doc
      if actual /= model || not (usable vector)
        then errorT $ "embed: unexpected model or vector for " <> path
        else do
          today <- CM.todayDay
          pure (path, today, doc, model, vector)
  where
    EmbeddingInput model dimensions doc = embeddingInput mdb bdb i
    usable xs = length xs == dimensions && validEmbedding xs

-- | Shell out to static/build/embed.py for the API request + JSON processing.
oaAPIEmbed :: Path -> T.Text -> IO (T.Text, [Double])
oaAPIEmbed p doc = do
  (status, stderr, mb) <- runShell "static/build/embed.py" [doc] -- plain text: embed.py does the JSON serialization
  case status of
    ExitFailure err ->
      errorT $ "Exit Failure: " <> T.intercalate " ::: "
        [ tshow (T.length doc)
        , doc
        , tshowPretty status
        , tshowPretty err
        , tshowPretty mb
        , tshow stderr
        ]
    _ -> do
      let results = T.lines $ outputText mb
      case results of
        [] -> errorT $ "Failed to read any embed.py output at all for the path: " <> p <>
                      "\n" <> tshow (T.length doc) <> "\n" <> doc <>
                      "\n" <> outputText mb <> "\n" <> tshow stderr
        (modelType:latents) ->
          case readMaybeT (T.unlines latents) :: Maybe [Double] of
            Nothing -> errorT $ "Failed to read embed.py's generated embeddings? " <>
                               "\n" <> tshow (T.length doc) <> "\n" <> doc <>
                               "\n" <> outputText mb <> "\n" <> tshow stderr
            Just embedding
              | validEmbedding embedding -> return (modelType, embedding)
              | otherwise -> errorT $ "GenerateSimilar.oaAPIEmbed: invalid embedding norm for " <> p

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

-- | Build the normalized in-memory vector index used by all exact lookup code.
--
-- Duplicate paths are collapsed by 'Map' insertion. Empty paths and empty
-- vectors are ignored. Each retained vector is normalized exactly once.
embeddings2Index :: Embeddings -> EmbeddingIndex
embeddings2Index es =
  let deduped = map Checked.embedding (M.elems (Checked.usableByPath es))
      rows = V.fromList $ map embeddingToRow deduped
      byPath = M.fromList $ zip (map erPath $ V.toList rows) [0..]
  in if V.null rows
       then error "GenerateSimilar.embeddings2Index: no non-empty embeddings."
       else EmbeddingIndex rows byPath

embeddingToRow :: Embedding -> EmbeddingRow
embeddingToRow (p, age, _, model, xs) =
  let v = VU.fromList xs
  in EmbeddingRow p age model (normalizeVector p v)

indexSize :: EmbeddingIndex -> Natural
indexSize = fromIntegral . V.length . eiRows

rowByPath :: EmbeddingIndex -> Path -> Maybe EmbeddingRow
rowByPath ix p = do
  i <- M.lookup p (eiByPath ix)
  let rows = eiRows ix
  if i < 0 || i >= V.length rows then Nothing else Just (rows V.! i)

rowDistance :: EmbeddingRow -> EmbeddingRow -> Maybe Double
rowDistance a b
  | erModel a /= erModel b = Nothing
  | VU.length (erVec a) /= VU.length (erVec b) =
      errorT $ "GenerateSimilar.rowDistance: dimension mismatch for " <> erPath a <>
              " and " <> erPath b <> ": " <> tshow (VU.length $ erVec a) <>
              " /= " <> tshow (VU.length $ erVec b)
  | otherwise =
      let !d = cosineDistance (erVec a) (erVec b)
      in Just d

-- | Look up the nearest embedded corpus items to an existing path.
--
-- Returns ascending cosine distances. Missing query paths return the empty list.
-- Candidates blacklisted by 'C.blackList' are excluded.
lookupPathK :: EmbeddingIndex -> Count -> Path -> [(Path, Double)]
lookupPathK ix k p = case rowByPath ix p of
  Nothing -> []
  Just q  -> nearestRowKWith (not . C.blackList) ix k q

embeddingQueryVector :: Embedding -> (Path, T.Text, VU.Vector Double)
embeddingQueryVector (p, _, _, model, xs) = (p, model, normalizeVector p $ VU.fromList xs)

normalizeVector :: Path -> VU.Vector Double -> VU.Vector Double
normalizeVector p v
  | VU.null v = error $ "GenerateSimilar.normalizeVector: empty vector for " ++ show p
  | not (validSquaredNorm n2) = error $ "GenerateSimilar.normalizeVector: invalid squared norm " ++ show n2 ++ " for " ++ show p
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
distancesK :: Count -> Embeddings -> Distances
distancesK k = distancesIndexK k . embeddings2Index

-- | Build a reusable global top-𝑘 cache from an in-memory index.
--
-- This stores only the nearest @k@ neighbors per path. It is not a full
-- pairwise distance matrix and should not be used when a complete local graph
-- is required.
distancesIndexK :: Count -> EmbeddingIndex -> Distances
distancesIndexK k ix = Distances $ M.fromList $ map oneRow $ V.toList $ eiRows ix
 where
  oneRow q = (erPath q, V.fromList $ nearestRowKWith (not . C.blackList) ix k q)

lookupK :: Distances -> Count -> Path -> [(Path, Double)]
lookupK (Distances m) k p = maybe [] (take (queryLimit k) . V.toList) $ M.lookup p m

-- | Exact k-NN lookup for a query embedding, which need not already be in the index.
-- Look up the nearest embedded corpus items to an arbitrary query embedding.
--
-- Use this for anonymous text, fresh embeddings, or other queries not already
-- present in the index.
lookupEmbeddingK :: EmbeddingIndex -> Count -> Embedding -> [(Path, Double)]
lookupEmbeddingK ix k e = TK.scanTopK k scoreRow (eiRows ix)
 where
  (qPath, qModel, qVec) = embeddingQueryVector e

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


nearestRowKWith :: (Path -> Bool) -> EmbeddingIndex -> Count -> EmbeddingRow -> [(Path, Double)]
nearestRowKWith pathOK ix k q = TK.scanTopK k (scoreNeighbor pathOK q) (eiRows ix)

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
incrementalLookups :: Count -> EmbeddingIndex -> CorpusStamp -> CorpusStamp
                   -> Path -> Maybe Neighbors -> Neighbors
incrementalLookups k ix old new = lookupOne
 where
  limit = queryLimit k
  additions = M.keysSet $ M.differenceWith changed new old
  affected = S.union additions (M.keysSet $ M.difference old new)
  changed a b = if a == b then Nothing else Just a
  candidates = filter (\r -> S.member (erPath r) additions) (V.toList $ eiRows ix)
  lookupOne p (Just prev)
    -- A corrupt winner may have displaced a valid one. Recompute the row
    -- instead of dropping that hit or discarding the snapshot's owner keys.
    | S.notMember p affected
    , Just q <- rowByPath ix p
    , reusable q limit S.empty prev =
        let added = mapMaybe (scoreNeighbor (not . C.blackList) q) candidates
        in take limit (sortNeighbors $ prev ++ added)
  lookupOne p _ = lookupPathK ix k p

  -- A short list is valid when there are fewer than k eligible candidates.
  -- Check eligibility without repeating the dot products on a warm cache.
  -- A short row must account for every still-eligible unchanged candidate.
  -- Additions are scored separately. This table is shared by the batch
  -- and never forced when all reusable rows are full.
  eligible = M.fromListWith (+)
    [(erModel r, 1 :: Int) | r <- V.toList (eiRows ix), S.notMember (erPath r) affected, not (C.blackList (erPath r))]
  reusable q remaining _ [] = remaining == 0 ||
    limit - remaining == M.findWithDefault 0 (erModel q) eligible - fromEnum (not (C.blackList (erPath q)))
  reusable q !remaining seen ((p,d):rest)
    | remaining > 0, validDistance d, S.notMember p affected
    , p /= erPath q, S.notMember p seen, not (C.blackList p)
    , Just r <- rowByPath ix p, erModel r == erModel q
    = reusable q (remaining-1) (S.insert p seen) rest
    | otherwise = False

sortNeighbors :: [(Path, Double)] -> [(Path, Double)]
sortNeighbors = sortBy compareNeighbor

-- Compatibility wrapper. The old iteration limit is obsolete under exact scan.
findN :: Forest -> Count -> Count -> Maybe Double -> Embedding -> (Path, [Path])
findN ix k _iter cutoff e@(p1, _, _, _, _) =
  let !mx = maybe C.maxDistance distanceCutoff cutoff
      hits = map fst $ filter ((< mx) . snd) $ lookupEmbeddingK ix k e
  in (p1, take (queryLimit C.bestNEmbeddings) $ nubOrd hits)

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

lookupLocalK :: LocalDistances -> Count -> Path -> [(Path, Double)]
lookupLocalK ld k p = case M.lookup p (ldByPath ld) of
  Nothing -> []
  Just i  -> map resolve $ take (queryLimit k) $ V.toList $ ldRows ld V.! i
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
          errorT $ "GenerateSimilar.seriateGreedy: seed has no embedding: " <> seed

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
singleShotMaxDistance = distanceCutoff 1

-- | Generate a transient “See Also” list for anonymous HTML/text.
--
-- This embeds the supplied text, scans the stored corpus, seriates the hits, and
-- renders a compact list without writing a persistent similar-link fragment.
--
-- Make it easy to generate a HTML list of recommendations for an arbitrary piece of text. This is useful for eg. getting the list of recommendations while writing an annotation, to whitelist links or incorporate into the annotation directly (freeing up slots in the 'similar' tab for additional links). Used in `preprocessMarkdown.hs`.
singleShotRecommendations :: T.Text -> IO T.Text
singleShotRecommendations html = C.rankingLimits `seq` do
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

-- | Render and write the on-disk similar-link fragment for one annotated item.
--
-- The input paths should already be selected and, if desired, seriated.
-- NOTE: for one item at a time: `linkedCandidate` indexes the whole backlinks database. The bulk path
-- (`GenerateSimilar.Rankings`) builds an index once and calls `writeOutMatchWithLinksWith` directly.
writeOutMatch :: Metadata -> Backlinks -> (Path, [Path]) -> IO ()
writeOutMatch md bdb row@(p, _) = writeOutMatchWithLinks md (linkedCandidate bdb p) row

writeOutMatchWithLinks :: Metadata -> (Path -> Bool) -> (Path, [Path]) -> IO ()
writeOutMatchWithLinks = writeOutMatchWithLinksWith C.rankingLimits

-- Carry the caller's validated configuration all the way to the writer.
-- A custom minimum may exceed the default capacity.
writeOutMatchWithLinksWith :: RankingLimits -> Metadata -> (Path -> Bool) -> (Path, [Path]) -> IO ()
writeOutMatchWithLinksWith limits md linked (p, matches) = limits `seq`
  case M.lookup (toKey p) md of
      Nothing                  -> return ()
      Just (_, _, _, _, _, _, "") -> return ()
      Just ("", _, _, _, _, _, _) -> return ()
      Just (_, _, _, _, _, _, abst)
        | not (similarFragmentWorthWritingWith (minimumCount limits) md linked p matches) -> printGreen ("GS.writeOutMatch: skipping " <> p)
        | otherwise -> do
        let similarLinksHtmlFragment = generateMatchesWithLinks md linked False p abst matches
            f = fragmentFile (fragmentFor Similar (toKey p))
        writeUpdatedFile "similar" f similarLinksHtmlFragment
        TIO.putStrLn $ "Wrote: " <> p <> " (" <> fileT f <> ")"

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
similarFragmentWorthWriting = similarFragmentWorthWritingWith C.minimumSuggestions

similarFragmentWorthWritingWith :: Count -> Metadata -> (Path -> Bool) -> Path -> [Path] -> Bool
similarFragmentWorthWritingWith minimumSuggestions md linked p matches = case M.lookup (toKey p) md of
  Just (title, _, _, _, _, _, abst) | not (T.null title) && hasAbstract abst ->
    fromIntegral (length (displayedMatches md linked p abst matches)) >= countValue minimumSuggestions
  _ -> False

generateMatches :: Metadata -> Backlinks -> Bool -> Path -> T.Text -> [Path] -> T.Text
generateMatches md bdb singleShot p = generateMatchesWithLinks md (linkedCandidate bdb p) singleShot p

-- Targets keep both the document aggregate and each exact group. Caller
-- aliases have different semantics: only local essay anchors imply a page.
newtype CitationIndex = CitationIndex (M.Map LinkKey (S.Set LinkKey))

citationIndex :: Backlinks -> CitationIndex
citationIndex db = CitationIndex $ M.fromListWith S.union
  [(key, citing) | (base,groups) <- M.toList db, (target,callers) <- groups
                 , let citing = S.fromList (concatMap forwardCallerKeys callers)
                 , key <- pageKey base : [target | target /= pageKey base]]

directlyLinked :: CitationIndex -> Path -> Path -> Bool
directlyLinked (CitationIndex index) a = let from = toKey a in \b -> let to = toKey b in cites from to || cites to from
  where cites source target = maybe False (S.member source) (M.lookup target index)

linkedCandidate :: Backlinks -> Path -> Path -> Bool
linkedCandidate = directlyLinked . citationIndex

generateMatchesWithLinks :: Metadata -> (Path -> Bool) -> Bool -> Path -> T.Text -> [Path] -> T.Text
generateMatchesWithLinks _ _ _ _ _ [] = ""
generateMatchesWithLinks md linked singleShot p abst matches =
  let matchesPruned = prunedMatches linked p abst matches

      similarItems = filter (not . null) $ map (generateItem md) matchesPruned
      googleScholar = case M.lookup (toKey p) md of
        Nothing -> []
        Just ("", _, _, _, _, _, _) -> []
        Just (_, _, _, _, _, _, "") -> []
        Just (title, _, _, _, kvs, _, _) ->
          let encode = urlEncodeT
              doi = kvDOI kvs
              doiEscaped = encode doi
              doiQuery = "doi:" <> doiEscaped
              title' = simplifiedString title
              titleQuery = encode $ "\"" <> title' <> "\""
              query
                | T.null title' && not (T.null doi) = doiQuery
                | T.null doi && not (T.null title) = titleQuery
                | otherwise = doiQuery <> "+OR+" <> titleQuery
              linkMetadataG  = ("", ["backlink-not", "id-not", "link-live-not", "archive-not"], [("link-icon", "alphabet"), ("link-icon-type", "svg")])
              linkMetadataGS = ("", ["backlink-not", "id-not", "link-live-not", "archive-not"], [("link-icon", "google-scholar"), ("link-icon-type", "svg")])
              linkMetadataCP = ("", ["backlink-not", "id-not", "link-live-not", "archive-not"], [("link-icon", "connected-papers"), ("link-icon-type", "svg")])
          in [[Para [Span ("", ["similar-links-search"], [])
                ([ Strong [Str "Search"], Str ": "
                 , Link linkMetadataGS [Str "GS"]
                     ("https://scholar.google.com/scholar?q=" <> query,
                      "Reverse citations of this paper in Google Scholar")
                 , Str "; "
                 ] ++
                 (if T.null doi then [] else
                   [ Link linkMetadataCP [Str "CP"]
                       ("https://www.connectedpapers.com/api/redirect/doi/" <> doiEscaped,
                        "Connected Papers lookup for DOI ‘" <> doiEscaped <> "’.")
                   , Str "; "
                   ]) ++
                 [ Link linkMetadataG [Str "Google"]
                     ("https://www.google.com/search?q=" <> titleQuery,
                      "Google search engine hits for ‘" <> title' <> "’.")
                 , Str "; "
                 , Link linkMetadataG [Str "site"]
                     ("https://www.google.com/search?q=site:gwern.net+-site:gwern.net/metadata/" <> encode title',
                      "Gwern.net site-wide search hits for ‘" <> title' <> "’.")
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
generateItem md p2 = case M.lookup (toKey p2) md of
  Nothing -> []
  Just ("", _, _, _, _, _, _) -> []
  Just (_, _, _, _, _, _, "") -> []
  Just (t, _, _, _, _, _, _) ->
    [Para
      [Link ("", ["link-annotated", "id-not", "backlink-not"], [])
        [RawInline (Format "html") (escapeBareAmpersands t)] (p2, "")]
    ]

--------------------------------------------------------------------------------
-- Sort-by-magic lists and tags

-- what was the short name suggested for a list of URLs? quick DB letting us look up cached short names:
type ListName = M.Map [Path] T.Text

-- metadata/listname.hs. Current format (V2): a header line, then 1 `show`n `(paths, name)` per line, append-only. V1 was 1 pretty-printed
-- list, which had to be re-read & rewritten in full (~70MB, ~15s) for every new name, under the lock: since any change to a tag moves its
-- clusters, a sync needs many new names, & so spent an hour here with all the other tag-directories waiting for the lock. Still read: V1.
listNameCache :: RowCache [Path] T.Text
listNameCache = RowCache { rowCachePath = "metadata/listname.hs", rowCacheLock = "listname.lock", rowCacheHeader = "ListNameV2\n"
                         , rowCacheDecode = decodeListName, rowCacheSeen = listNameSeen }

listNameSeen :: IORef (Maybe (RowCacheSeen [Path] T.Text))
listNameSeen = unsafePerformIO (newIORef Nothing)
{-# NOINLINE listNameSeen #-}

readListName :: IO ListName
readListName = snd <$> readRowCache listNameCache

decodeListName :: T.Text -> ListName
decodeListName ls
  | T.null ls = M.empty
  | Just rows <- T.stripPrefix (rowCacheHeader listNameCache) ls = decodeRows (map checked . maybeToList . SP.parseAll row) rows
  -- (`ShowParser`: `read` took minutes & gigabytes on this ~60MB file; it remains the fallback for any other layout)
  | otherwise = M.fromList $ map checked $ fromMaybe (readT ls) (SP.parseAll (SP.list row) ls)
 where
  row = SP.pair (SP.list SP.string) SP.string
  checked :: ([Path], T.Text) -> ([Path], T.Text)
  checked entry@(paths, name) | T.null name || null paths || any T.null paths = error ("decodeListName: read file failed sanity check: " ++ show entry)
                              -- lookups are by the sorted paths, but renaming a file in this database can leave a key unsorted:
                              | otherwise = (sort paths, name)

--------------------------------------------------------------------------------
-- Append-only caches: a header line, then 1 `show`n `(key, value)` per line.

data RowCache k v = RowCache
  { rowCachePath   :: FilePath -- relative to the site's root, so independent processes can exercise the real protocol in a fixture
  , rowCacheLock   :: FilePath -- inside `C.cacheDirectory`
  , rowCacheHeader :: T.Text
  , rowCacheDecode :: T.Text -> M.Map k v -- of the current format & any older ones
  , rowCacheSeen   :: IORef (Maybe (RowCacheSeen k v)) }

-- What this process last saw of the file: (absolute path, size, modification time), whether it can be appended to (ie. is in the current
-- format & ends in a newline), & its parsed contents. While the file still matches, `storeRow` need not read it again.
type RowCacheSeen k v = ((FilePath, Integer, UTCTime), Bool, M.Map k v)

-- The first entry for a key wins (as `storeRow` never appends a second one); a torn final line is skipped by the row parser.
decodeRows :: Ord k => (T.Text -> [(k, v)]) -> T.Text -> M.Map k v
decodeRows parse = M.fromListWith (\_ old -> old) . concatMap parse . T.lines

rowCacheStamp :: RowCache k v -> IO (Maybe (FilePath, Integer, UTCTime))
rowCacheStamp cache = do
  let path = rowCachePath cache
  exists <- doesFileExist path
  if not exists then return Nothing else do
    absolute <- makeAbsolute path
    size     <- getFileSize path
    modified <- getModificationTime path
    return (Just (absolute, size, modified))

readRowCache :: RowCache k v -> IO (Bool, M.Map k v)
readRowCache cache = do
  stamp <- rowCacheStamp cache
  seen  <- readIORef (rowCacheSeen cache)
  case (stamp, seen) of
    (Nothing, _) -> return (False, M.empty)
    (Just now, Just (before, appendable, rows)) | now == before -> return (appendable, rows)
    (Just now, _) -> do
      text <- TIO.readFile (rowCachePath cache)
      let rows       = rowCacheDecode cache text
          appendable = rowCacheHeader cache `T.isPrefixOf` text && "\n" `T.isSuffixOf` text
      rows `seq` writeIORef (rowCacheSeen cache) (Just (now, appendable, rows))
      return (appendable, rows)

-- Another worker or process can win the race between a miss and this lock, so return its value if there now is one. Validate
-- its row too. Replace corrupt rows atomically instead of appending duplicates.
storeRow :: (Ord k, Show k, Show v) => RowCache k v -> (v -> Maybe v) -> k -> v -> IO v
storeRow cache validate key value = withCacheLock $ do
  createDirectoryIfMissing True C.cacheDirectory
  withFile (C.cacheDirectory </> rowCacheLock cache) AppendMode $ \lockHandle -> do
    hLock lockHandle ExclusiveLock
    (appendable, rows) <- readRowCache cache
    case M.lookup key rows >>= validate of
      Just cached -> return cached
      Nothing -> do
        let path    = rowCachePath cache
            row kv  = tshow kv `T.append` "\n"
            updated = M.insert key value rows
        if appendable && not (M.member key rows) then TIO.appendFile path (row (key, value))
          else publishFile (takeBaseName path) path -- absent, an old format, or torn: write it out afresh
                 (`TIO.hPutStr` T.concat (rowCacheHeader cache : map row (M.toList updated))) (const $ pure ())
        stamp <- rowCacheStamp cache
        writeIORef (rowCacheSeen cache) (fmap (\now -> (now, True, updated)) stamp)
        return value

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
type SeriationIndex = M.Map Path (Checked.UsableEmbedding, T.Text)

prepareSeriation :: Embeddings -> SeriationIndex
prepareSeriation es = fmap fingerprint (Checked.usableByPath es)
 where
  fingerprint row = let (_,_,_,model,xs) = Checked.embedding row
                    in (row, sha256 (model, map castDoubleToWord64 xs))

seriationInputs :: SeriationIndex -> Path -> [Path] -> (T.Text, Embeddings)
seriationInputs index seed paths = (key, local)
 where
  ordered = nubOrd (seed : paths)
  found = [(p, M.lookup p index) | p <- ordered]
  key = sha256 [(p, snd <$> entry) | (p,entry) <- found]
  local = [Checked.embedding e | (_,Just (e,_)) <- found]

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
  | Just rows <- T.stripPrefix seriationVersion ls   = decodeRows (maybeToList . SP.parseAll seriationRow) rows
  | Just rows <- T.stripPrefix seriationVersionV2 ls = M.fromList $ fromMaybe (readT rows) (SP.parseAll (SP.list seriationRow) rows)
  -- V1 begins `[ ( fromList [`: recognize it by that, instead of `read`ing all of a 200MB file to learn that it is of no use:
  | isJust (SP.word "fromList" =<< SP.symbol '(' =<< SP.symbol '[' ls) = M.empty
  | otherwise = case readMaybeT ls :: Maybe [(S.Set Path, [Path])] of
      Just _  -> M.empty
      Nothing -> error "GenerateSimilar.readListSortedMagic: unrecognized cache format"
  where seriationRow = SP.pair SP.string (SP.list SP.string)

seriationCache :: RowCache T.Text [Path]
seriationCache = RowCache { rowCachePath = "metadata/listsortedmagic.hs", rowCacheLock = "seriation.lock", rowCacheHeader = seriationVersion
                          , rowCacheDecode = decodeListSortedMagic, rowCacheSeen = seriationSeen }

seriationSeen :: IORef (Maybe (RowCacheSeen T.Text [Path]))
seriationSeen = unsafePerformIO (newIORef Nothing)
{-# NOINLINE seriationSeen #-}

readListSortedMagic :: IO ListSortedMagic
readListSortedMagic = CM.cd >> readSeriationCache

readSeriationCache :: IO ListSortedMagic
readSeriationCache = snd <$> readRowCache seriationCache

storeSeriation :: T.Text -> [Path] -> IO [Path]
storeSeriation = storeRow seriationCache Just

sortWithTagPrepared :: SeriationIndex -> ListName -> ListSortedMagic -> Metadata -> T.Text
                    -> [(Path, MetadataItem)] -> IO [(T.Text, [(Path, MetadataItem)])]
sortWithTagPrepared index ldb sortDB md parentTag items = do
  groups <- sortNewestPrepared index md sortDB items
  nameClustersWith (processTitles parentTag) ldb groups

newtype ClusterName = ClusterName T.Text deriving (Eq, Show)

-- Legacy multi-word names are valid. Keep the wire representation and
-- spelling when reading them, but never cache a failed or blank answer.
clusterName :: T.Text -> Maybe ClusterName
clusterName t | T.null (T.strip t) = Nothing
              | otherwise = Just (ClusterName t)

type Cluster = [(Path, MetadataItem)]

nameClustersWith :: ([T.Text] -> [T.Text] -> IO (Maybe ClusterName))
                 -> ListName -> [Cluster] -> IO [(T.Text, Cluster)]
nameClustersWith suggest initial groups
  -- Naming can only merge groups. Keep the final display check too.
  | fromIntegral (length groups) < countValue C.minTagAuto = pure []
  | otherwise = fst <$> foldM add ([],[]) groups
 where
  add (acc, blacklist) group = do
    let key = sort (map fst group)
        cached db = M.lookup key db >>= clusterName
    result <- case cached initial of
      Just name -> pure (Just name)
      Nothing -> do
        proposed <- suggest blacklist [title | (_, (title,_,_,_,_,_,_)) <- group]
        case proposed of
          Nothing -> pure Nothing
          Just (ClusterName text) -> Just . ClusterName <$> storeRow listNameCache (\name -> name <$ clusterName name) key text
    case result of
      -- Failed guesses get separate anonymous headings. Equal real
      -- labels still merge, whether read from disk or newly generated.
      Nothing -> pure (("",group) : acc, blacklist)
      Just (ClusterName label) ->
        let combined = fromMaybe [] (lookup label acc) ++ group
        in pure ((label,combined) : filter ((/= label) . fst) acc, blacklist ++ [label])

sortNewestPrepared :: SeriationIndex -> Metadata -> ListSortedMagic -> [(Path, MetadataItem)]
                   -> IO [[(Path, MetadataItem)]]
sortNewestPrepared _ _ _ [] = return []
sortNewestPrepared _ _ _ [a] = return [[a]]
sortNewestPrepared _ _ _ [a,b] = return [[a,b]]
sortNewestPrepared index md sortDB items = concat <$> mapM sortModel (M.elems groups)
 where
  -- Distances between models are undefined. Keep each model together and
  -- select its newest usable seed before computing any distances.
  groups = M.fromListWith (++)
    [(model,[p]) | (p,_) <- items, Just (row,_) <- [M.lookup p index],
                  let (_,_,_,model,_) = Checked.embedding row]
  sortModel paths = do
    let entries = metadataRows $ M.restrictKeys md (S.fromList (map toKey paths))
        dated = LinkMetadata.sortItemPathDate [(p,(item,())) | (p,item) <- entries]
    case dated of
      [] -> pure []
      (newest,_):_ -> do
        ordered <- sortPrepared index sortDB newest (map fst entries)
        let local = [Checked.embedding row | p <- ordered, Just (row,_) <- [M.lookup p index]]
        pure [[(p,item) | p <- group, Just item <- [lookup p items]] | group <- clusterIntoSublist local ordered]

processTitles :: T.Text -> [T.Text] -> [T.Text] -> IO (Maybe ClusterName)
processTitles _ _ [] = pure Nothing
processTitles parentTag blacklistTags titles = do
  let input = T.take (4096 * 3) $ T.unlines $ [parentTag, T.unwords blacklistTags] ++ take (queryLimit C.maxTitlesForTagGuessing) titles
      clean = trim . deleteMany ["'", ".", "The suggested tag is ", "The best tag suggestion is: ", "Best tag: "] .
              sed "^[a-z0-9]\\) " "" . trim
  result <- runProbe "python3" ["static/build/tagguesser.py", input]
  case result of
    Found bytes | [label] <- T.lines (trim (outputText bytes))
                , Just name <- clusterName (clean label) -> pure (Just name)
    _ -> printRed "tagguesser.py failed or returned an invalid cluster name" >> pure Nothing

withCacheLock :: IO a -> IO a
withCacheLock = GL.lock

sortSimilars :: Embeddings -> ListSortedMagic -> Path -> [Path] -> IO [Path]
sortSimilars = sortPrepared . prepareSeriation

sortPrepared :: SeriationIndex -> ListSortedMagic -> Path -> [Path] -> IO [Path]
sortPrepared = sortPreparedWith CM.cd

-- Enter the wiki root only on a write. Tests run the same repair protocol
-- against a temporary directory without changing the process-wide HOME.
sortPreparedWith :: IO () -> SeriationIndex -> ListSortedMagic -> Path -> [Path] -> IO [Path]
sortPreparedWith _ _ _ _ [] = pure []
sortPreparedWith _ _ _ _ [a] = pure [a]
sortPreparedWith enter index sortDB requested paths = case filter (`M.member` index) unique of
  [] -> pure unique
  seed:_ -> do
    let others = filter (/= seed) unique
        (key, local) = seriationInputs index seed others
        validate row = Checked.orderPaths <$> Checked.checkOrder seed others row
    case nubOrd [model | (_,_,_,model,_) <- local] of
      [_] -> case M.lookup key sortDB >>= validate of
        Just cached -> pure cached
        Nothing -> do
          -- Force the expensive sort before taking the process-wide lock.
          ordered <- evaluate $ force $ seriateGreedy (embeddings2Index local) others seed
          enter >> storeRow seriationCache validate key ordered
      _ -> pure unique -- no comparable metric for a mixed-model request
 where
  unique = nubOrd ([requested | not (T.null requested)] ++ paths)

--------------------------------------------------------------------------------
-- Adjacent-distance clustering of already-seriated lists

pairwiseDistance :: [Double] -> [Double] -> Double
pairwiseDistance [] _ = error "Empty list passed to pairwiseDistance"
pairwiseDistance _ [] = error "Empty list passed to pairwiseDistance"
pairwiseDistance a b = cosineDistance (normalizeVector "pairwiseDistance/a" $ VU.fromList a)
                                      (normalizeVector "pairwiseDistance/b" $ VU.fromList b)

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

  , ("'formatDoc' numbers only eligible references, starting at one and keeping titles",
      let doc html = formatDoc ("/self", ("", "", "", "", [], [], html))
          link p = "<a href=\"" <> p <> "\" title=\"Tooltip\">Example</a>"
          urls = ["/other-" <> tshow i | i <- [1..10 :: Int]]
          rendered = doc (T.unwords $ map link ("/self#top" : urls))
      in doc "Plain text." == ". Plain text." && doc (link "/self#top") == ". Example" &&
         rendered == ". " <> T.unwords (replicate 11 "Example") <> "\n\nReferences:\n\n" <>
           T.intercalate "\n" [tshow i <> ". " <> u <> " Example, Tooltip" | (i,u) <- zip [1 :: Int ..] urls])

  , ("'embeddings2Index' drops empty paths and empty vectors",
      indexSize toyIndex == 4)

  , ("'lookupPathK' excludes self and returns ascending cosine distances",
      neighborsNear
        (lookupPathK toyIndex ten toyA)
        [(toyB, 0.2), (toyC, 1.0), (toyD, 2.0)])

  , ("'lookupPathK' respects 𝑘",
      neighborsNear
        (lookupPathK toyIndex two toyA)
        [(toyB, 0.2), (toyC, 1.0)])

  , ("a positive request can have no eligible neighbors",
      let ix = embeddings2Index [toyEmbedding toyA toyModel [1,0], toyEmbedding "/index" toyModel [1,0]]
      in null (lookupPathK ix one toyA) && null (lookupEmbeddingK ix one (toyEmbedding toyA toyModel [1,0])))

  , ("an empty vector index has no distances",
      let ix = EmbeddingIndex V.empty M.empty
      in indexSize ix == 0 && distancesIndexK one ix == Distances M.empty)

  , ("'lookupPathK' missing query path returns no results",
      null (lookupPathK toyIndex ten toyMissing))

  , ("'lookupEmbeddingK' supports anonymous query embeddings",
      neighborsNear
        (lookupEmbeddingK toyIndex ten (toyEmbedding toyQuery toyModel [1, 0]))
        [(toyA, 0.0), (toyB, 0.2), (toyC, 1.0), (toyD, 2.0)])

  , ("'lookupEmbeddingK' excludes same-path candidate",
      neighborsNear
        (lookupEmbeddingK toyIndex ten (toyEmbedding toyA toyModel [1, 0]))
        [(toyB, 0.2), (toyC, 1.0), (toyD, 2.0)])

  , ("'findN' applies distance threshold",
      findN toyIndex ten one (Just 0.5) (toyEmbedding toyA toyModel [1, 0]) ==
        (toyA, [toyB]))

  , ("'findN' excludes an exact cutoff tie and uses the default cutoff",
      let query mx = findN toyIndex ten one mx (toyEmbedding toyA toyModel [1,0])
      in query (Just 1) == (toyA, [toyB]) && query Nothing == (toyA, [toyB]))

  , ("'distancesIndexK' and 'lookupK' agree with 'lookupPathK'",
      neighborsNear
        (lookupK (distancesIndexK two toyIndex) ten toyA)
        [(toyB, 0.2), (toyC, 1.0)])

  , ("'distancesK' works from serialized embeddings",
      neighborsNear
        (lookupK (distancesK two toyEmbeddingsWithInvalid) ten toyA)
        [(toyB, 0.2), (toyC, 1.0)])

  , ("TopK agrees with sorting after every insertion, including ties, shrinking and growing",
      let check tk kept [] = topKToList tk == kept
          check tk kept ((limit, hit):more) =
            let tk' = insertTopK limit hit tk
                expected = take (queryLimit limit) $ sortOn (\(p,d) -> (d,p)) (hit : kept)
            in topKToList tk' == expected && tkSize tk' == fromIntegral (length expected)
               && tkWorst tk' == Just (last expected) && check tk' expected more
          trial k distance = check emptyTopK []
            [(three, (toyC,3)), (three, (toyB,1)), (three, (toyA,1)), (k, (toyD,distance)), (three, (toyC,2))]
      in tkSize emptyTopK == 0 && isNothing (tkWorst emptyTopK) &&
         and [trial k d | k <- [one,two,three], d <- [0.5,1,9]])

  , ("mixed model rows are not compared",
      case (rowByPath toyMixedModelIndex toyA, rowByPath toyMixedModelIndex toyOtherModel) of
        (Just a, Just b) -> isNothing (rowDistance a b)
        _                -> False)

  , ("'lookupPathK' excludes candidates from other embedding models",
      toyOtherModel `notElem` map fst (lookupPathK toyMixedModelIndex ten toyA))

  , ("'distancesLocal' drops missing paths and is complete over local embedded paths",
      neighborsNear
        (lookupLocalK toyLocalDistances ten toyA)
        [(toyB, 0.2), (toyC, 1.0), (toyD, 2.0)])

  , ("'lookupLocalK' respects 𝑘",
      neighborsNear
        (lookupLocalK toyLocalDistances one toyA)
        [(toyB, 0.2)])

  , ("'lookupLocalK' missing local path returns no results",
      null (lookupLocalK toyLocalDistances ten toyMissing))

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
      M.null (decodeListSortedMagic $ tshow [(S.fromList [toyA,toyB], [toyB,toyA])]) &&
      M.null (decodeListSortedMagic $ tshowPretty [(S.fromList [toyA,toyB], [toyB,toyA])]) &&
      decodeListSortedMagic (seriationVersionV2 `T.append` tshowPretty [("abc" :: T.Text, [toyB,toyA])])
        == M.fromList [("abc", [toyB,toyA])] &&
      -- V3: 1 row per line; the first row for a key wins; a torn final row is skipped
      decodeListSortedMagic (seriationVersion `T.append` T.pack (unlines [show ("abc" :: String, [toyB,toyA]), show ("d\"e\n" :: String, [toyA]), show ("abc" :: String, [toyA])] ++ "(\"torn\",[\"/a")) -- OK: `show`n test fixture
        == M.fromList [("abc", [toyB,toyA]), ("d\"e\n", [toyA])])

  , ("embeddings database round-trips, and the pre-#24 `String` encoding is still read (non-ASCII included)",
      let es = toyEmbedding "https://example.com/Erdős–Rényi" "modèle" [0.5, -1] : toyEmbeddings
          legacy = [(T.unpack p, age, T.unpack doc, T.unpack model, xs) | (p, age, doc, model, xs) <- es] -- OK: the legacy on-disk format is `String`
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
                refresh = incrementalLookups one ix' (corpusStamp ix) (corpusStamp ix')
            in all (\q -> refresh q (lookupPathK ix one q <$ rowByPath ix q) == lookupPathK ix' one q)
                   (M.keys $ eiByPath ix')
          fresh = embeddings2Index insert
      in map fst (lookupPathK fresh one toyA) == [toyC] && map fst (lookupPathK fresh one toyC) == [toyB]
          && all compareBatch [(base,base), (base,insert), (insert,moved), (insert,removed), (insert,otherModel)])

  , ("'seriateGreedy' starts with seed, walks nearest local neighbors, deduplicates, and appends unembedded paths",
      seriateGreedy toyIndex [toyD, toyMissing, toyC, toyB, toyA, toyB] toyA ==
        [toyA, toyB, toyC, toyD, toyMissing])
  ]
 where
  two = nextCount one
  three = nextCount two
  ten = fromMaybe (error "invalid toy count") (mkCount 10)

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

