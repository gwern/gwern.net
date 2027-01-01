{- GTX: custom document format for Gwern.net, for lightweight writing of annotations.

Author: Gwern Branwen
Date: 2024-02-28
When:  Time-stamp: "2026-06-18 22:03:57 gwern"
License: CC-0

A 'GTX' (short for 'Gwern text' until I come up with a better name) text file is a UTF-8 text file
with the extension '.gtx'. It is designed for writing Gwern.net 'annotations': document excerpts/summaries
used for the popups. (It replaces earlier solutions using Haskell Read/Show tuple formatted data files & YAML.)
It avoids named fields, quoting/escaping, or error-prone indentation/nesting/hierarchy, to make it as easy to hand-write entries as possible,
and allow easily appending new entries.

A GTX is a newline-delimited format of records, each *prefixed* by a mandatory '---\n' line. (It is a prefix of every record, not a
separator standing between 2 of them: the file therefore begins with '---\n' and ends with no delimiter at all.)

This is what makes appending unambiguous & purely additive, which is the point: to add an entry, write '---\n' and its lines at the end
of the file, touching nothing before it. There is deliberately no trailing separator to maintain, which would be another line to
hand-write and another to forget.

The cost of that choice is that an *omitted* '---' is not a parse error: the orphaned record is silently absorbed into the previous
record's abstract, leaving it keyless & invisible to the site while its host gains garbage. The file stays well-formed, so no parser can
object; `gtx-metadata-checker.py` catches it instead, by noticing an abstract line which is nothing but a URL.

A record contains the following lines:

0. initial '---\n' prefix (mandatory)
1. a naked URL (valid URI, text); this is the only mandatory field, all others can be left blank.
2. a title (UTF-8 HTML string)
3. comma-separated list of authors (UTF-8 HTML string)
4. first public release date of the work (YYYY[-MM[-DD]] digit-hyphen ASCII)

    Keep the first public release date when a preprint is revised or published in a journal, even if its title, abstract, authors, or DOI are updated.
    Use the precision actually known; do not invent a month/day for a year-only date. Correcting a mistaken date or adding verified precision is allowed.
    This is a curation/scraper policy, not something the GTX parser can infer or enforce from a date string.

    - OPTIONAL: a GTX implementation must guarantee that date values are either valid ISO 8601 dates or the empty string; it may however attempt to heuristically parse invalid dates into valid ones, for user convenience (eg. accepting 'September 1st, 1981' and rewriting it to '1981-09-01').
      If a GTX implementation does this, and a pseudo-date field cannot be successfully parsed, it should error out rather than return an empty string, as that indicates a serious error in the GTX metadata which needs to be fixed by hand.
5. date added or modified (YYYY[-MM[-DD]] digit-hyphen ASCII): the date used for recency sorting and highlighting

    For ordinary annotations, including local archived documents, this is the annotation's creation/addition date; preserve it on refresh and keep the earliest known addition date when merging duplicates.
    For scraped Gwern.net pages, it is instead the page's modification date (falling back to its publication date). Refresh it from the page; do not apply the earliest-addition-date merge rule to it.
    This distinction is intentional: updated essays should appear as recent, while merely rescraping an external annotation should not make it newly added.
    Writers fill a blank value with the annotation-recording date. This field is separate from the work's first public release date in field 4.
6. Miscellaneous metadata

    The canonical representation is a Haskell association list, eg. `[("doi","10.1234/paper"),("id","smith-2024")]`, or a blank line for no entries. Entries keep their order. Identical pairs collapse to the first occurrence. Conflicting values for one key require repair. See `Metadata.Misc` for the checked vocabulary, HTML, DOI, date, flag and thumbnail rules.

    For old files, the reader accepts a bare DOI, a bare ID, or one of each separated by whitespace in either order. Normalizing writes and changed misc lines always expand these spellings to key-value lists. The exact editor leaves untouched records byte-for-byte intact.

    On Gwern.net, prefer storing a link ID here, preserving other K-Vs, rather than in `Config.LinkID.linkIDOverrides` (which takes precedence if both are set).
    IDs must be unique across metadata URL keys. Prefer stable, lowercase hyphen-separated title/topic/model shorthands, such as `smith-2020-replication`, over arbitrary numbered disambiguations; distinguish separately annotated papers, code, project pages, mirrors, and sections. Reserve a leading underscore for generated hash IDs. See <https://gwern.net/style-guide-gwerndown#link-ids>.
7. tags (space-separated tag paths, which *must* correspond to on-disk directories in `doc/*`); parses into a list of strings. (Tags are semi-mandatory on Gwern.net: ideally every URL would have at least one tag.)
8. an 'abstract': an 'abstract' is all HTML (TODO: permit Markdown as well, as defined by whether the abstract begins with '<' or not) text after the tags and until the next '---\n' separator; it, and no other field, may contain arbitrarily many lines.

Empty fields still occupy their lines; do not omit the date-added/modified or K-V line.

Metadata ownership and duplicate URLs:

- Existing tags and K-Vs may be hand-curated. `LinkMetadata.updateGwernEntry` preserves them on rescrape, while refreshing source title, authors, publication date and abstract, plus the page-modification date described above. An empty scraper K-V list is not an instruction to erase existing metadata.
- `rescrapeGTX` replaces entries at their existing positions. It must not reorder records merely because their contents changed.
- `me.gtx`, `full.gtx`, and `half.gtx` should contain unique URL keys. `readLinkMetadataAndCheck` rejects duplicates across me/full after HTTP/HTTPS normalization, warns about exact duplicate keys within half, and warns about exact overlap between half and me/full.
- Curated duplicates require field-by-field reconciliation: union tags, preserve complementary notes and K-Vs, and resolve conflicting titles, authors, DOIs and abstract versions explicitly. Neither first/last occurrence nor abstract length is a merge policy. Keep the merged entry at its first occurrence.
- The GTX parser preserves duplicate records. Conversion to a `Map` silently keeps the last value, so validation/reconciliation must precede conversion. `rewriteLinkMetadata` intentionally uses this behavior only to sort/deduplicate the auto.gtx cache after removing entries already in me/full/half; it is not a merger for curated records.

An example GTX file with 3 entries of increasing completeness:

```
---
https://jackcook.com/2024/02/23/mamba.html





ai/nn/rnn

---
http://www.demarcken.org/carl/papers/ITA-software-travel-complexity/ITA-software-travel-complexity.pdf
Computational Complexity of Air Travel Planning
Carl de Marcken
2003


cs/computable

---
https://arxiv.org/abs/1003.0358#schmidhuber
Deep Big Simple Neural Nets Excel on Handwritten Digit Recognition
Dan Claudiu Ciresan, Ueli Meier, Luca Maria Gambardella, Jürgen Schmidhuber
2010-03-01

10.1162/NECO_a_00052
ai/nn/fully-connected ai/scaling/hardware
<p>Good old on-line back-propagation for plain multi-layer perceptrons yields
a very low 0.35% error rate on the famous <a href="https://en.wikipedia.org/wiki/MNIST_database">MNIST</a>
handwritten digits benchmark.</p> <p>All we need to achieve this best result so
far are many hidden layers, many neurons per layer, numerous deformed training
images, and [Nvidia] graphics cards to greatly speed up learning.</p>
```

Note that this format is intended to be extremely inflexible and tailored to the exact use case of writing annotations for Gwern.net, which avoids any need to care about newlines, quote marks, colons, indentation depth lining up, complex parsing etc., that were constant papercuts in writing annotations in more powerful formats like YAML.

Problems with YAML: indentation was easy to get wrong; the YAML writer alternates seemingly at random between single & double-quotes, so editing old annotations (eg. to add a link) would unpredictably break them; the *lack* of quotes also caused the same problem, when editing added a colon character & broke it; the YAML writer forcibly wraps lines at a rather short line length, which breaks many searches (which would work if it only line-broke at a more logical place like the end of a block element like `</p>`); dates could be frustrating to write because while `2000-01-01` would parse as a string, `2000` would *not* and had to be quoted as `"2000"` to ensure it wasn’t turned into an integer; it was easy to omit a field (because if I had required them to be labeled as key-value pairs, that would have meant a lot more typing/repetition); it was impossible to think about having Markdown entries (which would be ideal for writing convenience) because it would have to be wrapped in quotes and whitespace escaped and rendered un-editable natively since they are then hard to read & you might indentation...

The previous format, Haskell, lacked many of YAML’s "helpful" shortcuts and was highly regular; but unfortunately, it still requires whitespace & quotes to be escaped, was slow to parse/write, and the usual encoding, as a list, meant that it could not be appended to (because one would have to move the closing-bracket).
It is simpler than GNU Recutils <https://www.gnu.org/software/recutils/> <https://en.wikipedia.org/wiki/Recutils>, because it will be queried or manipulated primarily from inside Haskell, rather than from the CLI.

One alternative I didn’t explore too thoroughly was the idea of writing each annotation as a Markdown section; this might have worked but would have required somewhat unnatural formatting like requiring newlines between each field (so they could be unambiguously parsed as separate `Para` AST nodes) or ordered/unordered lists. This would have worked poorly with the increasingly-complicated HTML inside many annotations.
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
module GTX (appendLinkMetadata, appendNegative, metadataChunkSize, parChunksDeep, parseGTX, parseGTXForReview, readGTX, readGTXFast, readGTXIn,
            readGTXSlow, readSnapshot, readSnapshotWithLines, refreshGTXIn, rewriteLinkMetadata, rewriteLinkMetadataIn, runGTXTransaction,
            snapshotAuthorDB, snapshotIn, snapshotRows, snapshotSlow, untupleize, upgradeNegative, validateGTXPaths, writeGTX, writeGTXIn,
            GTXTransaction, RecordedNegative) where

import Control.DeepSeq (force, NFData)
import Control.Monad (unless, void)
import Control.Monad.IO.Class (liftIO, MonadIO)
import Control.Monad.Reader (ask, runReaderT, ReaderT)
import Data.Bifunctor (first)
import qualified Data.ByteString as B (hGet, null, readFile, ByteString)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (mapAccumL, sort)
import qualified Data.Set as S (fromList, member, notMember, Set)
import qualified Data.Text as T (any, breakOn, count, elem, intercalate, isInfixOf, isPrefixOf, isSuffixOf, lines, null, replace, split, splitOn, strip,
                                 stripPrefix, unlines, unpack, unwords, words, Text)
import qualified Data.Text.Encoding as TE (decodeUtf8, encodeUtf8)
import qualified Data.Text.IO as TIO (appendFile, readFile)
import GHC.Conc (par, pseq)
import System.Directory (doesFileExist)
import System.FilePath (equalFilePath, takeDirectory, takeFileName, (</>))
import System.IO (hSeek, withBinaryFile, IOMode(ReadMode), SeekMode(SeekFromEnd))

import System.GlobalLock as GL (lock) -- global-lock

import Text.Show.Pretty (ppShow)

import Boundary (fileT)
import Count (chunksOfCount, positiveSetting, Count)
import LinkMetadataTypes (checkedMetadataFields, metadataMap, metadataRows, MetadataFields(MetadataFields), MetadataItem, MetadataList)
import Metadata.Arxiv (checkArxivDOI)
import Metadata.Author (authorDB, authorsCanonicalize, cleanAuthors, manualAuthorDB, needsBylines, AuthorDB)
import Metadata.Date (guessDateFromLocalSchema, guessDateFromString, isDate)
import Metadata.DOI (addURLDOI)
import Metadata.GTXFormat (detectEnding, newline, nextRecord, startDocument, LineEnding(..), Slice(..))
import Metadata.GTXLock (withGTXLock, withGTXReadLock)
import qualified Metadata.Misc as Misc (doiValue, entry, pairs, parseMisc, parseRaw, render)
import Metadata.Stores (enumerate, filename, owners, Stores)
import Metadata.Title (normalizeTitle)
import Metadata.URLCruft (canonicalURL)
import Metadata.URLKey (invalidGTXKey)
import Path (mapPath, pathText, toPath, Path)
import Tags (guessTagFromShort, listTagsAll, pages2Tags, tag2Default, tag2TagsWithDefault, uniqTags)
import Utils (errorT, logError, logInfo, sed, showT, trimNbsp, tshow, tshowPretty, writeUpdatedFile, writeUpdatedFileOrEmpty, Topic(File))

import qualified Config.Misc as C (cd, lateNight, root, todayDayString, yesterdayDayString)

-- Resolve author aliases for both fast and slow readers without rewriting the file.
-- Keep parseGTX as the raw format parser.
readGTX :: FilePath -> IO MetadataList
readGTX f = do
  local <- doesFileExist f
  let path = if local then f else C.root ++ f
  exists <- doesFileExist path
  unless exists $ logError File "readGTX" "GTX path does not exist; refusing to continue. Create an empty or otherwise initialize the file to retry" [showT (fileT f)]
  withGTXReadLock (takeDirectory path) (readUnlocked path)

-- Callers in a transaction already own the directory lock.
readUnlocked :: FilePath -> IO MetadataList
readUnlocked path = do
  rows <- parseGTXBytes id <$> B.readFile path
  db <- aliasesForFile path (bylines rows)
  pure (map (canonicalAuthors db) rows)

bylines :: MetadataList -> [T.Text]
bylines rows = [a | (_,(_,a,_,_,_,_,_)) <- rows, not (T.null a)]

canonicalAuthors :: AuthorDB -> (Path, MetadataItem) -> (Path, MetadataItem)
canonicalAuthors db (k,(t,a,d,dc,kv,ts,s)) = (k,(t,authorsCanonicalize db a,d,dc,kv,ts,s))

-- Read the other stores only for a byline that could expand. Replacements supply
-- their new rows in place of the old file. Appends must include the old file too.
aliasesForFile :: FilePath -> [T.Text] -> IO AuthorDB
aliasesForFile path = aliasesIn (takeDirectory path) (Just (takeFileName path))

aliasesIn :: FilePath -> Maybe FilePath -> [T.Text] -> IO AuthorDB
aliasesIn dir replaced names
  | not (any needsBylines names) = pure manualAuthorDB
  | otherwise = aliasesWithPeers dir replaced names

aliasesWithPeers :: FilePath -> Maybe FilePath -> [T.Text] -> IO AuthorDB
aliasesWithPeers dir replaced names = do
  others <- mapM readNames [f | owner <- toList owners, let f = filename owner, Just f /= replaced]
  pure (authorDB (names ++ concat others))
  where
    readNames file = do
      let path = dir </> file
      exists <- doesFileExist path
      if exists then bylines . parseGTXBytes id <$> B.readFile path else pure []

readGTXFast :: FilePath -> IO MetadataList
readGTXFast = readGTX

-- Use the same chunk size for reading, checking and dumping metadata.
metadataChunkSize :: Count
metadataChunkSize = positiveSetting "metadataChunkSize" 256

-- Evaluate a list to normal form in parallel, in chunks of _n_: every chunk is sparked up front, and whichever chunks no spare
-- core picked up are evaluated by the consumer as it reaches them. This is `withStrategy (parListChunk n rdeepseq)` of the
-- `parallel` package, written out with `base` & `deepseq` so that this module (& so nearly every test and `ghci -e` one-liner)
-- loads in a bare `ghc`, where `parallel` is a hidden package.
parChunksDeep :: NFData a => Count -> [a] -> [a]
parChunksDeep chunkSize = concat . sparkAll . chunksOfCount chunkSize
  where
        sparkAll []     = []
        sparkAll (c:cs) = let c'  = force c
                              cs' = sparkAll cs
                          in c' `par` (cs' `pseq` (c' : cs'))

readGTXSlow :: FilePath -> IO MetadataList
readGTXSlow path = do
  C.cd
  allTags <- listTagsAll
  -- Cleanup can expose new initials. Capture the sibling bytes up front so
  -- regex cleanup stays parallel and runs after releasing the directory lock.
  let dir = takeDirectory path
  (db, rows) <- withGTXReadLock dir $ do
    raw <- parseGTXBytes id <$> B.readFile path
    aliases <- aliasesWithPeers dir (Just (takeFileName path)) (bylines raw)
    pure (aliases, raw)
  postprocessGTX allTags path db (map (canonicalAuthors db) rows)

-- Read the strict buffers under a single directory lock. A promotion updates
-- half, then auto. A reader spanning that interval could lose the whole row.
data GTXSnapshot = Snapshot (Stores MetadataList) AuthorDB

capture :: FilePath -> IO GTXSnapshot
capture dir = fst <$> captureWithLines dir

-- Diagnostics must refer to the same rows as the validated index, even
-- when the wiki is edited during validation. Count lines only on demand.
readSnapshotWithLines :: FilePath -> IO (GTXSnapshot, Stores [Int])
readSnapshotWithLines dir = withGTXReadLock dir (captureWithLines dir)

captureWithLines :: FilePath -> IO (GTXSnapshot, Stores [Int])
captureWithLines dir = do
  files <- traverse (B.readFile . (dir </>) . filename) owners
  let parsed = fmap (parseGTXWithSource id) files
      raw = fmap (map snd) parsed
      -- URL is line 2. Each record includes its body, plus a delimiter
      -- and the newline before the next delimiter (LF or normalized CRLF).
      locate line (chunk,_) = (line + 2 + T.count "\n" chunk, line)
  pure (Snapshot raw (authorDB (concatMap bylines raw)), fmap (snd . mapAccumL locate 2) parsed)

snapshotAuthorDB :: GTXSnapshot -> AuthorDB
snapshotAuthorDB (Snapshot _ db) = db

readSnapshot :: FilePath -> IO GTXSnapshot
readSnapshot dir = withGTXReadLock dir (capture dir)

-- A second flock on another descriptor can block on our own writer lock.
snapshotIn :: GTXTransaction GTXSnapshot
snapshotIn = GTXTransaction (ask >>= liftIO . capture)

snapshotRows :: GTXSnapshot -> Stores MetadataList
snapshotRows (Snapshot raw db) = fmap (map (canonicalAuthors db)) raw

snapshotSlow :: GTXSnapshot -> IO (Stores MetadataList)
snapshotSlow snapshot = do
  allTags <- listTagsAll
  traverse (\(owner,rows) -> postprocessGTX allTags ("metadata" </> filename owner) (snapshotAuthorDB snapshot) rows)
           (enumerate (snapshotRows snapshot))

postprocessGTX :: [T.Text] -> FilePath -> AuthorDB -> MetadataList -> IO MetadataList
postprocessGTX allTags path db raw = do
  let allTagsSet = S.fromList allTags
  -- The per-entry cleanup is pure, independent & ~20× the cost of parsing, so evaluate it in parallel chunks
  -- (a no-op unless the executable is linked `-threaded` & run with `+RTS -N`). NOTE: this forces every field
  -- now, so an `error` in any entry's cleanup fires at read time rather than when (if ever) the field is used.
  validateGTXPaths path raw
  -- Keep historical rows readable for review and repair. Check paper
  -- identity in the full audit as well as before a rewrite.
  mapM_ (\(u,(_,_,_,_,fields,_,_)) ->
    either (\problem -> error (path ++ ": " ++ T.unpack problem)) pure (checkArxivDOI (pathText u) (lookup "doi" fields))) raw -- OK: diagnostic
  let results = parChunksDeep metadataChunkSize $ map (postprocessing allTagsSet allTags) raw
  results' <- mapM fixDate results
  validateGTXPaths path results'
  return results'
     where postprocessing :: S.Set T.Text -> [T.Text] -> ((Path, MetadataItem) -> (Path, MetadataItem))
           postprocessing allTagsSet' allTags' (u, (t, a, d, dc, kvs, ts, s)) =
                (mapPath (T.replace "⁄" "/") u,
                  (reformatTitle (trimNbsp t), authorsCanonicalize db (cleanAuthors a), guessDateFromLocalSchema (pathText u) d, dc, sort kvs,
                   uniqTags $ map (\tg -> if tg `S.member` allTagsSet' then tg else guessTagFromShort ts allTags' tg) $ pages2Tags (pathText u) $ tag2TagsWithDefault (pathText u) (T.unwords ts), s))
           reformatTitle :: T.Text -> T.Text
           reformatTitle = sed "“(.*)”" "‘\\1’"-- we avoid double-quotes in titles because they are usually being substituted into double-quote wrappers blindly, so you wind up with problems like `““Foo” Bar Baz”`. We do not substitute anything but double-curly quotes, because there are way too many edge-cases and other ways to use quotes (eg. citation HTML fragments in titles).

validateGTXPaths :: FilePath -> MetadataList -> IO ()
validateGTXPaths source xs =
  let badEntries =
        [ (i, p)
        | (i, (p, _)) <- zip [(1 :: Int)..] xs
        , invalidGTXKey (pathText p)
        ]
  in if null badEntries
       then return ()
       else error $
         "GTX.validateGTXPaths: invalid URL keys (record number, URL) in " ++
         source ++ ":\n" ++ ppShow badEntries

fixDate :: (Path, MetadataItem) -> IO (Path, MetadataItem)
fixDate x@(_,(_,_,"",_,_,_,_))             = return x
fixDate x@(p,(t,a,d,dd,doi,tags,abstract)) = if isDate d then return x else
              do d' <- guessDateFromString (d <> ", " <> pathText p <> ", \"" <> t <> "\" by " <> a)
                 if d' == "" then return x else
                   if isDate d' then return (p,(t,a,d',dd,doi,tags,abstract))
                   else errorT $ "GTX.readGTXSlow.fixDate: attempted to parse a malformed date but the result was also malformed; original 'date': " <> d <> "; parsed 'date': " <> d' <> "; original metadata item: " <> tshow x

parseGTX :: T.Text -> MetadataList
parseGTX = parseGTXWith id

-- parse, applying a cleanup function to each author field (while it is still `Text`):
parseGTXWith :: (T.Text -> T.Text) -> T.Text -> MetadataList
parseGTXWith cleanAuthor = parseGTXBytes cleanAuthor . TE.encodeUtf8

parseGTXBytes :: (T.Text -> T.Text) -> B.ByteString -> MetadataList
parseGTXBytes cleanAuthor = map snd . parseGTXWithSource cleanAuthor

-- Keep each source body alongside its decoded fields for review tools.
-- The body excludes the delimiter and uses LF, preserving field spelling,
-- repeated tags and extra blank lines. Only the last can include a final LF.
parseGTXWithSource :: (T.Text -> T.Text) -> B.ByteString -> [(T.Text, (Path, MetadataItem))]
parseGTXWithSource cleanAuthor = parseRecords (tupleize cleanAuthor)

-- The read-only inspector and diff must be able to show the actual spelling,
-- duplicates and obsolete keys in a file being repaired. Keep the same framing,
-- syntax and ID checks as before. A review result cannot bypass encodeRecord.
parseGTXForReview :: B.ByteString -> [(T.Text, (Path, MetadataItem))]
parseGTXForReview = parseRecords (tupleizeWith id review)
  where
    review fields raw = case Misc.parseRaw raw of
      Left err -> invalid err
      Right kvs -> case [err | ("id",v) <- kvs, Left err <- [Misc.entry "id" v]] of
        [] -> kvs
        err:_ -> invalid err
      where invalid err = errorT ("GTX.parseGTXForReview: GTX review: " <> err <> " : " <> tshow fields)

parseRecords :: ([T.Text] -> (Path, MetadataItem)) -> B.ByteString -> [(T.Text, (Path, MetadataItem))]
parseRecords decode bytes = case startDocument bytes of
  Left err -> errorT err
  Right (_, Nothing) -> []
  Right (ending, Just body) -> go ending 1 body
  where
    go ending n input = case nextRecord ending n input of
      Left err -> errorT err
      Right (Slice record blankTag rest) ->
        let raw = TE.decodeUtf8 record
            text = case ending of
              LF -> raw
              CRLF -> T.replace "\r\n" "\n" raw
            -- An empty tag immediately before the next delimiter has
            -- its terminating newline in that delimiter.
            fields = if blankTag then T.lines text ++ [""] else T.lines text
        in (text, decode fields) : maybe [] (go ending (n+1)) rest

tupleize :: (T.Text -> T.Text) -> [T.Text] -> (Path, MetadataItem)
tupleize cleanAuthor = tupleizeWith cleanAuthor doiOrIDorKV

tupleizeWith :: (T.Text -> T.Text) -> ([T.Text] -> T.Text -> [(T.Text,T.Text)]) -> [T.Text] -> (Path, MetadataItem)
tupleizeWith _ _ x@("":_) = error $ "GTX.tupleizeWith: a record without a URL: " ++ show x
tupleizeWith cleanAuthor parseField x@(f:t:a:d:dc:kvs:tags:abstract) = (toPath f,
                                        (t,
                                         cleanAuthor a,
                                         d,
                                         dc,
                                         parseField x kvs,
                                         nubOrd $ T.words tags,
                                         if abstract==[""] then "" else T.unlines abstract))
tupleizeWith _ _ [] = error   "GTX.tupleizeWith: empty record (a '---' separator followed by nothing: truncated file, or doubled separator?)"
tupleizeWith _ _ x  = error $ "GTX.tupleizeWith: missing mandatory list entries: " ++ show x

-- Only the runner can turn a transaction into IO. The directory stays
-- locked throughout, including across reads, checks and multiple writes.
-- This serializes writers, but does not roll back files on failure.
newtype GTXTransaction a = GTXTransaction (ReaderT FilePath IO a)
  deriving (Functor, Applicative, Monad, MonadIO)

runGTXTransaction :: FilePath -> GTXTransaction a -> IO a
runGTXTransaction directory (GTXTransaction action) =
  withGTXLock directory (runReaderT action directory)

inDirectory :: FilePath -> IO a -> GTXTransaction a
inDirectory path action = GTXTransaction $ do
  directory <- ask
  unless (equalFilePath directory (takeDirectory path)) $
    liftIO $ ioError $ userError ("GTX file outside locked directory " ++ show directory ++ ": " ++ path)
  liftIO action

readGTXIn :: FilePath -> GTXTransaction MetadataList
readGTXIn path = inDirectory path (readUnlocked path)

-- Keys are written in their canonical spelling, like the links which look them up.
writeGTX :: FilePath -> MetadataList -> IO ()
writeGTX f ml = runGTXTransaction (takeDirectory f) $ writeGTXIn f ml

writeGTXIn :: FilePath -> MetadataList -> GTXTransaction ()
writeGTXIn f rows = do
  today <- liftIO C.todayDayString
  writeWithDefault today f rows

-- A refresh cannot manufacture a modification date for an old record,
-- including untouched records in the same file.
refreshGTXIn :: FilePath -> MetadataList -> GTXTransaction ()
refreshGTXIn = writeWithDefault ""

writeWithDefault :: T.Text -> FilePath -> MetadataList -> GTXTransaction ()
writeWithDefault today f m0 = inDirectory f $ do
  let ml = map (first (mapPath canonicalURL)) m0
  validateGTXPaths f ml
  db <- aliasesForFile f (bylines ml)
  records <- either error pure $ traverse (encodeRecord f today . canonicalAuthors db) ml
  (ending, _) <- fileLayout f
  -- 0 records are written as a zero-byte file (which `parseGTX` reads back as 0 records): unlike a
  -- generated page, a GTX database may legitimately become empty (the last auto.gtx entry is promoted or cleaned up).
  void $ GL.lock $ (if null ml then writeUpdatedFileOrEmpty else writeUpdatedFile) "gtx" f $
    renderRecords ending records

-- An append only needs the header and last byte, even for a large cache.
-- Supply a missing terminator after a final nonempty tag or abstract.
fileLayout :: FilePath -> IO (LineEnding, Bool)
fileLayout path = do
  exists <- doesFileExist path
  if not exists then pure (LF, False) else withBinaryFile path ReadMode $ \handle -> do
    prefix <- B.hGet handle 5
    if B.null prefix then pure (LF, False) else do
      hSeek handle SeekFromEnd (-1)
      final <- B.hGet handle 1
      pure (detectEnding prefix, final /= "\n")

renderRecords :: LineEnding -> [EncodedRecord] -> T.Text
renderRecords ending records =
  let text = T.unlines (concatMap recordLines records)
  in case ending of
    LF -> text
    CRLF -> T.replace "\n" "\r\n" text

-- Check the final field text, including any separator exposed by trimming.
-- Validate the entire list before the writer can open a destination.
newtype EncodedRecord = EncodedRecord [T.Text]

recordLines :: EncodedRecord -> [T.Text]
recordLines (EncodedRecord fields) = fields

encodeRecord :: FilePath -> T.Text -> (Path, MetadataItem) -> Either String EncodedRecord
encodeRecord source today (key, item) = do
  MetadataFields t aut d dc misc tags abstract <- case checkedMetadataFields item of
    Left problem -> Left ("GTX: " ++ show key ++ " in " ++ source ++ ": " ++ T.unpack problem) -- OK: diagnostic
    Right checked -> Right checked
  case checkArxivDOI (T.strip (pathText key)) (Misc.doiValue misc) of
    Left problem -> Left ("GTX: " ++ source ++ ": " ++ T.unpack problem) -- OK: diagnostic
    Right () -> pure ()
  let fields = [ ("key", T.strip (pathText key))
               , ("title", line t)
               , ("author", line aut)
               , ("publication date", line d)
               , ("added date", line (if T.null dc then today else dc))
               , ("metadata", Misc.render misc)
               , ("tags", line (T.unwords tags))
               ]
      line = T.strip . gtxOneLine
      -- Normalize before checking separators. Doing this while rendering
      -- can turn a literal "---\r" into a new record after validation.
      body = gtxAbstract (T.strip (T.replace "\r\n" "\n" abstract))
  case [name | (name, "---") <- fields] of
    bad:_ -> Left ("GTX: reserved separator in " ++ bad ++ " for " ++ show key ++ " in " ++ source)
    [] -> Right (EncodedRecord ("---" : map snd fields ++ [body]))

untupleize :: T.Text -> (Path, MetadataItem) -> [T.Text]
untupleize today = either error recordLines . encodeRecord "untupleize" today . canonicalAuthors manualAuthorDB

-- A GTX record is line-oriented: the fields before the abstract are exactly 1 line each, and records are split on a line
-- which is exactly '---'. So a line break inside a single-line field (eg. a scraped title "Foo\nBar", as LessWrong's API
-- returns for some posts: <https://github.com/ForumMagnum/ForumMagnum/issues/13385>) silently shifts every later field of its
-- record (the `created` date is read as the key-values, the title as the author…), and a '---' line inside an abstract splits
-- its record in 2. Whatever a scraper or API hands us, the writer must not be able to produce either:
-- line breaks in single-line fields become spaces, & an abstract line '---' is escaped (it renders identically).
gtxOneLine :: T.Text -> T.Text
gtxOneLine s = if T.any isGTXLineBreak s then T.intercalate " " $ filter (not . T.null) $ map T.strip $ T.split isGTXLineBreak s else s
  where isGTXLineBreak c = c `T.elem` "\n\r\v\f\x85\x2028\x2029" -- (`T.lines` splits only on '\n', but the rest are line breaks to an editor or reader)

gtxAbstract :: T.Text -> T.Text
gtxAbstract s = if "---" `T.isInfixOf` s then T.intercalate "\n" $ map (\l -> if l == "---" then "&#45;--" else l) $ T.splitOn "\n" s else s

doiOrIDorKV :: [T.Text] -> T.Text -> [(T.Text,T.Text)]
doiOrIDorKV mi s = case Misc.parseMisc s of
  Right misc -> Misc.pairs misc
  Left problem -> errorT $ "GTX.doiOrIDorKV: " <> problem <> " : " <> tshow mi

-- Clean the auto.gtx cache by sorting/deduplicating & re-normalizing titles & filling in DOIs (so that new title & DOI rules reach old entries); not a merger for curated GTX records (see format documentation above).
rewriteLinkMetadata :: MetadataList -> MetadataList -> FilePath -> IO ()
rewriteLinkMetadata half full gtx =
  runGTXTransaction (takeDirectory gtx) $ rewriteLinkMetadataIn half full gtx

rewriteLinkMetadataIn :: MetadataList -> MetadataList -> FilePath -> GTXTransaction ()
rewriteLinkMetadataIn half full gtx
  = do old <- readGTXIn gtx
       -- Validate before sorting, deduplication or the writer's whitespace trimming.
       liftIO $ validateGTXPaths gtx old
       -- de-duplicate by removing anything in auto.gtx which has been promoted to full/half:
       let (halfURLs,fullURLs) = (map fst half, map fst full)
       -- NOTE: must be a Set: a list `notElem` here is O(|auto| × (|half|+|full|)) String comparisons, which was ~82% of `checkMetadata`'s runtime (17 of 21 minutes at ~45k × ~42k entries).
       let betterURLs = S.fromList (halfURLs ++ fullURLs)
       let old' = filter (\(p,_) -> p `S.notMember` betterURLs) old
       let new = metadataMap old' -- NOTE: constructing a Map data structure automatically sorts/dedupes
       let newGTX = map (\(a,(b,c,d,dc,kvs,ts,f)) -> let defTag = tag2Default (pathText a) in (a, addURLDOI a (normalizeTitle b,c,d,dc,kvs, filter (/=defTag) ts, f))) $ -- flatten [(Path, (String, String, String, String, String))]
                     metadataRows new
       writeGTXIn gtx newGTX

-- append (rather than rewrite entirely) a new automatic annotation if its Path is not already in the auto-annotation database:
-- (Every new entry passes through here, even the blank one of a failed scrape, so this is where a DOI is read off the URL. Curated entries are never changed.)
appendLinkMetadata :: Path -> MetadataItem -> IO ()
appendLinkMetadata k item = do
  let l = canonicalURL (pathText k)
      i = addURLDOI (toPath l) item
  validateGTXPaths "metadata/auto.gtx" [(toPath l, i)]
  logInfo "appendLinkMetadata" "new metadata item" [showT l <> " : " <> tshowPretty i]
  overnight <- C.lateNight
  -- in comparison to `writeGTX`, entries generated using `appendLinkMetadata` have usually been found by compiling the site, which means, given slowness of compilation, they may well have been added the previous day, or day before that;
  -- if we are running after midnight, assume all new links are from the *previous* day:
  today <- if overnight then C.yesterdayDayString else C.todayDayString

  -- GTX removes as much delimiting as possible for easier editing/generation. This lack of explicit closing becomes a problem in one case: hand-editing 'auto.gtx' if the final entry lacks a tag and our text editor removes all but the final blank line (which then truncates the GTX entry). We solve this by simply tagging the last entry by hand, so there is exactly one trailing newline but that's the 'abstract' line and so it's fine.
  withGTXLock "metadata" $ do
    db <- aliasesIn "metadata" Nothing (bylines [(toPath l,i)])
    record <- either error pure (encodeRecord "metadata/auto.gtx" today (canonicalAuthors db (toPath l,i)))
    void $ GL.lock $ do
      (ending, needsTerminator) <- fileLayout "metadata/auto.gtx"
      let prefix = if needsTerminator then TE.decodeUtf8 (newline ending) else ""
      TIO.appendFile "metadata/auto.gtx" (prefix <> renderRecords ending [record])

-- A receipt is issued only by this process after it appends a negative.
-- A blank-looking record read from a curated database confers no such right.
data RecordedNegative = RecordedNegative Path T.Text

appendNegative :: Path -> IO RecordedNegative
appendNegative key = do
  today <- C.todayDayString
  let blank = ("","","",today,[],[],"")
  appendLinkMetadata key blank
  pure (RecordedNegative (mapPath canonicalURL key) today)

-- Preserve every other byte, including unrelated hand edits. A promotion,
-- duplicate key or change since our append makes the receipt unusable.
upgradeNegative :: RecordedNegative -> MetadataItem -> IO Bool
upgradeNegative (RecordedNegative key today) item = runGTXTransaction "metadata" $ inDirectory path $ do
  content <- TIO.readFile path
  old <- either error pure $ encodeRecord path today (key, addURLDOI key ("","","",today,[],[],"")) -- as `appendLinkMetadata` stored it
  let ending = if "---\r\n" `T.isPrefixOf` content then CRLF else LF
      nl = TE.decodeUtf8 (newline ending)
      start = "---" <> nl <> pathText key <> nl
      expected = renderRecords ending [old]
      (before, rest) = T.breakOn start content
  case T.stripPrefix expected rest of
    Just after | T.null before || "\n" `T.isSuffixOf` before,
                 T.null after || ("---" <> nl) `T.isPrefixOf` after,
                 not (start `T.isInfixOf` after) -> do
      let item' = addURLDOI key item
      db <- aliasesIn "metadata" Nothing (bylines [(key,item')])
      record <- either error pure $ encodeRecord path today (canonicalAuthors db (key,item'))
      GL.lock $ writeUpdatedFile "gtx" path (before <> renderRecords ending [record] <> after)
      pure True
    _ -> pure False
  where path = "metadata/auto.gtx"
