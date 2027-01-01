{-# LANGUAGE OverloadedStrings #-}
module GenerateSimilar.Rankings (refreshRankings, refreshRankingsWith) where

import Control.Monad (forM, unless, when)
import qualified Data.Map.Strict as M (elems, empty, filter, fromList, fromListWith, keys, keysSet, lookup, map, null, toList, Map)
import Data.Maybe (fromMaybe)
import qualified Data.Set as S (difference, empty, fromList, notMember, singleton, size, toList, union, unions, Set)
import qualified Data.Text as T (empty, null, snoc, unsnoc, Text)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>))

import BinaryCache (cacheFile, cachePath, readCache, requireCache, saveCache, CacheFile)
import qualified GenerateSimilar as GS (citationIndex, corpusStamp, directlyLinked, embeddings2Index, incrementalLookups, lookupPathK, seriateGreedy, sha256,
                                        similarFragmentWorthWritingWith, writeOutMatchWithLinksWith, CorpusStamp, Embeddings, Neighbors)
import GenerateSimilar.Limits (minimumCount, minimumInt, neighborCount, neighborInt, RankingLimits)
import LinkBacklink (fragmentFile, fragmentFiles, fragmentFor, Backlinks, FragmentKind(Similar))
import LinkMetadataTypes (Metadata)
import Path (pathKey, pathText, Path)
import Utils (logError, logInfo, tshow, Topic(Url))

import qualified Config.GenerateSimilar as C (cacheDirectory, maxDistance, rankingLimits)
import qualified Config.Misc as CM (currentYear)

-- A snapshot describes both the corpus used to rank and the last successful
-- rendering of each target. Bump the format on changes to ranking/rendering
-- semantics that are not represented by these inputs.
type RankingSnapshot = (Int, Int, GS.CorpusStamp, M.Map Path (GS.Neighbors, T.Text))

snapshotFile :: CacheFile RankingSnapshot
snapshotFile = cacheFile (C.cacheDirectory </> "rankings.bin")

dirtyFile :: CacheFile [Path]
dirtyFile = cacheFile (cachePath snapshotFile ++ ".pending")

protectedFile :: CacheFile (S.Set FilePath)
protectedFile = cacheFile (cachePath snapshotFile ++ ".protected")

-- The snapshot to continue from, and the targets a discarded snapshot owned fragments for.
-- A snapshot in the current format but for another number of neighbors has useless rankings & stamps, which are dropped;
-- but its target keys are still the only record of which fragments on disk are ours to retire. (They used to be dropped
-- too: a target removed in the same refresh as a change of k kept its fragment forever.)
-- Nothing is inferred from a file which does not decode, or which is in another format.
-- Even an empty rebuild must replace the old file, or a later run
-- could retire the same owners twice.
data SnapshotRead = Missing | Reusable RankingSnapshot | Rebuild [Path]

data Decision = Publish | Suppress deriving (Eq)

decodeDecision :: T.Text -> T.Text -> Maybe Decision
decodeDecision inputs stamp = case T.unsnoc stamp of
  Just (prefix,'+') | prefix == inputs -> Just Publish
  Just (prefix,'-') | prefix == inputs -> Just Suppress
  _ -> Nothing

readSnapshot :: Int -> IO SnapshotRead
readSnapshot bestN = do
  exists <- doesFileExist (cachePath snapshotFile)
  if not exists then return Missing else do
    parsed <- readCache snapshotFile
    case parsed of
      Right snapshot@(v,k,_,rows) | v == snapshotFormat ->
        if k == bestN then return (Reusable snapshot)
        else logInfo "readSnapshot" "rebuilding similarity snapshot for a new number of neighbors" [] >> return (Rebuild (M.keys rows))
      _ -> logInfo "readSnapshot" "rebuilding incompatible similarity snapshot" [] >> return (Rebuild [])

-- 2: paths, stamps & the hashed metadata item are `Text` (#24); a format-1 snapshot is rebuilt from scratch.
snapshotFormat :: Int
snapshotFormat = 2

refreshRankings :: Bool -> Metadata -> Backlinks -> GS.Embeddings -> [Path] -> IO ()
refreshRankings = refreshRankingsWith C.rankingLimits

-- The 2 settings which decide what is published are parameters, so that a change of configuration can be tested:
-- the minimum number of suggestions for a fragment, & the number of neighbors looked up.
refreshRankingsWith :: RankingLimits -> Bool -> Metadata -> Backlinks -> GS.Embeddings -> [Path] -> IO ()
refreshRankingsWith limits rewriteAll md bdb corpus targets = limits `seq` C.maxDistance `seq` do
  let bestN = neighborInt limits
      k = neighborCount limits
  previous <- readSnapshot bestN
  let (_,_,old,oldRows) = case previous of
        Reusable snapshot -> snapshot
        _ -> (snapshotFormat, bestN, M.empty, M.empty)
      formerOwners = case previous of
        Rebuild owners -> owners
        _ -> []
  interrupted <- doesFileExist (cachePath dirtyFile)
  pending <- if interrupted then requireCache dirtyFile else return []
  hasProtection <- doesFileExist (cachePath protectedFile)
  protectedBefore <- if hasProtection then requireCache protectedFile else return S.empty
  let full = rewriteAll || interrupted
      ix = GS.embeddings2Index corpus
      current = if null uniqueTargets then M.empty else GS.corpusStamp ix
      lookupOne = GS.incrementalLookups k ix old current
      outputPath = fragmentFile . fragmentFor Similar . pathKey
      -- Old writers truncated after appending .html. Both spellings can share
      -- an existing file with another owner, even across the two schemes.
      aliases = S.fromList . fragmentFiles Similar . pathText
      claims = M.fromListWith S.union
        [(file, S.singleton p) | p <- targets, file <- S.toList (aliases p)]
      collisions = M.filter ((> 1) . S.size) claims
      skipped = S.unions (M.elems collisions)
      uniqueTargets = filter (`S.notMember` skipped) targets
      protected = S.union protectedBefore (S.unions $ map aliases $ S.toList skipped)
      currentFiles = S.fromList (map outputPath targets)
      linked = GS.directlyLinked (GS.citationIndex bdb)
      title p = case M.lookup (pathKey p) md of
        Just (t,_,_,_,_,_,a) | not (T.null a) -> t
        _ -> T.empty
  unless (M.null collisions) $
    logError Url "refreshRankingsWith" "ambiguous similarity files; preserving files and skipping owners"
      (map tshow (M.toList $ M.map S.toList collisions))
  createDirectoryIfMissing True C.cacheDirectory
  -- Skipped owners leave no ranking rows. Remember their files separately so
  -- later cleanup cannot infer sole ownership after a collision disappears.
  -- A unique owner may regenerate its current file, but retirement still must
  -- preserve historically ambiguous files. Record protection before any write.
  when (protected /= protectedBefore) $ saveCache protectedFile protected
  -- Leave a recovery marker until all fragments and the atomic snapshot have
  -- landed. A subsequent invocation can recover even if inputs were reverted.
  let known = S.toList $ S.unions [S.fromList pending, S.fromList formerOwners, M.keysSet oldRows, S.fromList targets]
  saveCache dirtyFile known
  rows <- forM uniqueTargets $ \p -> do
    let prev = M.lookup p oldRows
        hits = if full then GS.lookupPathK ix k p else lookupOne p (fst <$> prev)
        linkedToP = linked p
        candidates = map fst $ filter ((< C.maxDistance) . snd) hits
        -- Everything the fragment, & the decision to publish one, depend on. The decision itself is the stamp's last
        -- character, so that a warm refresh need not re-derive it (it parses the target's abstract for its links).
        -- The minimum is an input of the decision: without it, a change of that setting left every cached decision stale.
        inputs = GS.sha256 (minimumInt limits, CM.currentYear, p, M.lookup (pathKey p) md,
                  [(h, M.lookup h current, title h, linkedToP h) | h <- candidates])
        cached = if full then Nothing else prev >>= decodeDecision inputs . snd
        decide = if GS.similarFragmentWorthWritingWith (minimumCount limits) md linkedToP p candidates
                 then Publish else Suppress
        renderable = fromMaybe decide cached == Publish
        stamp = T.snoc inputs (if renderable then '+' else '-')
        file = outputPath p
    exists <- doesFileExist file
    when (full || (snd <$> prev) /= Just stamp || exists /= renderable) $
      if renderable then case candidates of
        first : _ -> GS.writeOutMatchWithLinksWith limits md linkedToP (p, GS.seriateGreedy ix candidates first)
        [] -> return ()
      else when (exists && S.notMember file protected) (removeFile file)
    return (p, (hits,stamp))
  -- Delete only artifacts of known owners. The legacy writer truncated the
  -- entire filename *after* appending .html; recover those names as well.
  let obsolete = S.unions (map aliases known) `S.difference` S.union currentFiles protected
  mapM_ removeExisting obsolete
  let next = (snapshotFormat, bestN, current, M.fromList rows)
      shouldWrite = case previous of
        Reusable snapshot -> next /= snapshot
        Rebuild _ -> True
        Missing -> not (M.null current && null rows)
  when shouldWrite $ saveCache snapshotFile next
  removeFile (cachePath dirtyFile)

removeExisting :: FilePath -> IO ()
removeExisting file = doesFileExist file >>= \exists -> when exists (removeFile file)
