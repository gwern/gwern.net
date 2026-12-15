{-# LANGUAGE OverloadedStrings #-}
module GenerateSimilar.Rankings (refreshRankings, refreshRankingsWith) where

import Control.Monad (forM, unless, when)
import qualified Data.Binary as DB
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath ((</>))
import System.IO (hClose)
import System.IO.Temp (withTempFile)

import qualified Config.Misc as CM (currentYear)
import qualified Config.GenerateSimilar as C
import qualified GenerateSimilar as GS
import GenerateSimilar.Limits (RankingLimits, minimumCount, minimumInt, neighborCount, neighborInt)
import LinkBacklink (Backlinks, forwardCallerKeys, getSimilarLink)
import LinkMetadataTypes (Metadata, Path)
import Utils (urlEncodeT, tshow, printGreen, printRed)

-- A snapshot describes both the corpus used to rank and the last successful
-- rendering of each target. Bump the format on changes to ranking/rendering
-- semantics that are not represented by these inputs.
type RankingSnapshot = (Int, Int, GS.CorpusStamp, M.Map Path (GS.Neighbors, T.Text))

snapshotPath :: FilePath
snapshotPath = C.cacheDirectory </> "rankings.bin"

-- The snapshot to continue from, and the targets a discarded snapshot owned fragments for.
-- A snapshot in the current format but for another number of neighbors has useless rankings & stamps, which are dropped;
-- but its target keys are still the only record of which fragments on disk are ours to retire. (They used to be dropped
-- too: a target removed in the same refresh as a change of k kept its fragment forever.)
-- Nothing is inferred from a file which does not decode, or which is in another format.
-- Also returned: whether the file on disk was discarded. It must then be replaced by this refresh's snapshot even if that
-- one is empty, or its owners would be retired again by every later refresh: deleting whatever had since been put at
-- their paths by another owner. (The new snapshot was only written if it differed from the *substituted* empty one, so
-- a change of k together with the removal of every target left the obsolete snapshot in place.)
readSnapshot :: Int -> IO (RankingSnapshot, [Path], Bool)
readSnapshot bestN = do
  exists <- doesFileExist snapshotPath
  if not exists then return (empty, [], False) else do
    parsed <- DB.decodeFileOrFail snapshotPath
    case parsed of
      Right snapshot@(v,k,_,rows) | v == snapshotFormat ->
        if k == bestN then return (snapshot, [], False)
        else printGreen "Rebuilding similarity snapshot for a new number of neighbors." >> return (empty, M.keys rows, True)
      _ -> printGreen "Rebuilding incompatible similarity snapshot." >> return (empty, [], True)
 where empty = (snapshotFormat, bestN, M.empty, M.empty)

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
  (snapshot@(_,_,old,oldRows), formerOwners, discarded) <- readSnapshot bestN
  let dirtyFile = snapshotPath ++ ".pending"
      protectedFile = snapshotPath ++ ".protected"
  interrupted <- doesFileExist dirtyFile
  pending <- if interrupted then DB.decodeFile dirtyFile else return []
  hasProtection <- doesFileExist protectedFile
  protectedBefore <- if hasProtection then DB.decodeFile protectedFile else return S.empty
  let full = rewriteAll || interrupted
      ix = GS.embeddings2Index corpus
      current = if null uniqueTargets then M.empty else GS.corpusStamp ix
      lookupOne = GS.incrementalLookups k ix old current
      outputPath = fst . getSimilarLink
      -- Old writers truncated after appending .html. Both spellings can share
      -- an existing file with another owner, even across the two schemes.
      legacy p = T.unpack (T.take 274 ("metadata/annotation/similar/" <> urlEncodeT p <> ".html")) -- OK: a file name
      aliases p = S.fromList [outputPath p, legacy p]
      claims = M.fromListWith S.union
        [(file, S.singleton p) | p <- targets, file <- S.toList (aliases p)]
      collisions = M.filter ((> 1) . S.size) claims
      skipped = S.unions (M.elems collisions)
      uniqueTargets = filter (`S.notMember` skipped) targets
      protected = S.union protectedBefore (S.unions $ map aliases $ S.toList skipped)
      currentFiles = S.fromList (map outputPath targets)
      -- Use the same caller identities in both directions as generateMatches:
      -- local essay anchors also identify the essay, but file/external
      -- fragments remain independent annotations.
      callerKeys = M.map (S.fromList . concatMap (concatMap forwardCallerKeys . snd)) bdb
      contains index a b = maybe False (S.member b) (M.lookup a index)
      linked a b = contains callerKeys a b || contains callerKeys b a
      title p = case M.lookup p md of
        Just (t,_,_,_,_,_,a) | not (T.null a) -> t
        _ -> T.empty
  unless (M.null collisions) $
    printRed $ "Ambiguous similarity files; preserving files and skipping owners: " <>
      tshow (M.toList $ M.map S.toList collisions)
  createDirectoryIfMissing True C.cacheDirectory
  -- Skipped owners leave no ranking rows. Remember their files separately so
  -- later cleanup cannot infer sole ownership after a collision disappears.
  -- A unique owner may regenerate its current file, but retirement still must
  -- preserve historically ambiguous files. Record protection before any write.
  when (protected /= protectedBefore) $ writeAtomic protectedFile protected
  -- Leave a recovery marker until all fragments and the atomic snapshot have
  -- landed. A subsequent invocation can recover even if inputs were reverted.
  let known = S.toList $ S.unions [S.fromList pending, S.fromList formerOwners, M.keysSet oldRows, S.fromList targets]
  writeAtomic dirtyFile known
  rows <- forM uniqueTargets $ \p -> do
    let prev = M.lookup p oldRows
        hits = if full then GS.lookupPathK ix k p else lookupOne p (fst <$> prev)
        candidates = map fst $ filter ((< C.maxDistance) . snd) hits
        -- Everything the fragment, & the decision to publish one, depend on. The decision itself is the stamp's last
        -- character, so that a warm refresh need not re-derive it (it parses the target's abstract for its links).
        -- The minimum is an input of the decision: without it, a change of that setting left every cached decision stale.
        inputs = GS.sha256 (minimumInt limits, CM.currentYear, p, M.lookup p md,
                  [(h, M.lookup h current, title h, linked p h) | h <- candidates])
        decided = case snd <$> prev of
          Just s | not full, T.dropEnd 1 s == inputs -> Just (T.takeEnd 1 s == T.singleton '+')
          _ -> Nothing
        renderable = fromMaybe (GS.similarFragmentWorthWritingWith (minimumCount limits) md (linked p) p candidates) decided
        stamp = inputs <> T.singleton (if renderable then '+' else '-')
        file = outputPath p
    exists <- doesFileExist file
    when (full || (snd <$> prev) /= Just stamp || exists /= renderable) $
      if renderable then case candidates of
        first : _ -> GS.writeOutMatchWithLinksWith limits md (linked p) (p, GS.seriateGreedy ix candidates first)
        [] -> return ()
      else when (exists && S.notMember file protected) (removeFile file)
    return (p, (hits,stamp))
  -- Delete only artifacts of known owners. The legacy writer truncated the
  -- entire filename *after* appending .html; recover those names as well.
  let obsolete = S.unions (map aliases known) `S.difference` S.union currentFiles protected
  mapM_ removeExisting obsolete
  let next = (snapshotFormat, bestN, current, M.fromList rows)
  when (discarded || next /= snapshot) $ writeAtomic snapshotPath next
  removeFile dirtyFile

writeAtomic :: DB.Binary a => FilePath -> a -> IO ()
writeAtomic dst value = withTempFile C.cacheDirectory "similar-rankings.tmp" $ \tmp handle -> do
  BL.hPut handle (DB.encode value)
  hClose handle
  renameFile tmp dst

removeExisting :: FilePath -> IO ()
removeExisting file = doesFileExist file >>= \exists -> when exists (removeFile file)
