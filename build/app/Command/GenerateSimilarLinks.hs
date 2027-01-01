{-# LANGUAGE OverloadedStrings #-}

module Command.GenerateSimilarLinks (main) where

import Control.Exception (evaluate)
import Control.Monad (void, when)
import qualified Data.Map.Strict as M (filter, fromList, lookup)
import qualified Data.Set as S (fromList, member)
import qualified Data.Text as T (isPrefixOf, isSuffixOf)
import GHC.IO.Handle.Lock (hLock, LockMode(ExclusiveLock))
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.FilePath ((</>))
import System.IO (withFile, IOMode(AppendMode))

import qualified GenerateSimilar as GS (embed, missingEmbeddings, pruneEmbeddings, readEmbeddings, stripEmbedding, writeEmbeddings, Embeddings)
import GenerateSimilar.Rankings (refreshRankings)
import LinkBacklink (readBacklinksDB, Backlinks)
import LinkMetadata (readLinkMetadata, sortItemPathDateModified)
import LinkMetadataTypes (hasAbstract, metadataRows, Metadata, MetadataItem)
import Path (pathText, Path)
import Utils (logInfo, tshow)

import qualified Config.GenerateSimilar as C (cacheDirectory, maxDistance, maxEmbedAtOnce, rankingLimits)
import qualified Config.Misc as CM (cd)

data Mode = MissingOnly | EmbedOnly | RewriteAll deriving (Eq, Show)

parseMode :: [String] -> Mode
parseMode [] = MissingOnly
parseMode ["--update-only-missing-embeddings"] = MissingOnly
parseMode ["--only-embed"] = EmbedOnly
parseMode ["--all"] = RewriteAll
parseMode ["--rewrite-all"] = RewriteAll
parseMode args =
  error $ "Command.GenerateSimilarLinks.parseMode: unrecognized arguments: " ++ show args ++
          "; supported modes are [], --update-only-missing-embeddings, --only-embed, --all, --rewrite-all"

main :: IO ()
main = do
  mode <- parseMode <$> getArgs
  -- Reject bad settings before creating the lock, reading databases or contacting the service.
  when (mode /= EmbedOnly) $ do
    void $ evaluate C.rankingLimits
    void $ evaluate C.maxDistance
  void $ evaluate C.maxEmbedAtOnce
  CM.cd

  createDirectoryIfMissing True C.cacheDirectory
  withFile (C.cacheDirectory </> "worker.lock") AppendMode $ \lockHandle -> do
    hLock lockHandle ExclusiveLock
    run mode

run :: Mode -> IO ()
run mode = do
  md <- readLinkMetadata
  let annotatedPaths = annotatedMetadataPaths md

  bdb <- readBacklinksDB
  edb <- GS.readEmbeddings
  logInfo "run" "read databases; mode" [tshow mode]

  let todo = take (fromIntegral C.maxEmbedAtOnce) $ missingEmbeddingsByRecency md edb annotatedPaths

  edbUpdated <- updateEmbeddings md bdb edb todo
  case mode of
    EmbedOnly -> logInfo "run" "updated embeddings only" []
    _ -> do
      let corpus = map GS.stripEmbedding $ GS.pruneEmbeddings md edbUpdated
          embedded = S.fromList [p | (p,_,_,_,xs) <- corpus, not (null xs)]
          targets = filter (`S.member` embedded) annotatedPaths
      refreshRankings (mode == RewriteAll) md bdb corpus targets

annotatedMetadataPaths :: Metadata -> [Path]
annotatedMetadataPaths md =
  filter (not . indexPath) $
  map fst $
  reverse $
  sortItemPathDateModified $
  metadataRows $
  M.filter (\(_, _, _, _, _, _, abst) -> hasAbstract abst) md
 where
  indexPath :: Path -> Bool
  indexPath f = "/" `T.isPrefixOf` pathText f && "/index" `T.isSuffixOf` pathText f

missingEmbeddingsByRecency :: Metadata -> GS.Embeddings -> [Path] -> [(Path, MetadataItem)]
missingEmbeddingsByRecency md edb annotatedPaths =
  let missingByPath = M.fromList $ GS.missingEmbeddings md edb
  in [ (p, mi)
     | p <- annotatedPaths
     , Just mi <- [M.lookup p missingByPath]
     ]

updateEmbeddings :: Metadata -> Backlinks -> GS.Embeddings -> [(Path, MetadataItem)] -> IO GS.Embeddings
updateEmbeddings _ _ edb [] = do
  logInfo "updateEmbeddings" "all embeddings up to date" []
  return edb
updateEmbeddings md bdb edb todo = do
  logInfo "updateEmbeddings" "embedding…" (map tshow todo)
  newEmbeddings <- mapM (GS.embed edb md bdb) todo
  logInfo "updateEmbeddings" "generated embeddings" []

  let edbPruned = GS.pruneEmbeddings md (edb ++ newEmbeddings)

  GS.writeEmbeddings edbPruned
  logInfo "updateEmbeddings" "wrote embeddings" []
  return edbPruned
