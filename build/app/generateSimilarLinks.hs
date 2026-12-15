#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Exception (evaluate)
import Control.Monad (void, when)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import GHC.IO.Handle.Lock (LockMode(ExclusiveLock), hLock)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.Environment (getArgs)
import System.IO (IOMode(AppendMode), withFile)

import LinkBacklink (Backlinks, readBacklinksDB)
import LinkMetadata (readLinkMetadata, sortItemPathDateModified)
import LinkMetadataTypes (Metadata, MetadataItem, Path)
import qualified Data.Text as T (unlines, isPrefixOf, isSuffixOf)
import Utils (tshow, printGreen)

import GenerateSimilar.Rankings (refreshRankings)
import qualified GenerateSimilar as GS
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
  error $ "generateSimilarLinks: unrecognized arguments: " ++ show args ++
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
  printGreen $ "Read databases. Mode: " <> tshow mode

  let todo = take (fromIntegral C.maxEmbedAtOnce) $ missingEmbeddingsByRecency md edb annotatedPaths

  edbUpdated <- updateEmbeddings md bdb edb todo
  case mode of
    EmbedOnly -> printGreen "Updated embeddings only."
    _ -> do
      let corpus = map GS.stripEmbedding $ GS.pruneEmbeddings md edbUpdated
          embedded = S.fromList [p | (p,_,_,_,xs) <- corpus, p /= "", not (null xs)]
          targets = filter (`S.member` embedded) annotatedPaths
      refreshRankings (mode == RewriteAll) md bdb corpus targets

annotatedMetadataPaths :: Metadata -> [Path]
annotatedMetadataPaths md =
  filter (not . indexPath) $
  map fst $
  reverse $
  sortItemPathDateModified $
  M.toList $
  M.filter (\(_, _, _, _, _, _, abst) -> abst /= "") md
 where
  indexPath :: Path -> Bool
  indexPath f = "/" `T.isPrefixOf` f && "/index" `T.isSuffixOf` f

missingEmbeddingsByRecency :: Metadata -> GS.Embeddings -> [Path] -> [(Path, MetadataItem)]
missingEmbeddingsByRecency md edb annotatedPaths =
  let missingByPath = M.fromList $ GS.missingEmbeddings md edb
  in [ (p, mi)
     | p <- annotatedPaths
     , Just mi <- [M.lookup p missingByPath]
     ]

updateEmbeddings :: Metadata -> Backlinks -> GS.Embeddings -> [(Path, MetadataItem)] -> IO GS.Embeddings
updateEmbeddings _ _ edb [] = do
  printGreen "All embeddings up to date."
  return edb
updateEmbeddings md bdb edb todo = do
  printGreen $ "Embedding…\n" <> T.unlines (map tshow todo)
  newEmbeddings <- mapM (GS.embed edb md bdb) todo
  printGreen "Generated embeddings."

  let edbMerged = mergeEmbeddingsByPath $ edb ++ newEmbeddings
      edbPruned = GS.pruneEmbeddings md edbMerged

  GS.writeEmbeddings edbPruned
  printGreen "Wrote embeddings."
  return edbPruned

mergeEmbeddingsByPath :: GS.Embeddings -> GS.Embeddings
mergeEmbeddingsByPath es =
  M.elems $ M.fromList [(p, e) | e@(p, _, _, _, _) <- es]
