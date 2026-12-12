#!/usr/bin/env runghc
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Data.List (isSuffixOf)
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
import qualified Data.Text as T (pack, unpack)
import Utils (printGreen)

import GenerateSimilar.Rankings (refreshRankings)
import qualified GenerateSimilar as GS
import qualified Config.GenerateSimilar as C (cacheDirectory, maxEmbedAtOnce)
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
  CM.cd

  createDirectoryIfMissing True C.cacheDirectory
  withFile (C.cacheDirectory </> "worker.lock") AppendMode $ \lockHandle -> do
    hLock lockHandle ExclusiveLock
    run

run :: IO ()
run = do
  args <- getArgs
  let !mode = parseMode args

  md <- readLinkMetadata
  let annotatedPaths = annotatedMetadataPaths md

  bdb <- readBacklinksDB
  edb <- GS.readEmbeddings
  printGreen $ "Read databases. Mode: " ++ show mode

  let todo = take C.maxEmbedAtOnce $ missingEmbeddingsByRecency md edb annotatedPaths

  edbUpdated <- updateEmbeddings md bdb edb todo
  case mode of
    EmbedOnly -> printGreen "Updated embeddings only."
    _ -> do
      let corpus = map GS.stripEmbedding $ GS.pruneEmbeddings md edbUpdated
          embedded = S.fromList [p | (p,_,_,_,xs) <- corpus, p /= "", not (null xs)]
          targets = filter (`S.member` embedded) annotatedPaths
      refreshRankings (mode == RewriteAll) md bdb corpus targets

annotatedMetadataPaths :: Metadata -> [FilePath]
annotatedMetadataPaths md =
  filter (not . indexPath) $
  map (T.unpack . fst) $
  reverse $
  sortItemPathDateModified $
  M.toList $
  M.filter (\(_, _, _, _, _, _, abst) -> abst /= "") md
 where
  indexPath :: FilePath -> Bool
  indexPath f = not (null f) && head f == '/' && "/index" `isSuffixOf` f

missingEmbeddingsByRecency :: Metadata -> GS.Embeddings -> [FilePath] -> [(Path, MetadataItem)]
missingEmbeddingsByRecency md edb annotatedPaths =
  let missingByPath = M.fromList $ GS.missingEmbeddings md edb
  in [ (p, mi)
     | p <- map T.pack annotatedPaths
     , Just mi <- [M.lookup p missingByPath]
     ]

updateEmbeddings :: Metadata -> Backlinks -> GS.Embeddings -> [(Path, MetadataItem)] -> IO GS.Embeddings
updateEmbeddings _ _ edb [] = do
  printGreen "All embeddings up to date."
  return edb
updateEmbeddings md bdb edb todo = do
  printGreen $ "Embedding…\n" ++ unlines (map show todo)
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
