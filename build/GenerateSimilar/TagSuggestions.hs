{-# LANGUAGE OverloadedStrings #-}
-- Interactive review only. The saved input text, not just today's GTX
-- tags, determines whether a vector can serve as an unlabelled query.
module GenerateSimilar.TagSuggestions (preparePool, queries, suggest, Evidence(Evidence)) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (foldl', sortOn)
import qualified Data.Map.Strict as M (empty, findWithDefault, fromList, fromListWith, insert, lookup, toAscList, toList, Map)
import qualified Data.Set as S (disjoint, empty, fromList, union, Set)
import qualified Data.Text as T (isInfixOf, null, strip, toCaseFold, Text)

import qualified GenerateSimilar as G (embeddings2Index, embeddingToRow, nearestRowKWith, sha256, validateEmbeddings, EmbeddingIndex, EmbeddingRow, Embeddings,
                                       Neighbors)
import qualified GenerateSimilar.Checked as Checked (embedding, usableByPath)
import LinkMetadataTypes (Metadata)
import Metadata.LinkKey (LinkKey)
import Path (pathKey, pathText, Path)
import Utils (kvDOI)

import qualified Config.GenerateSimilar as C (bestNEmbeddings, blackList, maxDistance)

-- A repeated URL, identical saved document, or DOI mirror gets one vote.
data Identity = URL LinkKey | DOI T.Text | Document T.Text deriving (Eq, Ord)
data Query = Query G.EmbeddingRow (S.Set Identity)
data Labelled = Labelled (S.Set Identity) [T.Text]
data Pool = Pool (M.Map Path Query) (M.Map Path Labelled) (Maybe G.EmbeddingIndex)
data Evidence = Evidence T.Text G.Neighbors deriving (Eq, Show)

queries :: Pool -> M.Map Path Query
queries (Pool qs _ _) = qs

preparePool :: Metadata -> G.Embeddings -> Pool
preparePool md es = Pool unlabelled labels index
  where
    usable = Checked.usableByPath (G.validateEmbeddings "tag suggestions" es)
    entries = [(p,e,doc,model,ids,tags) | (p,cached) <- M.toAscList usable
              , Just (_,_,_,_,kv,tags,_) <- [M.lookup (pathKey p) md]
              , let e@(_,_,doc,model,_) = Checked.embedding cached
                    doi = T.toCaseFold (T.strip $ kvDOI kv)
                    ids = S.fromList $ URL (pathKey p) :
                          [DOI doi | not (T.null doi)] ++
                          [Document (G.sha256 doc) | not (T.null $ T.strip doc)]]
    unlabelled = M.fromList
      [(p,Query (G.embeddingToRow e) ids) | (p,e,doc,_,ids,[]) <- entries
        , not (T.null (T.strip doc)), not ("keywords:" `T.isInfixOf` T.toCaseFold doc)]
    -- Deduplicate before the bounded search, so mirrors cannot crowd
    -- independent works out of the top k. Keep model spaces separate.
    (_,kept) = foldl' add (M.empty,[]) entries
    add acc@(seen,rows) (p,e,_,model,ids,tags)
      | null tags || C.blackList (pathText p) || not (S.disjoint ids known) = acc
      | otherwise = (M.insert model (S.union ids known) seen,
                     (p,Labelled ids (nubOrd tags),e):rows)
      where known = M.findWithDefault S.empty model seen
    labels = M.fromList [(p,l) | (p,l,_) <- kept]
    index = if null kept then Nothing else Just (G.embeddings2Index [e | (_,_,e) <- kept])

-- Rank by number of distinct supporting works, then closest hit and
-- tag spelling. Distances are evidence, not calibrated probabilities.
suggest :: Pool -> Query -> [Evidence]
suggest (Pool _ _ Nothing) _ = []
suggest (Pool _ labels (Just index)) (Query row own) =
  [Evidence tag hits | (tag,hits) <- sortOn rank (M.toList grouped)]
  where
    eligible p = case M.lookup p labels of
      Just (Labelled ids _) -> S.disjoint own ids
      Nothing -> False
    nearest = G.nearestRowKWith eligible index C.bestNEmbeddings row
    grouped = M.fromListWith (flip (++))
      [(tag,[hit]) | hit@(p,d) <- nearest, d < C.maxDistance,
                     Just (Labelled _ tags) <- [M.lookup p labels], tag <- tags]
    rank (tag,hits) = (negate (length hits),map snd hits,tag)
