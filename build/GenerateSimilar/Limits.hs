-- | Validate the publication threshold and the search capacity together.
-- The exact Int projections preserve the version 2 snapshot and decision hash.
module GenerateSimilar.Limits (distanceCutoff, minimumCount, minimumInt, mkRankingLimits, neighborCount, neighborInt, validDistance, RankingLimits) where

import Count (countToInt, mkCount, Count)

-- Both comparisons are necessary. NaN fails the positive range test.
validDistance :: Double -> Bool
validDistance d = 0 <= d && d <= 2

distanceCutoff :: Double -> Double
distanceCutoff d
  | validDistance d = d
  | otherwise = error $ "GenerateSimilar.Limits.distanceCutoff: Cosine distance cutoff must be finite and in [0,2], got " ++ show d

data RankingLimits = RankingLimits !Count !Count !Int !Int

data LimitsError = InvalidLimit String Integer | MinimumExceedsCapacity Integer Integer
  deriving Eq

instance Show LimitsError where
  show (InvalidLimit name n) =
    name ++ " must be a positive Int, got " ++ show n
  show (MinimumExceedsCapacity m k) =
    "minimumSuggestions (" ++ show m ++ ") exceeds bestNEmbeddings (" ++ show k ++ ")"

mkRankingLimits :: Integer -> Integer -> Either LimitsError RankingLimits
mkRankingLimits m k = do
  (minCount, minInt) <- checked "minimumSuggestions" m
  (capacity, capInt) <- checked "bestNEmbeddings" k
  if minCount <= capacity
    then Right (RankingLimits minCount capacity minInt capInt)
    else Left (MinimumExceedsCapacity m k)
 where
  checked name n
    | Just c <- mkCount n, Just i <- countToInt c = Right (c, i)
    | otherwise = Left (InvalidLimit name n)

minimumCount, neighborCount :: RankingLimits -> Count
minimumCount (RankingLimits m _ _ _) = m
neighborCount (RankingLimits _ k _ _) = k

minimumInt, neighborInt :: RankingLimits -> Int
minimumInt (RankingLimits _ _ m _) = m
neighborInt (RankingLimits _ _ _ k) = k
