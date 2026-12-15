-- | Validate the publication threshold and the search capacity together.
-- The exact Int projections preserve the version 2 snapshot and decision hash.
module GenerateSimilar.Limits
  ( RankingLimits, LimitsError(..), mkRankingLimits
  , minimumCount, neighborCount, minimumInt, neighborInt
  ) where

import Count (Count, countToInt, mkCount)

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
