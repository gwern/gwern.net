-- | Whole-number percentile ranks in the inclusive range 0–100.
module Percentile (Percentile, mkPercentile, percentileValue, percentileRanks) where

import Data.Ratio ((%))
import Data.List (sort)
import qualified Data.Map.Strict as M (Map, empty, fromList, map, singleton)

newtype Percentile = Percentile Int deriving (Eq, Ord)

-- Keep the decimal representation used when inspecting a size database.
instance Show Percentile where
  showsPrec p = showsPrec p . percentileValue

-- Check before narrowing so even an oversized input cannot wrap into range.
mkPercentile :: Integer -> Maybe Percentile
mkPercentile n
  | 0 <= n && n <= 100 = Just (Percentile (fromInteger n))
  | otherwise          = Nothing

percentileValue :: Percentile -> Int
percentileValue (Percentile n) = n

-- | Ties take the highest zero-based rank. Round exact halves to even,
-- including cases such as 23/40, where Double would round 57.5 down to 57.
percentileRanks :: Ord a => [a] -> M.Map a Percentile
percentileRanks [] = M.empty
percentileRanks [x] = M.singleton x (Percentile 100)
percentileRanks xs =
  let ranks = M.fromList $ zip (sort xs) [(0 :: Int)..]
      denominator = toInteger (length xs - 1)
      percentile rank = Percentile $ round ((100 * toInteger rank) % denominator)
  in M.map percentile ranks
