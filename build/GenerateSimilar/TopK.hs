{-# LANGUAGE BangPatterns #-}
-- | A bounded list of nearest neighbors, best first. Only the scan needs
-- the machine-sized length and cached worst hit.
module GenerateSimilar.TopK
  ( TopK, emptyTopK, insertTopK, topKBy, topKToList, tkSize, tkWorst, compareNeighbor ) where

import qualified Data.Vector as V (Vector, foldl')
import Numeric.Natural (Natural)

import Count (Count, queryLimit)
import LinkMetadataTypes (Path)
import Utils (isFinite)

type Hit = (Path, Double)
data TopK = TopK !Int ![Hit] !(Maybe Hit) deriving (Eq, Show)

emptyTopK :: TopK
emptyTopK = TopK 0 [] Nothing

topKToList :: TopK -> [Hit]
topKToList (TopK _ xs _) = xs

tkSize :: TopK -> Natural
tkSize (TopK n _ _) = fromIntegral n

tkWorst :: TopK -> Maybe Hit
tkWorst (TopK _ _ w) = w

-- | Convert the limit before the scan. Partially applying 'insertTopK'
-- inside the caller lets GHC move the conversion into the loop.
{-# INLINE topKBy #-}
topKBy :: Count -> (a -> Maybe Hit) -> V.Vector a -> [Hit]
topKBy limit score rows =
  let !k = queryLimit limit
      step acc row = case score row of
        Nothing -> acc
        Just (p,d) -> insertBounded k p d acc
  in topKToList $ V.foldl' step emptyTopK rows

insertTopK :: Count -> Hit -> TopK -> TopK
insertTopK limit = let !k = queryLimit limit in \(p,d) ->
  if isFinite d then insertBounded k p d else error "insertTopK: non-finite score"

-- Pass the fields separately so losing candidates need no pair allocation.
insertBounded :: Int -> Path -> Double -> TopK -> TopK
insertBounded !k p d tk@(TopK len xs worst)
  -- A losing candidate must still shrink an accumulator built with a larger limit.
  | len > k = let kept = take k xs in insertBounded k p d (TopK k kept (lastMaybe kept))
  | len == k, Just w <- worst, compareNeighbor (p,d) w /= LT = tk
  | otherwise =
      let kept = take k (insertSortedNeighbor (p,d) xs)
          len' = if len < k then len + 1 else k
      in TopK len' kept (lastMaybe kept)

insertSortedNeighbor :: Hit -> [Hit] -> [Hit]
insertSortedNeighbor !x [] = [x]
insertSortedNeighbor !x ys@(y:ys')
  | compareNeighbor x y /= GT = x : ys
  | otherwise                 = y : insertSortedNeighbor x ys'

lastMaybe :: [a] -> Maybe a
lastMaybe [] = Nothing
lastMaybe xs = Just $ last xs

-- Global ties use paths, local ties use row indices.
compareNeighbor :: Ord a => (a, Double) -> (a, Double) -> Ordering
compareNeighbor (p1, d1) (p2, d2) = compare d1 d2 <> compare p1 p2
