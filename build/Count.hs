-- | Positive, unbounded counts. The constructor and arithmetic which could
-- produce zero are deliberately unavailable to callers.
module Count (chunksOfCount, countToInt, countValue, lengthRange, mkCount, mkMachineCount, naturalLimit, nextCount, one, positiveSetting, queryLimit,
              Count) where

import Numeric.Natural (Natural)

newtype Count = Count Natural deriving (Eq, Ord)

mkCount :: Integer -> Maybe Count
mkCount n
  | n > 0     = Just (Count (fromInteger n))
  | otherwise = Nothing

-- | For requests that must fit exactly, especially before starting IO.
mkMachineCount :: Integer -> Maybe Count
mkMachineCount n = do
  c <- mkCount n
  c <$ countToInt c

countValue :: Count -> Natural
countValue (Count n) = n

one :: Count
one = Count 1

nextCount :: Count -> Count
nextCount (Count n) = Count (n + 1)

-- | Exact conversion for a value which must fit in a machine word, eg. a cache header.
countToInt :: Count -> Maybe Int
countToInt (Count n)
  | n <= fromIntegral (maxBound :: Int) = Just (fromIntegral n)
  | otherwise = Nothing

-- | A request for /up to/ this many results from an Int-indexed collection.
-- A larger limit already includes every possible result. Never allocate by this limit.
queryLimit :: Count -> Int
queryLimit = naturalLimit . countValue

-- | Like queryLimit, for collections where a zero limit is meaningful.
naturalLimit :: Natural -> Int
naturalLimit n = fromIntegral (min n (fromIntegral (maxBound :: Int)))

-- | Validate fixed settings once, before using a machine-sized library API.
positiveSetting :: String -> Integer -> Count
positiveSetting name n
  | Just c <- mkMachineCount n = c
  | otherwise = error $ name ++ " must be a positive Int, got " ++ show n

-- | A nonempty input always advances, including for a very large Count.
chunksOfCount :: Count -> [a] -> [[a]]
chunksOfCount width = go
 where
  n = queryLimit width
  go [] = []
  go xs = let (a,b) = splitAt n xs in a : go b

-- | Keep related character cutoffs in order and representable by Text.
lengthRange :: String -> Natural -> Natural -> (Natural, Natural)
lengthRange name lo hi
  | lo <= hi && hi <= fromIntegral (maxBound :: Int) = (lo,hi)
  | otherwise = error $ name ++ ": invalid length range " ++ show (lo,hi)
