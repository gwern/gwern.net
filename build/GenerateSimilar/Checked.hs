-- The serialized tuples remain compatible with old embedding and directory
-- caches. Only checked rows participate in seed selection and cache reuse.
module GenerateSimilar.Checked
  ( Embedding, UsableEmbedding, usableByPath, embedding, validEmbedding, validSquaredNorm
  , SeriationOrder, checkOrder, orderPaths ) where

import Data.List (foldl')
import qualified Data.Map.Strict as M (Map, fromList)
import qualified Data.Set as S (fromList, size)
import qualified Data.Text as T (Text, null)
import LinkMetadataTypes (Path)
import Utils (isFinite)

type Embedding = (Path, Integer, T.Text, T.Text, [Double])
newtype UsableEmbedding = Usable Embedding

embedding :: UsableEmbedding -> Embedding
embedding (Usable e) = e

-- Filter BEFORE deduplication. An old empty placeholder must never
-- shadow a usable vector for the same path.
usableByPath :: [Embedding] -> M.Map Path UsableEmbedding
usableByPath es = M.fromList [(p,checked p e xs) | e@(p,_,_,_,xs) <- es, not (T.null p || null xs)]
  where
    checked p e xs
      | validEmbedding xs = Usable e
      | otherwise = error ("invalid squared norm for " ++ show p)

validEmbedding :: [Double] -> Bool
validEmbedding = validSquaredNorm . foldl' (\acc x -> acc + x*x) 0

-- In the subnormal range rounding can change even the distance to self.
validSquaredNorm :: Double -> Bool
validSquaredNorm n = n > 0 && isFinite n && not (isDenormalized n)

data SeriationOrder = Order Path [Path]

orderPaths :: SeriationOrder -> [Path]
orderPaths (Order p ps) = p : ps

-- A hit must be a permutation of this specific request, with its seed first.
checkOrder :: Path -> [Path] -> [Path] -> Maybe SeriationOrder
checkOrder seed paths = check
  where
    requested = S.fromList (seed:paths)
    check row@(p:ps)
      | p == seed, length row == S.size requested, S.fromList row == requested = Just (Order p ps)
    check _ = Nothing
