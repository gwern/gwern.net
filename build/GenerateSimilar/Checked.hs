-- The serialized tuples remain compatible with old embedding and directory
-- caches. Only checked rows participate in seed selection and cache reuse.
module GenerateSimilar.Checked (checkOrder, embedding, mergedByPath, orderPaths, usableByPath, validEmbedding, validSquaredNorm, Embedding,
                                UsableEmbedding) where

import Data.List (foldl')
import qualified Data.Map.Strict as M (fromListWith, map, mapMaybe, Map)
import qualified Data.Set as S (fromList, size)
import qualified Data.Text as T (null, Text)

import LinkMetadataTypes (Path)
import Utils (isFinite)

type Embedding = (Path, Integer, T.Text, T.Text, [Double])
newtype UsableEmbedding = Usable Embedding

embedding :: UsableEmbedding -> Embedding
embedding (Usable e) = e

-- Absence is a missing path. Keep legacy placeholders on disk, but never
-- let one satisfy a request or shadow a usable vector in either row order.
data EmbeddingState = Placeholder Embedding | Ready UsableEmbedding

indexRows :: [Embedding] -> M.Map Path EmbeddingState
indexRows es = M.fromListWith prefer [(p,classify p e xs) | e@(p,_,_,_,xs) <- es, not (T.null p)]
  where
    prefer (Placeholder _) old@Ready{} = old
    prefer new _ = new
    classify _ e [] = Placeholder e
    classify p e xs
      | validEmbedding xs = Ready (Usable e)
      | otherwise = error ("GenerateSimilar.Checked.indexRows: invalid squared norm for " ++ show p)

usableByPath :: [Embedding] -> M.Map Path UsableEmbedding
usableByPath = M.mapMaybe ready . indexRows
  where
    ready (Ready e) = Just e
    ready Placeholder{} = Nothing

mergedByPath :: [Embedding] -> M.Map Path Embedding
mergedByPath = M.map raw . indexRows
  where
    raw (Ready e) = embedding e
    raw (Placeholder e) = e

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
