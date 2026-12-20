-- Intrinsic pixel dimensions, or exact proportional units for an SVG.
-- Expose read-only projections. Exporting record fields would allow an
-- unchecked record update even with the constructor hidden.
module Image.Dimensions (Dimensions, mkDimensions, pixelWidth, pixelHeight) where

data Dimensions = Dimensions !Int !Int deriving (Eq, Show)

-- Both sources provide unbounded integers. Check before narrowing.
mkDimensions :: Integer -> Integer -> Maybe Dimensions
mkDimensions width height
  | valid width && valid height = Just (Dimensions (fromInteger width) (fromInteger height))
  | otherwise = Nothing
  where valid n = n > 0 && n <= toInteger (maxBound :: Int)

pixelWidth, pixelHeight :: Dimensions -> Int
pixelWidth (Dimensions width _) = width
pixelHeight (Dimensions _ height) = height
