{-# LANGUAGE OverloadedStrings #-}
module Config.GenerateSimilar
  ( rankingLimits, minimumSuggestions, bestNEmbeddings, maxEmbedAtOnce, maximumLength
  , maxTitlesForTagGuessing, minTagAuto, cacheDirectory, embeddingsPath, blackList, blackListURLs, maxDistance
  ) where

import qualified Data.Text as T (Text, isPrefixOf, isSuffixOf)
import Numeric.Natural (Natural)

import Count (Count, countToInt, mkCount)
import GenerateSimilar.Limits (RankingLimits, distanceCutoff, minimumCount, mkRankingLimits, neighborCount)

-- testing: Test.testConfigs forces all checked settings. Zero pauses embedding
-- while still permitting the current corpus to be ranked.
maxEmbedAtOnce :: Natural
maxEmbedAtOnce = budget 500
 where
  budget n
    | n >= 0 && n <= toInteger (maxBound :: Int) = fromInteger n
    | otherwise = error $ "maxEmbedAtOnce must be a nonnegative Int, got " ++ show n

-- Minimum displayable suggestions and raw neighbor capacity, respectively.
-- A minimum above the capacity would retire every published fragment.
rankingLimits :: RankingLimits
rankingLimits = either (error . show) id (mkRankingLimits 3 20)

minimumSuggestions, bestNEmbeddings :: Count
minimumSuggestions = minimumCount rankingLimits
bestNEmbeddings = neighborCount rankingLimits

-- Check the source Integer before passing any setting to a machine-sized API.
positiveSetting :: String -> Integer -> Count
positiveSetting name n
  | Just c <- mkCount n, Just _ <- countToInt c = c
  | otherwise = error $ name ++ " must be a positive Int, got " ++ show n

-- how long is too long? OA guesstimates 1 BPE = 4 characters on average (<https://platform.openai.com/tokenizer>), so text-embedding-ada-002's 8,191 BPEs ~ 32,764 characters. If a call fails, the shell script will truncate the input and retry until it works so we don't need to set the upper limit too low.
maximumLength :: Count
maximumLength = positiveSetting "maximumLength" 32700

-- Private derived data; Hakyll copies metadata/** to the public site.
cacheDirectory :: FilePath
cacheDirectory = ".similar-rankings"

embeddingsPath :: FilePath
embeddingsPath = "metadata/embeddings.bin"

-- in case of weird retrievals: for example, at one point, “Estimating the effect-size of gene dosage on cognitive ability across the coding genome” wsa somehow close to *every* embedding...?
blackList :: T.Text -> Bool
blackList p = p `elem` blackListURLs
  || "/doc/" `T.isPrefixOf` p && "/index" `T.isSuffixOf` p
  || "/newsletter/20" `T.isPrefixOf` p
  || "/lorem" `T.isPrefixOf` p

-- (Only used in 'blackList' but pulled out as a separate binding for testing.)
-- Testing: `Test` as unique-list & valid URI (`isURIReference`)
blackListURLs :: [T.Text]
blackListURLs = ["/index", "/changelog", "/help"]

maxDistance :: Double
maxDistance = distanceCutoff 0.95 -- [chosen ad hoc by looking at a small sample and noting there seemed to be a cliff of relevancy at ~0.60 as of 2023-09-04 using text-embedding-ada-002 - WARNING: must be rechecked for every engine change!] [rechosen 2024-08-28 for new smaller truncated embedding]

-- tag title guessing of clusters
-- after 30 titles, I can't imagine that you get much better at suggesting a tag name, and then it's just wasting tokens:
maxTitlesForTagGuessing :: Count
maxTitlesForTagGuessing = positiveSetting "maxTitlesForTagGuessing" 30

-- on directory pages, what should be the minimum number of auto-tags/clusters inferred before we bother to show the reader it?
-- Obviously, just 1 isn't very useful at all, but 2 might not be worth the overhead, and we usually use a '3' value.
-- (Used in 'generateDirectory.hs')
minTagAuto :: Count
minTagAuto = positiveSetting "minTagAuto" 3
