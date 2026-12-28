#!/usr/bin/env runghc

-- Parse the website & quote databases for the X-of-the-day, and use edit-distance to check for duplicates.
import Data.List (sortOn)
import Numeric.Natural (Natural)
import System.Exit (die)
import Text.Read (readMaybe)

import Text.EditDistance (defaultEditCosts, levenshteinDistance)

import Count (naturalLimit)

import qualified Config.XOfTheDay as C (quoteDBPath, siteDBPath)

-- type Quote = (String, String, Bool)
type Site = (String, String, Bool)

readData :: Read a => FilePath -> IO [a]
readData path = do
    content <- readFile path
    case readMaybe content of
        Just dta@(_:_) -> return dta
        Just [] -> die $ "duplicatequotesitefinder.hs: empty database: " ++ path
        Nothing -> die $ "duplicatequotesitefinder.hs: could not parse database: " ++ path

sortData :: [Site] -> [Site]
sortData = sortOn (\(site, _, _) -> site)

-- Edit distance is at least the difference in length, so most pairs can be skipped without the (quadratic) computation.
rankData :: Natural -> [Site] -> [(Site, [(Site, Int)])]
rankData maxDist dta = [(datum, filter ((<= limit) . snd) $ sortOn snd [(other, levenshteinDistance defaultEditCosts d o) | (n', other@(o, _, _)) <- sized, abs (n - n') <= limit, datum /= other]) | (n, datum@(d, _, _)) <- sized]
  where limit = naturalLimit maxDist
        sized = [(length d, datum) | datum@(d, _, _) <- dta]

main :: IO ()
main = do
    sites <- readData C.siteDBPath
    let sortedSites = sortData sites
    let rankedSites = rankData maxDistanceSite sortedSites
    let nonEmptyMatchesSites = filter (not . null . snd) rankedSites
    mapM_ print nonEmptyMatchesSites

    quotes <- readData C.quoteDBPath
    let sortedQuotes = sortData quotes
    let filteredQuotes = filter (\(q,_,_) -> fromIntegral (length q) > minQuoteLength) sortedQuotes
    let rankedQuotes = rankData maxDistanceQuote filteredQuotes
    let nonEmptyMatchesQuotes = filter (not . null . snd) rankedQuotes
    mapM_ print nonEmptyMatchesQuotes

-- heuristically chosen:
maxDistanceQuote, minQuoteLength, maxDistanceSite :: Natural
maxDistanceQuote = 18
minQuoteLength = 26

maxDistanceSite = 3
