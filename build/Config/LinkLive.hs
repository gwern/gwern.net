{-# OPTIONS_GHC -O0 #-}
{-# LANGUAGE OverloadedStrings #-}
module Config.LinkLive (badDomainsSimple, badDomainsSub, byVerdict, goodDomainsSimple, goodDomainsSub, linkLivePrioritizeBlacklist,
                        linkLivePrioritizeMinimum, miscUrlRules, overrideLinkLive, overrideLinkLiveNot, testPage, wikipediaURLs) where

import qualified Data.Text as T (isInfixOf, isPrefixOf, Text)
import Numeric.Natural (Natural)

import DataFile (loadTSV)
import Utils (setLike)

-- local relative path of Markdown source file to append links to via `writeLinkLiveTestcase` for manual review:
testPage :: FilePath
testPage = "lorem-link.md"

linkLivePrioritizeBlacklist :: [T.Text]
linkLivePrioritizeBlacklist = setLike ["omega.albany.edu"]
linkLivePrioritizeMinimum :: Natural
linkLivePrioritizeMinimum = 3

-- hardwire URLs which should/should not be live
overrideLinkLive, overrideLinkLiveNot :: [T.Text]
overrideLinkLive = setLike []
overrideLinkLiveNot = setLike ["https://en.wikipedia.org/w/index.php?title=Genome-wide_complex_trait_analysis&oldid=871165308"]

wikipediaURLs :: [T.Text]
wikipediaURLs = setLike [".wikipedia.org"]

miscUrlRules :: T.Text -> Maybe Bool
miscUrlRules u
          |  "https://www.youtube.com/embed/" `T.isPrefixOf` u = Just True -- embeds do not set X-FRAME options, which is why they work & all other regular YT links do not:
          | "https://www.youtube.com/" `T.isPrefixOf` u = Just False
          -- Markdeep is a self-contained JS in-page-Markdown library, so the main homepage (regular HTML) works as a live popup, but not any of the demos (which need to run JS, which live popup iframes don't allow)
          | "https://casual-effects.com" `T.isPrefixOf` u = Just $ not $ ".md.html" `T.isInfixOf` u
          | otherwise = Nothing

-- all tested using `isDomain` in `Test`, and are unique lists, and no overlap between: `goodDomainsSub`/`badDomainsSub`, `goodDomainsSimple`/`badDomainsSimple`.
-- The example URLs for each verdict, `goodLinks`/`badLinks`, are in `Config.LinkLiveTestcases`: fixed test inputs, which `gwsed` must not rewrite,
-- whereas this module is rewritten like any other source file.
-- The domains are in `LinkLive.tsv`.
goodDomainsSub, goodDomainsSimple, badDomainsSub, badDomainsSimple :: [T.Text]
goodDomainsSub    = domains "good-sub"
goodDomainsSimple = domains "good"
badDomainsSub     = domains "bad-sub"
badDomainsSimple  = domains "bad"
{-# NOINLINE goodDomainsSub #-}
{-# NOINLINE goodDomainsSimple #-}
{-# NOINLINE badDomainsSub #-}
{-# NOINLINE badDomainsSimple #-}

domains :: T.Text -> [T.Text]
domains verdict = setLike $ byVerdict ["good-sub", "good", "bad-sub", "bad"] domainTable verdict

domainTable :: [[T.Text]]
domainTable = loadTSV 2 "Config/LinkLive.tsv"
{-# NOINLINE domainTable #-}

-- | The values with a given verdict in a table of (verdict, value) rows; a verdict not in the list is an error, not ignored.
byVerdict :: [T.Text] -> [[T.Text]] -> T.Text -> [T.Text]
byVerdict verdicts table verdict = concatMap value table
  where value [v, x] | v == verdict      = [x]
                     | v `elem` verdicts = []
        value row = error $ "Config.LinkLive.byVerdict: unknown verdict: " ++ show row
