{-# LANGUAGE OverloadedStrings #-}
-- Shared by YAML, GTX and the standalone editor. Keep this module independent
-- of the site compiler and its Pandoc dependencies.
module Config.Metadata.Misc (badDOIPrefixes, badDOISubstrings, confidenceDisplay, parseLabel, statusDisplay, yamlValidConfidences,
                             yamlValidCssExtensions, yamlValidStatuses, Confidence(Impossible), Status) where

import qualified Data.Text as T (Text)

-- One exhaustive definition supplies the wire spelling and the progress
-- indicator. Keep the ordinal essay scale distinct from confidence labels.
data Status = Finished | InProgress | Draft | Notes | Abandoned | Obsolete
  deriving (Eq, Show, Enum, Bounded)

data Confidence = Certain | HighlyLikely | Likely | Possible | Unlikely
                | HighlyUnlikely | Remote | Impossible | Log | Emotional | Fiction
  deriving (Eq, Show, Enum, Bounded)

statusDisplay :: Status -> (T.Text, T.Text)
statusDisplay Finished   = ("finished", "100")
statusDisplay InProgress = ("in progress", "75")
statusDisplay Draft      = ("draft", "50")
statusDisplay Notes      = ("notes", "25")
statusDisplay Abandoned  = ("abandoned", "0")
statusDisplay Obsolete   = ("obsolete", "0")

confidenceDisplay :: Confidence -> (T.Text, T.Text)
confidenceDisplay Certain        = ("certain", "100")
confidenceDisplay HighlyLikely   = ("highly likely", "84")
confidenceDisplay Likely         = ("likely", "67")
confidenceDisplay Possible       = ("possible", "50")
confidenceDisplay Unlikely       = ("unlikely", "34")
confidenceDisplay HighlyUnlikely = ("highly unlikely", "17")
confidenceDisplay Remote         = ("remote", "0")
confidenceDisplay Impossible     = ("impossible", "0")
confidenceDisplay Log            = ("log", "100")
confidenceDisplay Emotional      = ("emotional", "0")
confidenceDisplay Fiction        = ("fiction", "0")

parseLabel :: (Bounded a, Enum a) => (a -> (T.Text,T.Text)) -> T.Text -> Maybe a
parseLabel display label = lookup label [(fst (display x),x) | x <- [minBound..maxBound]]

yamlValidStatuses, yamlValidConfidences, yamlValidCssExtensions :: [T.Text]
yamlValidStatuses = map (fst . statusDisplay) [minBound..maxBound]
yamlValidConfidences = map (fst . confidenceDisplay) [minBound..maxBound]
-- site-specific extensions:
yamlValidCssExtensions = ["dark-mode", "dropcaps-not" -- "dropcap-not" is local, and "dropcaps-not" is the page-level
                         , "dropcaps-cheshire", "dropcaps-de-zs"
                         , "dropcaps-dropcat", "dropcaps-gene-wolfe", "dropcaps-goudy"
                         , "dropcaps-kanzlei", "dropcaps-yinit", "extract-not", "index"
                         , "reader-mode", "test-april-fools-2024", "test-april-fools-2025"
                         , "test-april-fools-2026", "test-christmas", "test-easter"
                         , "test-halloween", "toc-not", "interview"]

badDOISubstrings :: [T.Text]
badDOISubstrings = ["–", "—", " ", ",", "{", "}", "!", "@", "#", "$", "\"", "'", "arxiv", ".org", "http"]

-- DOI prefixes which are never registered DOIs, but which turn up in scraped metadata & citation-manager exports:
-- '10.5555/': the ACM Digital Library's placeholder prefix for items without a real DOI (doi.org returns 404 for all of them);
-- '10.0000/': a nonexistent registrant, used by ProQuest for pseudo-DOIs like '10.0000/proquest/…'.
-- '10.1126/blog-post.': the URLs of _Science_'s blogs (eg. Derek Lowe's 'In the Pipeline') look like DOIs, but were never registered.
-- The remainder are whole DOIs: the placeholders in the ACM LaTeX templates, which authors leave in their preprints
-- (eg. '10.1145/0000000.0000000' in a TOIT preprint, whose real DOI is '10.1145/3155808').
badDOIPrefixes :: [T.Text]
badDOIPrefixes = ["10.5555/", "10.0000/", "10.1126/blog-post.", "10.1145/0000000.0000000", "10.1145/nnnnnnn.nnnnnnn", "10.475/123_4"]
