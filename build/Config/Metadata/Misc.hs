{-# LANGUAGE OverloadedStrings #-}
-- Shared by YAML, GTX and the standalone editor. Keep this module independent
-- of the site compiler and its Pandoc dependencies.
module Config.Metadata.Misc where

import qualified Data.Text as T

yamlValidStatuses, yamlValidConfidences, yamlValidCssExtensions :: [String]
yamlValidStatuses = ["finished", "in progress", "draft", "notes", "abandoned", "obsolete"]
-- Kesselman estimative words + custom extensions. See: <https://en.wikipedia.org/wiki/Words_of_estimative_probability>
yamlValidConfidences = ["certain", "highly likely", "likely", "possible", "unlikely"
                       , "highly unlikely", "remote", "impossible"
                       , "log", "emotional", "fiction"]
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
-- The remainder are whole DOIs: the placeholders in the ACM LaTeX templates, which authors leave in their preprints
-- (eg. '10.1145/0000000.0000000' in a TOIT preprint, whose real DOI is '10.1145/3155808').
badDOIPrefixes :: [T.Text]
badDOIPrefixes = ["10.5555/", "10.0000/", "10.1145/0000000.0000000", "10.1145/nnnnnnn.nnnnnnn", "10.475/123_4"]
