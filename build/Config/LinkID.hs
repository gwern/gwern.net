{-# LANGUAGE OverloadedStrings #-}
module Config.LinkID where

import qualified Data.Text as T (Text)

import Utils (setLike)

-- Testing: unique list
affiliationAnchors :: [T.Text]
affiliationAnchors = setLike ["ai21", "adobe", "alibaba", "allen", "amazon", "anthropic", "apple", "baai", "baidu", "bair", "bytedance"
                     , "cerebras", "cohere", "deepmind", "deepseek", "eleutherai", "elementai", "facebook", "flickr", "github", "google"
                     , "google-graphcore", "googledeepmind", "graphcore", "huawei", "huggingface", "ibm", "intel", "jd", "kakao"
                     , "laion", "lighton", "microsoft", "microsoftnvidia", "miri", "moonshot", "naver", "nvidia", "openai", "pinterest", "pdf"
                     , "salesforce", "samsung", "sberbank", "schmidhuber", "sensetime", "snapchat", "sony", "spotify", "tencent"
                     , "tensorfork", "twitter", "uber", "yandex"]

-- Short citation names for organizational (or otherwise multi-word) authors, used by `LinkID.authorsToCite` in place of
-- the last word of the name: otherwise 'Blue Rose Research' cites as 'Research 2026' (& gets the ID 'research-2026',
-- which collides with every other '… Research'), & 'Pew Research Center' cites as 'Center 2007'.
-- Prefer an established abbreviation or nickname (as the organization or its readers use it) over the full name.
-- Keys are the exact (canonical) author name as it appears in the GTX author field; list 'The …' variants separately.
-- Changing an entry changes the generated ID of every annotation by that author: check that nothing links to the old ID.
-- Testing: unique keys; values are non-empty & differ from their key
authorCiteNames :: [(T.Text, T.Text)]
authorCiteNames = setLike
  [ ("American Medical Association", "AMA")
  , ("American Psychological Association", "APA")
  , ("Apollo Research", "Apollo")
  , ("Associated Press", "AP")
  , ("Blue Rose Research", "BRR")
  , ("Epoch AI", "Epoch")
  , ("Hacker News", "HN")
  , ("Long Now Foundation", "Long Now")
  , ("New York Times", "NYT")
  , ("Our World in Data", "OWID")
  , ("Palisade Research", "Palisade")
  , ("Pew Research Center", "Pew")
  , ("The New York Times", "NYT")
  , ("The Public Domain Review", "PDR")
  ]

-- Testing: unique keys & unique values; keys are URIs, values are not URIs (to guard against swaps) & start with letters with no periods
linkIDOverrides :: [(T.Text, T.Text)]
linkIDOverrides = setLike
  [
  ]






