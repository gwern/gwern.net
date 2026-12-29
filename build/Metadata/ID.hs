{-# LANGUAGE OverloadedStrings #-}
module Metadata.ID (asciiID, asciiIDTestCases, isValidID, isValidIDTestCases) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isMark, toLower)
import qualified Data.Text as T (all, concatMap, filter, head, intercalate, isPrefixOf, isSuffixOf, length, map, null, singleton, splitOn, Text)

import qualified Data.Text.Normalize as N (normalize, NormalizationMode(NFC, NFD))

import Metadata.Calendar (isDate)

-- | Is this a valid link ID? A valid ID is either:
--
-- 1. a hash ID: an underscore followed by 8 URL-safe Base64 characters @[a-zA-Z0-9_-]@ (`LinkID.url2ID`);
-- 2. a structured ID of only ASCII lower-case letters, digits, & hyphens (@[a-z0-9-]+@), which neither starts nor ends
--    with a hyphen and is not a date. A double hyphen encodes a page section (@gwern-foo--bar@).
--
-- No other character is allowed, in particular no Unicode letter: IDs are written by hand as @#fragment@s, and a letter
-- which cannot be typed (or told apart: precomposed versus combining \'é\') is a silently broken anchor; it is also
-- percent-escaped whenever the URL is copied, & backslash-escaped in the GTX. Surnames are transliterated instead by
-- `asciiID` (\'Latané 1957\' → @latane-1957@); a name it cannot transliterate (eg. CJK) must be given a romanized `id`
-- by hand in the annotation (\'鴨嘴 2019\' → @kamohashi-2019-…@): see <https://gwern.net/style-guide-gwerndown#link-ids>.
isValidID :: T.Text -> Bool
isValidID s
    | T.null s        = False
    | T.length s == 9 = (T.head s == '_' && T.all isBase64Char s) || isStructuredID s
    | otherwise       = isStructuredID s
  where
    isBase64Char c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-'
    isStructuredID str = T.all (\c -> isAsciiLower c || isDigit c || c == '-') str
                         && not ("-" `T.isPrefixOf` str) && not ("-" `T.isSuffixOf` str) && not (isDate str)

isValidIDTestCases :: [(T.Text, Bool)]
isValidIDTestCases =
  [ ("smith-2024", True), ("smith-et-al-2024-2", True), ("gwern-foo--bar", True), ("_Mnw_2ofO", True), ("a", True)
  , ("", False), ("2024-01-01", False), ("2024", False), ("-smith-2024", False), ("smith-2024-", False), ("_smith-2024", False)
  , ("Smith-2024", False), ("images_ai-2022", False), ("smith.2024", False), ("smith 2024", False), ("smith/2024", False)
  , ("latané-1957", False), ("latane\x0301-1957", False), ("鴨嘴-2019", False), ("müller-2021", False) ]

-- | Transliterate a generated citation ID to the ASCII which `isValidID` requires: lower-cased, diacritics dropped
-- (decompose each Latin letter, & delete its combining marks), letters with no decomposition spelled out by the usual convention
-- (\'ß\' → @ss@, \'ø\' → @o@, \'æ\' → @ae@, \'ł\' → @l@…), & underscores (common in usernames) as hyphens, of which none may
-- lead, trail or repeat. Anything it cannot transliterate (CJK, Cyrillic, Greek…) is /kept/, so that the result fails
-- `isValidID` loudly & the annotation gets a hand-romanized `id`, rather than a silently mangled or empty one.
asciiID :: T.Text -> T.Text
asciiID t
  | T.all (\c -> isAsciiLower c || isDigit c || c == '-') t = dedash t -- the usual case, ~99%
  | otherwise = dedash $ T.concatMap (unaccent . T.singleton) $ T.concatMap spell $ T.map toLower $ N.normalize N.NFC t
  where
    -- only a Latin letter loses its marks: 'ぴ' also decomposes (to 'ひ' + a mark), into a different letter
    unaccent c = let d = N.normalize N.NFD c in if isAsciiLower (T.head d) then T.filter (not . isMark) d else c
    dedash = T.intercalate "-" . filter (not . T.null) . T.splitOn "-"
    spell c = case c of
      '_' -> "-"; 'ß' -> "ss"; 'ø' -> "o"; 'æ' -> "ae"; 'œ' -> "oe"; 'ł' -> "l"; 'đ' -> "d"; 'ð' -> "d"; 'þ' -> "th"
      'ı' -> "i"; 'ħ' -> "h"; 'ŧ' -> "t"; 'ŋ' -> "ng"; 'ĸ' -> "k"; 'ſ' -> "s"; 'ʻ' -> ""; 'ʼ' -> ""; '‘' -> ""; '’' -> ""; '\'' -> ""
      _   -> T.singleton c

asciiIDTestCases :: [(T.Text, T.Text)]
asciiIDTestCases =
  [ ("smith-2024", "smith-2024"), ("latané-1957", "latane-1957"), ("latane\x0301-1957", "latane-1957"), ("müller-et-al-2022-1", "muller-et-al-2022-1")
  , ("götz-2021", "gotz-2021"), ("cireşan-et-al-2012", "ciresan-et-al-2012"), ("gonçalves-2011", "goncalves-2011"), ("strøckens-2022", "strockens-2022")
  , ("großmann-łukasz-2020", "grossmann-lukasz-2020"), ("þórðarson-2001", "thordarson-2001"), ("García-Berthou-2004", "garcia-berthou-2004")
  , ("images_ai-2022-0105", "images-ai-2022-0105"), ("_jgvg-2018", "jgvg-2018"), ("___mlm___-2019", "mlm-2019"), ("o’brien-2020", "obrien-2020")
  , ("鴨嘴-2019", "鴨嘴-2019"), ("иванов-2020", "иванов-2020"), ("ぴぼ-2016", "ぴぼ-2016") ] -- not transliterable: left to fail `isValidID`
