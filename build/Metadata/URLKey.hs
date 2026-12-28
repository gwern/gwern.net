{-# LANGUAGE OverloadedStrings #-}
-- Which URLs may be a URL at all, and which may be the key of a GTX record: one rule for every writer of GTX
-- (the normalizing writer in `GTX` & the exact editor in `Metadata.Edit`), so that neither can store a key
-- which the other, or the next metadata check, rejects. Kept free of Pandoc & of the other site modules (but `Boundary`, which imports only libraries).
module Metadata.URLKey (invalidGTXKey, invalidURL) where

import Data.Char (isControl, isSpace)
import qualified Data.Text as T (any, isInfixOf, isPrefixOf, Text)

import Text.HTML.TagSoup (parseTags, Tag(TagClose, TagOpen))

import Boundary (unEscapeT)
import Metadata.URLEscape (invisibleCharacters, undecodable)

-- Check the original URL for forbidden characters. Decode once only to look
-- for HTML tags: escaped whitespace, quotes and comparison operators are valid.
invalidURL :: T.Text -> Bool
invalidURL url =
  "//" `T.isPrefixOf` url || -- a network-path reference: neither a site path nor a URL with a scheme (#26)
  T.any (\c -> isSpace c || isControl c || c == '<' || c == '>' || c == '"') url ||
  not (null (invisibleCharacters url)) || -- a zero-width space, word joiner, soft hyphen, bidirectional mark…, raw or escaped: typography which leaked into a URL
  undecodable url || -- a stray '%', or escapes which are not UTF-8: `decodeURIComponent` throws an exception in the reader's browser
  (("%3C" `T.isInfixOf` url || "%3c" `T.isInfixOf` url) &&
   ("%3E" `T.isInfixOf` url || "%3e" `T.isInfixOf` url) &&
   any tag (parseTags (unEscapeT url)))
  where
    tag (TagOpen _ _) = True
    tag (TagClose _)  = True
    tag _             = False

-- A record's first line is its key: so it can be neither empty nor the record separator (nor what the separator turns into as a page).
reservedGTXKeys :: [T.Text]
reservedGTXKeys = ["---", "---.md", ""]

invalidGTXKey :: T.Text -> Bool
invalidGTXKey key = key `elem` reservedGTXKeys || invalidURL key
