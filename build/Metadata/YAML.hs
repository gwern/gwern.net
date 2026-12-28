{-# LANGUAGE OverloadedStrings #-}
-- Scalar styles shared by generated blog and directory front matter.
module Metadata.YAML (dateScalar, plainAfter, quoted, singleQuoted) where

import qualified Data.ByteString.Lazy as BL (toStrict)
import Data.Char (isControl)
import qualified Data.Text as T (any, isInfixOf, isPrefixOf, replace, strip, Text)
import Data.Text.Encoding (decodeUtf8)

import Data.Aeson (encode)

import Metadata.Calendar (isDate)

-- JSON strings are also double-quoted YAML scalars. Escape YAML's additional
-- line separators, which would otherwise be folded by some readers.
quoted :: T.Text -> T.Text
quoted = T.replace "\x85" "\\u0085" . T.replace "\x2028" "\\u2028" .
         T.replace "\x2029" "\\u2029" . decodeUtf8 . BL.toStrict . encode

multiline :: Char -> Bool
multiline c = isControl c || c `elem` ['\x2028','\x2029']

singleQuoted :: T.Text -> T.Text
singleQuoted value
  | T.any multiline value = quoted value
  | otherwise = "'" <> T.replace "'" "''" value <> "'"

-- Keep known-safe prefixes in the historical unquoted style.
plainAfter :: [T.Text] -> T.Text -> T.Text
plainAfter prefixes value
  | any (`T.isPrefixOf` value) prefixes, value == T.strip value
  , not (T.any (\c -> multiline c || c == ':' || c == '\\') value)
  , not (" #" `T.isInfixOf` value) = value
  | otherwise = quoted value

dateScalar :: T.Text -> T.Text
dateScalar date
  | isDate date || date == "N/A" = date
  | otherwise = quoted date
