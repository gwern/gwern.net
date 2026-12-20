{-# LANGUAGE OverloadedStrings #-}
module Metadata.ID (isValidID) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isLetter, ord)
import qualified Data.Text as T
import Metadata.Calendar (isDate)

-- | Validates whether a string is a valid ID
-- Valid IDs are either:
-- 1. An underscore followed by 8 URL-safe Base64 characters [a-zA-Z0-9_-]
-- 2. Structured IDs with letters (including Unicode), digits, and hyphens; double-hyphens are permitted to encode page-sections.
isValidID :: T.Text -> Bool
isValidID s
    | T.null s        = False
    | T.length s == 9 = (T.head s == '_' && T.all isBase64Char s) || isStructuredID s && not (isDate s)
    | otherwise       = isStructuredID s && not (isDate s)
  where
    -- URL-safe Base64 character set [a-zA-Z0-9_-]
    isBase64Char c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-'

    -- Structured ID validation
    isStructuredID str =
        let nonEmpty = not (T.null str)
            noLeadingHyphen = not ("-" `T.isPrefixOf` str)
            noTrailingHyphen = not ("-" `T.isSuffixOf` str)
            validChars = T.all isValidStructuredChar str
            nonHashPrefixed = T.head str /= '_'
        in nonEmpty && validChars && noLeadingHyphen && noTrailingHyphen && nonHashPrefixed

    -- Allow any letter (including Unicode), digits, and hyphens; we accept all non-ASCII Unicode characters because it's quite difficult to define invalid Unicode characters given all the surnames floating around; we also have to permit '_' because too many usernames include it as a space separator...
    isValidStructuredChar c = isLetter c || isDigit c || c == '-' || c == '_' || ord c >= 128
