{-# LANGUAGE OverloadedStrings #-}
-- Only the string literals use JSON. Aeson writes Unicode as UTF-8 and
-- escapes quotes, backslashes and controls compatibly with the Emacs reader.
-- Haskell Show uses decimal escapes (and sometimes \&), which Lisp misreads.
module LinkSuggestions (haskellListToElispList) where

import qualified Data.ByteString.Lazy as BL (toStrict)
import qualified Data.Text as T (intercalate, Text)
import Data.Text.Encoding (decodeUtf8)

import Data.Aeson (encode)

haskellListToElispList :: [(T.Text, T.Text)] -> T.Text
haskellListToElispList xs =
    "(setq markdown-rewrites '(\n                 " <>
    T.intercalate "\n                 " (map row xs) <>
    "\n                 )\n      )\n"
  where
    row (t,u) = "(" <> literal t <> " " <> literal u <> ")"
    literal = decodeUtf8 . BL.toStrict . encode
