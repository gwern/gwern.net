{-# LANGUAGE OverloadedStrings #-}
-- Structural parsing for both the exact editor and the normalizing reader.
-- Return byte slices so an edit can preserve untouched records verbatim.
module Metadata.GTXFormat (detectEnding, newline, nextRecord, startDocument, LineEnding(..), Slice(..)) where

import Control.Monad (when)
import qualified Data.ByteString as B (drop, isPrefixOf, isSuffixOf, isValidUtf8, length, null, stripPrefix, take, ByteString)
import qualified Data.ByteString.Char8 as C (count, elemIndex)
import Data.Maybe (isNothing)
import qualified Data.Text as T (count, Text)
import qualified Data.Text.Encoding as TE (decodeUtf8)

import Boundary (tshow)

data LineEnding = LF | CRLF deriving (Eq, Show)

newline :: LineEnding -> B.ByteString
newline LF = "\n"
newline CRLF = "\r\n"

detectEnding :: B.ByteString -> LineEnding
detectEnding bytes | "---\r\n" `B.isPrefixOf` bytes = CRLF
                   | otherwise = LF

startDocument :: B.ByteString -> Either T.Text (LineEnding, Maybe B.ByteString)
startDocument bytes
  | B.null bytes = Right (LF, Nothing)
  | not (B.isValidUtf8 bytes) = Left "Invalid UTF-8 in GTX file"
  | Just body <- B.stripPrefix ("---" <> newline ending) bytes = Right (ending, Just body)
  | otherwise = Left "GTX must begin with --- followed by a newline"
  where ending = detectEnding bytes

data Slice = Slice B.ByteString Bool (Maybe B.ByteString)

-- Six separators introduce the tag field. At EOF a terminating newline
-- after the KV line alone does not constitute a blank tag line. Between
-- records the following separator supplies that last newline.
nextRecord :: LineEnding -> Int -> B.ByteString -> Either T.Text Slice
nextRecord ending n bytes = do
  let nl = newline ending
      (body, rest) = splitRecord nl ("---" <> nl) bytes
      count = case ending of
        LF -> C.count '\n' body
        CRLF -> T.count "\r\n" (TE.decodeUtf8 body)
      context = "GTX record #" <> tshow n
      blankTag = count == 6 && nl `B.isSuffixOf` body
      missing = count < 6 || (blankTag && isNothing rest)
  when (("---" <> nl) `B.isPrefixOf` body) $ Left (context <> " has a separator as its URL key")
  when missing $ Left (context <> " is missing mandatory fields")
  pure (Slice body blankTag rest)

-- Look only at line boundaries. Both sides of a separator must match the
-- file's newline. Distinguish EOF from a separator with no record after it.
splitRecord :: B.ByteString -> B.ByteString -> B.ByteString -> (B.ByteString, Maybe B.ByteString)
splitRecord nl header body = search body
  where
    search remaining = case C.elemIndex '\n' remaining of
      Nothing -> (body, Nothing)
      Just n ->
        let rest = B.drop (n+1) remaining
            end = B.length body - B.length rest - B.length nl
        in if header `B.isPrefixOf` rest && nl `B.isPrefixOf` B.drop end body
           then (B.take end body, Just (B.drop (B.length header) rest))
           else search rest
