{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Exception (ErrorCall, evaluate, try)
import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T (Text)
import Text.Pandoc (Block(BlockQuote, Div, HorizontalRule), Pandoc(Pandoc), nullMeta)

import Config.Typography (cycleCount)
import Count (Count, countValue, mkCount, one)
import GTX (metadataChunkSize, parChunksDeep)
import Typography (rulersCycle)
import Utils (truncateString)

check :: String -> Bool -> IO ()
check label ok = unless ok $ error ("FAIL: " ++ label)

positive :: Integer -> Count
positive n = fromMaybe (error "invalid positive length fixture") (mkCount n)

main :: IO ()
main = do
  let huge = positive (2^(1024 :: Int))
      rows = [1..513 :: Int]
  check "metadata chunk size" (countValue metadataChunkSize == 256)
  forM_ [one, positive 2, metadataChunkSize, huge] $ \n -> do
    check "empty chunks" (null $ parChunksDeep n ([] :: [Int]))
    check "chunking preserves order and the final partial chunk" (parChunksDeep n rows == rows)

  let rule i = Div ("", ["horizontal-rule-nth-" <> i], []) [HorizontalRule]
      doc a b c d = Pandoc nullMeta [a, BlockQuote [b,c], d]
      input = doc HorizontalRule HorizontalRule HorizontalRule HorizontalRule
      expected a b c d = doc (rule a) (rule b) (rule c) (rule d)
  check "rulers cycle across nested blocks" (rulersCycle cycleCount input == expected "1" "2" "3" "1")
  check "one ruler style" (rulersCycle one input == expected "1" "1" "1" "1")
  check "two ruler styles" (rulersCycle (positive 2) input == expected "1" "2" "1" "2")
  check "oversized cycle does not wrap" (rulersCycle huge input == expected "1" "2" "3" "4")

  let cut = truncateString . positive
  check "one Unicode character" (truncateString one "月火水" == "月")
  check "two characters" (cut 2 "abc" == "ab")
  check "ellipsis alone" (cut 3 "abcd" == "…")
  check "exact fit" (cut 5 "a b c" == "a b c")
  check "word boundary" (cut 8 "ab cd ef ghi" == "ab…")
  check "hard break" (cut 6 "abcdefgh" == "abc…")
  check "oversized limit leaves text intact" (truncateString huge "月火水" == "月火水")
  empty <- try (evaluate (truncateString one "")) :: IO (Either ErrorCall T.Text)
  check "empty input still rejected" (isLeft empty)
