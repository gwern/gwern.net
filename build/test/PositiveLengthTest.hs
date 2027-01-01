{-# LANGUAGE OverloadedStrings #-}
module PositiveLengthTest (main) where

import Control.Exception (evaluate, try, ErrorCall)
import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import qualified Data.Map.Strict as M (empty, singleton)
import Data.Maybe (fromMaybe, isNothing)
import qualified Data.Text as T (pack, Text)
import Numeric.Natural (Natural)

import Text.Pandoc (nullMeta, Block(BlockQuote, Div, HorizontalRule), Pandoc(Pandoc))

import Count (chunksOfCount, countValue, lengthRange, mkCount, mkMachineCount, one, Count)
import GTX (metadataChunkSize, parChunksDeep)
import LinkArchive (archiveSelections)
import LinkBacklink (keyBacklinks)
import LinkMetadataTypes (metadataMap)
import Metadata.Author (authorsUnlinked)
import Metadata.LinkKey (toKey)
import Typography (rulersCycle)
import Utils (truncateString)

import Config.LinkArchive (internetArchiveMax)
import Config.Typography (cycleCount)
import PathLiteral ()

check :: String -> Bool -> IO ()
check label ok = unless ok $ error ("FAIL: " ++ label)

positive :: Integer -> Count
positive n = fromMaybe (error "invalid positive length fixture") (mkCount n)

main :: IO ()
main = do
  let bound = toInteger (maxBound :: Int)
  forM_ [-1,0,bound+1,2*bound+3] $ \n ->
    check "invalid manual quota" (isNothing $ mkMachineCount n)
  forM_ [1,bound] $ \n -> check "exact manual quota" ((countValue <$> mkMachineCount n) == Just (fromInteger n))
  let cheap = (toKey "https://example.org/first.pdf", 1)
      extra = (toKey "https://example.org/third.pdf", 3)
      second = (toKey "https://example.org/second", 2)
  check "all cheap items plus the oldest due items, including overlap" $
    archiveSelections (positive 2) [extra, second, cheap] == ([extra, cheap], [cheap, second])
  let ia = [(toKey ("https://web.archive.org/web/" <> T.pack (show n) <> "/http://example.org/"), n) | n <- [2000..2100]]
  check "the Internet Archive gets only its oldest few, outside the quota" $
    archiveSelections (positive 2) (reverse ia ++ [second]) == (take internetArchiveMax ia, [second])
  let entry names = ("", names, "", "", [], [], "")
      md = metadataMap [("/a", entry "Fixture A, Fixture B"), ("/b", entry "Fixture A"), ("/c", entry "Fixture C")]
      links = keyBacklinks $ M.singleton "/c" [("/c", ["/x", "/y"])]
  check "empty author pool" (null $ authorsUnlinked M.empty M.empty)
  check "weighted authors" (take 1 (authorsUnlinked md links) == [(3,"Fixture C")])
  check "descending ties" $
    authorsUnlinked md M.empty == [(2,"Fixture A"),(1,"Fixture C"),(1,"Fixture B")]

  check "zero minimum" (lengthRange "test" 0 5 == (0,5))
  forM_ [(6,5),(0,fromIntegral (maxBound :: Int) + 1)] $ \(lo,hi) -> do
    result <- try (evaluate $ lengthRange "test" lo hi)
    check "invalid length range" (isLeft (result :: Either ErrorCall (Natural,Natural)))

  let huge = positive (2^(1024 :: Int))
      rows = [1..513 :: Int]
  check "last partial group" (chunksOfCount (positive 2) (take 5 rows) == [[1,2],[3,4],[5]])
  check "huge width" (chunksOfCount huge rows == [rows])
  check "no empty groups" (null $ chunksOfCount one ([] :: [Int]))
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
