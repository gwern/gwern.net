{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (forM_, unless)
import qualified Data.Text as T
import Text.Pandoc (Inline(..))
import Text.Pandoc.Walk (query)
import Metadata.Date (dateRangeDuration, dateRangeDurationTestCasesTestsuite)

assert :: String -> Bool -> IO ()
assert label result = unless result $ error $ "DateRangeBoundaryTest: " ++ label

main :: IO ()
main = do
  forM_ ["1939-12-31--1939-01-01", "1939-01-02--1939-01-01",
         "1939-02-31--1945-05-08", "1939-02-29--1945-05-08",
         "1900-02-29--1945-05-08", "1939-00-01--1945-05-08",
         "1939-13--1945-05", "1939-12--1939-01"] $ \dates -> do
    let input = Str $ "Before " <> dates <> " After"
        marked = Span ("", ["date-range"], []) [Str dates]
    assert ("invalid/reversed range remains literal: " ++ T.unpack dates) $
      dateRangeDuration 2026 input == input
    assert ("explicit range marker does not override validation: " ++ T.unpack dates) $
      dateRangeDuration 2026 marked == marked
  forM_ [("1940-02-29--1940-03-01", "lasted 2 days"),
         ("2000-02-29--2000-03-01", "lasted 2 days"),
         ("1939-01-01--1939-01", "lasted 1 days"),
         ("1939-01--1939-01-02", "lasted 2 days"),
         ("1939-01--1939-02", "lasted 32 days"),
         ("1939--1945", "lasted 6 years")] $ \(dates, duration) -> do
    let input = Str dates
        actual = dateRangeDuration 2026 input
        titles = query getTitles actual
    assert ("valid range still annotated: " ++ T.unpack dates) $ actual /= input
    assert ("partial-date precision preserved: " ++ T.unpack dates) $ any (T.isInfixOf duration) titles
  assert "existing date-range expected-output corpus unchanged" $ null dateRangeDurationTestCasesTestsuite
  where
    getTitles (Span (_, _, attrs) _) = [value | (key, value) <- attrs, key == "title"]
    getTitles _ = []
