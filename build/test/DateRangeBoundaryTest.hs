{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (forM_, unless)
import qualified Data.Text as T
import Text.Pandoc (Inline(..))
import Text.Pandoc.Walk (query)
import Data.Time (Day(..))
import Utils (calculateDays, formatDaysInLargestUnit)
import Metadata.Date (dateRangeDuration, dateRangeDurationTestCasesTestsuite)

assert :: String -> Bool -> IO ()
assert label result = unless result $ error $ "DateRangeBoundaryTest: " ++ label

main :: IO ()
main = do
  let start = ModifiedJulianDay 0
      huge = 2 * (toInteger (maxBound :: Int) + 1)
  assert "inclusive unbounded days" (calculateDays start (ModifiedJulianDay huge) == huge + 1)
  assert "inclusive single day" (calculateDays start start == 1)
  assert "reversed days stay signed" (calculateDays start (ModifiedJulianDay (-2)) == -1)
  assert "display unit boundaries" (map formatDaysInLargestUnit [0,30,31,364,365] == ["0d","30d","1m","12m","1y"])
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
  forM_ ["arXiv:1611.04135", "doi:10.1287/mnsc.2013.1853.", "Read 1997.06.09.",
         "measure 2000.5 feet", "ratio 0.1999 here", "Read https://blog.com/2013/12/01/post",
         "http://example.org/waka1516.shtml", "https://example.org/1939–1945/",
         "Lancet 379 (9826): 1630–1640.", "Lancet 365:1978–1980.", "67(11):1817.",
         "See p. 1547.", "pp. 1939–1945."] $ \text ->
    assert ("no year inside a number, URL or page reference: " ++ T.unpack text) $
      dateRangeDuration 2026 (Str text) == Str text
  forM_ ["In 1997.", "In 1997. Next.", "In 1997 see arXiv:1611.04135.",
         "Read 2000.5 in 1997.", "In 1997 see https://example.org/2010/.",
         "Published (1997). Journal 24(5): 1630–1640. doi:10.1234/abc.1998.07"] $ \text ->
    assert ("preserve a nearby standalone year: " ++ T.unpack text) $
      query getTitles (dateRangeDuration 2026 (Str text)) == ["1997 was 29 years ago."]
  assert "existing date-range expected-output corpus unchanged" $ null dateRangeDurationTestCasesTestsuite
  where
    getTitles (Span (_, _, attrs) _) = [value | (key, value) <- attrs, key == "title"]
    getTitles _ = []
