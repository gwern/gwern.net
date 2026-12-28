{-# LANGUAGE OverloadedStrings #-}
-- Shared by the standalone GTX editor and the build.
module Metadata.Calendar (dateYear, isDate, isValidDate, isYear, optionalDate, parseDate, renderDate, startOfPeriod, DateError(InvalidDate), PartialDate) where

import Data.Char (isDigit)
import Data.Maybe (isJust)
import qualified Data.Text as T (all, foldl', length, splitOn, Text)
import Data.Time (fromGregorian, fromGregorianValid, toGregorian, Day)

import Boundary (parseDayT)

-- Precision is part of the publication date. A missing field, an unknown
-- month, and an invalid calendar day have three different meanings.
data PartialDate = YearOnly T.Text Int | YearMonth T.Text Int Int | Exact T.Text Day deriving (Eq, Show)
newtype DateError = InvalidDate T.Text deriving (Eq, Show)

parseDate :: T.Text -> Either DateError PartialDate
parseDate raw
  | n /= 4 && n /= 7 && n /= 10 = invalid
  | otherwise = case T.splitOn "-" raw of
      [y] | year y -> Right (YearOnly y (number y))
      [y,m] | year y, pair m, let month = number m, month >= 1, month <= 12 ->
        Right (YearMonth raw (number y) month)
      [y,m,d] | year y, pair m, pair d ->
        maybe invalid (Right . Exact raw) (fromGregorianValid (toInteger (number y)) (number m) (number d))
      -- The old reader also accepted a padded year such as " 202-01".
      -- Keep its spelling and precision. Never try a shorter prefix after
      -- a failed full-date parse.
      [_,_] | n == 7, Just day <- parseDayT "%Y-%m" raw ->
        let (y,m,_) = toGregorian day in Right (YearMonth raw (fromInteger y) m)
      [_,_,_] | n == 10, Just day <- parseDayT "%Y-%m-%d" raw -> Right (Exact raw day)
      _ -> invalid
  where
    n = T.length raw
    invalid = Left (InvalidDate raw)
    year t = T.length t == 4 && T.all isDigit t
    pair t = T.length t == 2 && T.all isDigit t
    -- At most four ASCII digits.
    number = T.foldl' (\v c -> v * 10 + (fromEnum c - fromEnum '0')) 0

optionalDate :: T.Text -> Either DateError (Maybe PartialDate)
optionalDate "" = Right Nothing
optionalDate t = Just <$> parseDate t

renderDate :: PartialDate -> T.Text
renderDate (YearOnly raw _) = raw
renderDate (YearMonth raw _ _) = raw
renderDate (Exact raw _) = raw

dateYear :: PartialDate -> Int
dateYear (YearOnly _ y) = y
dateYear (YearMonth _ y _) = y
dateYear (Exact _ day) = let (y,_,_) = toGregorian day in fromInteger y

-- Only arithmetic callers should expand a partial date to a specific day.
startOfPeriod :: PartialDate -> Day
startOfPeriod (YearOnly _ y) = fromGregorian (toInteger y) 1 1
startOfPeriod (YearMonth _ y m) = fromGregorian (toInteger y) m 1
startOfPeriod (Exact _ day) = day

isDate :: T.Text -> Bool
isDate = either (const False) (const True) . optionalDate

isYear :: T.Text -> Bool
isYear "" = True
isYear d = T.length d == 4 && T.all isDigit d

isValidDate :: String -> T.Text -> Bool -- (the format, a constant, is a `String` for `parseTimeM`)
isValidDate format = isJust . parseDayT format
