{-# LANGUAGE OverloadedStrings #-}
-- Shared by the standalone GTX editor and the build.
module Metadata.Calendar
  ( PartialDate, DateError(..), parseDate, optionalDate, renderDate, dateYear, startOfPeriod
  , isDate, isYear, isValidDate ) where

import Data.Char (isDigit)
import qualified Data.Text as T
import Data.Time (parseTimeM, defaultTimeLocale, Day, fromGregorian, fromGregorianValid, toGregorian)

-- Precision is part of the publication date. A missing field, an unknown
-- month, and an invalid calendar day have three different meanings.
data PartialDate = YearOnly Int | YearMonth T.Text Int Int | Exact T.Text Day deriving (Eq, Show)
newtype DateError = InvalidDate T.Text deriving (Eq, Show)

parseDate :: T.Text -> Either DateError PartialDate
parseDate raw
  | n /= 4 && n /= 7 && n /= 10 = invalid
  | otherwise = case T.splitOn "-" raw of
      [y] | year y -> Right (YearOnly (number y))
      [y,m] | year y, pair m, let month = number m, month >= 1, month <= 12 ->
        Right (YearMonth raw (number y) month)
      [y,m,d] | year y, pair m, pair d ->
        maybe invalid (Right . Exact raw) (fromGregorianValid (toInteger (number y)) (number m) (number d))
      -- The old reader also accepted a padded year such as " 202-01".
      -- Keep its spelling and precision. Never try a shorter prefix after
      -- a failed full-date parse.
      [_,_] | n == 7, Just day <- legacy "%Y-%m" ->
        let (y,m,_) = toGregorian day in Right (YearMonth raw (fromInteger y) m)
      [_,_,_] | n == 10, Just day <- legacy "%Y-%m-%d" -> Right (Exact raw day)
      _ -> invalid
  where
    legacy format = parseTimeM True defaultTimeLocale format (T.unpack raw) -- OK: `parseTimeM` parses a String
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
renderDate (YearOnly y) = T.justifyRight 4 '0' (T.pack (show y))
renderDate (YearMonth raw _ _) = raw
renderDate (Exact raw _) = raw

dateYear :: PartialDate -> Int
dateYear (YearOnly y) = y
dateYear (YearMonth _ y _) = y
dateYear (Exact _ day) = let (y,_,_) = toGregorian day in fromInteger y

-- Only arithmetic callers should expand a partial date to a specific day.
startOfPeriod :: PartialDate -> Day
startOfPeriod (YearOnly y) = fromGregorian (toInteger y) 1 1
startOfPeriod (YearMonth _ y m) = fromGregorian (toInteger y) m 1
startOfPeriod (Exact _ day) = day

isDate :: T.Text -> Bool
isDate = either (const False) (const True) . optionalDate

isYear :: T.Text -> Bool
isYear "" = True
isYear d = T.length d == 4 && T.all isDigit d

isValidDate :: String -> T.Text -> Bool -- `parseTimeM` is a `String` library function
isValidDate format str = case parseTimeM True defaultTimeLocale format (T.unpack str) :: Maybe Day of -- OK: `parseTimeM` parses a `String`
    Just _ -> True
    Nothing -> False
