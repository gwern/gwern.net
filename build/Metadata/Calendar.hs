{-# LANGUAGE OverloadedStrings #-}
-- Shared by the standalone GTX editor and the build.
module Metadata.Calendar (isDate, isYear, isValidDate) where

import Data.Char (isDigit)
import qualified Data.Text as T
import Data.Time (parseTimeM, defaultTimeLocale, Day)

isDate :: T.Text -> Bool
isDate "" = True -- this makes checks/lints easier
isDate d
  -- This is asked of every author field & date on every metadata check, so decide the common cases without `parseTimeM`
  -- (a `String` parser): every date is 4, 7 or 10 characters long; and all-digit fields with an ordinary month & a day
  -- which every month has are certainly valid.
  | len /= 4 && len /= 7 && len /= 10 = False
  | shape == "0000"                                              = True
  | shape == "0000-00"    && month >= 1 && month <= 12           = True
  | shape == "0000-00-00" && month >= 1 && month <= 12 && day >= 1 && day <= 28 = True
  | otherwise = case length (T.splitOn "-" d) of
                  1 -> isYear d
                  2 -> (len == 7)  && isValidDate "%Y-%m"    d
                  3 -> (len == 10) && isValidDate "%Y-%m-%d" d
                  _ -> False
  where len   = T.length d
        shape = T.map (\c -> if isDigit c then '0' else c) d -- (`isDigit` is ASCII-only); the marker must itself be a digit, or a literal marker character in the input would pass for one ('19d0-04-15')
        number = T.foldl' (\n c -> n * 10 + (fromEnum c - fromEnum '0')) (0 :: Int)
        month = number (T.take 2 (T.drop 5 d))
        day   = number (T.take 2 (T.drop 8 d))

isYear :: T.Text -> Bool
isYear "" = True
isYear d = T.length d == 4 && T.all isDigit d

isValidDate :: String -> T.Text -> Bool -- `parseTimeM` is a `String` library function
isValidDate format str = case parseTimeM True defaultTimeLocale format (T.unpack str) :: Maybe Day of -- OK: `parseTimeM` parses a `String`
    Just _ -> True
    Nothing -> False
