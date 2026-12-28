{-# LANGUAGE OverloadedStrings #-}
-- | `DataFile.parseTSV`: the format of the `Config/*.tsv` tables. Exits with status 1 on a failure. Quiet on success.
module DataFileTest (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import System.Exit (exitFailure)

import DataFile (parseTSV)

main :: IO ()
main = do
  let failures = [ name | (name, False) <-
        [ ("rows, comments, blank lines" :: String, parseTSV 2 "# head\na\tb\n\nc d\te\n" == Right [["a","b"], ["c d","e"]])
        , ("trailing comment",            parseTSV 2 "a\tb\t# why, \"quoted\"" == Right [["a","b"]])
        , ("'#' in a URL is not a comment", parseTSV 2 "a#b\thttps://x.com/#c" == Right [["a#b","https://x.com/#c"]])
        , ("1 column",                    parseTSV 1 "A. A. Brill\n" == Right [["A. A. Brill"]])
        , ("missing field",               isLeft (parseTSV 2 "a\tb\nc\n"))
        , ("extra field",                 isLeft (parseTSV 2 "a\tb\tc"))
        , ("empty field",                 isLeft (parseTSV 2 "a\t"))
        , ("stray whitespace",            isLeft (parseTSV 2 "a\t b"))
        , ("CRLF",                        isLeft (parseTSV 2 "a\tb\r\n"))
        , ("error names the line",        parseTSV 1 "a\nb\tc" == Left "line 2: expected 1 tab-separated field(s), got [\"b\",\"c\"]") ] ]
  unless (null failures) $ putStrLn ("DataFileTest failed: " ++ show failures) >> exitFailure
