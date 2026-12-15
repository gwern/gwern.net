{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Config.XOfTheDay (minAnnotationAbstractLength)
import XOfTheDay (generateAnnotationOfTheDay, readAnnotDayDB)

main :: IO ()
main = withSystemTempDirectory "annotation-of-the-day" $ \dir -> do
  let db = dir </> "history.hs"
      snippet = dir </> "today.html"
      item n = ("", "Someone", "", "", [], [], T.replicate (fromIntegral minAnnotationAbstractLength + n) "a")
      metadata = M.fromList [("/long", item 2), ("/short", item 1)]
      run m = generateAnnotationOfTheDay m db snippet id
      check history displayed = do
        actual <- readAnnotDayDB db
        text <- TIO.readFile snippet
        unless (actual == history && text == T.pack displayed) $
          fail ("Unexpected history/snippet: " ++ show (actual, text))
  run metadata
  check ["/long"] "/long"
  run metadata
  check ["/long", "/short"] "/short"
  run metadata
  check [] "/short"
  run metadata
  check ["/long"] "/long"
  run M.empty
  check [] "/long"
