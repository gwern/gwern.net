{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Exception (ErrorCall, evaluate, try)
import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import LinkID (generateID, generateURL, id2URLdb, isValidID)

assert :: String -> Bool -> IO ()
assert label result = unless result $ error $ "LinkIDBoundaryTest: " ++ label

main :: IO ()
main = do
  let metadata = ("Title", "Gwern", "2020", "", [], ["test"], "Abstract")
      roots = ["/", "https://gwern.net", "https://gwern.net/"]
      fragments = [("/blog/2025/example#section", "gwern-2025-example--section"),
                   ("https://gwern.net/blog/2025/example#section", "gwern-2025-example--section")]
  forM_ roots $ \url -> do
    let ident = generateID M.empty url "" ""
    assert ("homepage keeps its existing valid ID: " ++ T.unpack url) $ ident == "gwern" && isValidID ident
    assert ("homepage /ref URL is usable: " ++ T.unpack url) $
      generateURL M.empty url metadata == "https://gwern.net/ref/" <> ident
  forM_ fragments $ \(url, expected) -> do
    let ident = generateID M.empty url "Gwern" "2025"
    assert ("blog section ID matches essay convention: " ++ T.unpack url) $ ident == expected && isValidID ident
    assert ("blog section /ref URL is usable: " ++ T.unpack url) $
      generateURL M.empty url metadata == "https://gwern.net/ref/" <> expected
  assert "published ID database accepts root and blog section" $
    all (isValidID . fst) $ id2URLdb $ M.fromList [("/", metadata), ("/blog/2025/example#section", metadata)]
  forM_ [("/blog/2025/example", "Gwern", "2025", "gwern-2025-example"),
         ("/essay#section", "Gwern", "2020", "gwern-essay--section"),
         ("https://example.org/paper", "Jane Doe", "2020", "doe-2020")] $ \(url, author, date, expected) ->
    assert ("ordinary ID unchanged: " ++ T.unpack url) $ generateID M.empty url author date == expected
  -- organizations cite by their short name from `Config.LinkID.authorCiteNames`, not their last word ('Research 2026');
  -- names merely *shaped* like organizations ('Ofir Press') still cite by their last word:
  forM_ [("Blue Rose Research", "2026-03-17", "brr-2026"),
         ("Long Now Foundation", "2019", "long-now-2019"),
         ("Alice Jones, The New York Times", "2020", "jones-nyt-2020"),
         ("Blue Rose Research, Bob Lee, Carol Wu", "2026", "brr-et-al-2026"),
         ("Ofir Press", "2023", "press-2023")] $ \(author, date, expected) ->
    assert ("organization short citation name: " ++ T.unpack author) $
      generateID M.empty "https://example.org/report" author date == expected
  let overridden = M.fromList [("/", ("Title", "Gwern", "2020", "", [("id", "custom-home")], ["test"], "Abstract"))]
  assert "manual homepage ID still takes precedence" $ generateID overridden "/" "" "" == "custom-home"
  empty <- try $ evaluate $ generateID M.empty "" "" ""
  assert "empty input is still rejected" $ isLeft (empty :: Either ErrorCall T.Text)
