{-# LANGUAGE OverloadedStrings #-}
module BacklinkGraphTest (main) where

import Control.Monad (unless)
import qualified Data.Map.Strict as M
import LinkBacklink (getForwardLinks, keyBacklinks, mergeBacklinkRows)
import Metadata.LinkKey (keyText, toKey)

main :: IO ()
main = do
  let rows = mergeBacklinkRows
        [("/a", [("/a", ["/page#citation", "/file.pdf#org", "https://x.org/#part"])]),
         ("/b", [("/b", ["/page"])]),
         ("/a", [("/a", ["/page#citation", "/page#other"])])]
      db = keyBacklinks rows
      cites u = map keyText (getForwardLinks db (toKey u))
      check label ok = unless ok (fail label)
  check "duplicate target groups retain all distinct callers" $
    M.lookup "/a" rows == Just [("/a", ["/file.pdf#org","/page#citation","/page#other","https://x.org/#part"])]
  check "whole-page lookup includes citation contexts" $ cites "/page" == ["/a","/b"]
  check "specific page context is exact" $ cites "/page#other" == ["/a"]
  check "PDF fragments retain annotation identity" $
    null (cites "/file.pdf") && cites "/file.pdf#org" == ["/a"]
  check "external URL fragments retain annotation identity" $
    null (cites "https://x.org/") && cites "https://x.org/#part" == ["/a"]
  -- 2 spellings of a target, & of a caller, are 1 row, found by either:
  let respelled = keyBacklinks $ mergeBacklinkRows
        [("https://gwern.net/a", [("https://gwern.net/a#x", ["https://gwern.net/b"])]), ("/a", [("/a#x", ["/b","/c"])])]
  check "spellings of a page are merged" $
    respelled == M.singleton (toKey "/a") [(toKey "/a#x", [toKey "/b", toKey "/c"])]
