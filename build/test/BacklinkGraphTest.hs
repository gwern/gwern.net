{-# LANGUAGE OverloadedStrings #-}
module BacklinkGraphTest (main) where

import Control.Monad (unless)
import qualified Data.Map.Strict as M (lookup, singleton)

import LinkBacklink (callersOf, getForwardLinks, keyBacklinks, mergeBacklinkRows)
import Metadata.LinkKey (keyText, pageOf, pageText, toKey)

main :: IO ()
main = do
  let rows = mergeBacklinkRows
        [("/a", [("/a", ["/page#citation", "/file.pdf#org", "https://x.org/#part"])]),
         ("/b", [("/b", ["/page"])]),
         ("/a", [("/a", ["/page#citation", "/page#other"])])]
      db = keyBacklinks rows
      cites u = map pageText (getForwardLinks db (toKey u))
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
    respelled == M.singleton (pageOf (toKey "/a")) [(toKey "/a#x", [toKey "/b", toKey "/c"])]
  -- a page has the callers of every place in it, but a place only its own; this site's queries select nothing, another's can:
  let grouped = keyBacklinks $ mergeBacklinkRows
        [("/a", [("/a", ["/b"]), ("/a#x", ["/c"])]), ("https://x.org/?v=1", [("https://x.org/?v=1#t", ["/d"])])]
      callers u = map keyText (callersOf grouped (toKey u))
  check "callers of a page"  $ callers "/a" == ["/b","/c"] && callers "/a?q" == ["/b","/c"]
  check "callers of a place" $ callers "/a#x" == ["/c"] && null (callers "/a#y")
  check "callers of a query" $ callers "https://x.org/?v=1" == ["/d"] && null (callers "https://x.org/?v=2")
  check "pages" $ map (pageText . pageOf . toKey)
    ["/a?q#x", "https://gwern.net/a#x", "https://x.org/?v=1#t", "https://en.wikipedia.org/wiki/Chess_annotation_symbols#?!_(Dubious_move)"]
    == ["/a", "/a", "https://x.org/?v=1", "https://en.wikipedia.org/wiki/Chess_annotation_symbols"]
