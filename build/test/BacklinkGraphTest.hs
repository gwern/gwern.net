{-# LANGUAGE OverloadedStrings #-}
module BacklinkGraphTest (main) where

import Control.Monad (unless)
import qualified Data.Map.Strict as M
import LinkBacklink (getForwardLinks, mergeBacklinkRows)

main :: IO ()
main = do
  let db = mergeBacklinkRows
        [("/a", [("/a", ["/page#citation", "/file.pdf#org", "https://x.org/#part"])]),
         ("/b", [("/b", ["/page"])]),
         ("/a", [("/a", ["/page#citation", "/page#other"])])]
      check label ok = unless ok (fail label)
  check "duplicate target groups retain all distinct callers" $
    M.lookup "/a" db == Just [("/a", ["/file.pdf#org","/page#citation","/page#other","https://x.org/#part"])]
  check "whole-page lookup includes citation contexts" $ getForwardLinks db "/page" == ["/a","/b"]
  check "specific page context is exact" $ getForwardLinks db "/page#other" == ["/a"]
  check "PDF fragments retain annotation identity" $
    null (getForwardLinks db "/file.pdf") && getForwardLinks db "/file.pdf#org" == ["/a"]
  check "external URL fragments retain annotation identity" $
    null (getForwardLinks db "https://x.org/") && getForwardLinks db "https://x.org/#part" == ["/a"]
