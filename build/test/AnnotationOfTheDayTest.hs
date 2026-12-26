{-# LANGUAGE OverloadedStrings #-}
module AnnotationOfTheDayTest (main) where

import Control.Monad (unless)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Config.XOfTheDay (minAnnotationAbstractLength)
import XOfTheDay (siteCounts, rankSites, SiteCounts(..), SiteMeasure(..), TargetCount(..), CallerCount(..), selectSnippet, Selection(..), readTTDB, generateSnippetAndWriteTTDB, generateAnnotationOfTheDay, readAnnotDayDB)
import LinkBacklink (keyBacklinks)
import LinkMetadataTypes (metadataMap)

main :: IO ()
main = withSystemTempDirectory "annotation-of-the-day" $ \dir -> do
  let link p cs = (p,[(p,cs)])
      graph = keyBacklinks $ M.fromList [link "https://example.org/a" ["/a#x","/a#y","/b","/c"],
                          link "https://example.com/a" ["/a#x","/a#y"],
                          link "https://example.com/b" ["/a","/a#x"],
                          link "https://example.com/c" ["/a"],
                          link "https://example.net/a" ["/file.pdf#one","/file.pdf#two"],
                          link "http://known.org/a" ["/a"],link "https://abcnews.go.com/a" ["/a"]]
      counts = siteCounts [("https://known.org/a","",True)] graph
  unless (counts == M.fromList [("example.org",SiteCounts (TargetCount 1) (CallerCount 3)),
                                 ("example.com",SiteCounts (TargetCount 3) (CallerCount 1)),
                                 ("example.net",SiteCounts (TargetCount 1) (CallerCount 2))] &&
          rankSites TargetGroups counts == [(3,"example.com")] &&
          rankSites CitingPages counts == [(3,"example.org")]) $
    fail ("incorrect site evidence or exclusions: " ++ show counts)
  let db = dir </> "history.hs"
      snippet = dir </> "today.html"
      item n = ("", "Someone", "", "", [], [], T.replicate (fromIntegral minAnnotationAbstractLength + n) "a")
      metadata = metadataMap [("/long", item 2), ("/short", item 1)]
      run m = generateAnnotationOfTheDay m db snippet pure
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
  check ["/long"] "/long"
  run metadata
  check ["/long","/short"] "/short"
  run (metadataMap [("/a",item 1),("/b",item 1)])
  check ["/long","/short","/b"] "/b"
  run M.empty
  check [] "/b"
  run metadata
  check ["/long"] "/long"
  let short = ("a","attr",False)
      long = ("bb","attr",False)
      used (x,y,_) = (x,y,True)
  unless (selectSnippet [] == NoEligible &&
          selectSnippet [long,short] == Selected short [used short,long] &&
          selectSnippet [short,used short,long] == Selected long [used short,used long] &&
          selectSnippet [used long,used short,short] == Selected short [used short,long]) $
    fail "snippet selection or rollover"
  writeFile db "[(\"x\",\"\",True),(\"y\",\"\",True)]"
  generateSnippetAndWriteTTDB db snippet (\(x,_,_) -> x)
  stored <- readTTDB db
  unless (stored == [("x","",True),("y","",False)]) $ fail "legacy usage flags"
