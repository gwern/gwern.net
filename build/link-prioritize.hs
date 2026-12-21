#!/usr/bin/env runghc
{- LinkPrioritize.hs: simple CLI utility for taking a list of URLs, comparing to automatic & manual
                      link annotation databases, and ranking poorly-annotated links by frequency to help prioritize
                      creation of manual link annotations.
Author: Gwern Branwen
Date: 2019-11-22
When:  Time-stamp: "2026-05-03 13:13:57 gwern"
License: CC-0
Dependencies: Gwern.net Hakyll libraries

For writing manual link annotations, a simple way to go is count un-annotated links by frequency.
Links can be extracted from Markdown documents with `linkExtractor.hs` but counting is harder: not
appearing in the manual annotation database `/metadata/{me,full}.gtx` doesn't mean a link needs to be
annotated, because it could be one of the good auto-generated links in `/metadata/auto.hs` so we
can't simply `grep $URL {me,full}.gtx` for each URL & `sort --unique | sort --numeric-sort`; the list
of good auto-generated links also may change over time, because a query failed or new domains become
supported.
So instead we take a more heavyweight approach of explicitly parsing both and checking for no or
short entries.

Simple use: (because it uses the LinkMetadata module, invoking it from a different directory than
inside static/build/ is a bit tricky)

$ linkExtractor dnb-faq.md | runghc -istatic/build/ ./static/build/link-prioritize.hs
175 : !W
4 : https://groups.google.com/g/brain-training/browse_thread/thread/3008683d4b314f6/5e833c4c0df9fb9b
4 : #jaeggi-2010
4 : #jaeggi-2008
3 : https://www.newsweek.com/2010/06/18/this-is-your-brain-aging.print.html
3 : https://www.mindsparke.com/
3 : https://www.klingberglab.se/pub/McNab2008.pdf
...

More complex use:

$ find ~/wiki/ -name "*.md" -type f -print0 | parallel --null linkExtractor | grep -E '^http' | ./static/build/link-prioritize.hs
65 https://www.patreon.com/cw/gwern
15 https://fis.fda.gov/sense/app/d10be6bb-494e-4cd2-82e4-0135608ddc13/sheet/45beeb74-30ab-46be-8267-5756582633b4/state/analysis
12 http://forum.evageeks.org/viewtopic.php?p=366709#366709
9 http://forum.evageeks.org/viewtopic.php?p=366717#366717
8 http://forum.evageeks.org/viewtopic.php?p=366731#366731
7 https://www.lesswrong.com/w/inside-outside-view
7 http://predictionbook.com/users/gwern
6 https://www.reddit.com/r/TOUHOUMUSIC/search/?q=author%3Agwern&sort=new&restrict_sr=on&t=all
...
1 https://17th-angel.tumblr.com/post/11409371268/anno-a-transfer-student-opens-the-door-with-a
1 http://1000enpark.com/park/tokyo/oota/photo_heiwajima/p_main.jpg
1 http://10000yearclock.net/
1 https://0xeb.net/wp-content/uploads/2018/02/StarCraft_EUD_Emulator.pdf
1 http://0b4af6cdc2f0c5998459-c0245c5c937c5dedcca3f1764ecc9b2f.r43.cf2.rackcdn.com/12061-woot13-bangert.pdf
-}

{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Monad (when)
import qualified Data.Map.Strict as M (elems, fromListWith, lookup, map, size, toList, elems)
import Data.List (sort)
import qualified Data.Set as S (fromList, notMember)
import qualified Data.Text as T (unlines, isInfixOf, length, Text, replace)
import Text.Read (readMaybe)
import System.Environment (getArgs)

import LinkBacklink (readBacklinksDB)
import LinkMetadata (readLinkMetadata)
import LinkMetadataTypes (Metadata)
import Utils (tshow)
import qualified Data.Text.IO as TIO (putStrLn)
import qualified Config.Metadata.AuthorLink as CA (authorLinkDB)

main :: IO ()
main = do args <- getArgs
          -- how many to print: no argument or an empty one means all of them (which is not the same as 0);
          -- the number is read as an `Integer`, so an oversized one is a large limit & not a wrapped-around `Int`.
          let limit = case args of
                        []     -> id
                        ("":_) -> id
                        (n:_)  -> case readMaybe n :: Maybe Integer of
                                    Just k | k >= 0 -> take (fromInteger (min k (toInteger (maxBound :: Int))))
                                    _ -> error $ "link-prioritize.hs: the number of links to print must be a non-negative integer (or empty for all); was: " ++ show n

          db <- readLinkMetadata
          when (M.size db < 1000) $ error $ "link-prioritize.hs: GTX databases are suspiciously small? final database was: " ++ show db
          bdb <- readBacklinksDB
          -- filter out all URLs used as author bio links: these will often rack up many backlinks, but we generally do not intend to write biographies or summaries of an author's entire career & bibliography, as that is way too hard compared to a more normal annotation requirement. So we extract all URLs from the author database, and filter those out:
          let authorURLs = S.fromList $ M.elems CA.authorLinkDB

          let urls = M.toList $ M.map length $ M.fromListWith (++) $ concat $ M.elems bdb

          let urls' = filter (\(url,_) -> not (isAnnotated db url) && "." `T.isInfixOf` url && not ("wikipedia.org/wiki/" `T.isInfixOf` url) && url `S.notMember` authorURLs) urls

          let uses = reverse $ sort $ map (\(a,b) -> (b,a)) urls'

          TIO.putStrLn $ T.unlines $ limit $ map (\(n,url) -> tshow n <> " " <> url) uses

isAnnotated :: Metadata -> T.Text -> Bool
isAnnotated md target =
  let target' = T.replace "https://gwern.net/" "/" target in
    let annotated = M.lookup target' md in
      case annotated of
       -- the link has a valid annotation already defined (>100 chars, no meaningful abstract can be written in <100), so build & return;
       Just (_,_,_,_,_,_,abstrct)  -> T.length abstrct > 100
       Nothing -> False
