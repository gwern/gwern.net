{- LinkPrioritize.hs: simple CLI utility for taking all URLs with backlinks, comparing to automatic & manual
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

The links & their frequencies come from the backlinks database (`metadata/backlinks.hs`), not from arguments or stdin.

Use (the optional argument is how many links to print; default: all):

$ site-lint links 3
181 https://openai.com/index/gpt-4-research/
30 https://stability.ai/news/stable-diffusion-public-release
28 https://en.wikipedia.org/w/index.php?title=Genome-wide_complex_trait_analysis&oldid=871165308

This is part of `site-lint.hs`, compiled by Cabal, because `runghc` took 59s versus 2s compiled.
-}

{-# LANGUAGE OverloadedStrings #-}
module LinkPrioritize (linkPrioritize) where

import Control.Monad (when)
import Data.List (sort)
import qualified Data.Map.Strict as M (elems, fromListWith, lookup, size, toList)
import qualified Data.Set as S (fromList, notMember)
import qualified Data.Text as T (isInfixOf, length, unlines, Text)
import qualified Data.Text.IO as TIO (putStrLn)

import Boundary (readMaybeT)
import LinkBacklink (readBacklinksDB)
import LinkMetadata (readLinkMetadata)
import LinkMetadataTypes (Metadata)
import Metadata.LinkKey (keyText, toKey)
import Utils (tshow, visibleText)

import qualified Config.Metadata.AuthorLink as CA (authorLinkDB)

-- | The optional argument is how many to print: none or an empty one means all of them (which is not the same as 0).
-- It is read as an `Integer`, so an oversized one is a large limit & not a wrapped-around `Int`. `Nothing` if it is invalid.
linkPrioritize :: [T.Text] -> Maybe (IO ())
linkPrioritize args = case args of
  []   -> Just (printLinks id)
  [""] -> Just (printLinks id)
  [n]  -> case readMaybeT n :: Maybe Integer of
            Just k | k >= 0 -> Just $ printLinks $ take (fromInteger (min k (toInteger (maxBound :: Int))))
            _ -> Nothing
  _    -> Nothing

printLinks :: ([(Int, T.Text)] -> [(Int, T.Text)]) -> IO ()
printLinks limit = do
          db <- readLinkMetadata
          when (M.size db < 1000) $ error $ "LinkPrioritize.printLinks: GTX databases are suspiciously small? final database was: " ++ show db
          bdb <- readBacklinksDB
          -- filter out all URLs used as author bio links: these will often rack up many backlinks, but we generally do not intend to write biographies or summaries of an author's entire career & bibliography, as that is way too hard compared to a more normal annotation requirement. So we extract all URLs from the author database, and filter those out:
          let authorURLs = S.fromList $ M.elems CA.authorLinkDB

          let urls = [(keyText target, length callers) | (target, callers) <- M.toList $ M.fromListWith (++) $ concat $ M.elems bdb]

          let urls' = filter (\(url,_) -> not (isAnnotated db url) && "." `T.isInfixOf` url && not ("wikipedia.org/wiki/" `T.isInfixOf` url) && url `S.notMember` authorURLs) urls

          let uses = reverse $ sort $ map (\(a,b) -> (b,a)) urls'

          TIO.putStrLn $ T.unlines $ map (\(n,url) -> tshow n <> " " <> url) $ limit uses

isAnnotated :: Metadata -> T.Text -> Bool
isAnnotated md target =
  let annotated = M.lookup (toKey target) md in
      case annotated of
       -- the link has a valid annotation already defined (>100 chars, no meaningful abstract can be written in <100), so build & return;
       Just (_,_,_,_,_,_,abstrct)  -> T.length (visibleText abstrct) > 100
       Nothing -> False
