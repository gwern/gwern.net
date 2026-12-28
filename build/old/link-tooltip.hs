#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}

import Data.List (sort)
import qualified Data.Map.Strict as M (fromList, lookup, Map)
import qualified Data.Text as T (length, pack, Text)
import qualified Data.Text.IO as TIO (readFile)
import System.Environment (getArgs)

import Text.Pandoc (queryWith, Inline(Link), Pandoc)

import Annotation (tooltipToMetadata)
import LinkMetadata (walkAndUpdateLinkMetadata)
import LinkMetadataTypes (MetadataItem, Path)
import Query (parseMarkdownOrHTML)

main :: IO ()
main = do -- update specified Markdown files:
          args <- getArgs
          triplets <- extractMetadataCandidates (head args)
          -- update annotations; reminder: `walkAndUpdateLinkMetadata :: Bool → ((Path, MetadataItem) → IO (Path, MetadataItem)) → IO ()`
          walkAndUpdateLinkMetadata False (upgradeMetadata (M.fromList triplets))

extractAnchorTooltips :: Pandoc -> [(Path,T.Text)]
extractAnchorTooltips = queryWith extractURLSquashed
 where
   extractURLSquashed :: Inline -> [(Path,T.Text)]
   extractURLSquashed (Link _ _ (_,""))     = []
   extractURLSquashed (Link _ _ (u,tooltip)) = [(u, tooltip)]
   extractURLSquashed _ = []

upgradeMetadata :: M.Map Path (T.Text,T.Text,T.Text) -> (Path, MetadataItem) -> IO (Path, MetadataItem)
upgradeMetadata db x@(p,(t,a,d,dc,kvs,ts,abst)) = if t/= "" then return x else
                                                 case M.lookup p db of
                                                   Nothing -> return x
                                                   Just (t',a',d') -> return (p, (t', a `m` a', d `m` d', dc,
                                                                                      kvs,ts,abst))
  where m y z = if T.length y > T.length z then y else z

extractMetadataCandidates :: FilePath -> IO [(Path, (T.Text,T.Text,T.Text))]
extractMetadataCandidates filepath = do
          fileContents <- TIO.readFile filepath
          let pandoc = parseMarkdownOrHTML True fileContents
          let tooltips = extractAnchorTooltips pandoc
          let new = sort $ map (\(u,tt) -> (u, tooltipToMetadata (T.pack filepath) tt)) tooltips
          let new' = filter (\(_,(t,_,_)) -> t /= "") new
          return new'
