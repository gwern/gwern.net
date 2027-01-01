{-# LANGUAGE OverloadedStrings #-}
-- | The DOI of a paper, when it can be read off the URL alone: either the URL contains the DOI ('dl.acm.org/doi/pdf/10.1145/1822258.1822279'),
-- or the site mints its DOIs from the same ID which it puts in its URLs ('nber.org/papers/w19136' → '10.3386/w19136').
--
-- This is offline & runs on every new annotation (`GTX.appendLinkMetadata`), even one whose scrape failed, so a wrong guess would not be noticed:
-- anything uncertain must be `Nothing`. So there are no rules for sites whose IDs need a lookup (PMC, PubMed, ScienceDirect, Cell, JAMA, IEEE),
-- nor for SSRN, which registers only some of its papers, nor for supplements, which are not the paper. Before adding a rule, compare it with the DOIs already in the GTX databases.
module Metadata.DOI (addURLDOI, doiFromURL) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Char (isAsciiLower, isDigit)
import Data.Either (isRight)
import Data.List (dropWhileEnd)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import qualified Data.Text as T (all, any, breakOn, breakOnEnd, concat, drop, elem, intercalate, isPrefixOf, length, null, span, splitAt, splitOn, stripPrefix,
                                 stripSuffix, takeWhile, toLower, Text)

import Boundary (unEscapeT)
import LinkMetadataTypes (MetadataItem)
import Metadata.Arxiv (arxivDOI, parseArxiv)
import qualified Metadata.Misc as Misc (entry)
import Path (pathText, Path)
import URLParts (splitURL, URLParts(URLParts))

-- | Fill in the DOI of an entry which has none. An existing DOI always wins: it may be that of the journal version of a preprint.
addURLDOI :: Path -> MetadataItem -> MetadataItem
addURLDOI url item@(t,a,d,dc,kvs,tags,abst)
  | isJust (lookup "doi" kvs) = item
  | otherwise = maybe item (\doi -> (t,a,d,dc,("doi",doi):kvs,tags,abst)) (doiFromURL (pathText url))

doiFromURL :: T.Text -> Maybe T.Text
doiFromURL url = do
  (host,segments,query) <- parts url
  guard (not (any (`elem` supplements) segments))
  doi <- (arxivDOI . fst <$> parseArxiv url) <|> siteDOI host segments <|> literalDOI host segments <|> queryDOI host query
  guard (isRight (Misc.entry "doi" doi)) -- the same check as when it is read back, which also rejects placeholders like '10.5555/'
  pure doi
  where supplements = ["suppl", "suppl_file", "supplementary-material", "MediaObjects", "esm", "DC1"]

-- Host without 'www.', decoded path segments, and decoded query parameters.
parts :: T.Text -> Maybe (T.Text, [T.Text], [(T.Text,T.Text)])
parts url = do
  let URLParts base query _ = splitURL url
  rest <- T.stripPrefix "https://" base <|> T.stripPrefix "http://" base
  let (host,path) = T.breakOn "/" rest
      host' = T.toLower host
      field f = let (k,v) = T.breakOn "=" f in (k, unEscapeT (T.drop 1 v))
  pure ( fromMaybe host' (T.stripPrefix "www." host')
       , filter (not . T.null) $ T.splitOn "/" $ unEscapeT path
       , map field $ T.splitOn "&" $ T.drop 1 query)

-- Sites whose DOI is a function of the URL's ID.
siteDOI :: T.Text -> [T.Text] -> Maybe T.Text
siteDOI host segments = case (host,segments) of
  ("nber.org", "papers":n:_) -> working n
  ("nber.org", ["system","files","working_papers",n,_]) -> working n
  ("elifesciences.org", "articles":n:_) -> number n >>= mint "10.7554/eLife."
  ("zenodo.org", kind:n:_) | kind `elem` ["record","records"] -> number n >>= mint "10.5281/zenodo."
  ("osf.io", "preprints":server:n:_) -> lookup server preprintServers >>= \prefix -> preprint n >>= mint (prefix <> "/osf.io/")
  ("nature.com", "articles":n:_) -> natureID (fromMaybe n (T.stripSuffix ".pdf" n)) >>= \ident -> mint (if any (`T.isPrefixOf` ident) palgrave then "10.1057/" else "10.1038/") ident
  _ -> Nothing
  where
    mint prefix = Just . (prefix <>)
    number n = n <$ guard (digits n)
    working n = do { serial <- T.stripPrefix "w" n; guard (digits serial); mint "10.3386/" n }
    preprint n = let (ident,version) = T.breakOn "_v" n
                 in n <$ guard (T.length ident == 5 && T.all (\c -> isAsciiLower c || isDigit c) ident && (T.null version || digits (T.drop 2 version)))
    palgrave = ["s41599-", "palcomms."] -- _Humanities & Social Sciences Communications_, né _Palgrave Communications_
    preprintServers = [("psyarxiv","10.31234"), ("socarxiv","10.31235"), ("osf","10.31219")]

-- | Nature's IDs are the DOI suffix, except that the older journals' lost its periods: 'ejhg201659' is '10.1038/ejhg.2016.59'.
natureID :: T.Text -> Maybe T.Text
natureID n
  | T.null n || T.any (not . plain) n = Nothing
  | digits n, T.length n == 7 = Nothing -- the older journals' other scheme, '10.1038/sj.bdj.4800840', whose journal is not in the URL
  | (journal,rest) <- T.span isAsciiLower n, not (T.null journal), digits rest, (year,serial) <- T.splitAt 4 rest
  , not (T.null serial), year >= "1947", year <= "2018", journal `notElem` serialJournals = Just (T.intercalate "." [journal,year,serial])
  | otherwise = Just n
  where plain c = isAsciiLower c || isDigit c || c `T.elem` "-."
        serialJournals = ["nature","ncomms","srep"] -- numbered consecutively: 'ncomms2015' is no year

-- | The URL contains the DOI, as its own path segment(s), perhaps followed by which view of the paper it is.
literalDOI :: T.Text -> [T.Text] -> Maybe T.Text
literalDOI host segments = listToMaybe (mapMaybe start (suffixes segments))
  where
    suffixes xs = takeWhile (not . null) (iterate (drop 1) xs)
    start (x:rest) = do
      let prefix = fromMaybe x (T.stripPrefix "doi:" x)
      guard (registrant prefix)
      let suffix = dropWhileEnd (`elem` views) rest
          suffix' = if host == "academic.oup.com" && length suffix > 1 && digits (last suffix) then init suffix else suffix -- 'bhx268/4560155': OUP's own article ID
      guard (T.length (T.concat suffix') >= 4) -- eg. '10.1371/j', a truncated '10.1371/journal.pone.0000217'
      pure $ T.intercalate "/" (prefix : init suffix' ++ [unversioned prefix (extensionless (last suffix'))])
    start [] = Nothing
    registrant p = case T.stripPrefix "10." p of
      Just r -> T.length (T.takeWhile isDigit r) >= 4 && all digits (T.splitOn "." r)
      Nothing -> False
    views = ["full","abstract","abs","pdf","epdf","epub","html","fulltext","full-text","meta","standard","summary","references","figures","tables"]
    extensionless t = case mapMaybe (`T.stripSuffix` t) [".full.pdf", ".full-text", ".full", ".abstract", ".pdf", ".html"] of
      shorter:_ | not (T.null shorter) -> shorter
      _ -> t
    -- bioRxiv & medRxiv, where the DOI is of all versions:
    unversioned prefix t
      | prefix `elem` ["10.1101","10.64898"], (base,version) <- T.breakOnEnd "v" t, digits version, Just ident <- T.stripSuffix "v" base, not (T.null ident) = ident
      | otherwise = t

-- | 'journals.plos.org/plosone/article?id=10.1371/journal.pone.0000217'; 'dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/OGVWDE'
queryDOI :: T.Text -> [(T.Text,T.Text)] -> Maybe T.Text
queryDOI host query = listToMaybe $ mapMaybe (\k -> lookup k query >>= literalDOI host . T.splitOn "/") ["id","persistentId","doi"]

digits :: T.Text -> Bool
digits t = not (T.null t) && T.all isDigit t
