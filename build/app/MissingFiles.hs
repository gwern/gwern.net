{-# LANGUAGE OverloadedStrings #-}
-- | Links & images in pages or annotations which point to a local file that does not exist, eg. after a rename which missed a
-- caller. nginx often hides these by redirecting the old path, but a build reads the local file & fails (2026-12-25:
-- `/doc/statistics/bias/1998-vickers.pdf`, moved in 2024). `gwmv` cannot rewrite extensionless page links either.
module MissingFiles (missingFiles) where

import Control.Monad (filterM)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as M (fromListWith, toList)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T (intercalate, isPrefixOf, stripPrefix, stripSuffix, Text)
import qualified Data.Text.IO as TIO (putStrLn, readFile)

import Control.Parallel.Strategies (parList, rdeepseq, withStrategy)

import Text.HTML.TagSoup (parseTags, Tag(TagOpen))

import Text.Pandoc (Inline(Image))

import Boundary (doesDirectoryExistT, doesFileExistT, fileT, unEscapeT)
import LinkMetadata (readLinkMetadata)
import LinkMetadataTypes (metadataRows)
import Path (pathText)
import Query (extractImages, extractURLs, parseMarkdownOrHTML)
import URLParts (dropSuffix)
import Utils (anyPrefixT)

-- | Print each missing path & everything which uses it, given the Markdown pages to read. All annotations are always checked.
-- (All ~800 pages take ~5 minutes on 1 thread, so run it with `+RTS -N8 -A64m`.)
missingFiles :: [FilePath] -> IO ()
missingFiles pages = do
  md <- readLinkMetadata
  sources <- mapM (\page -> (,) (fileT page) <$> TIO.readFile page) pages
  let keys        = [ (path, ["(annotation)"]) | (url,_) <- metadataRows md, Just path <- [localPath (pathText url)] ]
      pageTargets = withStrategy (parList rdeepseq) [ (page, targets (pageURLs source)) | (page, source) <- sources ]
      inPages     = [ (path, [page]) | (page, paths) <- pageTargets, path <- paths ]
      inAbstracts = [ (path, [pathText url])  | (url, (_,_,_,_,_,_,abstract)) <- metadataRows md, path <- targets (abstractURLs abstract) ]
      uses = M.fromListWith (flip (++)) $ keys ++ inPages ++ inAbstracts
  missing <- filterM (fmap not . exists . fst) $ M.toList uses
  mapM_ (\(path, users) -> TIO.putStrLn ("/" <> path <> " : " <> T.intercalate " " (nubOrd users))) missing

targets :: [T.Text] -> [T.Text]
targets urls = nubOrd [ path | url <- urls, Just path <- [localPath url] ]

pageURLs, abstractURLs :: T.Text -> [T.Text]
pageURLs source = extractURLs doc ++ [ url | Image _ _ (url,_) <- extractImages doc ]
  where doc = parseMarkdownOrHTML True source
-- Abstracts are already clean HTML; parsing all ~50k with Pandoc would take minutes.
abstractURLs abstract = [ url | TagOpen _ attributes <- parseTags abstract, (name, url) <- attributes, name `elem` ["href", "src", "poster"] ]

-- | The path relative to the wiki root; `Nothing` for other sites, & for paths generated during a build.
-- > localPath "https://gwern.net/doc/foo.pdf#page=2" → Just "doc/foo.pdf"; localPath "https://example.com/" → Nothing
localPath :: T.Text -> Maybe T.Text
localPath url = case T.stripPrefix "/" (fromMaybe url (T.stripPrefix "https://gwern.net" url)) of
  Just rest | path <- dropSuffix rest
            , path /= "", not ("/" `T.isPrefixOf` path), not (anyPrefixT path ["ref/", "metadata/annotation/"]) -> Just path
  _ -> Nothing

-- A URL may be a file, a page without its extension, or a directory with an index.
exists :: T.Text -> IO Bool
exists path = or <$> sequence ([ doesFileExistT (p <> ext) | p <- nubOrd [path, unEscapeT path], ext <- ["", ".md", "/index.md"] ] ++
                               [ doesDirectoryExistT dir | Just dir <- [T.stripSuffix "/index" path] ] ++ [ doesDirectoryExistT path ])
