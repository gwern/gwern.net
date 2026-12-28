-- A change list may include deletions. A full manifest must account for all
-- Markdown pages and surviving previously indexed files, including HTML.
module GenerateBacklinks.Sources (checkedSources, fullSnapshot, paths, uniqueRoutes, Mode(..), Sources) where

import Control.Monad (filterM, forM, unless, when)
import Data.Containers.ListUtils (nubOrd)
import Data.List (isPrefixOf, isSuffixOf)
import qualified Data.Map.Strict as M (filter, fromList, fromListWith, null, toList, Map)
import qualified Data.Set as S (fromList, null, toList, (\\))
import Data.Text (Text)
import System.Directory (doesFileExist, listDirectory)
import System.Exit (die)
import System.FilePath (isRelative, normalise, splitDirectories, (</>))
import System.Posix.Files (getSymbolicLinkStatus, isDirectory, isRegularFile)

data Mode = Incremental | Full | Empty deriving Eq
data Sources = Changes [FilePath] | FullSourceManifest [FilePath]

paths :: Sources -> [FilePath]
paths (Changes fs) = fs
paths (FullSourceManifest fs) = fs

fullSnapshot :: Sources -> Bool
fullSnapshot Changes{} = False
fullSnapshot FullSourceManifest{} = True

source :: FilePath -> Bool
source f = not (any (`isPrefixOf` f) ["/backlink/","#",".#"]) &&
           (".md" `isSuffixOf` f || ".html" `isSuffixOf` f)

-- Generated indexes and ignored Markdown still own routes. Never discover
-- HTML by extension here: archived web pages are not citation sources.
markdownInventory :: FilePath -> IO [FilePath]
markdownInventory dir = do
  names <- listDirectory dir
  fmap concat $ forM names $ \name -> do
    let path = normalise (dir </> name)
    if name `elem` [".git","_cache","_site",".backlinks"] || path == "metadata/annotation"
      then pure []
      else do
        status <- getSymbolicLinkStatus path
        if isDirectory status then markdownInventory path
          else pure [path | isRegularFile status, ".md" `isSuffixOf` path, source path]

checkedSources :: Mode -> [FilePath] -> [FilePath] -> IO Sources
checkedSources mode previous raw = do
  let input = nubOrd (map normalise (filter (not . null) raw))
      fs = filter source input
      valid path = isRelative path && ".." `notElem` splitDirectories path
  unless (all valid fs) $ die "generateBacklinks: expected site-relative sources"
  case mode of
    Incremental -> pure (Changes fs)
    Empty -> do
      unless (null input) $ die "generateBacklinks: --empty requires empty input"
      pure (FullSourceManifest [])
    Full -> do
      when (null fs) $ die "generateBacklinks: incomplete --full input, use --full --empty to clear file contributions"
      unless (fs == input) $ die "generateBacklinks: unexpected filename in --full input"
      inventory <- markdownInventory "."
      retained <- filterM doesFileExist previous
      let missing = S.fromList (inventory ++ retained) S.\\ S.fromList fs
      unless (S.null missing) $ die ("generateBacklinks: incomplete --full input, omitted " ++ show (S.toList missing))
      pure (FullSourceManifest fs)

-- Check the effective set after incremental removals. Distinct source files
-- must not silently collapse to the same published caller.
uniqueRoutes :: (FilePath -> Text) -> [FilePath] -> IO (M.Map Text FilePath)
uniqueRoutes route files = do
  let groups = M.fromListWith (++) [(route f,[f]) | f <- files]
      conflicts = M.filter ((> 1) . length) groups
  unless (M.null conflicts) $ die ("generateBacklinks: conflicting source routes " ++ show (M.toList conflicts))
  pure (M.fromList [(route f,f) | f <- files])
