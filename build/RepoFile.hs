{-# LANGUAGE OverloadedStrings #-}
{- RepoFile: a file of this site, named relative to the wiki root ('doc/foo.pdf'); the only thing which should be opened (#26).

A link target ('/doc/foo.pdf#page=3') & the file it names ('doc/foo.pdf') are both strings, 1 slash & 1 suffix apart; passing one
for the other fails quietly, as a file which 'does not exist' or has size 0. So they are different types: a `RepoFile` can be made
only by the functions here, & a function which touches the disk asks for one.

There are 2 conversions from a URL, because the site has 2 kinds of file name:

- `sitePathToFile` decodes nothing: no page or document has a '%' in its name (& a link to one is spelled as it is on disk).
- `siteImageFile` decodes the percent-escapes once: the names of thumbnails are themselves escaped paths
  ('metadata/thumbnail/530px/%2Fdoc%2Fa.png', whose URL is '…/%252Fdoc%252Fa.png').

A `RepoFile` need not exist, now or later: check when opening it. -}
module RepoFile (appendToFile, existingFile, repoFile, repoFilePath, siteImageFile, sitePathToFile, RepoFile) where

import qualified Data.Text as T (isPrefixOf, stripPrefix, unpack, Text)
import GHC.Stack (HasCallStack)
import System.Directory (doesFileExist)
import System.FilePath (isAbsolute, splitDirectories)

import Boundary (errorT, unEscapeT)
import URLParts (dropSuffix)

newtype RepoFile = RepoFile FilePath deriving (Eq, Ord, Show)

-- | A name which is already relative to the wiki root. `Nothing` if it is empty or absolute, or has a '.' or '..' segment
-- (which would be another spelling of a file, or a file outside the wiki).
repoFile :: FilePath -> Maybe RepoFile
repoFile file
  | null file || isAbsolute file || any (`elem` [".", ".."]) (splitDirectories file) = Nothing
  | otherwise = Just (RepoFile file)

repoFilePath :: RepoFile -> FilePath
repoFilePath (RepoFile file) = file

-- | The file beside this one with a longer name: 'gpt-3' → 'gpt-3.md', 'a.mp4' → 'a.mp4-poster.jpg'.
appendToFile :: RepoFile -> FilePath -> RepoFile
appendToFile (RepoFile file) suffix = RepoFile (file ++ suffix)

-- | The file, if there is one there at the moment.
existingFile :: Maybe RepoFile -> IO (Maybe RepoFile)
existingFile Nothing = pure Nothing
existingFile (Just file) = do
  exists <- doesFileExist (repoFilePath file)
  pure (if exists then Just file else Nothing)

-- | The file which a site path names: without the leading '/', & any '?query' or '#fragment'. An essay's route is not resolved
-- to its Markdown source. `Nothing` if it cannot name a file (the root '/', or a '..' segment); anything but a site path
-- (a URL, '//host/…', or a name without the '/') is a bug in the caller, & fatal.
-- > sitePathToFile "/doc/foo.pdf?v=2#page=2" → Just "doc/foo.pdf"
sitePathToFile :: HasCallStack => T.Text -> Maybe RepoFile
sitePathToFile = repoFile . T.unpack . siteFileName -- OK: a file name

-- | Likewise, for an `<img>` or thumbnail URL, which is percent-encoded. The suffix is cut off *before* decoding: '%23' is a '#' in the
-- file's name. A raw non-ASCII character is itself.
-- > siteImageFile "/doc/hash%23name.png#openai" → Just "doc/hash#name.png"
siteImageFile :: HasCallStack => T.Text -> Maybe RepoFile
siteImageFile = repoFile . T.unpack . unEscapeT . siteFileName -- OK: a file name

siteFileName :: HasCallStack => T.Text -> T.Text
siteFileName url = case T.stripPrefix "/" url of
  Just rest | not ("/" `T.isPrefixOf` rest) -> dropSuffix rest
  _ -> errorT ("RepoFile.siteFileName: not a site path: " <> url)
