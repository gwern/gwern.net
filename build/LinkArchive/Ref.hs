{-# LANGUAGE OverloadedStrings #-}
-- | Where a saved copy of an external page is: a file under 'doc/www/', & the place in it to open (#26).
--
-- `metadata/archive.hs` stores the two as 1 string, 'doc/www/arxiv.org/HASH.pdf#page=6', which is neither the name of a file nor a
-- link: the reader is sent to '/doc/www/arxiv.org/HASH.pdf#page=6', & the file is 'doc/www/arxiv.org/HASH.pdf'.
-- The suffix is kept exactly (with its '#', as a bare '#' does occur), & belongs to the copy: it can differ from that of the URL.
module LinkArchive.Ref (ArchiveRef, parseArchiveRef, knownArchiveRef, archiveFile, archiveHref, archiveText) where

import URLParts (splitFragment)
import qualified Data.Text as T (Text, any, isPrefixOf, unpack)
import GHC.Stack (HasCallStack)

import Boundary (errorT, fileT, tshow)
import RepoFile (RepoFile, repoFile, repoFilePath)

data ArchiveRef = ArchiveRef RepoFile T.Text deriving (Eq, Ord, Show)

-- | From the stored string. `Left` is a message.
parseArchiveRef :: T.Text -> Either T.Text ArchiveRef
parseArchiveRef stored = case repoFile (T.unpack name) of -- OK: a file name
    Just file | "doc/www/" `T.isPrefixOf` name, name /= "doc/www/", not (T.any (`elem` ['?', '\n']) stored) -> Right (ArchiveRef file suffix)
    _ -> Left ("not an archived file (doc/www/HOST/HASH.EXT, & optionally a #fragment): " <> tshow stored)
  where (name, suffix) = splitFragment stored

-- | For literals, in tests.
knownArchiveRef :: HasCallStack => T.Text -> ArchiveRef
knownArchiveRef = either errorT id . parseArchiveRef

archiveFile :: ArchiveRef -> RepoFile
archiveFile (ArchiveRef file _) = file

-- | The link to it: > "/doc/www/arxiv.org/HASH.pdf#page=6"
archiveHref :: ArchiveRef -> T.Text
archiveHref ref = "/" <> archiveText ref

-- | The string which is stored: the inverse of `parseArchiveRef`.
archiveText :: ArchiveRef -> T.Text
archiveText (ArchiveRef file suffix) = fileT (repoFilePath file) <> suffix
