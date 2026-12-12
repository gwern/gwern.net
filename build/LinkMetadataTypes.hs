{-# LANGUAGE OverloadedStrings #-}
module LinkMetadataTypes where

import qualified Data.Map.Strict as M (Map)
import qualified Data.Text as T (isPrefixOf, unpack, Text)
import System.FilePath (dropExtension, takeExtension)

import Utils (isLocal, anyInfixT, deleteT)

type ArchiveMetadataItem = Either
  Integer -- Age: first seen date -- ModifiedJulianDay, eg. 2019-11-22 = 58810
  (Maybe FilePath) -- Our archive of the URL: local archive path (if successful, otherwise, should be skipped - already dead?)
type ArchiveMetadataList= [(Path, -- URL: original raw URL of an external link
                            ArchiveMetadataItem)] -- date/path
type ArchiveMetadata = M.Map Path ArchiveMetadataItem

type Metadata = M.Map Path MetadataItem
-- See GTX.hs for the on-disk schema and curation rules. Publication date means first public release, not latest revision.
-- The fourth field is annotation addition time for ordinary links, but page modification time for scraped Gwern.net pages.
type MetadataItem = (T.Text, T.Text, T.Text, T.Text, [(T.Text,T.Text)], [T.Text], T.Text) -- (Title, Author, Date-Published, Date-Added-Or-Modified, K-Vs, Tags, Abstract)
type MetadataList = [(Path, MetadataItem)]
-- A URL or a site-relative path ('/doc/foo.pdf'): an identifier, *not* something to hand to the filesystem (use `Utils.toFilePath` for that).
type Path = T.Text

-- TEMPORARY (#24): the old all-`String` item, whose binary encoding `GenerateSimilar.Rankings` hashes into its cache stamps.
type MetadataItemS = (String, String, String, String, [(String,String)], [String], String)
itemToS :: MetadataItem -> MetadataItemS
itemToS (t,a,d,dc,kvs,ts,s) = (T.unpack t, T.unpack a, T.unpack d, T.unpack dc, map (\(k,v) -> (T.unpack k, T.unpack v)) kvs, map T.unpack ts, T.unpack s)

-- the size of each URL if known, in bytes and as a percentile; percentiles are normalized within 3 classes:
-- essays (Markdown), local file sizes (PDFs, HTML files etc.), and local-archive snapshots of external URLs (taking into account the split-HTML archives as well).
type SizeDB = M.Map Path (Int,Int)

data Failure = Temporary | Permanent deriving Show

-- local essays: this excludes locally-hosted files such as PDFs.
-- Hakyll's public path for a Markdown source, relative to the site root.
-- File scanners constructing caller URLs must use the same route as the writer.
markdownRoute :: FilePath -> FilePath
markdownRoute = map replaceSpace . filter (\c -> c /= ',' && c /= '\'') . dropExtension
  where
    replaceSpace ' ' = '-'
    replaceSpace c = c

-- We define a local essay as a local page, not in /static/, which also has no file extension. All files are guaranteed to have an extension, and extensions are stripped from Markdown pages after compilation ('/foo.md' → '/foo'), so therefore a local filepath with no extension = a Markdown-compiled essay page.
isPagePath :: T.Text -> Bool
isPagePath f = let f' = deleteT "https://gwern.net" f in
                 (not (not ("/" `T.isPrefixOf` f') || ("/static/" `T.isPrefixOf` f')) &&
                   (takeExtension (T.unpack f') == ""))

-- Does this local file have a perfect HTML substitute usable for in-browser viewing, especially file-transclusion?
-- This is to be distinguished from syntax-highlighted versions of files.
-- If True, then `$FILE.html` must exist and be of high-quality for the reader, and an acceptable replacement for the original.
hasHTMLSubstitute :: Path -> Bool
hasHTMLSubstitute f = isLocal f && anyInfixT f [".csv", ".doc", ".docx", ".ods", ".xls", ".xlsx"] -- converted by LibreOffice to HTML, see `/static/build/sync.sh`
