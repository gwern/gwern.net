{-# LANGUAGE DeriveTraversable, OverloadedStrings #-}
module LinkMetadataTypes (checkedMetadataFields, hasAbstract, hasHTMLSubstitute, htmlSubstitute, isPagePath, lintOverridden, markdownRoute, metadataDatesValid,
                          metadataFields, metadataItem, metadataMap, metadataRecency, metadataRows, visibleAbstract, ArchiveMetadata,
                          ArchiveMetadataItem, ArchiveMetadataList, Failure(..), Metadata,
                          MetadataFields(addedOrModifiedOn, itemAbstract, itemAuthor, itemKVs, itemTitle, publishedOn, MetadataFields), MetadataItem,
                          MetadataList, Path, Recency(EssayModified), SizeDB) where

import Data.Bifunctor (first)
import qualified Data.Map.Strict as M (fromList, toList, Map)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text as T (append, breakOn, drop, isInfixOf, isPrefixOf, null, strip, stripPrefix, Text)
import Numeric.Natural (Natural)
import System.FilePath (dropExtension)

import LinkArchive.Ref (ArchiveRef)
import qualified Metadata.Calendar as Calendar (dateYear, optionalDate, PartialDate)
import Metadata.LinkKey (keyText, toKey, LinkKey)
import qualified Metadata.Misc as Misc (fromPairs, Misc)
import Percentile (Percentile)
import URLParts (dropSuffix, splitSuffix)
import Utils (isLocal, pathExtension)

import Config.FileExtension (fileExtensions, htmlSubstituteExtensions)

type ArchiveMetadataItem = Either
  Integer -- Age: first seen date -- ModifiedJulianDay, eg. 2019-11-22 = 58810
  (Maybe ArchiveRef) -- Saved (or given up on)
-- The rows as they are stored & read, before the references are checked.
type ArchiveMetadataList= [(Path, -- URL: original raw URL of an external link
                            Either Integer (Maybe T.Text))] -- date/path
type ArchiveMetadata = M.Map LinkKey ArchiveMetadataItem

type Metadata = M.Map LinkKey MetadataItem
-- See GTX.hs for the on-disk schema and curation rules. Publication date means first public release, not latest revision.
-- The fourth field is annotation addition time for ordinary links, but page modification time for scraped Gwern.net pages.
type MetadataItem = (T.Text, T.Text, T.Text, T.Text, [(T.Text,T.Text)], [T.Text], T.Text) -- (Title, Author, Date-Published, Date-Added-Or-Modified, K-Vs, Tags, Abstract)
-- Named view of the existing seven-field record. Raw dates remain available
-- to the editor and lint tools even when an old field needs repairing.
data MetadataFields misc date = MetadataFields
  { itemTitle :: T.Text
  , itemAuthor :: T.Text
  , publishedOn :: date
  , addedOrModifiedOn :: date
  , itemKVs :: misc
  , itemTags :: [T.Text]
  , itemAbstract :: T.Text
  } deriving (Eq, Show, Functor, Foldable, Traversable)

metadataFields :: MetadataItem -> MetadataFields [(T.Text,T.Text)] T.Text
metadataFields (t,a,p,d,kvs,tags,body) = MetadataFields t a p d kvs tags body

-- What a browser shows of an abstract, images included: all but its HTML comments (hidden keywords, TODOs). Every check of whether there is an
-- abstract, or if it is long enough, must use this (or, for reading length, `Utils.visibleText`), so that a record with only a comment is still a partial annotation.
-- (Not for anything written back to the GTX databases, which must keep the comments.) As in HTML, an unclosed comment runs to the end.
visibleAbstract :: T.Text -> T.Text
visibleAbstract = T.strip . go
  where go t = case T.breakOn "<!--" t of
                 (_, "")        -> t
                 (before, rest) -> before `T.append` go (T.drop 3 (snd (T.breakOn "-->" (T.drop 4 rest))))

-- Has an annotation opted out of a lint, with a comment like '<!-- NOTE: lint override: paragraphs, 1 tight unit -->'? (/style-guide-gwerndown: "Lint/Rewrite overrides")
-- The lint is named by its `site-lint` command. The comma is required, so that no override lacks a reason.
lintOverridden :: T.Text -> T.Text -> Bool
lintOverridden lint = T.isInfixOf ("<!-- NOTE: lint override: " <> lint <> ", ")

hasAbstract :: T.Text -> Bool
hasAbstract = not . T.null . visibleAbstract

-- The tuple remains the wire/repair view. Writers and typed consumers can
-- require checked entries independently of the precision of either date.
checkedMetadataFields :: MetadataItem -> Either T.Text (MetadataFields Misc.Misc T.Text)
checkedMetadataFields item = do
  let fields = metadataFields item
  checked <- Misc.fromPairs (itemKVs fields)
  pure fields { itemKVs = checked }

metadataItem :: MetadataFields [(T.Text,T.Text)] T.Text -> MetadataItem
metadataItem (MetadataFields t a p d kvs tags body) = (t,a,p,d,kvs,tags,body)

metadataDatesValid :: Integer -> MetadataItem -> Bool
metadataDatesValid lastYear item = case traverse Calendar.optionalDate (metadataFields item) of
  Left _ -> False
  Right fields -> all (maybe True ((<= lastYear) . toInteger . Calendar.dateYear)) fields

-- GTX field 5 sorts both kinds of record by recency. Only the site's
-- page adapter supplies a revision date. Unknown subjects (including
-- anonymous drafts) must never imply that the work was revised.
data Recency = AnnotationAdded Calendar.PartialDate | EssayModified Calendar.PartialDate
  deriving (Eq, Show)

metadataRecency :: Path -> MetadataItem -> Maybe Recency
metadataRecency target item = do
  Right (Just day) <- pure (Calendar.optionalDate (addedOrModifiedOn (metadataFields item)))
  let local = fromMaybe target (T.stripPrefix "https://gwern.net" target)
      page = dropSuffix local
      essay = isPagePath page && not (any (`T.isPrefixOf` page)
                ["//","/metadata/","/blog/","/ref/","/doc/www/"])
  pure (if essay then EssayModified day else AnnotationAdded day)

type MetadataList = [(Path, MetadataItem)]

-- | The records in key order. Their URLs are only text again: to look one up needs `toKey`.
metadataRows :: Metadata -> MetadataList
metadataRows = map (first keyText) . M.toList

-- | Of 2 rows for 1 page, however each spells its URL, the last wins.
metadataMap :: MetadataList -> Metadata
metadataMap = M.fromList . map (first toKey)

-- A URL or a site-relative path ('/doc/foo.pdf'): an identifier, *not* something to hand to the filesystem (`RepoFile` converts it; the `Utils.path*` functions take its components as `Text`).
type Path = T.Text

-- the size of each URL if known, in bytes and as a percentile; percentiles are normalized within 3 classes:
-- essays (Markdown), local file sizes (PDFs, HTML files etc.), and local-archive snapshots of external URLs (taking into account the split-HTML archives as well).
type SizeDB = M.Map LinkKey (Natural, Percentile)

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
-- The extension is that of the path alone: a '#fragment' or '?query' is not part of the file name, so '/gpt-3#section-1.5'
-- is the essay '/gpt-3'. A network-path reference ('//host/…') is neither a page nor a file of this site, & is not allowed.
-- Nor is an extension outside `Config.FileExtension.fileExtensions`: it is a typo, a stray dot in an essay's name, or a
-- new kind of file which has to be added there, and guessing which would file the path under the wrong kind.
isPagePath f
  | "//" `T.isPrefixOf` f' = error ("LinkMetadataTypes.isPagePath: network-path reference ('//host/…') used as a link: " ++ show f)
  | not ("/" `T.isPrefixOf` f') || "/static/" `T.isPrefixOf` f' = False
  | T.null ext = True
  | ext `elem` fileExtensions = False
  | otherwise = error ("LinkMetadataTypes.isPagePath: local path with an unknown file extension " ++ show ext ++ " (if it is a real file type, add it to Config.FileExtension): " ++ show f)
  where f'   = fromMaybe f (T.stripPrefix "https://gwern.net" f)
        path = dropSuffix f'
        ext  = pathExtension path

-- Does this local file have a perfect HTML substitute usable for in-browser viewing, especially file-transclusion?
-- This is to be distinguished from syntax-highlighted versions of files.
-- If True, then `$FILE.html` must exist and be of high-quality for the reader, and an acceptable replacement for the original.
hasHTMLSubstitute :: Path -> Bool
hasHTMLSubstitute = isJust . htmlSubstitute

-- LibreOffice produces $FILE.html. Keep the query and fragment on the new URL.
htmlSubstitute :: Path -> Maybe Path
htmlSubstitute u
  | isLocal u && pathExtension path `elem` htmlSubstituteExtensions = Just (path <> ".html" <> suffix)
  | otherwise = Nothing
  where (path, suffix) = splitSuffix u
