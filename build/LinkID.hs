{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}

module LinkID (authorsToCite, describeReferenceProblems, generateID, generateIDWithOrigin, generateURL, getDisambiguatedPairs, id2URLdb, isValidID,
               metadataItem2ID, referenceIndex, referenceIndexWithMirrors, referenceShards, url2ID, writeOutID2URLdb, IDOrigin(..)) where

import Data.Array (accumArray, assocs, Array)
import Data.Bifunctor (second)
import qualified Data.ByteString.Char8 as BS (take)
import qualified Data.ByteString.Lazy.Char8 as LBS (toStrict)
import Data.Char (chr, isAlpha, isAlphaNum, isAsciiLower, isDigit, isPunctuation, ord, toLower)
import Data.Either (partitionEithers)
import Data.List (elemIndex, sort, sortOn)
import qualified Data.Map.Strict as M (fromList, fromListWith, lookup, toList, Map, (!))
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import qualified Data.Text as T (all, any, append, dropEnd, dropWhileEnd, filter, head, isInfixOf, isPrefixOf, justifyRight, last, length, map, null, replace,
                                 snoc, splitOn, stripPrefix, stripSuffix, tail, take, takeWhile, takeWhileEnd, toCaseFold, toLower, uncons, unlines, Text)
import qualified Data.Text.Encoding as TE (decodeUtf8, encodeUtf8)

import qualified Crypto.Hash.SHA1 as SHA1 (hash) -- hash IDs
import qualified Data.ByteString.Base64.URL as B64URL (encode)

import Data.Aeson (encode, object, (.=)) -- serializing the JSON maps for client-side JS browser use
import qualified Data.Aeson.Key as Key (fromText)

import LinkMetadataTypes (metadataRows, Metadata, MetadataItem)
import Metadata.ID (asciiID, isValidID)
import Path (parsePath, pathKey, pathText, toPath, Path)
import URLParts (hasFragment, splitURL, URLParts(URLParts))
import Utils (delete, deleteMany, kvDOI, pathExtension, readMaybeT, replaceMany, sedMany, simplifiedHtmlToString, trim, tshow, writeUpdatedFile)

import qualified Config.LinkID as C (authorCiteNames, legacyReferences, linkIDOverrides, referenceMirrors)
import qualified Config.Misc as CM (authorL, cd)

-- Convert a URL/path to a 9-character URL-safe Base64 (the 64-character range [a-zA-Z0-9_-] or "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-") ID, using SHA-1.
-- This ID must start with an underscore, to uniquely identify hash-IDs from manually-written or citation-inferred cites (which themselves must not start with an underscore).
-- This ID must also not be a valid YYYY-MM-DD date, to avoid field confusion.
--
-- This is the 'universal' fallback ID for all URLs/paths where there isn't enough metadata to create a human-readable citation-style ID like "foo-2020". (Note that the two kinds of IDs are not mutually exclusive: "foo-2020" is also a possible hash value.)
-- It ensures we can always define backlinks for URLs (eg. in link-bibliographies) as the targets of `<a>` links, as the IDs will always be safe to use as a hash like '#ID'.
--
-- Implementation: We use a Web Crypto browser-available hash (SHA-1, like LinkArchive), encoded into URL-safe Base64 (eg. 'https://example.com' → '_Mnw_2ofO'), which we truncate to a short length (9 characters) which is readable & will not bloat the HTML *too* much, but which is long enough that it should have near-zero collision probability over the expected scale of Gwern.net for the foreseeable future (<1m metadata-less URL paths).
-- Resolve collisions by adding an `id` K-V to the GTX annotation, or using `Config.LinkID` if no suitable annotation exists. See <https://gwern.net/style-guide-gwerndown#link-ids>.
url2ID :: T.Text -> T.Text
url2ID "" = error "LinkID.url2ID: passed empty string as a URL/path to hash into an ID, which should never happen."
url2ID url = T.append "_" $ T.take 8 $ TE.decodeUtf8 $ B64URL.encode $ BS.take 6 hash -- 6 bytes / 48 bits
  where
    hash = SHA1.hash (TE.encodeUtf8 url)

-- convenience wrapper around `generateID`:
metadataItem2ID :: Metadata -> Path -> MetadataItem -> T.Text
-- we choose to not require non-empty author/dates, to allow convenient application to the entire metadata database, like to look for colliding IDs:
metadataItem2ID md u (_,author,date,_,_,_,_) = generateID md u author date

-- To ensure unique-ish links (see /design#backlink on why this is important), duplicate annotation links should be handled:
--
-- 1. all citations like 'Foo & Bar 1990' or 'Quux et al 2020' should be hyperlinked (either as a internal anchor or fulltext link);
-- 2. annotated links get a predictable anchor ID generated from the metadata, like '#foo-et-al-2020' (ie. grab the first 4 characters of the date, check
--    the number of commas in the author field to decide if 'foo 1990' or 'foo & bar 1990' or 'foo et al 1990' etc.);
-- 3. duplicate links will, then, generate invalid HTML as two Foo et al 2020s (which must be links per #1) will both define id='#foo-et-al-2020', and this will trigger htmltidy errors/warnings on sync; so, one of them will be manually edited to either point to another instance which
--    is part of a larger discussion/context, or be given a manual ID like id='#foo-et-al-2020-2'. (since the annotation is based on the URL not the
--    ID, this doesn't affect the annotations.)
--
-- so, all citations have a hyperlink, supporting hypertextual reading or readers who didn't happen to
-- memorize the previous use in the page, independent instances of links remain independent while back/forward
-- references pop up the relevant section with the annotated link in context, htmltidy automatically detects links that need to be updated, and a
-- regexp can warn about citation-text which needs to be linkified.
-- This editorial policy applies to readable and explicit IDs. Ordinary pages
-- allocate new hash-fallback occurrences separately in LinkMetadata.hasAnnotationPage;
-- their global URL IDs and the first unreserved occurrence keep the value below.
generateID :: Metadata -> Path -> T.Text -> T.Text -> T.Text
generateID md url author date = fst $ generateIDWithOrigin md url author date

-- Preserve provenance rather than guessing from the underscore/hash syntax:
-- even an explicit override equal to url2ID is not an automatic fallback.
data IDOrigin = FallbackID | NonFallbackID deriving (Eq, Show)

-- Off-site newsletters use absolute URLs for local annotations. Look
-- up the exact key first, then the local spelling, for each source.
localIDPath :: Path -> Path
localIDPath = fromMaybe (toPath "/") . parsePath . delete "https://gwern.net" . pathText

idOverride :: Metadata -> Path -> Maybe (T.Text,T.Text)
idOverride md url
  | Just ident <- firstJust ((`lookup` C.linkIDOverrides) . pathText) = Just (ident,"Config.LinkID")
  | Just (_,_,_,_,kv,_,_) <- firstJust ((`M.lookup` md) . pathKey)
  , Just ident <- lookup "id" kv = Just (ident,"GTX id")
  | otherwise = Nothing
 where
  local = localIDPath url
  firstJust f = case f url of { Nothing | local /= url -> f local; r -> r }

generateIDWithOrigin :: Metadata -> Path -> T.Text -> T.Text -> (T.Text, IDOrigin)
generateIDWithOrigin md url author date
  | Just (ident,_) <- idOverride md url = blacklistIDs (ident, NonFallbackID)
  | otherwise = blacklistIDs generateID'
 where
  url' = localIDPath url
  blacklistIDs result@(i,_) = if i `notElem` (["9jvwHKDX","CgaXg9w7","CrWYuUGd","J4QE_Ni0","NOJxosKS","Nt-HgfVu","TdyKOIAM","YffqVj7A","abojh9Co","dF10QFII","jJtPk-Ln","kM7gdAh1","krywxZcd","vpFpfPxe","zVk76M9i"]::[T.Text]) then result else error ("LinkID.generateID.blacklistIDs: forbidden ID generated! Inputs were: " ++ show [pathText url, author, date]) -- indicate interwiki or inflation gone wrong
  generateID' :: (T.Text, IDOrigin)
  generateID'
    | T.head (pathText url') `elem` ['!', '$', '₿'] = error $ "LinkID.generateID.generateID': invalid pseudo-URL passed in. Inputs were: "  ++ show [pathText url, author, date]
    -- is it a /blog/ self-post? If so, we can infer the ID immediately from the slug, avoiding needing to add a manual ID to its annotation, reducing friction; eg. '/blog/2025/large-files' → 'gwern-2025-large-files'
    | "/blog/2" `T.isPrefixOf` pathText url' = (CM.authorL <> "-" <> replaceMany [("/", "-"), ("#", "--")] (delete "/blog/" (pathText url')), NonFallbackID)
    -- my own files: a series (comic panels, samples from each image generator, model checkpoints, datasets) shares 1 author & usually 1 year, so the
    -- citation ID 'gwern-2026' collides for every member; take the ID from the filename instead, which is already unique & descriptive:
    -- '/doc/ai/nn/diffusion/midjourney/2026-05-11-gwern-midjourneyv81-jackyrabbit-14-repairthepipeposter.png' → 'gwern-2026-midjourneyv81-jackyrabbit-14-repairthepipeposter'
    | Just i <- ownFileID url' author date = (i, NonFallbackID)
  -- indexes or tag-directories shouldn't be cited as they would be often linked many times on a page due to transcludes:
  -- | ("https://gwern.net" `isPrefixOf` url || "/" `isPrefixOf` url) && ("/index" `isSuffixOf` url) = ""
  -- eg. '/face' = '#gwern-face'; `generateID "https://gwern.net/font" "Gwern Branwen" "2021-01-01"` → "gwern-font" (since we are using the short URL/slug, we don't need a year/date to disambiguate, and those are often meaningless on Gwern.net anyway).
  -- NOTE: we have hitherto not set IDs on *section* or *anchor* links like '/improvement#microsoft'. Those got no ID, because no authorship metadata is available (unless metadata had been manually added via an annotation for that URL specifically). If we *assume*, no contrary metadata being available, that they were written by me, then they would get an ID like 'gwern-improvement-microsoft'. (Tacking on the hash to the baseline ID of '/improvement' → 'gwern-improvement'.)
    | ("Gwern Branwen" == author || "gwern" == author || "Gwern" == author || "" == author) &&
      (("/" `T.isPrefixOf` pathText url') && T.all (/= '.') (pathText url') && not ("/index" `T.isInfixOf` pathText url'))
    = (trim $ replaceMany [(".", "-"), ("/", "-"), ("#", "--"), ("'", ""), ("https://", "")] $ T.map toLower $ "gwern-" <> T.tail (pathText url'), NonFallbackID)
    -- skip the ubiquitous WP links: I don't repeat WP refs, and the identical author/dates impedes easy cites/links anyway (forcing use of hashes).
    -- | "https://en.wikipedia.org/wiki/" `isPrefixOf` url = ""
    | "#" `T.isPrefixOf` pathText url = ("", NonFallbackID) -- HACK (2024-11-04)/TODO: skip self-links: often there's a bunch of them because we may repeatedly refer to a particular section on a page (is this safe? do we actually need self-links to have unique IDs per use?)
    -- _shikata ga nai_, not enough metadata; we use the hash ID fallback:
    | author == "" || date == "" = (url2ID (pathText url), FallbackID)
    -- 'Foo 2020' → '#foo-2020'; 'Foo & Bar 2020' → '#foo-bar-2020'; 'foo et al 2020' → 'foo-et-al-2020'
    | otherwise = (citeToID $ authorsToCite url author date, NonFallbackID)

-- The filename-based ID for one of my own files under /doc/ (see `generateID'`), if it is one: the year of its date, then its
-- filename without extension, leading date, or 'gwern-' (eg. '2025-03-18-gwern-foo-06.png' → 'gwern-2025-foo-06', '2019-06-03-gwern-bar.tar.xz' → 'gwern-2019-bar').
-- Not for documents (PDF/HTML), which are cited like any other writing; nor for anchored links ('foo.png#bar'), nor without a date (the year is part of the ID).
ownFileID :: Path -> T.Text -> T.Text -> Maybe T.Text
ownFileID url author date
  | author `elem` ["Gwern", "Gwern Branwen", "gwern"], T.length date >= 4, T.all isDigit (T.take 4 date)
  , "/doc/" `T.isPrefixOf` pathText url, not (hasFragment (pathText url)), pathExtension (pathText url) `notElem` ["", ".pdf", ".html", ".htm"]
  , let slug = T.toLower $ deletePrefix "gwern-" $ sedMany [("^[0-9]{4}(-[0-9]{2}){0,2}-", "")] $ dropTar $ T.dropEnd 1 (T.dropWhileEnd (/= '.') file) -- (checked above to have an extension)
        dropTar f = fromMaybe f (T.stripSuffix ".tar" f)
        file = T.takeWhileEnd (/= '/') (pathText url)
        slug' = T.dropWhileEnd (== '-') $ T.map (\c -> if isAsciiLower c || isDigit c then c else '-') slug
  , not (T.null slug') = Just (CM.authorL <> "-" <> T.take 4 date <> "-" <> slug')
  | otherwise = Nothing
  where deletePrefix pre t = fromMaybe t (T.stripPrefix pre t)

-- Filename disambiguators and page numbers are independent. Splitting
-- literal delimiters also accepts Unicode keys and stray percent signs.
data CitationLocator = CitationLocator (Maybe T.Text) (Maybe T.Text)

citationLocator :: Path -> CitationLocator
citationLocator url = CitationLocator suffix (T.stripPrefix "#page=" fragment)
  where
    URLParts path _ fragment = splitURL (pathText url)
    suffix
      | "/doc/" `T.isPrefixOf` path
      , let digits = docSuffix path, digits /= path
      , Just n <- readMaybeT digits = Just (letters (max 1 n))
      | otherwise = Nothing
    -- The legacy -0 and -00 spellings both designate the first document.
    letters :: Int -> T.Text
    letters n = let (q,r) = (n-1) `divMod` 26
                in T.snoc (if q == 0 then "" else letters q) (chr (ord 'a' + r))

renderLocator :: CitationLocator -> T.Text
renderLocator (CitationLocator suffix page) =
  fromMaybe "" suffix <> maybe "" (\p -> " (page " <> T.map clean p <> ")") page
  where clean c = if isAlphaNum c then c else ' '

authorsToCite :: Path -> T.Text -> T.Text -> T.Text
authorsToCite url author date =
  let -- YYYY-MM-DD. If the date is unknown, cite only the author, not a made-up year; the filename letter ('2020b') then has nothing to attach to:
      locator@(CitationLocator _ page) = citationLocator url
      year = if T.null date then renderLocator (CitationLocator Nothing page) else " " <> T.take 4 date <> renderLocator locator
      -- an organization's short name (eg. 'Blue Rose Research' → 'BRR'), else the last word ('John Smith' → 'Smith'):
      surname a = fromMaybe (T.filter (\c -> isAlphaNum c || isPunctuation c) $ T.takeWhileEnd (/=' ') a) (M.lookup (trim a) authorCiteNamesMap)
      authors = (\a -> if T.null a then [] else map (T.takeWhile (/= '#')) (T.splitOn ", " a)) (if T.any (\c -> c == '(' || c == '[') author then stripAffiliations author else author) -- affiliations like "Schizophrenia Working Group of the Psychiatric Genomics Consortium (PGC), Stephan Foo" or "Foo Bar (Atlas Obscura)" or /doc/math/humor/lion-hunting/1976-barrington.pdf's "John Barrington [Ian Stewart]" (the former is a pseudonym) would break the later string-munging & eventually the HTML
      authorCount = length authors
      firstAuthorSurname = if authorCount==0 then "" else surname $ deleteSeniority $ (\a -> if isPlainName a then a else simplifiedHtmlToString a) $ head authors -- 'John Smith Junior 2020' is a weird cite if it turns into 'Junior 2020'! easiest fix is to just delete it, so as to get the expected 'Smith 2020'.
  in
       if authorCount == 0 then "" else
           if authorCount >= 3 then
                           firstAuthorSurname <> " et al" <> year else
                             if authorCount == 2 then
                               let secondAuthorSurname = surname (authors !! 1) in
                                 firstAuthorSurname <> " & " <> secondAuthorSurname <> year
                             else
                               firstAuthorSurname <> year

-- `authorsToCite` is called for every annotation (& again by `generateID`), so its rewrites are built once here rather than
-- per call, and each is skipped when the input cannot match it: that made it ~8× faster on the full metadata databases.
authorCiteNamesMap :: M.Map T.Text T.Text
authorCiteNamesMap = M.fromList C.authorCiteNames

stripAffiliations, docSuffix, deleteSeniority :: T.Text -> T.Text
stripAffiliations = sedMany [(" \\([A-Za-z ]+\\)", ""), (" \\[[A-Za-z ]+\\]", "")]
docSuffix         = sedMany [("^/doc/.*-([0-9][0-9]?)\\.[a-z]+$", "\\1")]
deleteSeniority   = deleteMany [" Senior", " Junior"]

-- Is a name certain to pass through `simplifiedHtmlToString` (a full Pandoc HTML parse & render) unchanged?
-- True of ~95% of names: only letters, single interior spaces, & periods. Anything which could be markup, an entity, or
-- rewritten typography (quotes, dashes, ellipses, odd whitespace) is left to Pandoc.
isPlainName :: T.Text -> Bool
isPlainName a = not (T.null a) && T.all (\c -> isAlpha c || c == ' ' || c == '.') a
                && T.head a /= ' ' && T.last a /= ' ' && not ("  " `T.isInfixOf` a) && not (".." `T.isInfixOf` a)
citeToID :: T.Text -> T.Text
citeToID = asciiID . T.filter (\c -> c/='.' && c/='\'' && c/='’'&& c/='('&&c/=')') . T.map toLower . T.replace " " "-" . T.replace " & " "-"

-- Find ambiguous link IDs and print provisional '-n' suggestions. These are not applied or checked against unrelated IDs: curate meaningful, globally unique GTX IDs instead (see field 6 of the GTX format documentation in GTX.hs; the MoS has no section on link IDs).
getDisambiguatedPairs :: Metadata -> [(Path, T.Text)]
getDisambiguatedPairs md = sortOn snd $ -- sort by the new IDs, to make it easier to see what URLs are disambiguated from each other
    concatMap processDuplicates $
    filter (\(ident, urls) -> length urls > 1 && isNothing (mirrorOwner referenceMirrors md ident urls)) $
    M.toList $
    M.fromListWith (++) $
    mapMaybe (\(url, item) ->
        let ident = metadataItem2ID md url item
        in if T.null ident then Nothing else Just (ident, [url])
    ) $
    metadataRows md
  where
    processDuplicates :: (T.Text, [Path]) -> [(Path, T.Text)]
    processDuplicates (ident, urls) =
        let padding = length (show (length urls))
            sortedUrls = sortOn (\url -> metadataItem2ID md url (md M.! pathKey url)) urls
        in zipWith (\url (n :: Int) -> (url, ident <> "-" <> T.justifyRight padding '0' (tshow n))) sortedUrls [1..]

-- create a mapping of ID → URL for easier search.
--
-- Useful for creating the JSON maps to power the client-side /ref/ annotation queries. We split them by the first character of the ID (minus the common underscore for hashes), so that we only need to query 1 small JSON file instead of the entire DB. If necessary, we can split them further, recursively, until the download size is tolerable.
-- (We also provide an `all.json` which contains all of them in reversed order, (URL,ID), for the occasional rare query-by-URL rather than query-by-ID.)
-- Then the JS can look at the current URL `/ref/$ID`, take the first character of $ID, download the relevant JSON dictionary (<100kb on the wire), look up the corresponding URL, and display its annotation the usual way. (The prefixes are limited to the URL-safe Base-64 subset; any characters not inside that, like Unicode from foreign surnames, is put into the final entry, for '-'.)
-- This enables stable easy links to arbitrary annotations, which currently can only be awkwardly linked as unstable section anchor-links in tag-directories.
-- The /ref/ URLs are directly exposed to readers in the popup/popover title-bar, where they replace the original URL (which makes sense conceptually: all the other buttons in the title-bar refer to the popup/annotation itself, rather than to the contents or the URL).
--
-- If this isn't efficient enough, perhaps because the list of IDs is *extremely* large (for a much larger site, or perhaps due to assigning IDs to every paragraph or block element), a more scalable approach might ultimately be to adopt the HTTP range-query trick: create a single large sorted line-delimited list, and then the client does binary search through it using <https://en.wikipedia.org/wiki/Byte_serving> queries to download only a few kilobytes at a time to check indices and compute the next offset to query. This allows efficient querying of even gigabyte-sized databases, using only log queries + a few kilobytes total payload. (We can even support complicated queries through running SQLite3 in JavaScript and doing range queries onto a server-side database! <https://github.com/psanford/sqlite3vfshttp> <https://phiresky.github.io/blog/2021/hosting-sqlite-databases-on-github-pages/> <https://ansiwave.net/blog/sqlite-over-http.html>)
id2URLdb :: Metadata -> [(T.Text, Path)]
id2URLdb md = map (\(url,ident) -> (ident,url)) $
              sort $ -- URLs are much more compressible than random IDs, so we'll sort by the value (URL) instead of key (ID), to let URLs compress better with each other & save some bytes on the wire
              [(url, metadataItem2ID md url item) | (url, item) <- metadataRows md]

newtype ReferenceID = ReferenceID T.Text
data ReferenceIndex = ReferenceIndex [(Path, T.Text)] [(ReferenceID, Path)]
data ReferenceProblem = InvalidReference T.Text [Path] | ConflictingOwners T.Text [Path]
  deriving (Eq, Show)

mirrorOwner :: [(T.Text,Path,Path)] -> Metadata -> T.Text -> [Path] -> Maybe Path
mirrorOwner mirrors md ident urls = case
    [local | (key,local,remote) <- mirrors, ident == key,
             sort urls == sort [local,remote], let d = doi local, not (T.null d), d == doi remote] of
  [owner] -> Just owner
  _ -> Nothing
  where doi u = maybe "" (\(_,_,_,_,kv,_,_) -> T.toCaseFold (kvDOI kv)) (M.lookup (pathKey u) md)

-- Validate both directions before any JSON object can discard a duplicate key.
referenceMirrors :: [(T.Text,Path,Path)]
referenceMirrors = [(ident, toPath local, toPath remote) | (ident, local, remote) <- C.referenceMirrors]

referenceIndex :: Metadata -> Either [ReferenceProblem] ReferenceIndex
referenceIndex = referenceIndexWithMirrors referenceMirrors

-- Test the ownership checks even when no live citation needs a mirror.
referenceIndexWithMirrors :: [(T.Text,Path,Path)] -> Metadata -> Either [ReferenceProblem] ReferenceIndex
referenceIndexWithMirrors mirrors md = case partitionEithers (map check (M.toList groups)) of
  ([], checked) -> Right (ReferenceIndex [(u,i) | (i,u) <- pairs] checked)
  (problems, _) -> Left problems
  where
    pairs = id2URLdb md
    groups = M.fromListWith (++) [(i,[u]) | (i,u) <- pairs]
    check (i,urls)
      | not (isValidID i || all (legacy i) urls) = Left (InvalidReference i urls)
      | [url] <- urls = accept url
      | Just owner <- mirrorOwner mirrors md i urls = accept owner
      | otherwise = Left (ConflictingOwners i urls)
      where accept url = Right (ReferenceID i, url)
    legacy i u = (i, pathText u) `elem` C.legacyReferences &&
      maybe False (\(_,_,_,_,kv,_,_) -> isNothing (lookup "id" kv)) (M.lookup (pathKey u) md)

-- The caller supplies the winning row's location from the same snapshot.
describeReferenceProblems :: Metadata -> (Path -> T.Text) -> [ReferenceProblem] -> T.Text
describeReferenceProblems md location = T.unlines . concatMap describe
  where
    describe (InvalidReference i us) = ("Invalid reference ID " <> i) : map entry us
    describe (ConflictingOwners i us) = ("Conflicting reference ID " <> i) : map entry us
    entry u = "  " <> location u <> " [" <> origin u <> "] " <> pathText u
    origin u
      | Just (_,label) <- idOverride md u = label
      | Just (_,author,date,_,_,_,_) <- M.lookup (pathKey u) md
      , (_,FallbackID) <- generateIDWithOrigin md u author date = "URL hash"
      | otherwise = "generated"

referenceShards :: ReferenceIndex -> [(Char, [(T.Text, Path)])]
referenceShards (ReferenceIndex _ xs)  = [ (alphabet !! i, group) | (i, group) <- assocs arr ]
  where
    alphabet :: String
    alphabet = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-"

    arr :: Array Int [(T.Text,Path)]
    arr = accumArray (flip (:)) [] (0, 63)
          [ (index s, (s, p)) | (ReferenceID s, p) <- xs ]

    index :: T.Text -> Int
    index s = case T.uncons s of
      Nothing -> error "LinkID.referenceShards: Key is empty"
      -- hash-IDs are always prefixed with underscore, so detect those and strip '_' when looking it up:
      Just ('_', rest) | Just (c, _) <- T.uncons rest -> fromMaybe 63 (elemIndex c alphabet)  -- dump Unicode-prefix IDs into final fallback entry, '-'
      -- otherwise just look it up normally:
      Just (c, _) -> fromMaybe 63 (elemIndex c alphabet)

tupleList2JSONString :: [(T.Text, T.Text)] -> T.Text
tupleList2JSONString xs =
  TE.decodeUtf8 . LBS.toStrict . encode $
    -- we'll pretty-print them later with `jq` in the post-site-compilation reformatting passes
    object [ Key.fromText key .= path | (key, path) <- xs ]

writeOutID2URLdb :: Metadata -> IO ()
writeOutID2URLdb md = case referenceIndex md of
  Left problems -> fail ("Cannot publish reference IDs: " ++ show problems)
  Right index@(ReferenceIndex byURL _) -> do
    CM.cd
    writeUpdatedFile "id-all" "metadata/annotation/id/all.json" (tupleList2JSONString [(pathText url, ident) | (url, ident) <- byURL])
    mapM_ (\(char,shard) -> writeUpdatedFile "id-shard" ("metadata/annotation/id/" ++ [char] ++ ".json") (tupleList2JSONString (map (second pathText) shard))) (referenceShards index)

-- return the /ref/ URL for a specific annotation somewhere for easier linking (used in `gwa` dumps)
generateURL :: Metadata -> Path -> MetadataItem -> T.Text
generateURL _ _ (_,_,_,_,_,[],_) = ""
generateURL md url x@(_,a,d,_,_,_,_) =
  let ident = generateID md url a d in
    if T.null ident then "" else
      if not (isValidID ident) then
        error $ "LinkID.generateURL: invalid ID generated? ID was: " ++ show ident ++ "; " ++ show url ++ show x
      else "https://gwern.net/ref/" <> ident
