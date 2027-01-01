{- LinkBacklink.hs: utility functions for working with the backlinks database.
Author: Gwern Branwen
Date: 2022-02-26
When:  Time-stamp: "2025-01-24 12:04:41 gwern"
License: CC-0

This is the inverse to Query: Query extracts hyperlinks within a Pandoc document which point 'out' or 'forward',
which is the usual simple unidirectional form of a hyperlink. Backlinks are the reverse: all documents which
link *to* the current one. As a global property over all documents, they cannot be computed locally or easily.
We generate them inside the `generateBacklinks.hs` executable and store them in a database.
(Most of the complexity is inside `generateBacklinks.hs` in dealing with what files to parse, what to filter out,
how to write out the HTML snippets used to provide 'backlinks' links as Gwern.net popups, etc.)

This module provides helper functions for reading & writing the backlinks database.
Because every used link necessarily has a backlink (the document in which it is used), the backlinks database
is also a convenient way to get a list of all URLs. -}

{-# LANGUAGE OverloadedStrings #-}
module LinkBacklink (backlinkProblem, backlinksText, callerPage, callersOf, countSimilarLinks, forwardCallerKeys, fragmentFile, fragmentFiles,
                     fragmentFor, fragmentHref, fragmentJSONFile, fragmentMayBeTruncated, fromBacklinkEdges, getBackLinkCheck, getBackLinkCount,
                     getForwardLinks, getLinkBibLinkCheck, getSimilarLinkCheck, getSimilarLinkCount, graphRows, invalidBase, keyBacklinks,
                     mergeBacklinkRows, parseBacklinksText, readBacklinkRows, readBacklinksDB, suggestAnchorsToSplitOut, writeBacklinksDB, BacklinkRows,
                     Backlinks, Fragment, FragmentKind(Annotation, Backlink, Bibliography, Similar)) where

import Control.Monad (unless)
import Data.Char (isSpace)
import Data.List (find, sort)
import qualified Data.Map.Strict as M (empty, filter, findWithDefault, fromDistinctAscList, fromListWith, keys, map, toAscList, toList, unionWith, Map)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as S (fromList, toAscList, union)
import qualified Data.Text as T (all, count, drop, null, pack, splitOn, take, toLower, unpack, words, Text)
import Data.Text.IO as TIO (hPutStr, readFile)
import Numeric.Natural (Natural)
import System.Directory (copyPermissions, doesFileExist, renameFile)
import System.IO (hClose)
import System.Posix.Files (setFileMode)

import System.IO.Temp (withTempFile)

import Network.HTTP (urlEncode)
import Text.HTML.TagSoup (parseTags, Tag(TagOpen))

import LinkMetadataTypes (isPagePath)
import Metadata.LinkKey (keyText, pageKey, pageOf, pageText, toKey, LinkKey, PageKey)
import Path (keyPath, pathText, toPath, Path)
import ShowParser (list, pair, parseAll, ppValue, string, vString, vText, Value(List, Tuple))
import URLParts (hasFragment, pagePart)
import Utils (readMaybeT, tshow)

import qualified Config.Misc as C (cd, sectionizeMinN, sectionizeWhiteList)

-- base URL, then fragment+links. eg. "/improvement" has links from "/note/note" etc., but those links may target anchors like "#microsoft", and those are conceptually distinct from the page as a whole - they are sub-pages. So to preserve that, we nest.
-- eg. ("/Improvements",
--                     [("/improvement#microsoft", ["/note/note", "/review/book"])
--                      , ("/improvement", ["/index"])]
--     )
type Backlinks = M.Map PageKey [(LinkKey, [LinkKey])]

-- The rows as they are spelled in the file. Only `generateBacklinks` needs them, to check them, & because the fragment of a badly
-- spelled target is a file named by that spelling, which must be found to be deleted.
type BacklinkRows = M.Map T.Text [(T.Text, [T.Text])]

keyBacklinks :: BacklinkRows -> Backlinks
keyBacklinks rows = mergeBacklinkRows
  [(pageOf (toKey base), [(toKey target, map toKey callers) | (target, callers) <- groups]) | (base, groups) <- M.toAscList rows]

-- | What cites this link: for a page or file, everything citing any place in it; for a place in one, only what cites exactly that.
callersOf :: Backlinks -> LinkKey -> [LinkKey]
callersOf db key = concat [callers | (target, callers) <- M.findWithDefault [] (pageOf key) db, not (hasFragment (keyText key)) || key == target]

-- Old DBs can repeat both the outer target and the exact fragment. Each
-- occurrence contributes independent edges; a repeated caller is one edge.
mergeBacklinkRows :: (Ord page, Ord k) => [(page, [(k, [k])])] -> M.Map page [(k, [k])]
mergeBacklinkRows rows = M.map (M.toAscList . M.map S.toAscList) $
  M.fromListWith (M.unionWith S.union)
    [(target, M.fromListWith S.union [(fragment, S.fromList callers) | (fragment, callers) <- groups])
    | (target, groups) <- rows]

readBacklinksDB :: IO Backlinks
readBacklinksDB = keyBacklinks <$> readBacklinkRows

readBacklinkRows :: IO BacklinkRows
readBacklinkRows = do
  C.cd
  exists <- doesFileExist "metadata/backlinks.hs"
  bll <- if exists then TIO.readFile "metadata/backlinks.hs" else return ""
  if bll=="" then return M.empty else
    let bllM = case parseBacklinksText bll of
                 Nothing -> readMaybeT bll :: Maybe [(T.Text,[(T.Text,[T.Text])])] -- not the layout we expected: let `Read` decide
                 parsed  -> parsed
    in case bllM of
      Nothing   -> error ("LinkBacklink.readBacklinkRows: Failed to parse backlinks.hs; read string: " ++ show bll)
      Just bldb -> return $ mergeBacklinkRows bldb

-- | Parse the text of metadata/backlinks.hs: a `show`n `[(String,[(String,[String])])]` (as pretty-printed by `writeBacklinksDB`).
-- `readMaybe` took ~15s on the 18MB database, this ~0.3s (see `ShowParser`); `Nothing` if the input is not exactly such a value.
parseBacklinksText :: T.Text -> Maybe [(T.Text,[(T.Text,[T.Text])])]
parseBacklinksText = parseAll (list (pair string (list (pair string (list string)))))

-- | The text of metadata/backlinks.hs: the same bytes as `ppShow` of the `[(String,[(String,[String])])]` rows, without the detour
-- through `show` & a re-parse (see `ShowParser`). (Callers are sorted as `String`s, as they always were.)
backlinksText :: BacklinkRows -> T.Text
backlinksText bldb = ppValue $ List [ Tuple [vText base, List [Tuple [vText target, List (map vString (sort (map T.unpack callers)))] | (target, callers) <- groups]] -- OK: sort order
                                    | (base, groups) <- M.toAscList bldb ]

-- A DB key (including a pending retirement) must be a nonempty base URL.
invalidBase :: T.Text -> Bool
invalidBase key = T.null key || pagePart key /= key

-- Report the first bad group per key, including targets with no callers.
-- The source lookup is only needed on failure, after grouping has lost filenames.
backlinkProblem :: (T.Text -> T.Text -> T.Text) -> T.Text -> [(T.Text, [T.Text])] -> Maybe T.Text
backlinkProblem source key = check
  where
    check []
      | invalidBase key = Just ("invalid base key=" <> tshow key)
      | otherwise = Nothing
    check ((target, callers):rest)
      | T.null target = bad "empty target"
      | T.null base = bad "fragment-only target"
      | invalidBase key = bad "invalid base"
      | key /= base = bad "target does not match key"
      | Just caller <- find (T.null . pagePart) callers = problem "caller has no base URL" caller
      | otherwise = check rest
      where
        base = pagePart target
        bad reason = problem reason (fromMaybe "" (listToMaybe callers))
        problem reason caller = Just (reason <> " key=" <> tshow key <> " target=" <> tshow target <>
                                      " caller=" <> tshow caller <> source target caller)

-- Legacy rows may contain conflicting keys. Only a graph derived from
-- exact edges and checked before publication can replace the database.
newtype BacklinkGraph = Graph Backlinks

graphRows :: BacklinkGraph -> Backlinks
graphRows (Graph rows) = rows

fromBacklinkEdges :: (T.Text -> T.Text -> T.Text) -> [(LinkKey,LinkKey)] -> Either T.Text BacklinkGraph
fromBacklinkEdges source edges =
  let rows = mergeBacklinkRows [(pageOf t, [(t,[c])]) | (t,c) <- edges]
  in case [e | (key,groups) <- M.toList rows, Just e <- [backlinkProblem source (pageText key) (rowTexts groups)]] of
       e:_ -> Left e
       [] -> Right (Graph rows)

rowTexts :: [(LinkKey, [LinkKey])] -> [(T.Text, [T.Text])]
rowTexts groups = [(keyText target, map keyText callers) | (target, callers) <- groups]

writeBacklinksDB :: BacklinkGraph -> IO ()
writeBacklinksDB (Graph bldb) = do
  let path = "metadata/backlinks.hs"
      contents = backlinksText $ M.fromDistinctAscList [(pageText base, rowTexts groups) | (base, groups) <- M.toAscList bldb]
  exists <- doesFileExist path
  unchanged <- if exists then (== contents) <$> TIO.readFile path else pure False
  unless unchanged $ withTempFile "metadata" ".backlinks.tmp" $ \tmp handle -> do
    TIO.hPutStr handle contents
    hClose handle
    if exists then copyPermissions path tmp else setFileMode tmp 0o644
    renameFile tmp path

data FragmentKind = Annotation | Backlink | Bibliography | Similar deriving (Eq, Show)
-- The basename is already escaped on disk, including any truncated escape.
-- Encode that exact string once more for the browser.
data Fragment = Fragment FilePath FilePath deriving (Eq, Show)

fragmentLimit :: Int
fragmentLimit = 246

-- At the limit even a currently unique filename may have had other owners.
fragmentMayBeTruncated :: Fragment -> Bool
fragmentMayBeTruncated (Fragment _ name) = length name >= fragmentLimit + extensionLength

extensionLength :: Int
extensionLength = length (".html" :: String)

fragmentFile :: Fragment -> FilePath
fragmentFile (Fragment dir name) = dir ++ name

-- | The same annotation as JSON (`AnnotationJSON`). The extension is as long as '.html', so both names are truncated alike.
fragmentJSONFile :: Fragment -> FilePath
fragmentJSONFile (Fragment dir name) = dir ++ take (length name - extensionLength) name ++ ".json"

fragmentHref :: Fragment -> Path
fragmentHref (Fragment dir name) = toPath (T.pack ('/' : dir ++ urlEncode name)) -- OK: a file name → its URL

-- | Named by the key of the record, which is how compiled links are spelled, & so what the browser requests.
fragmentFor :: FragmentKind -> LinkKey -> Fragment
fragmentFor kind = fst . destinations kind . keyPath

-- Pre-migration writers truncated the whole path, sometimes losing .html.
-- Keep the alias for reads, ownership checks and retirement.
destinations :: FragmentKind -> Path -> (Fragment, [Fragment])
destinations kind target = (current, [old | kind == Backlink || kind == Similar, old /= current])
  where
    dir = "metadata/annotation/" ++ case kind of
      Annotation -> ""
      Backlink -> "backlink/"
      Bibliography -> "link-bibliography/"
      Similar -> "similar/"
    key = if kind == Backlink && isPagePath (pathText target) then pagePart (pathText target) else pathText target
    encoded = urlEncode (T.unpack key) -- OK: a file name
    current = Fragment dir (take fragmentLimit encoded ++ ".html")
    old = Fragment dir (take (274 - length dir) (encoded ++ ".html"))

-- | Every file which may have been written for a name, to find what to delete or protect: it takes text & not a `LinkKey` because
-- an old database may have named a file by another spelling.
fragmentFiles :: FragmentKind -> T.Text -> [FilePath]
fragmentFiles kind target = let (current, old) = destinations kind (toPath target) in map fragmentFile (current:old)

getXLinkExists :: FragmentKind -> LinkKey -> IO (Maybe Fragment)
getXLinkExists kind target = do
  C.cd
  let (current, old) = destinations kind (keyPath target)
  firstExisting (current:old)
  where
    firstExisting [] = pure Nothing
    firstExisting (f:fs) = do
      exists <- doesFileExist (fragmentFile f)
      if exists then pure (Just f) else firstExisting fs

getBackLinkCheck, getLinkBibLinkCheck, getSimilarLinkCheck :: LinkKey -> IO (Maybe Fragment)
getBackLinkCheck       = getXLinkExists Backlink
getLinkBibLinkCheck    = getXLinkExists Bibliography
getSimilarLinkCheck    = getXLinkExists Similar

getBackLinkCount, getSimilarLinkCount :: LinkKey -> IO Natural
getBackLinkCount = countFragment Backlink (fromIntegral . T.count "[backlink context]")
getSimilarLinkCount = countFragment Similar countSimilarLinks

countFragment :: FragmentKind -> (T.Text -> Natural) -> LinkKey -> IO Natural
countFragment _ _ p | T.null (keyText p) = pure 0
countFragment kind count p = do
  found <- getXLinkExists kind p
  maybe (pure 0) (fmap count . TIO.readFile . fragmentFile) found

-- The recommendations in a similar-links fragment: the `<a>`s whose classes include `link-annotated`, `id-not` & `backlink-not`
-- (so not the heading or the search-engine links). By class *token*: matching the 1 exact serialization
-- `class="link-annotated id-not backlink-not"` missed every recommendation with another class, like `link-live`.
-- Only the `<a …>` tags are handed to the HTML parser, since this runs for every annotation written & parsing each whole
-- fragment is far slower than the old substring count. (This relies on the fragments being serialized by Pandoc, which escapes
-- a `<` inside an attribute; a raw one would cut that tag short.)
countSimilarLinks :: T.Text -> Natural
countSimilarLinks html = fromIntegral $ length [ () | chunk <- drop 1 (T.splitOn "<" html)
                                     , T.take 1 chunk `elem` ["a", "A"], T.all isSpace (T.take 1 (T.drop 1 chunk))
                                     , TagOpen _ attributes <- take 1 (parseTags ("<" <> chunk))
                                     , Just classes <- [lookup "class" (map (\(key, value) -> (T.toLower key, value)) attributes)]
                                     , let tokens = T.words classes, all (`elem` tokens) ["link-annotated", "id-not", "backlink-not"] ]

-- a backlinks database implicitly defines all the forward links as well. It's not efficient compared to converting it to a 'forwardlinks database', but we can support one-off searches easily:
-- WARNING: this scans the entire database, so it is for single queries only. To query many items, build an index once instead, as
-- `GenerateSimilar.Rankings` does (`callerKeys`): calling this per item is quadratic.
getForwardLinks :: Backlinks -> LinkKey -> [PageKey]
getForwardLinks bdb p
  | T.null (keyText p) = error "LinkBacklink.getForwardLinks: queried for an empty URL, that should never happen."
  | otherwise = M.keys $ M.filter (any (any matches . snd)) bdb
  where
    matches caller = p `elem` forwardCallerKeys caller

-- Citing an explicit location on an essay also counts as a citation from the
-- essay. External/file fragments can be separate annotations in the database.
forwardCallerKeys :: LinkKey -> [LinkKey]
forwardCallerKeys caller = caller : [base | let base = callerPage caller, base /= caller]

callerPage :: LinkKey -> LinkKey
callerPage caller =
  let base = pageKey (pageOf caller)
  in if base /= caller && isPagePath (keyText base) then base else caller

-- look for candidates to refactor into standalone pages, by reading the backlinks database to get internal frequency use, and ranking.
suggestAnchorsToSplitOut :: IO [(Natural,T.Text)]
suggestAnchorsToSplitOut = do bdb <- readBacklinksDB
                              let anchors = filter (\(a,_) -> isPagePath a && hasFragment a && a `notElem` C.sectionizeWhiteList) $ concatMap (rowTexts . snd) $ M.toList bdb
                              let anchorsPopular = reverse $ sort $ filter (\(b,_) -> b > C.sectionizeMinN) $ map (\(a,b) -> (fromIntegral (length b), a)) anchors
                              return anchorsPopular

----------------------

-- type Forwardlinks = M.Map T.Text [T.Text]
-- convertBacklinksToForwardlinks :: Backlinks -> Forwardlinks
-- convertBacklinksToForwardlinks = M.fromListWith (++) . convertBacklinks

-- convertBacklinks :: Backlinks -> [(T.Text,[T.Text])]
-- convertBacklinks = reverseList . M.toList
--   where reverseList :: [(a,[b])] -> [(b,[a])]
--         reverseList = concatMap (\(a,bs) -> zip bs [[a]])
