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
module LinkBacklink (backlinksText, parseBacklinksText, getBackLinkCount, getSimilarLinkCount, countSimilarLinks, Backlinks, mergeBacklinkRows, readBacklinksDB, writeBacklinksDB, getForwardLinks, forwardCallerKeys,
                    getAnnotationLink, getBackLink, getLinkBibLink, getSimilarLink,
                    getAnnotationLinkCheck, getBackLinkCheck, getLinkBibLinkCheck, getSimilarLinkCheck, suggestAnchorsToSplitOut) where

import Data.List (sort)
import qualified Data.Map.Strict as M (empty, filter, fromListWith, toAscList, unionWith, keys, map, toList, Map) -- fromListWith,
import Data.Char (isSpace)
import qualified Data.Text as T (pack, all, count, drop, isInfixOf, splitOn, take, toLower, unpack, takeWhile, words, Text)
import Text.HTML.TagSoup (parseTags, Tag(TagOpen))
import ShowParser (parseAll, list, pair, string, ppValue, vText, vString, Value(List, Tuple))
import Data.Text.IO as TIO (readFile, hPutStr)
import Control.Monad (unless)
import System.IO (hClose)
import System.Posix.Files (setFileMode)
import System.IO.Temp (withTempFile)
import qualified Data.Set as S
import Network.HTTP (urlEncode)
import Numeric.Natural (Natural)
import System.Directory (doesFileExist, renameFile, copyPermissions)

import Utils (readMaybeT)
import LinkMetadataTypes (isPagePath, Path)
import qualified Config.Misc as C (sectionizeWhiteList, sectionizeMinN, cd)

-- base URL, then fragment+links. eg. "/improvement" has links from "/note/note" etc., but those links may target anchors like "#microsoft", and those are conceptually distinct from the page as a whole - they are sub-pages. So to preserve that, we nest.
-- eg. ("/Improvements",
--                     [("/improvement#microsoft", ["/note/note", "/review/book"])
--                      , ("/improvement", ["/index"])]
--     )
type Backlinks = M.Map T.Text [(T.Text, [T.Text])]

-- Old DBs can repeat both the outer target and the exact fragment. Each
-- occurrence contributes independent edges; a repeated caller is one edge.
mergeBacklinkRows :: [(T.Text, [(T.Text, [T.Text])])] -> Backlinks
mergeBacklinkRows rows = M.map (M.toAscList . M.map S.toAscList) $
  M.fromListWith (M.unionWith S.union)
    [(target, M.fromListWith S.union [(fragment, S.fromList callers) | (fragment, callers) <- groups])
    | (target, groups) <- rows]

readBacklinksDB :: IO Backlinks
readBacklinksDB = do C.cd
                     exists <- doesFileExist "metadata/backlinks.hs"
                     bll <- if exists then TIO.readFile "metadata/backlinks.hs" else return ""
                     if bll=="" then return M.empty else
                       let bllM = case parseBacklinksText bll of
                                    Nothing -> readMaybeT bll :: Maybe [(T.Text,[(T.Text,[T.Text])])] -- not the layout we expected: let `Read` decide
                                    parsed  -> parsed
                       in case bllM of
                         Nothing   -> error ("Failed to parse backlinks.hs; read string: " ++ show bll)
                         Just bldb -> return $ mergeBacklinkRows bldb
-- | Parse the text of metadata/backlinks.hs: a `show`n `[(String,[(String,[String])])]` (as pretty-printed by `writeBacklinksDB`).
-- `readMaybe` took ~15s on the 18MB database, this ~0.3s (see `ShowParser`); `Nothing` if the input is not exactly such a value.
parseBacklinksText :: T.Text -> Maybe [(T.Text,[(T.Text,[T.Text])])]
parseBacklinksText = parseAll (list (pair string (list (pair string (list string)))))

-- | The text of metadata/backlinks.hs: the same bytes as `ppShow` of the `[(String,[(String,[String])])]` rows, without the detour
-- through `show` & a re-parse (see `ShowParser`). (Callers are sorted as `String`s, as they always were.)
backlinksText :: Backlinks -> T.Text
backlinksText bldb = ppValue $ List [ Tuple [vText base, List [Tuple [vText target, List (map vString (sort (map T.unpack callers)))] | (target, callers) <- groups]] -- OK: sort order
                                    | (base, groups) <- M.toAscList bldb ]

writeBacklinksDB :: Backlinks -> IO ()
writeBacklinksDB bldb = do
  let path = "metadata/backlinks.hs"
      contents = backlinksText bldb
  exists <- doesFileExist path
  unchanged <- if exists then (== contents) <$> TIO.readFile path else pure False
  unless unchanged $ withTempFile "metadata" ".backlinks.tmp" $ \tmp handle -> do
    TIO.hPutStr handle contents
    hClose handle
    if exists then copyPermissions path tmp else setFileMode tmp 0o644
    renameFile tmp path

-- return the raw FilePath of an x-link, and also the URL-encoded version safe to substitute into HTML:
getXLink :: String -> Path -> (FilePath, -- raw on-disk relative link like 'metatata/.../foo.html'
                                   Path)     -- URL-encoded absolute like '/metadata'.../%...foo.html': a URL, for a `href` (computed only if asked for)
getXLink linkType "" = error $ "LinkBacklink.getXLink: called on empty URL/path; this should never happen; `linkType` was: " ++ show linkType
getXLink linkType u = let p' = T.unpack $ (if isPagePath u && linkType == "backlink" then T.takeWhile (/='#') else id) u -- OK: a file name
                          -- p' = (if head p == '/' then takeWhile (/='#') else id) p
                          -- p' = p
                          linkType' = "/metadata/annotation/" ++ linkType
                          linkBase = if linkType=="" then linkType' else linkType'++"/"
                          linkRaw = linkBase ++ take 246 (urlEncode p') ++ ".html"
                          -- create the doubly-URL-escaped version which decodes to the singly-escaped on-disk version (eg. `/metadata/annotation/$LINKTYPE/%252Fdocs%252Frl%252Findex.html` is how it should be in the final HTML href, but on disk it's only `metadata/annotation/$LINKTYPE/%2Fdocs%2Frl%2Findex.html`)
                          -- NOTE: we append '.html' to remove the ambiguity over whether `/metadata/annotation/%2Ffoo.pdf` is a PDF file, or a HTML snippet about a PDF file. This ensures that the MIME type is set to HTML etc. We could probably get away without it and ignore MIME types but meh.
                          link' = linkBase ++ urlEncode (concatMap (\t -> if t `elem` ['/', ':', '=', '?', '%', '&', '#', '(', ')', '+'] then urlEncode [t] else [t]) (p'++".html"))
                      in (tail linkRaw, T.pack link') -- OK: the URL is assembled by `urlEncode` (a `String` function); converted here, once, at construction
getXLinkExists :: String -> Path -> IO (FilePath,Path)
getXLinkExists linkType "" = error $ "LinkBacklink.getXLinkExists: called on empty URL/path; this should never happen; `linkType` was: " ++ show linkType
getXLinkExists linkType p  = do C.cd
                                let x@(linkRaw,_) = getXLink linkType p
                                linkExists <- doesFileExist linkRaw
                                if not linkExists then return ("","")
                                  else return x

-- convert a URL to the local path of its annotation (which may not exist because it hasn't been written yet so no need to do IO to check disk), eg. 'https://www.biology.ualberta.ca/locke.hp/dougandbill.htm' → 'metadata/annotation/https%3A%2F%2Fwww2.biology.ualberta.ca%2Flocke.hp%2Fdougandbill.htm.html'
getAnnotationLink, getBackLink, getLinkBibLink, getSimilarLink :: Path -> (FilePath, -- on-disk
                                                                               Path)     -- URL-escaped
getAnnotationLink = getXLink ""
getBackLink       = getXLink "backlink"
getLinkBibLink    = getXLink "link-bibliography"
getSimilarLink    = getXLink "similar"

-- IO versions which check for existence on-disk: `("","")` means False/non-existence
getAnnotationLinkCheck, getBackLinkCheck, getLinkBibLinkCheck, getSimilarLinkCheck :: Path -> IO (FilePath,Path)
getAnnotationLinkCheck = getXLinkExists ""
getBackLinkCheck       = getXLinkExists "backlink"
getLinkBibLinkCheck    = getXLinkExists "link-bibliography"
getSimilarLinkCheck    = getXLinkExists "similar"

-- avoid use of backlinks/similar-links database for one-off convenience (use the database for global searches, of course) and just quickly grep the on-disk snippet:
getBackLinkCount :: Path -> IO Natural
getBackLinkCount "" = return 0
getBackLinkCount p = do (file,_) <- getBackLinkCheck p
                        if null file then return 0 else do
                          fileContents <- TIO.readFile file
                          return $ fromIntegral $ T.count "[backlink context]" fileContents -- WARNING: cannot count '.backlink-not' because not necessarily 1:1 with the bl count
getSimilarLinkCount :: Path -> IO Natural
getSimilarLinkCount "" = return 0
getSimilarLinkCount p = do (file,_) <- getSimilarLinkCheck p
                           if null file then return 0 else do
                             fileContents <- TIO.readFile file
                             return $ countSimilarLinks fileContents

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
getForwardLinks :: Backlinks -> T.Text -> [T.Text]
getForwardLinks _  "" = error "LinkBacklink.getForwardLinks: queried for an empty URL, that should never happen."
getForwardLinks bdb p = M.keys $ M.filter (any (any matches . snd)) bdb
  where
    matches caller = p `elem` forwardCallerKeys caller

-- Citing an explicit location on an essay also counts as a citation from the
-- essay. External/file fragments can be separate annotations in the database.
forwardCallerKeys :: T.Text -> [T.Text]
forwardCallerKeys caller =
  let base = T.takeWhile (/= '#') caller
  in if base /= caller && isPagePath base then [caller, base] else [caller]

-- look for candidates to refactor into standalone pages, by reading the backlinks database to get internal frequency use, and ranking.
suggestAnchorsToSplitOut :: IO [(Natural,T.Text)]
suggestAnchorsToSplitOut = do bdb <- readBacklinksDB
                              let anchors = filter (\(a,_) -> isPagePath a && "#" `T.isInfixOf` a && a `notElem` C.sectionizeWhiteList) $ concatMap snd $ M.toList bdb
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
