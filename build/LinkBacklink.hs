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
module LinkBacklink (parseBacklinksText, getBackLinkCount, getSimilarLinkCount, Backlinks, mergeBacklinkRows, readBacklinksDB, writeBacklinksDB, getForwardLinks, forwardCallerKeys,
                    getAnnotationLink, getBackLink, getLinkBibLink, getSimilarLink,
                    getAnnotationLinkCheck, getBackLinkCheck, getLinkBibLinkCheck, getSimilarLinkCheck, suggestAnchorsToSplitOut) where

import Data.List (sort)
import qualified Data.Map.Strict as M (empty, filter, fromListWith, toAscList, unionWith, keys, map, toList, Map) -- fromListWith,
import qualified Data.Text as T (count, isInfixOf, pack, unpack, takeWhile, Text, null, stripStart, uncons, break, take, drop)
import Data.Text.IO as TIO (readFile, hPutStr)
import Control.Monad (unless)
import System.IO (hClose)
import System.Posix.Files (setFileMode)
import System.IO.Temp (withTempFile)
import qualified Data.Set as S
import Text.Read (readMaybe)
import Network.HTTP (urlEncode)
import Text.Show.Pretty (ppShow)
import System.Directory (doesFileExist, renameFile, copyPermissions)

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
                                    Nothing -> readMaybe (T.unpack bll) :: Maybe [(T.Text,[(T.Text,[T.Text])])] -- not the layout we expected: let `Read` decide
                                    parsed  -> parsed
                       in case bllM of
                         Nothing   -> error ("Failed to parse backlinks.hs; read string: " ++ show bll)
                         Just bldb -> return $ mergeBacklinkRows bldb
-- | Parse the text of metadata/backlinks.hs: a `show`n `[(String,[(String,[String])])]` (as pretty-printed by `writeBacklinksDB`).
-- Does what `read` does, but on `Text` & without `Read`'s generality: `readMaybe` took ~16s on the 18MB database, this ~0.3s;
-- and every tool which uses backlinks reads it. A string literal with no backslash is sliced out of the input; one with escapes
-- is handed to `read`, so all of Haskell's escapes are still understood. `Nothing` if the input is not exactly such a value.
parseBacklinksText :: T.Text -> Maybe [(T.Text,[(T.Text,[T.Text])])]
parseBacklinksText input = case list (pair string (list (pair string (list string)))) input of
                             Just (rows, rest) | T.null (T.stripStart rest) -> Just rows
                             _                                              -> Nothing
  where
    symbol :: Char -> T.Text -> Maybe T.Text
    symbol c t = case T.uncons (T.stripStart t) of
                   Just (c', rest) | c == c' -> Just rest
                   _                         -> Nothing
    string :: T.Text -> Maybe (T.Text, T.Text)
    string t = do afterQuote <- symbol '"' t
                  let (plain, rest) = T.break (\c -> c == '"' || c == '\\') afterQuote
                  case T.uncons rest of
                    Just ('"', rest') -> Just (plain, rest')
                    Just _            -> do n <- literalLength 0 afterQuote -- has an escape: find the closing quote, & let `read` decode the literal
                                            s <- readMaybe ('"' : T.unpack (T.take n afterQuote) ++ "\"") :: Maybe String -- OK: `read` is a `String` API
                                            Just (T.pack s, T.drop (n+1) afterQuote) -- OK: (as above)
                    Nothing           -> Nothing
    -- length of a string literal's body, up to its closing quote (a backslash always escapes the character after it):
    literalLength :: Int -> T.Text -> Maybe Int
    literalLength n t = case T.uncons t of
                          Nothing        -> Nothing
                          Just ('"', _)  -> Just n
                          Just ('\\', t') -> literalLength (n+2) (T.drop 1 t')
                          Just (_, t')   -> literalLength (n+1) t'
    pair :: (T.Text -> Maybe (a, T.Text)) -> (T.Text -> Maybe (b, T.Text)) -> T.Text -> Maybe ((a,b), T.Text)
    pair pa pb t = do (a, t2) <- pa =<< symbol '(' t
                      (b, t3) <- pb =<< symbol ',' t2
                      t4      <- symbol ')' t3
                      Just ((a,b), t4)
    list :: (T.Text -> Maybe (a, T.Text)) -> T.Text -> Maybe ([a], T.Text)
    list p t = do t1 <- symbol '[' t
                  case symbol ']' t1 of
                    Just rest -> Just ([], rest)
                    Nothing   -> items [] t1
      where items acc u = do (x, u') <- p u
                             case symbol ',' u' of
                               Just u'' -> items (x:acc) u''
                               Nothing  -> do rest <- symbol ']' u'
                                              Just (reverse (x:acc), rest)

writeBacklinksDB :: Backlinks -> IO ()
writeBacklinksDB bldb = do
  let path = "metadata/backlinks.hs"
      rows = [(T.unpack base, [(T.unpack target, sort $ map T.unpack callers) | (target, callers) <- groups])
             | (base, groups) <- M.toAscList bldb]
      contents = T.pack $ ppShow rows
  exists <- doesFileExist path
  unchanged <- if exists then (== contents) <$> TIO.readFile path else pure False
  unless unchanged $ withTempFile "metadata" ".backlinks.tmp" $ \tmp handle -> do
    TIO.hPutStr handle contents
    hClose handle
    if exists then copyPermissions path tmp else setFileMode tmp 0o644
    renameFile tmp path

-- return the raw FilePath of an x-link, and also the URL-encoded version safe to substitute into HTML:
getXLink :: String -> Path -> (FilePath, -- raw on-disk relative link like 'metatata/.../foo.html'
                                   FilePath) -- URL-encoded absolute like '/metadata'.../%...foo.html'
getXLink linkType "" = error $ "LinkBacklink.getXLink: called on empty URL/path; this should never happen; `linkType` was: " ++ show linkType
getXLink linkType u = let p' = T.unpack $ (if isPagePath u && linkType == "backlink" then T.takeWhile (/='#') else id) u
                          -- p' = (if head p == '/' then takeWhile (/='#') else id) p
                          -- p' = p
                          linkType' = "/metadata/annotation/" ++ linkType
                          linkBase = if linkType=="" then linkType' else linkType'++"/"
                          linkRaw = linkBase ++ take 246 (urlEncode p') ++ ".html"
                          -- create the doubly-URL-escaped version which decodes to the singly-escaped on-disk version (eg. `/metadata/annotation/$LINKTYPE/%252Fdocs%252Frl%252Findex.html` is how it should be in the final HTML href, but on disk it's only `metadata/annotation/$LINKTYPE/%2Fdocs%2Frl%2Findex.html`)
                          -- NOTE: we append '.html' to remove the ambiguity over whether `/metadata/annotation/%2Ffoo.pdf` is a PDF file, or a HTML snippet about a PDF file. This ensures that the MIME type is set to HTML etc. We could probably get away without it and ignore MIME types but meh.
                          link' = linkBase ++ urlEncode (concatMap (\t -> if t `elem` ['/', ':', '=', '?', '%', '&', '#', '(', ')', '+'] then urlEncode [t] else [t]) (p'++".html"))
                      in (tail linkRaw,link')
getXLinkExists :: String -> Path -> IO (FilePath,FilePath)
getXLinkExists linkType "" = error $ "LinkBacklink.getXLinkExists: called on empty URL/path; this should never happen; `linkType` was: " ++ show linkType
getXLinkExists linkType p  = do C.cd
                                let x@(linkRaw,_) = getXLink linkType p
                                linkExists <- doesFileExist linkRaw
                                if not linkExists then return ("","")
                                  else return x

-- convert a URL to the local path of its annotation (which may not exist because it hasn't been written yet so no need to do IO to check disk), eg. 'https://www.biology.ualberta.ca/locke.hp/dougandbill.htm' → 'metadata/annotation/https%3A%2F%2Fwww2.biology.ualberta.ca%2Flocke.hp%2Fdougandbill.htm.html'
getAnnotationLink, getBackLink, getLinkBibLink, getSimilarLink :: Path -> (FilePath, -- on-disk
                                                                               FilePath) -- URL-escaped
getAnnotationLink = getXLink ""
getBackLink       = getXLink "backlink"
getLinkBibLink    = getXLink "link-bibliography"
getSimilarLink    = getXLink "similar"

-- IO versions which check for existence on-disk: `("","")` means False/non-existence
getAnnotationLinkCheck, getBackLinkCheck, getLinkBibLinkCheck, getSimilarLinkCheck :: Path -> IO (FilePath,FilePath)
getAnnotationLinkCheck = getXLinkExists ""
getBackLinkCheck       = getXLinkExists "backlink"
getLinkBibLinkCheck    = getXLinkExists "link-bibliography"
getSimilarLinkCheck    = getXLinkExists "similar"

-- avoid use of backlinks/similar-links database for one-off convenience (use the database for global searches, of course) and just quickly grep the on-disk snippet:
getBackLinkCount :: Path -> IO Int
getBackLinkCount "" = return 0
getBackLinkCount p = do (file,_) <- getBackLinkCheck p
                        if null file then return 0 else do
                          fileContents <- TIO.readFile file
                          return $ T.count "[backlink context]" fileContents -- WARNING: cannot count '.backlink-not' because not necessarily 1:1 with the bl count
getSimilarLinkCount :: Path -> IO Int
getSimilarLinkCount "" = return 0
getSimilarLinkCount p = do (file,_) <- getSimilarLinkCheck p
                           if null file then return 0 else do
                             fileContents <- TIO.readFile file
                             return $ T.count "class=\"link-annotated id-not backlink-not\"" fileContents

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
suggestAnchorsToSplitOut :: IO [(Int,T.Text)]
suggestAnchorsToSplitOut = do bdb <- readBacklinksDB
                              let anchors = filter (\(a,_) -> isPagePath a && "#" `T.isInfixOf` a && a `notElem` C.sectionizeWhiteList) $ concatMap snd $ M.toList bdb
                              let anchorsPopular = reverse $ sort $ filter (\(b,_) -> b > C.sectionizeMinN) $ map (\(a,b) -> (length b, a)) anchors
                              return anchorsPopular

----------------------

-- type Forwardlinks = M.Map T.Text [T.Text]
-- convertBacklinksToForwardlinks :: Backlinks -> Forwardlinks
-- convertBacklinksToForwardlinks = M.fromListWith (++) . convertBacklinks

-- convertBacklinks :: Backlinks -> [(T.Text,[T.Text])]
-- convertBacklinks = reverseList . M.toList
--   where reverseList :: [(a,[b])] -> [(b,[a])]
--         reverseList = concatMap (\(a,bs) -> zip bs [[a]])
