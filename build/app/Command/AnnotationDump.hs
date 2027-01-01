-- Print out single-line-formatted annotations for easier grepping.
-- If URL lines on stdin are provided, they are read as URLs/paths to query for; their annotation (if non-empty) is provided, as well as any other annotation which contains them as a substring.
{-# LANGUAGE OverloadedStrings #-}
-- If an argument has an empty annotation, it is printed out as well, as a separate line. (This enables use-cases like parsing all the links out of a file using link-extracter.hs and passing it into annotation-dump.hs to see which ones do not so much as have a tag, so a tag can be added.)

module Command.AnnotationDump (main) where

import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as M (empty, fromList, lookup, map, toList, union)
import qualified Data.Text as T (concat, drop, dropWhile, head, intercalate, isInfixOf, isPrefixOf, isSuffixOf, length, lines, map, null, splitOn, take,
                                 unlines, Text)
import Data.Text.IO as TIO (getContents, putStrLn)

import GTX (metadataChunkSize, parChunksDeep, readSnapshot, snapshotRows)
import LinkID (authorsToCite, generateURL)
import LinkMetadata (sortItemPathDate)
import LinkMetadataTypes (Metadata, MetadataItem)
import Metadata.Author (authorsTruncateString)
import Metadata.LinkKey (toKey)
import Metadata.Stores (enumerate, Owner(..))
import Path (keyPath, pathKey, pathText, toPath, Path)
import Tags (validateTagsSyntax)
import Utils (anyInfixT, tshow)

import qualified Config.Misc as C (root)

ownerLabel :: Owner -> T.Text
ownerLabel Me = "m"
ownerLabel Full = "f"
ownerLabel Half = "h"
ownerLabel Auto = "a"

main :: IO ()
main = do
  -- One lock and one author database for the four stores. Like the site,
  -- choose the last row per store and the highest-priority store before
  -- filtering the search view. An exact lookup sees even a hidden winner.
  stores <- snapshotRows <$> readSnapshot (C.root ++ "metadata")
  let owned (owner,rows) = M.fromList [(pathKey p,(item,owner)) | (p,item) <- rows]
      winners = foldr (M.union . owned) M.empty (enumerate stores)
      db = M.map fst winners
      visible (f, ((title,_,_,_,_,_,_),_)) =
        not (T.null title || "en.wikipedia.org" `T.isInfixOf` pathText f ||
             ("/doc/" `T.isPrefixOf` pathText f && "/index" `T.isSuffixOf` pathText f))
      ordered = sortItemPathDate $ filter visible $ map (first keyPath) $ M.toList winners
      lines' = parChunksDeep metadataChunkSize $ map (toSingleLine db) ordered
      exact "" = ""
      exact p = maybe (p <> " []") (\row -> toSingleLine db (toPath p,row)) (M.lookup (toKey p) winners)
  stdin <- nubOrd . T.lines <$> TIO.getContents
  TIO.putStrLn $ T.unlines $ if null stdin then lines'
    else filter (`anyInfixT` stdin) lines' ++ map exact stdin

toSingleLine :: Metadata -> (Path,(MetadataItem,Owner)) -> T.Text
toSingleLine _ (f,(("",_,_,_,_,[],_),_)) = pathText f <> " []" -- we insert '[]' to parallel links with barebones auto-metadata but lacking even a tag; this lets us grep output for all untagged links (as opposed to only being able to grep for the smaller & much more arbitrary subset, 'untagged but has an auto-title')
toSingleLine md x@(f,(mi@(b,c,d,_,_,tags,abst),label)) = T.intercalate "; "
  ([ ownerLabel label,
     authorsToCite f c d,
     T.take 4 d,
     c,
     urlPrefix <> "\x1b[32m" <> T.drop (T.length urlPrefix) (pathText f) <> " \x1b[0m",
     tshow tags',
     "\x1b[35m\""<>b<>"\"\x1b[0m",
     " (" <> authors <> ")",
     d,
     squeezeSpaces abst] ++
    (let url = generateURL md f mi in if T.null url then [] else ["\x1b[32m "<>url<>"\x1b[0m"])
  )
  where authorsShort = authorsTruncateString c
        authors = if authorsShort == c then authorsShort else authorsShort <> "…"
        tags' = if validateTagsSyntax tags then tags else error $ "Command.AnnotationDump.toSingleLine: syntactically-invalid tags in item: " ++ show x
        urlPrefix | T.head (pathText f) == '/' = "/"
                  | "https://" `T.isPrefixOf` pathText f = "https"
                  | otherwise = "http"

-- Put an abstract on 1 line: newlines become spaces, and every run of spaces becomes 1 space.
-- Equivalent to `sed " +" " " . T.replace "\n" " "`, but that regexp was run over all ~50MB of abstracts & was most of the
-- runtime of formatting; plain `Text` search for the (rare) double-spaces is >10× faster.
squeezeSpaces :: T.Text -> T.Text
squeezeSpaces t = case T.splitOn "  " (T.map (\c -> if c == '\n' then ' ' else c) t) of
                    []     -> ""
                    [p]    -> p -- no run of spaces anywhere: the common case
                    (p:ps) -> T.concat (p : go ps)
  where -- each piece followed a double-space, and may begin with the rest of that run of spaces (or be nothing but it):
        go :: [T.Text] -> [T.Text]
        go []     = []
        go [q]    = [" ", T.dropWhile (==' ') q] -- the last piece is kept even if empty: a run at the very end still becomes 1 space
        go (q:qs) = let q' = T.dropWhile (==' ') q in if T.null q' then go qs else " " : q' : go qs
