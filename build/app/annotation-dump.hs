#!/usr/bin/env runghc
-- Print out single-line-formatted annotations for easier grepping.
-- If arguments or stdin are provided, they are read as URLs/paths to query for; their annotation (if non-empty) is provided, as well as any other annotation which contains them as a substring.
{-# LANGUAGE OverloadedStrings #-}
-- If an argument has an empty annotation, it is printed out as well, as a separate line. (This enables use-cases like parsing all the links out of a file using link-extracter.hs and passing it into annotation-dump.hs to see which ones do not so much as have a tag, so a tag can be added.)

import Data.Containers.ListUtils (nubOrd)
import Data.Map as M (lookup, union, toList, fromList)
import qualified Data.Text as T
import Data.Text.IO as TIO (getContents, putStrLn)

import qualified Config.Misc as C (root)
import LinkID (authorsToCite, generateURL)
import LinkMetadata (sortItemPathDate)
import GTX (metadataChunkSize, parChunksDeep, readGTXFast)
import LinkMetadataTypes (Metadata, MetadataItem, MetadataList, Path)
import Utils (anyInfixT, tshow)
import Metadata.Author (authorsTruncateString)
import Tags (validateTagsSyntax)

main :: IO ()
main = do -- We read the databases as-is (`readGTXFast`), like the site compilation does (`LinkMetadata.readLinkMetadata`),
          -- so a query shows exactly what the site will use. `readGTXSlow` would re-run the cleanup pass (author & title
          -- rewrites, tag expansion, date guessing) on every entry; but its results are written back to the databases by
          -- the metadata checks, so on checked databases it changes nothing, while being most of the runtime & able to
          -- run `date-guesser.py` (an LLM call) on a malformed date. Only an entry hand-edited since the last check can
          -- look different: it is printed as written.
          me   <- readGTXFast (C.root ++ "metadata/me.gtx")
          full <- readGTXFast (C.root ++ "metadata/full.gtx") -- hand-written
          half <- readGTXFast (C.root ++ "metadata/half.gtx") -- tagged but not handwritten/cleaned-up
          auto <- readGTXFast (C.root ++ "metadata/auto.gtx") -- auto-generated cached definitions; can be deleted if gone stale
          let incompleteDB = M.union (M.fromList me) $ M.union (M.fromList full) $ M.union (M.fromList half) (M.fromList auto)
          let finalDB = M.union (M.fromList $ blacklist "m" me) $ M.union (M.fromList $ blacklist "f" full) $ M.union (M.fromList $ blacklist "h" half) (M.fromList $ blacklist "a" auto)
          let final = sortItemPathDate $ M.toList finalDB
          -- formatting a line costs ~0.3ms (citation & ID generation), ×40k lines; the lines are independent, so format them in parallel chunks:
          let finalSingleLine = parChunksDeep metadataChunkSize $ map (toSingleLine incompleteDB) final

          stdin <- fmap (nubOrd . T.lines) TIO.getContents
          if null stdin then TIO.putStrLn (T.unlines finalSingleLine)
            else do let lookups = map (\p -> case M.lookup p incompleteDB of
                                              Nothing -> toSingleLine incompleteDB (p, (("","","","",[],[],""),""))
                                              Just a  -> toSingleLine incompleteDB (p,(a,"a"))
                                      ) stdin
                    let hits = filter (`anyInfixT` stdin) finalSingleLine
                    TIO.putStrLn $ T.unlines $ hits ++ lookups

blacklist :: T.Text -> MetadataList -> [(Path,(MetadataItem,T.Text))]
blacklist sourceLabel = map (\(a,b) -> (a,(b,sourceLabel))) . filter (\(f,(title,_,_,_,_,_,_)) -> not (title=="" ||
                                                                                                  "en.wikipedia.org" `T.isInfixOf` f ||
                                                                                                  ("/doc/"`T.isPrefixOf`f && "/index" `T.isSuffixOf` f)))

toSingleLine :: Metadata -> (Path,(MetadataItem,T.Text)) -> T.Text
toSingleLine _ ("",_) = ""
toSingleLine _ (f,(("",_,_,_,_,[],_),_)) = f <> " []" -- we insert '[]' to parallel links with barebones auto-metadata but lacking even a tag; this lets us grep output for all untagged links (as opposed to only being able to grep for the smaller & much more arbitrary subset, 'untagged but has an auto-title')
toSingleLine md x@(f,(mi@(b,c,d,_,_,tags,abst),label)) = T.intercalate "; "
  ([ label,
     authorsToCite f c d,
     T.take 4 d,
     c,
     urlPrefix <> "\x1b[32m" <> T.drop (T.length urlPrefix) f <> " \x1b[0m",
     tshow tags',
     "\x1b[35m\""<>b<>"\"\x1b[0m",
     " (" <> authors <> ")",
     d,
     squeezeSpaces abst] ++
    (let url = generateURL md f mi in if T.null url then [] else ["\x1b[32m "<>url<>"\x1b[0m"])
  )
  where authorsShort = authorsTruncateString c
        authors = if authorsShort == c then authorsShort else authorsShort <> "…"
        tags' = if validateTagsSyntax tags then tags else error $ "annotation-dump: syntactically-invalid tags in item: " ++ show x
        urlPrefix | T.head f == '/' = "/"
                  | "https://" `T.isPrefixOf` f = "https"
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
