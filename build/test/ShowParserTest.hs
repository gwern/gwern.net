{-# LANGUAGE OverloadedStrings #-}
-- | `ShowParser`: the fast parsers of metadata/backlinks.hs & metadata/archive.hs must agree with `Read` wherever they answer,
-- & must decline (`Nothing`, so that the caller falls back to `Read`) rather than guess. Quiet on success.
-- With `GWERNNET_SHOWPARSER_LIVE=1`, also compares both parsers with `readMaybe` on the live databases (run from static/;
-- slow, because `readMaybe` is: ~1 minute & ~10GB).
module ShowParserTest (main) where

import Control.Monad (forM_, unless, when)
import Data.Binary (decode, decodeOrFail, encode)
import qualified Data.ByteString.Lazy as BL (ByteString)
import Data.Int (Int64)
import Data.List (sort)
import qualified Data.Map.Strict as M (fromList, mapKeys, size, toAscList, Map)
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as T (isPrefixOf, lines, pack, replicate, unlines, unpack, Text)
import qualified Data.Text.IO as TIO (readFile)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

import Text.Show.Pretty (ppShow)

import GenerateSimilar (decodeListName)
import LinkArchive (archiveMetadataText, parseArchiveMetadataText)
import LinkArchive.Ref (knownArchiveRef)
import LinkBacklink (backlinksText, mergeBacklinkRows, parseBacklinksText)
import LinkMetadataTypes (ArchiveMetadataList)
import Metadata.LinkKey (toKey)
import Path (parsePath, pathText, toPath, Path)
import PathLiteral ()

type BacklinkRows = [(T.Text,[(T.Text,[T.Text])])]

check :: String -> Bool -> IO ()
check label ok = unless ok $ error ("ShowParserTest: " ++ label)

main :: IO ()
main = do
  -- a `Path` is stored as its text alone, & is never empty, in any cache:
  let item = ("/é \"q\"", 1) :: (T.Text, Int)
      stored = (toPath (fst item), snd item)
  check "Path: show & binary formats" (show stored == show item && encode stored == encode item && readMaybe (show item) == Just stored && decode (encode item) == stored)
  check "Path: empty" (isNothing (parsePath "") && isNothing (readMaybe "\"\"" :: Maybe Path) &&
                       either (const True) (const False) (decodeOrFail (encode ("" :: T.Text)) :: Either (BL.ByteString, Int64, String) (BL.ByteString, Int64, Path)))
  -- values → text (both `show` & the pretty-printer the writers use) → the same values, including every kind of escape:
  let backlinks = [ [], [("/a", [])], [("/a", [("/a#b", ["/c", "/d"]), ("/a", [])]), ("", [("x", [""])])]
                  , [("quote \" backslash \\ newline \n tab \t unicode λ\1234 nul \0 del \DEL", [("\\", ["\"", "\\\""])])] ] :: [BacklinkRows] -- O(n) OK: a string escape, not a list difference
      archives  = [ [], [("https://a.example/", Left 61381)], [("https://a.example/?q=\"x\"\\", Right Nothing), ("u", Right (Just "doc/www/a/b.html")), ("v", Left 0)]
                  , [("w", Right (Just "odd \"name\"\n.html"))] ] :: [ArchiveMetadataList]
  forM_ backlinks $ \v -> forM_ [show v, ppShow v, "\n  " ++ show v ++ " \n"] $ \s ->
    check ("backlinks roundtrip: " ++ s) (parseBacklinksText (T.pack s) == Just v && readMaybe s == Just v)
  forM_ archives $ \v -> forM_ [show v, ppShow v, "\n  " ++ show v ++ " \n"] $ \s ->
    check ("archive roundtrip: " ++ s) (parseArchiveMetadataText (T.pack s) == Just v && readMaybe s == Just v)
  -- must decline, never guess (the callers then let `Read` decide):
  forM_ ["", "[", "[(\"a\",[])] x", "[(\"a\",[]),]", "[(\"a\")]", "[(\"unterminated,[])]", "[(\"a\",[(\"b\",[c])])]", "(\"a\",[])"] $ \s ->
    check ("backlinks must decline: " ++ show s) (isNothing (parseBacklinksText s))
  forM_ ["", "[(\"a\",Left)]", "[(\"a\",Leftover 1)]", "[(\"a\",Right Just \"p\")]", "[(\"a\",Right (Just \"p\")]", "[(\"a\",Right (Nothing))]", "[(\"a\",Left 1) junk"] $ \s ->
    check ("archive must decline: " ++ show s) (isNothing (parseArchiveMetadataText s))
  -- a negative day is `show`n in parentheses; declining it is fine, because `Read` then handles it:
  check "negative day is left to Read" (isNothing (parseArchiveMetadataText (T.pack (show ([("a", Left (-5))] :: ArchiveMetadataList)))))

  -- the writers must produce exactly what `ppShow` did (wide & narrow rows, escapes, every constructor, a negative day):
  let wide = T.replicate 30 "wide/"
      bl = M.fromList [("/a", [("/a#b", ["/d", "/c", "é", "Z"]), ("/a", [])]), (wide, [(wide, [wide, "x \"q\" \\ \n"])]), ("", [])]
      ar = M.fromList [("https://a.example/", Left 61381), ("b", Left (-5)), ("c", Right Nothing), ("d", Right (Just "doc/www/a/b.html")), (wide, Right (Just ("doc/www/" <> wide <> "\"#page=1")))] :: M.Map T.Text (Either Integer (Maybe T.Text))
      typed = M.mapKeys toKey . fmap (fmap (fmap knownArchiveRef))
  check "backlinks writer == ppShow" (backlinksText bl == T.pack (ppShow [(T.unpack b, [(T.unpack t, sort (map T.unpack cs)) | (t, cs) <- gs]) | (b, gs) <- M.toAscList bl]))
  check "archive writer == ppShow"   (archiveMetadataText (typed ar) == T.pack (ppShow (M.toAscList ar)))
  let names1 = [(["/a", "/z"], "nick"), (["/é", toPath wide], "x \"q\" \\ \n")] :: [([Path], T.Text)]
      names2 = "ListNameV2\n" <> T.unlines (map (T.pack . show) names1)
  check "list names: old format" (decodeListName (T.pack (ppShow names1)) == M.fromList names1)
  check "list names: a key left unsorted by a rename is still found" (decodeListName "ListNameV2\n([\"/b\",\"/a\"],\"x\")\n" == M.fromList [(["/a","/b"],"x")])
  check "list names: rows, of which the first for a key wins & a torn last one is skipped"
    (decodeListName (names2 <> "([\"/a\",\"/z\"],\"late\")\n([\"/b\"],\"to") == M.fromList names1)
  check "backlinks writer round-trips" (parseBacklinksText (backlinksText bl) == Just [(b, [(t, sort cs) | (t, cs) <- gs]) | (b, gs) <- M.toAscList bl])

  live <- lookupEnv "GWERNNET_SHOWPARSER_LIVE"
  when (live == Just "1") $ do
    b <- TIO.readFile "../metadata/backlinks.hs"
    check "live backlinks.hs: fast parser == Read" (let fast = parseBacklinksText b in isJust fast && fast == readMaybe (T.unpack b))
    a <- TIO.readFile "../metadata/archive.hs"
    check "live archive.hs: fast parser == Read"   (let fast = parseArchiveMetadataText a in isJust fast && fast == readMaybe (T.unpack a))
    l <- TIO.readFile "../metadata/listname.hs"
    let names = decodeListName l -- (throws on an invalid row)
    check "live listname.hs: every row is read" (not ("ListNameV2\n" `T.isPrefixOf` l) || M.size names == length (T.lines l) - 1)
    -- (against the rows the old `writeBacklinksDB` built from the database; the file itself may predate the merge of repeated targets)
    let oldRows db = [(T.unpack base, [(T.unpack t, sort (map T.unpack cs)) | (t, cs) <- gs]) | (base, gs) <- M.toAscList db]
    check "live backlinks.hs: writer == ppShow" (fmap (backlinksText . mergeBacklinkRows) (parseBacklinksText b) == fmap (T.pack . ppShow . oldRows . mergeBacklinkRows) (parseBacklinksText b))
    check "live archive.hs: writer == ppShow"   (fmap (archiveMetadataText . typed . M.mapKeys pathText . M.fromList) (parseArchiveMetadataText a) == fmap (T.pack . ppShow . M.toAscList . M.fromList) (parseArchiveMetadataText a))
    putStrLn ("live databases agree: " ++ show (fmap length (parseBacklinksText b), fmap length (parseArchiveMetadataText a), M.size names))
