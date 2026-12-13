{-# LANGUAGE OverloadedStrings #-}
-- | `ShowParser`: the fast parsers of metadata/backlinks.hs & metadata/archive.hs must agree with `Read` wherever they answer,
-- & must decline (`Nothing`, so that the caller falls back to `Read`) rather than guess. Quiet on success.
-- With `GWERNNET_SHOWPARSER_LIVE=1`, also compares both parsers with `readMaybe` on the live databases (run from static/;
-- slow, because `readMaybe` is: ~1 minute & ~10GB).
module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import Text.Show.Pretty (ppShow)

import LinkArchive (parseArchiveMetadataText)
import LinkBacklink (parseBacklinksText)
import LinkMetadataTypes (ArchiveMetadataList)
import ShowParser (parseAll, list, pair, string)

type BacklinkRows = [(T.Text,[(T.Text,[T.Text])])]

check :: String -> Bool -> IO ()
check label ok = unless ok $ error ("ShowParserTest: " ++ label)

main :: IO ()
main = do
  -- values → text (both `show` & the pretty-printer the writers use) → the same values, including every kind of escape:
  let backlinks = [ [], [("/a", [])], [("/a", [("/a#b", ["/c", "/d"]), ("/a", [])]), ("", [("x", [""])])]
                  , [("quote \" backslash \\ newline \n tab \t unicode λ\1234 nul \0 del \DEL", [("\\", ["\"", "\\\""])])] ] :: [BacklinkRows]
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

  live <- lookupEnv "GWERNNET_SHOWPARSER_LIVE"
  when (live == Just "1") $ do
    b <- TIO.readFile "../metadata/backlinks.hs"
    check "live backlinks.hs: fast parser == Read" (let fast = parseBacklinksText b in isJust fast && fast == readMaybe (T.unpack b))
    a <- TIO.readFile "../metadata/archive.hs"
    check "live archive.hs: fast parser == Read"   (let fast = parseArchiveMetadataText a in isJust fast && fast == readMaybe (T.unpack a))
    l <- TIO.readFile "../metadata/listname.hs" -- (as `GenerateSimilar.readListName` parses it)
    let names = parseAll (list (pair (list string) string)) l
    check "live listname.hs: fast parser == Read"  (isJust names && names == readMaybe (T.unpack l))
    putStrLn ("live databases agree: " ++ show (fmap length (parseBacklinksText b), fmap length (parseArchiveMetadataText a), fmap length names))
