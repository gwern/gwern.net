{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Monad (unless)
import Data.Either (isLeft)
import qualified Data.Text as T
import System.Exit (exitFailure)

import Metadata.Edit

assert :: String -> Bool -> IO ()
assert label result = unless result $ putStrLn ("FAIL: " ++ label) >> exitFailure

right :: Show e => Either e a -> a
right = either (error . show) id

entry :: T.Text -> T.Text -> T.Text
entry url kv = T.intercalate "\n"
  ["---",url,"  A title  ","Original_Alias","1999","2001-02-03",kv,
   "tag/two tag/one","<p>First paragraph.</p>","<p>Second paragraph.</p>",""]

emptyDocs :: [Document]
emptyDocs = replicate 4 $ right $ parseDocument ""

main :: IO ()
main = do
  let raw = entry "/doc/a.png" "[(\"doi\",\"10.1/abc\"),(\"invert\",\"false\"),(\"note\",\"keep \\\"quotes\\\"\"),(\"invert\",\"false\")]"
      untouched = entry "/doc/b.jpg" "a-stable-id"
      doc = right $ parseDocument $ raw <> untouched
      docs = [head emptyDocs,head emptyDocs,doc,head emptyDocs]
      changed = right $ planEdits "2026-12-05" [Edit "/doc/a.png" "invert" (Just "true")] docs
      result = renderDocument $ changed !! 2
      expected = T.replace
        "[(\"doi\",\"10.1/abc\"),(\"invert\",\"false\"),(\"note\",\"keep \\\"quotes\\\"\"),(\"invert\",\"false\")]"
        "[(\"doi\",\"10.1/abc\"),(\"invert\",\"True\"),(\"note\",\"keep \\\"quotes\\\"\")]" (raw <> untouched)
  assert "only edited KV line changes" $ result == expected
  assert "idempotent differently cased setting" $ right (planEdits "2026-12-06" [Edit "/doc/a.png" "invert" (Just "tRuE")] changed) == changed
  assert "ordinary parse/render preserves bytes" $ renderDocument doc == raw <> untouched
  let crlf = T.replace "\n" "\r\n" raw
      crlfDocs = [head emptyDocs,head emptyDocs,right (parseDocument crlf),head emptyDocs]
      crlfChanged = right $ planEdits "2026-12-05" [Edit "/doc/a.png" "invert" (Just "true")] crlfDocs
  assert "CRLF retained" $ renderDocument (crlfChanged !! 2) == T.replace "\n" "\r\n" (T.take (T.length expected - T.length untouched) expected)
  assert "DOI preserved" $ parseKV "10.1000/foo" == Right [("doi","10.1000/foo")]
  assert "ID preserved" $ parseKV "smith-2020-title" == Right [("id","smith-2020-title")]
  assert "naked DOI + ID preserved" $ parseKV "smith-2020-title 10.1000/foo" == Right [("doi","10.1000/foo"),("id","smith-2020-title")]
  assert "ambiguous naked metadata rejected" $ isLeft $ parseKV "10.1000/foo 10.1000/bar"
  assert "deletion only removes matching keys" $ setKV "invert" Nothing [("doi","a"),("invert","true"),("note","b"),("invert","false")] == [("doi","a"),("note","b")]

  let auto = right $ parseDocument $ entry "/doc/auto.jpg" "10.1000/foo"
      half = right $ parseDocument untouched
      promoted = right $ planEdits "2026-12-05" [Edit "/doc/auto.jpg" "invert" (Just "false")]
                              [head emptyDocs,head emptyDocs,half,auto]
      promotedText = renderDocument $ promoted !! 2
  assert "automatic annotation preserved and promoted" $
    T.replace "10.1000/foo" "[(\"doi\",\"10.1000/foo\"),(\"invert\",\"False\")]" (entry "/doc/auto.jpg" "10.1000/foo") `T.isSuffixOf` promotedText
  assert "automatic original removed" $ T.null $ renderDocument $ promoted !! 3
  assert "old half file remains prefix" $ untouched `T.isPrefixOf` promotedText
  let precedence = right $ planEdits "2026-12-05" [Edit "/doc/auto.jpg" "invert" (Just "true")] [auto,auto,half,auto]
  assert "only highest precedence record edited" $ precedence !! 1 == auto && precedence !! 2 == half && precedence !! 3 == auto
  assert "higher precedence record changed" $ precedence !! 0 /= auto
  let fresh = right $ planEdits "2026-12-05" [Edit "/doc/new.png" "invert" (Just "true")] emptyDocs
  assert "new stub stored in half" $ renderDocument (fresh !! 2) == "---\n/doc/new.png\n\n\n\n2026-12-05\n[(\"invert\",\"True\")]\n\n"
  assert "delete absent URL creates nothing" $ right (planEdits "2026-12-05" [Edit "/doc/new.png" "invert" Nothing] emptyDocs) == emptyDocs
  assert "duplicate target rejected" $ isLeft $ planEdits "2026-12-05" [Edit "/doc/a.png" "invert" (Just "true")] [head emptyDocs,head emptyDocs,right (parseDocument (raw <> raw)),head emptyDocs]
  assert "conflicting input rejected" $ isLeft $ planEdits "2026-12-05" [Edit "/doc/a.png" "invert" (Just "tRuE"),Edit "/doc/a.png" "invert" (Just "FALSE")] docs
  assert "identical input harmless" $ right (planEdits "2026-12-05" (replicate 2 $ Edit "/doc/a.png" "invert" (Just "true")) docs) == changed
  assert "mixed-case duplicate input coalesces" $ right (planEdits "2026-12-05" [Edit "/doc/a.png" "invert" (Just "True"),Edit "/doc/a.png" "invert" (Just "tRuE")] docs) == changed
  mapM_ (\(input,expectedValue) -> assert ("boolean normalized: " ++ input) $
    validateEdit (Edit "/doc/a.png" "invert" (Just input)) == Right (Edit "/doc/a.png" "invert" (Just expectedValue)))
    [("True","True"),("true","True"),("tRuE","True"),("False","False"),("FALSE","False"),("fAlSe","False")]
  assert "other string values preserve case" $ validateEdit (Edit "/doc/a.png" "note" (Just "tRuE")) == Right (Edit "/doc/a.png" "note" (Just "tRuE"))
  assert "invalid boolean rejected" $ isLeft $ validateEdit $ Edit "/doc/a.png" "invert" (Just "maybe")
  assert "malformed dictionary rejected" $ isLeft $ parseKV "[(\"invert\",)]"
  assert "empty values rejected" $ isLeft $ validateEdit $ Edit "/doc/a.png" "note" (Just "")
  assert "malformed GTX rejected" $ isLeft $ parseDocument "---\n/doc/a.png\n"
  assert "batch normalizes URL, Boolean case, and CRLF" $ parseBatch "/home/gwern/wiki" "# a comment\nhttps://gwern.net/doc/a.png?x=1#zoom\tinvert\ttRuE\r\n" == Right [Edit "/doc/a.png" "invert" (Just "True")]
  assert "batch rejects missing field" $ isLeft $ parseBatch "" "/doc/a.png\ttrue\n"
  assert "external query retained" $ canonicalizeURL "" "https://example.org/a.png?width=100#zoom" == Right "https://example.org/a.png?width=100"
  assert "nonimage anchors retained" $ canonicalizeURL "" "https://example.org/paper#figure1" == Right "https://example.org/paper#figure1"
  assert "absolute local path normalized" $ canonicalizeURL "/home/gwern/wiki" "/home/gwern/wiki/doc/a.png" == Right "/doc/a.png"
  assert "relative doc path normalized" $ canonicalizeURL "" "./doc/a.png" == Right "/doc/a.png"
  putStrLn "Metadata field edit regression tests passed."
