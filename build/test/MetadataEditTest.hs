{-# LANGUAGE OverloadedStrings #-}
module MetadataEditTest (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import qualified Data.Text as T (intercalate, isPrefixOf, isSuffixOf, length, null, replace, take, unpack, Text)
import System.Exit (exitFailure)

import Metadata.Edit (asEdit, canonicalizeURL, localInvertFiles, parseBatch, parseDocument, parseGTXEdits, parseKV, planChecked, planEdits, renderDocument, setKV, validateEdit,
                      Document, Edit(Edit))
import Metadata.Stores (at, owners, Owner(Half), Stores(Stores))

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
  assert "higher precedence record changed" $ head precedence /= auto
  let fresh = right $ planEdits "2026-12-05" [Edit "/doc/new.png" "invert" (Just "true")] emptyDocs
  assert "new stub stored in half" $ renderDocument (fresh !! 2) == "---\n/doc/new.png\n\n\n\n2026-12-05\n[(\"invert\",\"True\")]\n\n"
  assert "delete absent URL creates nothing" $ right (planEdits "2026-12-05" [Edit "/doc/new.png" "invert" Nothing] emptyDocs) == emptyDocs
  assert "duplicate target rejected" $ isLeft $ planEdits "2026-12-05" [Edit "/doc/a.png" "invert" (Just "true")] [head emptyDocs,head emptyDocs,right (parseDocument (raw <> raw)),head emptyDocs]
  assert "conflicting input rejected" $ isLeft $ planEdits "2026-12-05" [Edit "/doc/a.png" "invert" (Just "tRuE"),Edit "/doc/a.png" "invert" (Just "FALSE")] docs
  assert "identical input harmless" $ right (planEdits "2026-12-05" (replicate 2 $ Edit "/doc/a.png" "invert" (Just "true")) docs) == changed
  assert "mixed-case duplicate input coalesces" $ right (planEdits "2026-12-05" [Edit "/doc/a.png" "invert" (Just "True"),Edit "/doc/a.png" "invert" (Just "tRuE")] docs) == changed
  mapM_ (\(input,expectedValue) -> assert ("boolean normalized: " ++ T.unpack input) $
    fmap asEdit (validateEdit (Edit "/doc/a.png" "invert" (Just input))) == Right (Edit "/doc/a.png" "invert" (Just expectedValue)))
    [("True","True"),("true","True"),("tRuE","True"),("False","False"),("FALSE","False"),("fAlSe","False")]
  assert "other string values preserve case" $ fmap asEdit (validateEdit (Edit "/doc/a.png" "note" (Just "tRuE"))) == Right (Edit "/doc/a.png" "note" (Just "tRuE"))
  assert "invalid boolean rejected" $ isLeft $ validateEdit $ Edit "/doc/a.png" "invert" (Just "maybe")
  assert "malformed dictionary rejected" $ isLeft $ parseKV "[(\"invert\",)]"
  assert "empty values rejected" $ isLeft $ validateEdit $ Edit "/doc/a.png" "note" (Just "")
  assert "markup in a new key rejected" $ isLeft $ planEdits "2026-12-05" [Edit "/doc/a<b" "note" (Just "x")] emptyDocs
  assert "encoded markup in a new key rejected" $ isLeft $ planEdits "2026-12-05" [Edit "/%3Cem%3Ep%3C/em%3E" "note" (Just "x")] emptyDocs
  assert "batch rejects markup in a key" $ isLeft $ parseBatch "" "/doc/a<b\tnote\tx\n"
  assert "encoded comparison operators remain valid keys" $ fmap (renderDocument . (!! 2)) (planEdits "2026-12-05" [Edit "/?q=%3C%3D%3E" "note" (Just "x")] emptyDocs) == Right "---\n/?q=%3C%3D%3E\n\n\n\n2026-12-05\n[(\"note\",\"x\")]\n\n"
  assert "malformed GTX rejected" $ isLeft $ parseDocument "---\n/doc/a.png\n"
  assert "batch normalizes URL, Boolean case, and CRLF" $ fmap (map asEdit) (parseBatch "/home/gwern/wiki" "# a comment\nhttps://gwern.net/doc/a.png?x=1#zoom\tinvert\ttRuE\r\n") == Right [Edit "/doc/a.png" "invert" (Just "True")]
  assert "batch rejects missing field" $ isLeft $ parseBatch "" "/doc/a.png\ttrue\n"
  assert "double-pasted local URL before prefix removal" $ canonicalizeURL "" "https://gwern.net/onehttps://gwern.net/one" == Right "/one"
  assert "double-pasted external image before query handling" $ canonicalizeURL "" "https://x.org/p.png?w=1https://x.org/p.png?w=1" == Right "https://x.org/p.png?w=1"
  assert "external query retained" $ canonicalizeURL "" "https://example.org/a.png?width=100#zoom" == Right "https://example.org/a.png?width=100"
  assert "scheme-relative external URL rejected" $ isLeft $ canonicalizeURL "" "//example.org/a.png?width=100#zoom"
  assert "scheme-relative external page rejected" $ isLeft $ canonicalizeURL "" "//example.org/post"
  assert "absolute site URL keyed by its site path" $ canonicalizeURL "" "https://gwern.net/gpt-3#prompts" == Right "/gpt-3#prompts"
  assert "scheme-relative local image remains local" $ canonicalizeURL "" "//gwern.net/doc/a.png?width=100#zoom" == Right "/doc/a.png"
  assert "nonimage anchors retained" $ canonicalizeURL "" "https://example.org/paper#figure1" == Right "https://example.org/paper#figure1"
  assert "absolute local path normalized" $ canonicalizeURL "/home/gwern/wiki" "/home/gwern/wiki/doc/a.png" == Right "/doc/a.png"
  assert "relative doc path normalized" $ canonicalizeURL "" "./doc/a.png" == Right "/doc/a.png"
  assert "scheme-relative site path normalized" $ canonicalizeURL "" "//gwern.net/doc/A.PNG" == Right "/doc/A.PNG"
  assert "local inversion path retains case" $ localInvertFiles "/site" (Edit "/doc/A.PNG" "invert" (Just "True")) == Right ["/site/doc/A.PNG"]
  assert "local inversion path decodes UTF-8 and preserves plus" $
    localInvertFiles "/site" (Edit "/doc/a+%20%C3%A9%20%23.png" "invert" (Just "True")) == Right ["/site/doc/a+%20%C3%A9%20%23.png", "/site/doc/a+ é #.png"]
  assert "local inversion path removes URL query and anchor before decoding" $
    localInvertFiles "/site" (Edit "/doc/a.png?width=30#zoom" "invert" (Just "True")) == Right ["/site/doc/a.png?width=30#zoom", "/site/doc/a.png"]
  assert "external inversion URL has no local path" $ localInvertFiles "/site" (Edit "https://example.org/A.PNG" "invert" (Just "True")) == Right []
  assert "scheme-relative external image has no local path" $ localInvertFiles "/site" (Edit "//example.org/A.PNG" "invert" (Just "True")) == Right []
  assert "inversion deletion needs no local file" $ localInvertFiles "/site" (Edit "/doc/missing.png" "invert" Nothing) == Right []
  assert "other keys need no local file" $ localInvertFiles "/site" (Edit "/doc/missing.png" "note" (Just "keep")) == Right []
  assert "literal percent filename remains a candidate" $
    localInvertFiles "/site" (Edit "/doc/100%.png" "invert" (Just "True")) == Right ["/site/doc/100%.png"]
  assert "decoded traversal never leaves root" $
    localInvertFiles "/site" (Edit "/doc/%2e%2e/other.png" "invert" (Just "True")) == Right ["/site/doc/%2e%2e/other.png"]
  -- the abstract, which is a field of its own rather than a key of the miscellaneous field
  let abstractEdit url = Edit url "abstract"
      replaced = right $ planEdits "2026-12-05" [abstractEdit "/doc/a.png" (Just "<p>New.</p>\n<p>Second.</p>\n")] docs
  assert "only the abstract changes" $ renderDocument (replaced !! 2) ==
    T.replace "<p>First paragraph.</p>\n<p>Second paragraph.</p>\n---" "<p>New.</p>\n<p>Second.</p>\n---"
      (T.replace "</p>\n\n---" "</p>\n---" (raw <> untouched))
  assert "abstract edit is idempotent" $ right (planEdits "2026-12-06" [abstractEdit "/doc/a.png" (Just "<p>New.</p>\n<p>Second.</p>")] replaced) == replaced
  assert "abstract stays CRLF" $ "\r\n<p>New.</p>\r\n<p>B.</p>\r\n" `T.isSuffixOf`
    renderDocument (right (planEdits "2026-12-05" [abstractEdit "/doc/a.png" (Just "<p>New.</p>\n<p>B.</p>")] crlfDocs) !! 2)
  assert "abstract deleted" $ "\ntag/two tag/one\n" `T.isSuffixOf`
    renderDocument (right (planEdits "2026-12-05" [abstractEdit "/doc/b.jpg" Nothing] docs) !! 2)
  let bare url = T.intercalate "\n" ["---",url,"T","A","1999","2001-02-03","",""] -- no tag & no abstract
      autos = right $ parseDocument $ bare "/doc/one.pdf" <> "\n" <> bare "/doc/two.pdf" <> "\n"
      filled = right $ planEdits "2026-12-05" [abstractEdit "/doc/one.pdf" (Just "<p>X.</p>")] [head emptyDocs,head emptyDocs,half,autos]
  assert "filled automatic entry is promoted, & ends with a newline" $ (bare "/doc/one.pdf" <> "\n<p>X.</p>\n") `T.isSuffixOf` renderDocument (filled !! 2)
  assert "the other automatic entry is kept" $ renderDocument (filled !! 3) == bare "/doc/two.pdf" <> "\n"
  mapM_ (\bad -> assert ("invalid abstract rejected: " ++ T.unpack bad) $ isLeft $ validateEdit $ abstractEdit "/doc/a.png" (Just bad))
    ["", " \n", "<p>open", "<p>a</p>\n---\n<p>b</p>", "<p>a\tb</p>", "<p>a\rb</p>"]

  -- whole drafts
  let draft = "---\nhttps://gwern.net/doc/one.pdf\nNew <em>title</em>\n\n1999-05\n2027-01-01\n[(\"doi\",\"10.1000/foo\")]\n\n<p>X.</p>\n"
      merged = right (parseGTXEdits "" draft >>= \es -> planChecked "2026-12-05" es (Stores (head docs) (head docs) half autos))
  assert "a draft's non-empty fields replace the old; the rest, & the addition date, are kept" $
    "---\n/doc/one.pdf\nNew <em>title</em>\nA\n1999-05\n2001-02-03\n[(\"doi\",\"10.1000/foo\")]\n\n<p>X.</p>\n" `T.isSuffixOf` renderDocument (at Half merged)
  assert "a draft for a new URL" $ fmap (renderDocument . at Half) (parseGTXEdits "" draft >>= \es -> planChecked "2026-12-05" es (fmap (const (head emptyDocs)) owners)) ==
    Right "---\n/doc/one.pdf\nNew <em>title</em>\n\n1999-05\n2026-12-05\n[(\"doi\",\"10.1000/foo\")]\n\n<p>X.</p>\n"
  assert "a draft with an invalid date or title is rejected" $ all (isLeft . parseGTXEdits "")
    [T.replace "1999-05" "1999-13" draft, T.replace "</em>" "" draft]
  assert "2 drafts of 1 URL conflict" $ isLeft $ parseGTXEdits "" (draft <> T.replace "X." "Y." draft) >>= \es -> planChecked "2026-12-05" es (fmap (const (head emptyDocs)) owners)
  mapM_ (\path -> assert ("invalid local path rejected: " ++ T.unpack path) $
    isLeft $ localInvertFiles "/site" (Edit path "invert" (Just "True")))
    ["/doc/../other.png", "/doc/control\0.png"]
