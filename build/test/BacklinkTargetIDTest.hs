{-# LANGUAGE OverloadedStrings #-}
module BacklinkTargetIDTest (main) where

import Control.Monad (forM_, unless)
import qualified Data.Map.Strict as M (empty, singleton)
import qualified Data.Text as T (Text)

import Text.Pandoc (Block, Inline(Link, Str))
import Text.Pandoc.Walk (query)

import GenerateBacklinks (generateCaller)
import LinkID (url2ID)
import LinkMetadata (hasAnnotationOrIDInline, Metadata)
import LinkMetadataTypes (metadataMap)
import Metadata.LinkKey (toKey, LinkKey)
import Path (pathKey, pathText)
import PathLiteral ()

-- Tests the actual `GenerateBacklinks.generateCaller`; no copy of the renderer or its ID-selection logic is tested.
-- Run by `run-tests.sh` as `backlink-target-id-tests`, or interpreted via test_backlink_target_id.py.
main :: IO ()
main = testBacklinkTargetIDs generateCaller

testBacklinkTargetIDs :: (Metadata -> (LinkKey, [LinkKey]) -> [[Block]]) -> IO ()
testBacklinkTargetIDs render = forM_ cases $ \(label, md, rowTarget, expected) -> do
    let output = render md (pathKey rowTarget, [toKey "/essay"])
        full = if expected == "" then "/essay" else "/essay#" <> expected
        attrs = if expected == "" then [] else [("target-id", expected)]
        citation = hasAnnotationOrIDInline md $ Link ("", [], []) [Str "citation"] (pathText rowTarget, "")
    check label [full] $ query fullContext output
    check (label ++ ": target-id") [attrs] $ query targetAttrs output
    case citation of
      Link (ident, _, _) _ _ -> check (label ++ ": matches source citation") expected ident
      other -> error $ "Unexpected annotated source citation: " ++ show other
  where
    check label expected actual = unless (expected == actual) $
        error $ label ++ ": expected " ++ show expected ++ ", got " ++ show actual
    fullContext :: Inline -> [T.Text]
    fullContext (Link _ [Str "full context"] (url, _)) = [url]
    fullContext _ = []
    targetAttrs :: Inline -> [[(T.Text, T.Text)]]
    targetAttrs (Link (_, _, attrs) [Str "[backlink context]"] _) = [attrs]
    targetAttrs _ = []
    item author date kvs = ("", author, date, "", kvs, [], "")
    base = "/paper.pdf"
    exact = "/paper.pdf#section"
    alpha = (base, item "Alice Alpha" "2001" [])
    beta = (exact, item "Bob Beta" "2002" [])
    cases =
      [ ("fragment metadata overrides base authorship", metadataMap [alpha, beta], exact, "beta-2002")
      , ("fragment metadata without a base record", metadataMap [beta], exact, "beta-2002")
      , ("base metadata is not inherited by an unannotated fragment", metadataMap [alpha], exact, url2ID (pathText exact))
      , ("missing metadata uses fallback", M.empty, exact, url2ID (pathText exact))
      , ("fragment ID override without base record",
         M.singleton (pathKey exact) $ item "" "" [("id", "section-override")], exact, "section-override")
      , ("fragment and base ID overrides differ",
         metadataMap [(base, item "" "" [("id", "base-override")]),
                     (exact, item "" "" [("id", "section-override")])], exact, "section-override")
      , ("canonical target lookup", metadataMap [beta],
         "https://gwern.net/paper.pdf#section", "beta-2002")
      , ("annotator deliberately omits blog IDs",
         M.singleton (toKey "/blog/2025/example") $ item "Gwern Branwen" "2025" [],
         "/blog/2025/example", "")
      ]
