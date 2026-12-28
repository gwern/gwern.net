{-# LANGUAGE OverloadedStrings #-}
module TestIdentUniquefy (testIdentUniquefy) where

import Control.Monad (replicateM, unless)
import qualified Data.Set as Set (fromList, size)
import qualified Data.Text as T (null, Text)

import Text.Pandoc (nullMeta, Alignment(AlignDefault), Block(CodeBlock, Div, Figure, Header, Para, RawBlock, Table), Caption(Caption), Cell(Cell),
                    ColWidth(ColWidthDefault), Format(Format), Inline(Code, Image, Link, Note, RawInline, Span, Str), Pandoc(Pandoc), Row(Row),
                    TableBody(TableBody), TableFoot(TableFoot), TableHead(TableHead))
import Text.Pandoc.Walk (query, walk)

import Typography (identUniquefy)

-- Run through Test.testAll, or directly with:
-- ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/TestIdentUniquefy.hs -e testIdentUniquefy
-- Fixtures exercise the production AST transform; expected outputs are independent
-- of its allocator and cover both later IDs and IDs outside links.
testIdentUniquefy :: IO ()
testIdentUniquefy = do
    mapM_ check cases
    -- A range of overlapping bases/suffixes catches interactions among allocators.
    mapM_ checkProperties
      [page [Para $ map link ids] | ids <- replicateM 5 ["", "x", "x-2", "x-3"]]
  where
    attr ident = (ident, [], [])
    link ident = Link (ident, ["citation"], [("data-custom", "kept")])
                      [Str "A citation"] ("https://example.com/paper#page=2", "Title")
    page = Pandoc nullMeta
    getIDs :: Inline -> [T.Text]
    getIDs (Link (ident,_,_) _ _) = [ident]
    getIDs _ = []
    eraseID :: Inline -> Inline
    eraseID (Link (_,classes,kvs) label target) = Link ("",classes,kvs) label target
    eraseID x = x
    check (label, original, expected) = do
        let changed = identUniquefy original
        unless (query getIDs changed == expected) $
          error $ "identUniquefy: " ++ label ++ ": expected " ++ show expected ++
                  ", got " ++ show (query getIDs changed)
        checkProperties original
    checkProperties original = do
        let changed = identUniquefy original
            identifiers = filter (not . T.null) $ query getIDs changed
        unless (length identifiers == Set.size (Set.fromList identifiers)) $
          error $ "identUniquefy: repeated link IDs remain: " ++ show identifiers
        unless (identUniquefy changed == changed) $
          error "identUniquefy: not idempotent"
        unless (walk eraseID changed == walk eraseID original) $
          error "identUniquefy: changed something other than a link ID"
    cases =
      [ ("empty and unique IDs", page [Para [link "", link "single"]], ["", "single"])
      , ("repeated citation", page [Para [link "cite", link "cite", link "cite"]],
         ["cite", "cite-2", "cite-3"])
      , ("reserve a later suffix", page [Para [link "cite", link "cite", link "cite-2"]],
         ["cite", "cite-3", "cite-2"])
      , ("reserve an earlier suffix", page [Para [link "cite-2", link "cite", link "cite"]],
         ["cite-2", "cite", "cite-3"])
      , ("overlapping suffix families", page [Para [link "cite", link "cite", link "cite-2", link "cite-2", link "cite-2-2"]],
         ["cite", "cite-3", "cite-2", "cite-2-3", "cite-2-2"])
      , ("Unicode and numbered metadata IDs", page [Para [link "øhrn-et-al-2019", link "øhrn-et-al-2019", link "liu-et-al-2023-18", link "liu-et-al-2023-18"]],
         ["øhrn-et-al-2019", "øhrn-et-al-2019-2", "liu-et-al-2023-18", "liu-et-al-2023-18-2"])
      , ("protect block and inline anchors", page
          [Para [link "anchor", Span (attr "anchor-2") [Str "span"],
                 Code (attr "anchor-3") "code", Image (attr "anchor-4") [Str "alt"] ("image.png", "")],
           Header 2 (attr "anchor") [Str "Heading"],
           CodeBlock (attr "anchor-5") "code", Div (attr "anchor-6") [],
           Figure (attr "anchor-7") (Caption Nothing []) []], ["anchor-8"])
      , ("reserve every table component", page
          [Para [link "table"],
           Table (attr "table") (Caption Nothing []) [(AlignDefault, ColWidthDefault)]
             (TableHead (attr "table-2") [Row (attr "table-3") [Cell (attr "table-4") AlignDefault 1 1 []]])
             [TableBody (attr "table-5") 0 [Row (attr "table-6") []]
                [Row (attr "table-7") [Cell (attr "table-8") AlignDefault 1 1 []]]]
             (TableFoot (attr "table-9") [Row (attr "table-10") [Cell (attr "table-11") AlignDefault 1 1 []]])],
         ["table-12"])
      , ("reserve raw HTML identifiers", page
          [Para [link "raw", RawInline (Format "html") "<span ID='raw-2'></span>"],
           RawBlock (Format "html") "<div id='raw'></div>"], ["raw-3"])
      , ("nested notes and later heading", page
          [Para [link "note", Note [Para [link "note", link "note-2"]]],
           Header 2 (attr "note-3") [Str "Heading"]], ["note", "note-4", "note-2"])
      ]
