{-# LANGUAGE OverloadedStrings #-}
-- Run from static: ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/FallbackLinkIDTest.hs -e main
module FallbackLinkIDTest (main) where

import Control.Monad (forM_, unless)
import qualified Data.Map.Strict as M (empty, singleton)
import qualified Data.Text as T (filter, pack, Text)

import Text.Pandoc (nullAttr, nullMeta, Alignment(AlignDefault), Block(CodeBlock, Div, Figure, Header, Para, RawBlock, Table), Caption(Caption), Cell(Cell),
                    ColWidth(ColWidthDefault), Format(Format), Inline(Code, Emph, Image, Link, Note, RawInline, Span, Str), Pandoc(..), Row(Row),
                    TableBody(TableBody), TableFoot(TableFoot), TableHead(TableHead))
import Text.Pandoc.Walk (query, walk)

import LinkID (generateID, generateIDWithOrigin, url2ID, IDOrigin(FallbackID, NonFallbackID))
import LinkMetadata (hasAnnotation, hasAnnotationPage, hasAnnotationPageWith, Metadata)
import Metadata.LinkKey (toKey)
import Path (toPath)

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual = unless (expected == actual) $
    error $ label ++ ": expected " ++ show expected ++ ", got " ++ show actual

main :: IO ()
main = do
    assertEqual "stable fallback URL hash" "_Mnw_2ofO" base
    assertEqual "fallback provenance" (base, FallbackID) $
        generateIDWithOrigin M.empty (toPath url) "" ""
    assertEqual "readable provenance" ("smith-2020", NonFallbackID) $
        generateIDWithOrigin M.empty (toPath url) "Alice Smith" "2020"
    assertEqual "metadata hash override is not a fallback" (base, NonFallbackID) $
        generateIDWithOrigin hashOverride (toPath url) "" ""
    assertEqual "existing generateID API" base $ generateID M.empty (toPath url) "" ""

    forM_ cases $ \(label, md, doc, expected) -> do
        let annotated = hasAnnotationPage md doc
            oldAnnotated = walk (hasAnnotation md) doc
        assertEqual label expected $ query linkIDs annotated
        assertEqual (label ++ ": idempotence") annotated $ hasAnnotationPage md annotated
        assertEqual (label ++ ": preserve everything except Link IDs")
            (walk eraseLinkIDs oldAnnotated) (walk eraseLinkIDs annotated)

    assertEqual "legacy annotator retains duplicate fallback IDs" [base, base] $
        query linkIDs $ walk (hasAnnotation M.empty) $ page [Para [link "", link ""]]

    surviving <- hasAnnotationPageWith M.empty (pure . dropFirstLink) $ page [Para [link "", link ""]]
    assertEqual "first surviving fallback keeps base after removal" [base] $ query linkIDs surviving
    copied <- hasAnnotationPageWith M.empty (pure . copyFirstLink) $ page [Para [link ""]]
    assertEqual "copied marked link receives distinct occurrence IDs" [base, suffix 2] $ query linkIDs copied
    assertEqual "copied output is idempotent" copied $ hasAnnotationPage M.empty copied
    sanitized <- hasAnnotationPageWith M.empty (pure . walk sanitizeHeader) $
        page [Para [link "", link ""], Header 2 (attr $ suffix 2 <> ".") [Str "Heading"]]
    assertEqual "reserve heading IDs after callback sanitization" [base, suffix 3] $ query linkIDs sanitized
  where
    url = "https://example.com"
    base = url2ID url
    suffix n = base <> "-" <> T.pack (show (n :: Int))
    attr ident = (ident, [], [])
    link ident = Link (ident, ["custom"], [("data-custom", "kept")])
        [Str "Label", Emph [Str "text"]] (url, "Title")
    atURL target = Link nullAttr [Str "Other"] (target, "")
    page = Pandoc nullMeta
    metadata kvs author date = ("", author, date, "", kvs, [], "")
    hashOverride = M.singleton (toKey url) $ metadata [("id", base)] "" ""
    readable = M.singleton (toKey url) $ metadata [] "Alice Smith" "2020"
    linkIDs :: Inline -> [T.Text]
    linkIDs (Link (ident, _, _) _ _) = [ident]
    linkIDs _ = []
    eraseLinkIDs :: Inline -> Inline
    eraseLinkIDs (Link (_, classes, kvs) label target) = Link ("", classes, kvs) label target
    eraseLinkIDs x = x
    dropFirstLink (Pandoc meta [Para (_ : rest)]) = Pandoc meta [Para rest]
    dropFirstLink _ = error "dropFirstLink: unexpected fixture"
    copyFirstLink (Pandoc meta [Para [x]]) = Pandoc meta [Para [x, x]]
    copyFirstLink _ = error "copyFirstLink: unexpected fixture"
    sanitizeHeader (Header level (ident, classes, kvs) label) =
        Header level (T.filter (/= '.') ident, classes, kvs) label
    sanitizeHeader x = x
    cases :: [(String, Metadata, Pandoc, [T.Text])]
    cases =
      [ ("repeated fallback", M.empty, page [Para [link "", link "", link ""]],
         [base, suffix 2, suffix 3])
      , ("reserve later authored suffix", M.empty, page [Para [link "", link "", link $ suffix 2]],
         [base, suffix 3, suffix 2])
      , ("authored base takes precedence even when later", M.empty,
         page [Para [link "", link "", link base]], [suffix 2, suffix 3, base])
      , ("explicit underscore duplicate IDs remain", M.empty,
         page [Para [link base, link base]], [base, base])
      , ("authored marker-shaped ID is preserved", M.empty,
         page [Para [link "", link "", link "_gwern:fallback::1"]],
         [base, suffix 2, "_gwern:fallback::1"])
      , ("metadata hash override duplicate IDs remain", hashOverride,
         page [Para [link "", link ""]], [base, base])
      , ("metadata override reserves base before fallback allocation",
         M.singleton (toKey "https://example.org") $ metadata [("id", base)] "" "",
         page [Para [link "", atURL "https://example.org", link ""]], [suffix 2, base, suffix 3])
      , ("readable citation duplicate IDs remain", readable,
         page [Para [link "", link ""]], ["smith-2020", "smith-2020"])
      , ("readable page duplicate IDs remain", M.empty,
         page [Para [atURL "/about", atURL "/about"]], ["gwern-about", "gwern-about"])
      , ("empty metadata override stays empty",
         M.singleton (toKey url) $ metadata [("id", "")] "" "",
         page [Para [link "", link ""]], ["", ""])
      , ("skip excluded and already annotated links", M.empty,
         page [Para [Link ("", ["id-not"], []) [] (url, ""),
                     Link ("", ["link-annotated"], []) [] (url, ""),
                     atURL "/blog/2025/example", link "", link ""]], ["", "", "", base, suffix 2])
      , ("internal fragment destination stays unchanged", M.empty,
         page [Para [link "", atURL $ "#" <> base, link ""]], [base, "", suffix 2])
      , ("raw HTML base and suffix are reserved", M.empty,
         page [Para [link "", RawInline (Format "html") $ "<span ID='" <> suffix 2 <> "'></span>"],
               RawBlock (Format "html") $ "<a id='" <> base <> "' href='#elsewhere'>raw</a>"], [suffix 3])
      , ("HTML format matching is case insensitive", M.empty,
         page [Para [link "", RawInline (Format "Html") $ "<span id='" <> suffix 2 <>
                     "'></span><b id='_gwern:fallback::1'></b>"],
               RawBlock (Format "HTML") $ "<div id='" <> base <> "'></div>"], [suffix 3])
      , ("all block and inline anchors are reserved", M.empty,
         page [Para [link "", Span (attr $ suffix 2) [], Code (attr $ suffix 3) "code",
                           Image (attr $ suffix 4) [Str "alt"] ("image.png", "")],
               Header 2 (attr base) [Str "Heading"], CodeBlock (attr $ suffix 5) "code",
               Div (attr $ suffix 6) [], Figure (attr $ suffix 7) (Caption Nothing []) []], [suffix 8])
      , ("generated image ID is reserved", M.empty,
         page [Para [link "", Image nullAttr [Str "alt"] (url, ""), link ""]], [suffix 2, suffix 3])
      , ("every table component is reserved", M.empty,
         page [Para [link ""],
           Table (attr base) (Caption Nothing []) [(AlignDefault, ColWidthDefault)]
             (TableHead (attr $ suffix 2) [Row (attr $ suffix 3) [Cell (attr $ suffix 4) AlignDefault 1 1 []]])
             [TableBody (attr $ suffix 5) 0 [Row (attr $ suffix 6) []]
                [Row (attr $ suffix 7) [Cell (attr $ suffix 8) AlignDefault 1 1 []]]]
             (TableFoot (attr $ suffix 9) [Row (attr $ suffix 10) [Cell (attr $ suffix 11) AlignDefault 1 1 []]])],
         [suffix 12])
      , ("nested notes preserve traversal provenance", M.empty,
         page [Para [link "", Note [Para [link "", link $ suffix 2]], link ""]],
         [base, suffix 3, suffix 2, suffix 4])
      ]
