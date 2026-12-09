#!/usr/bin/env python3
"""Exercise the actual Hakyll transform tail and heading rewrite, quietly.

Extract those production definitions to avoid loading the unrelated Hakyll site
compiler. The archive database is supplied explicitly; no network or DB writes.
"""

from pathlib import Path
import subprocess
import tempfile


ROOT = Path(__file__).resolve().parents[2]


def main():
    source = (ROOT / "build/app/hakyll.hs").read_text()
    tail = source.split("     let pb = addPageLinkWalk pw", 1)[1].split(
        "\n-- | Validate YAML", 1)[0]
    tail = "     let pb = addPageLinkWalk pw" + tail
    header = source.split("headerSelflinkAndSanitize ::", 1)[1].split(
        "headerSelflinkAndSanitize x = x", 1)[0]
    header = "headerSelflinkAndSanitize ::" + header + "headerSelflinkAndSanitize x = x\n"
    program = r'''{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import Control.Monad ((<=<), forM_, unless, when)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import System.IO.Unsafe (unsafePerformIO)
import Text.Pandoc
import Text.Pandoc.Walk (query, walk, walkM)
import Image (applyImageInversion, imageLinkHeightWidthSet)
import Inflation (nominalToRealInflationAdjuster)
import LinkArchive (ArchiveMetadata, localizeLink)
import LinkID (url2ID)
import LinkMetadata (Metadata, addPageLinkWalk, addCanPrefetch, hasAnnotation, hasAnnotationPageWith)
import Typography (typographyTransformTemporary, titlecaseInline)
import Utils (wrapInParagraphs, printRed, flattenLinksInInlines, inlinesToText)

productionTail :: Metadata -> ArchiveMetadata -> Bool -> Pandoc -> IO Pandoc
productionTail md adb indexp pw = do
''' + tail + "\n" + header + r'''
oldTail :: Metadata -> ArchiveMetadata -> Bool -> Pandoc -> IO Pandoc
oldTail md adb indexp pw = do
    let pb = addPageLinkWalk pw
    pbt <- fmap typographyTransformTemporary . walkM (localizeLink adb) $ walk (hasAnnotation md)
             $ if indexp then pb else walk (map nominalToRealInflationAdjuster) pb
    let pbth = wrapInParagraphs $ addPageLinkWalk $ walk headerSelflinkAndSanitize pbt
    walkM (addCanPrefetch <=< imageLinkHeightWidthSet) $ walk (applyImageInversion md) pbth

main :: IO ()
main = forM_ cases $ \(label, doc, expected) ->
    forM_ [False, True] $ \indexp ->
      forM_ [Nothing, Just "doc/www/fallback-fixture.invalid/entry"] $ \archive -> do
        let md = M.empty
            adb = M.singleton (T.unpack url) $ Right archive
        actual <- productionTail md adb indexp doc
        old <- oldTail md adb indexp doc
        unless (query ids actual == expected) $
            error $ label ++ ": wrong surviving IDs: " ++ show (query ids actual)
        unless (walk eraseIDs old == walk eraseIDs actual) $
            error $ label ++ ": changed non-ID AST fields"
        unless (not $ "_gwern:fallback:" `T.isInfixOf` T.pack (show actual)) $
            error $ label ++ ": leaked temporary provenance"
  where
    url = "https://fallback-fixture.invalid/entry"
    base = url2ID url
    link = Link nullAttr [Str "2000–2020", Space, Emph [Str "a study"]] (url, "")
    body = Para [link, Space, link]
    ids :: Inline -> [T.Text]
    ids (Link (ident, _, _) _ _) = [ident | ident /= ""]
    ids _ = []
    eraseIDs :: Inline -> Inline
    eraseIDs (Link (_, classes, kvs) label target) = Link ("", classes, kvs) label target
    eraseIDs x = x
    page = Pandoc nullMeta
    cases =
      [ ("discard first link in mixed heading",
          page [Header 2 ("mixed", [], []) [Str "Study", Space, link], body], [base, base <> "-2"])
      , ("preserve sole-link heading",
          page [Header 2 ("sole", [], []) [link], Para [link]], [base, base <> "-2"])
      , ("empty span collapses to surviving sole-link heading",
          page [Header 2 ("empty-span", [], []) [link, Span nullAttr []], Para [link]], [base, base <> "-2"])
      , ("later explicit suffix survives mixed-heading deletion",
          page [Header 2 ("mixed", [], []) [Str "Study", Space, link], body,
                Para [Link (base <> "-2", [], []) [Str "Explicit"] (url, "")]],
          [base, base <> "-3", base <> "-2"])
      ]
'''
    with tempfile.TemporaryDirectory() as directory:
        fixture = Path(directory) / "FallbackPipelineFixture.hs"
        fixture.write_text(program)
        subprocess.run(
            ["runghc", "--ghc-arg=-package", "--ghc-arg=random",
             "--ghc-arg=-Wall", "--ghc-arg=-Werror", "-i" + str(ROOT / "build"), str(fixture)],
            cwd=ROOT, check=True)


if __name__ == "__main__":
    main()
