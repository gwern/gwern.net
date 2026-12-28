{-# LANGUAGE OverloadedStrings #-}
-- | Exercise the real tail of the page transform (`Page.pandocTransformTail`) and heading rewrite
-- (`Page.headerSelflinkAndSanitize`): which fallback link IDs survive heading cleanup, compared against the old ordering
-- of the passes. The archive database is supplied explicitly; no network or DB writes. Quiet on success.
-- Run by `run-tests.sh` as `fallback-link-id-pipeline-tests`, or interpreted via test_fallback_link_id_pipeline.py.
module FallbackLinkIDPipelineTest (main) where
import Control.Monad (forM_, unless, when, (<=<))
import qualified Data.Map.Strict as M (empty, singleton)
import qualified Data.Text as T (isInfixOf, pack, Text)

import Text.Pandoc (nullAttr, nullMeta, Block(Header, Para), Inline(Emph, Link, Space, Span, Str), Pandoc(..))
import Text.Pandoc.Walk (query, walk, walkM)

import Image (applyImageInversion, imageLinkHeightWidthSet)
import Inflation (nominalToRealInflationAdjuster)
import LinkArchive (localizeLink, ArchiveMetadata)
import LinkArchive.Ref (knownArchiveRef)
import LinkID (url2ID)
import LinkMetadata (addCanPrefetch, addPageLinkWalk, hasAnnotation, Metadata)
import Metadata.LinkKey (toKey)
import Page (headerSelflinkAndSanitize, pandocTransformTail)
import Typography (typographyTransformTemporary)
import Utils (wrapInParagraphs)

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
      forM_ [Nothing, Just (knownArchiveRef "doc/www/fallback-fixture.invalid/entry")] $ \archive -> do
        let md = M.empty
            adb = M.singleton (toKey url) $ Right archive
        actual <- pandocTransformTail md adb doc
        old <- oldTail md adb indexp doc
        unless (query ids actual == expected) $
            error $ label ++ ": wrong surviving IDs: " ++ show (query ids actual)
        unless (walk eraseIDs old == walk eraseIDs actual) $
            error $ label ++ ": changed non-ID AST fields"
        when ("_gwern:fallback:" `T.isInfixOf` T.pack (show actual)) $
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
