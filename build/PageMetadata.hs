{-# LANGUAGE OverloadedStrings #-}
-- | The pure renderers of a page's native (YAML) metadata into the values which `Page.postCtx` substitutes into
-- `default.html`'s `<title>`, `<meta>` & `<link>` contexts. They are separate from "Page" so that tests can import the
-- real functions cheaply (test/test_native_metadata.py, test_template_title.py, test_template_html.py), instead of
-- extracting expressions from the source text or loading the whole site compiler.
--
-- The metadata are `Text` throughout (`Page.textField` hands them to Hakyll, whose fields hold a `String`), and every
-- result is HTML-escaped because every template use is an HTML text/attribute context.
module PageMetadata (importanceValid, literalEscaped, parseFlag, parsePageFlags, plainEscaped, tagsPlainEscaped, unicodeEscaped, unicodeHTMLMetadata,
                     PageFlags(pageError404, pageMode, pagePlaceholder), PageMode(IndexPage)) where

import qualified Data.Text as T (intercalate, pack, unpack, Text)
import qualified Data.Text as Text (toCaseFold)

import Data.Aeson (Value(..))
import qualified Data.Aeson.KeyMap as KM (lookup)

import Hakyll (escapeHtml)
import qualified Hakyll (Metadata)

import Metadata.Misc (importanceValid)
import Utext (rawMarkdown2Utext)
import Utils (plainHTMLMetadata, preserveHTMLMetadata)

escapeHtmlT :: T.Text -> T.Text
escapeHtmlT = T.pack . escapeHtml . T.unpack -- OK: Hakyll's escaper is `String`-only

-- | Fields which may hold formatting like `<em>` (`title`, `thumbnail-text`), flattened to plain text for a non-display
-- context like `<title>` or `og:image:alt`. Ambiguous literal angle-bracket text (such as Markdown autolinks) is preserved.
plainEscaped :: T.Text -> T.Text
plainEscaped = escapeHtmlT . plainHTMLMetadata

-- | Fields rendered to plain Unicode text via Utext, for `<meta>` tags (`description`, `author`).
unicodeEscaped :: T.Text -> T.Text
unicodeEscaped = escapeHtmlT . unicodeHTMLMetadata

-- | Literal attribute-only fields are not HTML prose: they are not parsed or decoded. Escaping preserves filenames,
-- CSS class strings, and literal entities.
literalEscaped :: T.Text -> T.Text
literalEscaped = escapeHtmlT

-- | The comma-separated tag list of `<meta name="keywords">`.
tagsPlainEscaped :: [T.Text] -> T.Text
tagsPlainEscaped = escapeHtmlT . T.intercalate ", "

-- | Preserve literal angle-bracket text in native metadata when it cannot safely be parsed as HTML.
-- Complete HTML/Markdown retains the usual Utext styling.
unicodeHTMLMetadata :: T.Text -> T.Text
unicodeHTMLMetadata = preserveHTMLMetadata rawMarkdown2Utext

-- Hakyll renders a defined string, even "false", as a successful conditional.
-- Decode the native values first, also accepting quoted historical spellings.
data PageMode = OrdinaryPage | IndexPage deriving (Eq, Show)
data PageFlags = PageFlags { pageMode :: PageMode, pageError404, pagePlaceholder, pageBacklink :: Bool }
  deriving (Eq, Show)

parseFlag :: T.Text -> Maybe Bool
parseFlag t = case Text.toCaseFold t of
  "true"  -> Just True
  "false" -> Just False
  _       -> Nothing

parsePageFlags :: Hakyll.Metadata -> Either String PageFlags
parsePageFlags fields = PageFlags <$> (mode <$> flag "index" False) <*> flag "error404" False
                                  <*> flag "placeholder" False <*> flag "backlink" True
  where
    mode value = if value then IndexPage else OrdinaryPage
    flag key fallback = case KM.lookup key fields of
      Nothing -> Right fallback
      Just (Bool value) -> Right value
      Just (String t) | Just value <- parseFlag t -> Right value
      Just other -> Left (show key ++ " requires true or false, got " ++ show other)
