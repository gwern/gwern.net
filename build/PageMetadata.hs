{-# LANGUAGE OverloadedStrings #-}
-- | The pure renderers of a page's native (YAML) metadata into the values which `Page.postCtx` substitutes into
-- `default.html`'s `<title>`, `<meta>` & `<link>` contexts. They are separate from "Page" so that tests can import the
-- real functions cheaply (test/test_native_metadata.py, test_template_title.py, test_template_html.py), instead of
-- extracting expressions from the source text or loading the whole site compiler.
--
-- The metadata stay `Text` through their transformations; the result is a `String` because that is what a Hakyll
-- field holds, and every result is HTML-escaped because every template use is an HTML text/attribute context.
module PageMetadata (plainEscaped, unicodeEscaped, literalEscaped, tagsPlainEscaped, unicodeHTMLMetadata, importanceValid) where

import qualified Data.Text as T (intercalate, unpack, Text)
import Hakyll (escapeHtml)

import Utext (rawMarkdown2Utext)
import Utils (plainHTMLMetadata, preserveHTMLMetadata)

-- | Fields which may hold formatting like `<em>` (`title`, `thumbnail-text`), flattened to plain text for a non-display
-- context like `<title>` or `og:image:alt`. Ambiguous literal angle-bracket text (such as Markdown autolinks) is preserved.
plainEscaped :: T.Text -> String
plainEscaped = escapeHtml . T.unpack . plainHTMLMetadata -- OK: Hakyll field value

-- | Fields rendered to plain Unicode text via Utext, for `<meta>` tags (`description`, `author`).
unicodeEscaped :: T.Text -> String
unicodeEscaped = escapeHtml . T.unpack . unicodeHTMLMetadata -- OK: Hakyll field value

-- | Literal attribute-only fields are not HTML prose: they are not parsed or decoded. Escaping preserves filenames,
-- CSS class strings, and literal entities.
literalEscaped :: String -> String
literalEscaped = escapeHtml

-- | The comma-separated tag list of `<meta name="keywords">`.
tagsPlainEscaped :: [T.Text] -> String
tagsPlainEscaped = escapeHtml . T.unpack . T.intercalate ", " -- OK: Hakyll field value

-- | Is this a valid `importance`: "N/A", or an integer 0–10?
-- The number is read as an `Integer`: read as an `Int`, a number beyond the machine word wraps around, and
-- "18446744073709551621" passed the range check as 5.
importanceValid :: String -> Bool
importanceValid "N/A" = True
importanceValid value = case reads value :: [(Integer, String)] of
                          [(n, "")] -> 0 <= n && n <= 10
                          _         -> False

-- | Preserve literal angle-bracket text in native metadata when it cannot safely be parsed as HTML.
-- Complete HTML/Markdown retains the usual Utext styling.
unicodeHTMLMetadata :: T.Text -> T.Text
unicodeHTMLMetadata = preserveHTMLMetadata rawMarkdown2Utext
