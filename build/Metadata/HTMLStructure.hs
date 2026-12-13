{-# LANGUAGE OverloadedStrings #-}
-- Check and repair annotation HTML before Pandoc consumes it.
module Metadata.HTMLStructure (closeFigureCaptions, invalidURL, invalidURLAttributes) where

import Data.Char (isControl, isSpace, toLower)
import qualified Data.Text as T (any, isInfixOf, map, pack, take, toLower, unpack, Text)
import Network.URI (unEscapeString)
import Text.HTML.TagSoup (Tag(..), ParseOptions(..), parseOptions, parseTags, parseTagsOptions)
import Utils (isHTMLVoidTag)

-- Check the original URL for forbidden characters. Decode once only to look
-- for HTML tags: escaped whitespace, quotes and comparison operators are valid.
invalidURL :: T.Text -> Bool
invalidURL url =
  T.any (\c -> isSpace c || isControl c || c == '<' || c == '>' || c == '"') url ||
  (("%3C" `T.isInfixOf` url || "%3c" `T.isInfixOf` url) &&
   ("%3E" `T.isInfixOf` url || "%3e" `T.isInfixOf` url) &&
   any tag (parseTags (unEscapeString (T.unpack url))))
  where
    tag (TagOpen _ _) = True
    tag (TagClose _)  = True
    tag _             = False

-- Inspect URL attributes before Pandoc can escape them. An HTML character
-- reference for whitespace still decodes to whitespace in the URL.
invalidURLAttributes :: T.Text -> [(T.Text, T.Text)]
invalidURLAttributes html
  | not ("<" `T.isInfixOf` html) = []
  | otherwise =
      [ (key, value)
      | TagOpen _ attrs <- parseTags html
      , (key, value) <- attrs
      , T.toLower key `elem` ["href", "src", "poster", "cite", "action", "formaction",
                             "data-url-original", "data-url-archive", "data-url-iframe", "data-href-mobile"]
      , invalidURL value
      ]

-- A caption is the sole remaining child at these figure end tags. Add its
-- missing closer without reserializing any original HTML. Do not guess at
-- crossed wrappers, unclosed inline formatting, nested figures, or other
-- malformed structure. A later unmatched closer cancels the whole repair too.
closeFigureCaptions :: T.Text -> T.Text
closeFigureCaptions source = case scan [] (1, 1) [] tags of
  Nothing -> source
  Just [] -> source -- the usual case: nothing to repair
  Just positions -> T.pack $ insertAt (reverse positions) (1, 1) (T.unpack source)
  where
    tags = parseTagsOptions parseOptions{optTagPosition = True} source

    scan :: [T.Text] -> (Int, Int) -> [(Int, Int)] -> [Tag T.Text] -> Maybe [(Int, Int)]
    scan [] _ found [] = Just found
    scan _ _ _ [] = Nothing
    scan stack _ found (TagPosition row column : rest) = scan stack (row, column) found rest
    scan stack position found (TagOpen name _ : rest)
      | isHTMLVoidTag name || T.take 1 name `elem` ["!", "?"] = scan stack position found rest
      | otherwise = scan (T.map toLower name : stack) position found rest
    scan stack position found (TagClose name : rest)
      | isHTMLVoidTag name = scan stack position found rest
      | otherwise = case stack of
          "figcaption" : "figure" : parents
            | T.map toLower name == "figure"
            , not (any (`elem` protected) parents) -> scan parents position (position : found) rest
          top : parents | top == T.map toLower name -> scan parents position found rest
          _ -> Nothing
    scan stack position found (_ : rest) = scan stack position found rest

    protected :: [T.Text]
    protected = ["figure", "code", "pre", "script", "style", "textarea", "title", "xmp", "iframe", "noembed", "noframes", "plaintext", "noscript", "template", "svg", "math"]

    insertAt :: [(Int, Int)] -> (Int, Int) -> String -> String
    insertAt [] _ input = input
    insertAt (target : rest) position input
      | target == position = "</figcaption>" ++ insertAt rest position input
    insertAt targets (row, column) (character : rest) =
      character : insertAt targets (advance row column character) rest
    insertAt _ _ [] = []

    -- TagSoup positions use one-based columns and eight-column tab stops.
    advance row _ '\n' = (row + 1, 1)
    advance row column '\t' = (row, column + 8 - (column - 1) `mod` 8)
    advance row column _ = (row, column + 1)
