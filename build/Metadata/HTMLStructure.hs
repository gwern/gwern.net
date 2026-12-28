{-# LANGUAGE OverloadedStrings #-}
-- Check and repair annotation HTML before Pandoc consumes it.
module Metadata.HTMLStructure (balancedHTMLFragment, closeFigureCaptions, invalidURL, invalidURLAttributes, isHTMLVoidTag) where

import Data.Char (toLower)
import qualified Data.Text as T (concat, isInfixOf, map, take, toLower, uncons, Text)

import Text.HTML.TagSoup (parseOptions, parseTags, parseTagsOptions, ParseOptions(optTagPosition), Tag(TagClose, TagOpen, TagPosition))

import Metadata.URLKey (invalidURL)

-- HTML void elements have no closing tag (including when TagSoup sees XHTML syntax).
isHTMLVoidTag :: T.Text -> Bool
isHTMLVoidTag name = T.map toLower name `elem`
  ["area", "base", "br", "col", "embed", "hr", "img", "input", "link", "meta", "param", "source", "track", "wbr"]

-- Markdown's HTML extension can split one HTML element across several RawBlock or
-- RawInline nodes. Reading an opening tag in isolation lets Pandoc close it early:
-- <figure> becomes an empty Figure, followed later by an orphan </figure>. Preserve
-- partial fragments so the writer can join them around the intervening AST nodes.
-- This is deliberately conservative: leave optional-end-tag HTML raw as well.
balancedHTMLFragment :: T.Text -> Bool
balancedHTMLFragment = balanced [] . parseTags
  where
    balanced [] [] = True
    balanced _  [] = False
    balanced stack (TagOpen name _ : tags)
      | isHTMLVoidTag name || T.take 1 name `elem` ["!", "?"] = balanced stack tags
      | otherwise = balanced (T.map toLower name : stack) tags
    -- TagSoup represents XHTML <br> as an open/close pair.
    balanced stack (TagClose close : tags)
      | isHTMLVoidTag close = balanced stack tags
    balanced (name : stack) (TagClose close : tags)
      | name == T.map toLower close = balanced stack tags
    balanced _ (TagClose _ : _) = False
    balanced stack (_ : tags) = balanced stack tags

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
  Just positions -> T.concat $ insertAt (reverse positions) (1, 1) 0 source source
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

    -- `n` characters of `chunk`, the text since the last insertion, have been passed; `input` is the rest of it.
    insertAt :: [(Int, Int)] -> (Int, Int) -> Int -> T.Text -> T.Text -> [T.Text]
    insertAt [] _ _ chunk _ = [chunk]
    insertAt (target : rest) position n chunk input
      | target == position = T.take n chunk : "</figcaption>" : insertAt rest position 0 input input
    insertAt targets (row, column) n chunk input = case T.uncons input of
      Nothing -> [chunk]
      Just (character, input') -> insertAt targets (advance row column character) (n + 1) chunk input'

    -- TagSoup positions use one-based columns and eight-column tab stops.
    advance row _ '\n' = (row + 1, 1)
    advance row column '\t' = (row, column + 8 - (column - 1) `mod` 8)
    advance row column _ = (row, column + 1)
