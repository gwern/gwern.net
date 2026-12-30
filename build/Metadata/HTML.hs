{-# LANGUAGE OverloadedStrings #-}
-- Apply prose rewrites without treating HTML attributes or code as prose.
-- Preserve the original tag/comment bytes: parsing and reserializing arbitrary
-- annotation fragments can change entities, whitespace, and partial wrappers.
module Metadata.HTML (balancedInlineHTMLReplacement, containsHTMLTag, mapHTMLText, mapHTMLTextEdges, mapHTMLTextOutsideLinks, protectNativeHTMLAttributes) where

import Data.Char (isAlpha, isAlphaNum, isSpace, toLower)
import Data.List (foldl', mapAccumL)
import qualified Data.Map.Strict as M (findWithDefault, fromList)
import qualified Data.Set as S (empty, insert, notMember)
import qualified Data.Text as T (break, breakOn, concat, concatMap, drop, elem, foldl', isPrefixOf, isSuffixOf, length, map, null, singleton, snoc, span,
                                 splitAt, take, uncons, Text)

-- Preserve native tooltip/alternative-text values across the entire legacy
-- rewrite pipeline, including its fixed-point iterations. One distinct private
-- use character represents each value; none occurs in the input or rewrite
-- rules, and restoration is a single character lookup (never recursive).
-- Masking values rather than tags preserves structural rules' matching/order.
protectNativeHTMLAttributes :: [T.Text] -> (T.Text -> T.Text) -> T.Text -> T.Text
protectNativeHTMLAttributes rules rewrite = protect
  where
    reserved = foldl' (T.foldl' (flip S.insert)) S.empty rules
    protect input =
      let excluded = T.foldl' (flip S.insert) reserved input
          candidates = filter (`S.notMember` excluded) (map toEnum ([0xe000..0xf8ff] ++ [0xf0000..0xffffd] ++ [0x100000..0x10fffd]))
          ((_, saved), chunks) = mapAccumL mask (candidates, []) (attributeSegments input)
          originals = M.fromList saved
      in if null saved then rewrite input -- nothing was masked: the chunks are just the input
         else T.concatMap (\c -> M.findWithDefault (T.singleton c) c originals) (rewrite $ T.concat chunks)
    mask state (Left literal) = (state, literal)
    mask (c : available, saved) (Right value) = ((available, (c, value) : saved), T.singleton c)
    mask ([], _) (Right _) = error "Metadata.HTML.protectNativeHTMLAttributes: exhausted native-attribute placeholders"

attributeSegments :: T.Text -> [Either T.Text T.Text]
attributeSegments input
  | T.null input = []
  | otherwise =
  let (prose, remaining) = textBeforeTag input
  in Left prose : if T.null remaining then [] else
    case scanTag remaining of
      Incomplete -> [Right remaining] -- keep an ambiguous suffix byte-for-byte
      NotTag -> [Left remaining]
      Complete tag name closing rest ->
        let parts = if closing || T.null name then [Left tag] else nativeValues tag
        in if not closing && name `elem` rawTextTags
           then let (body, following) = throughRawClose name rest
                in parts ++ [Left body] ++ attributeSegments following
           else parts ++ attributeSegments rest

-- A complete tag is already isolated by the quote-aware scanner. Attribute
-- names must match exactly; data-title/data-alt and ordinary class/style
-- attributes continue through the existing structural cleanup unchanged.
nativeValues :: T.Text -> [Either T.Text T.Text]
nativeValues tag =
  let (name, rest) = T.span (\c -> not (isSpace c) && c /= '>') tag
  in Left name : attributes rest
  where
    attributes input
      | T.null input = []
      | otherwise =
      let (space, afterSpace) = T.span isSpace input
          (name, afterName) = T.span (\c -> not (isSpace c) && not (c `T.elem` "=/>\"'")) afterSpace
          (gap, afterGap) = T.span isSpace afterName
      in if T.null name
         then [Left input]
         else case T.uncons afterGap of
           Just ('=', afterEquals) ->
             let (padding, valueStart) = T.span isSpace afterEquals
                 prefix = T.concat [space, name, gap, "=", padding]
                 protected = T.map toLower name `elem` ["title", "alt"]
                 valuePart value = if protected then Right value else Left value
             in case T.uncons valueStart of
               Just (quote, afterQuote) | quote == '\'' || quote == '"' ->
                 let (value, ending) = T.break (== quote) afterQuote
                 in case T.uncons ending of
                   Just (_, following) -> Left (prefix `T.snoc` quote) : valuePart value : Left (T.singleton quote) : attributes following
                   Nothing -> [Left input]
               _ -> let (value, following) = T.span (\c -> not (isSpace c) && c /= '>') valueStart
                    in Left prefix : valuePart value : attributes following
           _ -> Left (T.concat [space, name, gap]) : attributes afterGap

rawTextTags :: [T.Text]
rawTextTags = ["script", "style", "textarea", "title", "xmp", "iframe", "noembed", "noframes", "plaintext"]

-- Distinguish literal mathematical '<' from HTML. Partial tag-looking syntax
-- is conservative: malformed-tag repair rules stay in the structural pass.
containsHTMLTag :: T.Text -> Bool
containsHTMLTag input = not (T.null $ snd $ textBeforeTag input)

-- Only complete, balanced phrasing-markup replacements are prose rules.
-- Partial tag repairs and paragraph/list/figure rewrites keep their existing
-- whole-fragment behavior. Anchors have a separate exclusion policy.
balancedInlineHTMLReplacement :: T.Text -> Bool
balancedInlineHTMLReplacement = go False []
  where
    inline :: [T.Text]
    inline = ["em", "strong", "sup", "sub", "span", "code", "s", "small", "mark", "i", "b", "u", "del", "ins", "q", "abbr", "cite", "kbd", "samp", "var", "br", "wbr"]
    go :: Bool -> [T.Text] -> T.Text -> Bool
    go seen stack input =
      let remaining = snd (textBeforeTag input)
      in if T.null remaining then seen && null stack else
        case scanTag remaining of
          Complete _ name closing rest
            | name `notElem` inline -> False
            | name `elem` ["br", "wbr"] -> not closing && go True stack rest
            | closing -> case stack of
                top : others | top == name -> go True others rest
                _ -> False
            | otherwise -> go True (name : stack) rest
          _ -> False

mapHTMLText :: (T.Text -> T.Text) -> T.Text -> T.Text
mapHTMLText = mapHTMLTextExcept []

mapHTMLTextOutsideLinks :: (T.Text -> T.Text) -> T.Text -> T.Text
mapHTMLTextOutsideLinks = mapHTMLTextExcept ["a"]

mapHTMLTextExcept :: [T.Text] -> (T.Text -> T.Text) -> T.Text -> T.Text
mapHTMLTextExcept extra rewrite = mapHTMLTextEdgesExcept extra (\_ _ -> rewrite)

-- Like `mapHTMLText`, but the rewrite is also told whether its text token starts & ends at a block boundary (the start/end of
-- the input, or a block-level tag like `<p>`/`</li>`), ie. where a word can begin/end without any adjacent whitespace.
mapHTMLTextEdges :: (Bool -> Bool -> T.Text -> T.Text) -> T.Text -> T.Text
mapHTMLTextEdges = mapHTMLTextEdgesExcept []

mapHTMLTextEdgesExcept :: [T.Text] -> (Bool -> Bool -> T.Text -> T.Text) -> T.Text -> T.Text
mapHTMLTextEdgesExcept extra rewrite = T.concat . go True []
  where
    protected = extra ++ ["code", "pre", "svg", "math", "select", "option", "button"]
    blockTags = ["p", "li", "ul", "ol", "dl", "dt", "dd", "div", "blockquote", "figure", "figcaption", "table", "caption", "tr", "td", "th", "br", "hr", "h1", "h2", "h3", "h4", "h5", "h6", "section"] :: [T.Text]
    blockNext remaining = T.null remaining || case scanTag remaining of
                                                Complete _ name _ _ -> name `elem` blockTags
                                                _                   -> False

    go :: Bool -> [T.Text] -> T.Text -> [T.Text]
    go blockBefore stack input
      | T.null input = []
      | otherwise =
      let (prose, remaining) = textBeforeTag input
          output = if null stack then rewrite blockBefore (blockNext remaining) prose else prose
      in output : if T.null remaining then [] else
        case scanTag remaining of
          Incomplete -> [remaining] -- ambiguous/missing closing quote: leave the rest alone
          NotTag -> [remaining] -- textBeforeTag already consumed non-tag '<' characters
          Complete tag name closing rest
            | not closing && (name `elem` ["svg", "math"] || any (`elem` ["svg", "math"]) stack)
              && "/>" `T.isSuffixOf` tag -> tag : go (name `elem` blockTags) stack rest
            | not closing && name `elem` rawTextTags ->
                let (body, following) = throughRawClose name rest
                in tag : body : go False stack following
            | closing -> tag : go (name `elem` blockTags) (close name stack) rest
            | name `elem` protected -> tag : go False (name : stack) rest
            | otherwise -> tag : go (name `elem` blockTags) stack rest

    close name (top : rest) | name == top = rest
    close _ stack = stack

-- Only a plausible tag starts protected markup. In ordinary prose, '< 5' is
-- text; an unfinished '<a ...' is ambiguous and must not be rewritten.
-- Returns `(the text before the first tag, the rest starting at that tag)`.
textBeforeTag :: T.Text -> (T.Text, T.Text)
textBeforeTag = collect []
  where
    collect acc input =
      let (before, rest) = T.break (== '<') input
      in if T.null rest then (T.concat (reverse (before : acc)), "")
         else case scanTag rest of
           NotTag -> collect ("<" : before : acc) (T.drop 1 rest)
           _ -> (T.concat (reverse (before : acc)), rest)

-- `Complete tag name isClosing rest`: `tag` is the tag's exact text, `name` its lowercased name ("" for comments/declarations).
data ScannedTag = NotTag | Incomplete | Complete T.Text T.Text Bool T.Text

scanTag :: T.Text -> ScannedTag
scanTag input
  | "<!--" `T.isPrefixOf` input = special "-->" 4
  | "<![CDATA[" `T.isPrefixOf` input = special "]]>" 9
  | "<?" `T.isPrefixOf` input = special "?>" 2
  | "<!" `T.isPrefixOf` input = quotedTag 2 "" False
  | otherwise = case T.uncons input of
      Just ('<', afterOpen) -> case T.uncons afterOpen of
        Just ('/', afterSlash) | Just (c, _) <- T.uncons afterSlash, isAlpha c -> ordinary True 2
        Just (c, _) | isAlpha c -> ordinary False 1
        _ -> NotTag
      _ -> NotTag
  where
    -- `start`: how many characters ('<' or '</') precede the tag name
    ordinary closing start =
      let (name, afterName) = T.span (\c -> isAlphaNum c || c `T.elem` ":-_") (T.drop start input)
      in case T.uncons afterName of
        Nothing -> Incomplete
        Just (c, _) | isSpace c || c `T.elem` "/>" ->
          quotedTag (start + T.length name) (T.map toLower name) closing
        _ -> NotTag

    special terminator offset =
      let (body, found) = T.breakOn terminator (T.drop offset input)
      in if T.null found then Incomplete
         else Complete (T.concat [T.take offset input, body, terminator]) "" False (T.drop (T.length terminator) found)

    -- the tag runs from the start of the input through the first '>' outside a quoted attribute value, searching from `offset`:
    quotedTag :: Int -> T.Text -> Bool -> ScannedTag
    quotedTag offset name closing = case seek 0 Nothing (T.drop offset input) of
      Nothing -> Incomplete
      Just n -> let (tag, rest) = T.splitAt (offset + n) input in Complete tag name closing rest

    seek :: Int -> Maybe Char -> T.Text -> Maybe Int
    seek n quote t = case T.uncons t of
      Nothing -> Nothing
      Just (c, rest) -> case quote of
        Just q | c == q    -> seek (n + 1) Nothing rest
               | otherwise -> seek (n + 1) quote rest
        Nothing | c == '>'              -> Just (n + 1)
                | c == '\'' || c == '"' -> seek (n + 1) (Just c) rest
                | otherwise             -> seek (n + 1) Nothing rest

-- Raw-text contents can contain '<' and arbitrary quotes. Only their own end
-- tag terminates them; do not interpret apparent anchors in JavaScript/CSS.
throughRawClose :: T.Text -> T.Text -> (T.Text, T.Text)
throughRawClose "plaintext" input = (input, "")
throughRawClose name source = collect [] source
  where
    collect acc input =
      let (before, rest) = T.break (== '<') input
      in if T.null rest then (T.concat (reverse (before : acc)), "")
         else case scanTag rest of
           Complete tag closingName True following | closingName == name ->
             (T.concat (reverse (tag : before : acc)), following)
           _ -> collect ("<" : before : acc) (T.drop 1 rest)
