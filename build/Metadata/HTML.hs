-- Apply prose rewrites without treating HTML attributes or code as prose.
-- Preserve the original tag/comment bytes: parsing and reserializing arbitrary
-- annotation fragments can change entities, whitespace, and partial wrappers.
module Metadata.HTML (mapHTMLText, mapHTMLTextOutsideLinks, protectNativeHTMLAttributes,
                      containsHTMLTag, balancedInlineHTMLReplacement) where

import Data.Char (isAlpha, isAlphaNum, isSpace, toLower)
import Data.List (isPrefixOf, mapAccumL)
import qualified Data.Map.Strict as M
import qualified Data.Set as S

-- Preserve native tooltip/alternative-text values across the entire legacy
-- rewrite pipeline, including its fixed-point iterations. One distinct private
-- use character represents each value; none occurs in the input or rewrite
-- rules, and restoration is a single character lookup (never recursive).
-- Masking values rather than tags preserves structural rules' matching/order.
protectNativeHTMLAttributes :: [String] -> (String -> String) -> String -> String
protectNativeHTMLAttributes rules rewrite = protect
  where
    reserved = S.fromList (concat rules)
    protect input =
      let excluded = S.union reserved (S.fromList input)
          candidates = filter (`S.notMember` excluded) (map toEnum ([0xe000..0xf8ff] ++ [0xf0000..0xffffd] ++ [0x100000..0x10fffd]))
          ((_, saved), chunks) = mapAccumL mask (candidates, []) (attributeSegments input)
          originals = M.fromList saved
      in concatMap (\c -> M.findWithDefault [c] c originals) (rewrite $ concat chunks)
    mask state (Left literal) = (state, literal)
    mask (c : available, saved) (Right value) = ((available, (c, value) : saved), [c])
    mask ([], _) (Right _) = error "Metadata.HTML: exhausted native-attribute placeholders"

attributeSegments :: String -> [Either String String]
attributeSegments [] = []
attributeSegments input =
  let (prose, remaining) = textBeforeTag input
  in Left prose : case remaining of
    [] -> []
    _ -> case scanTag remaining of
      Incomplete -> [Right remaining] -- keep an ambiguous suffix byte-for-byte
      NotTag -> [Left remaining]
      Complete tag name closing rest ->
        let parts = if closing || null name then [Left tag] else nativeValues tag
        in if not closing && name `elem` rawTextTags
           then let (body, following) = throughRawClose name rest
                in parts ++ [Left body] ++ attributeSegments following
           else parts ++ attributeSegments rest

-- A complete tag is already isolated by the quote-aware scanner. Attribute
-- names must match exactly; data-title/data-alt and ordinary class/style
-- attributes continue through the existing structural cleanup unchanged.
nativeValues :: String -> [Either String String]
nativeValues tag =
  let (name, rest) = span (\c -> not (isSpace c) && c /= '>') tag
  in Left name : attributes rest
  where
    attributes [] = []
    attributes input =
      let (space, afterSpace) = span isSpace input
          (name, afterName) = span (\c -> not (isSpace c) && c `notElem` ("=/>\"'" :: String)) afterSpace
          (gap, afterGap) = span isSpace afterName
      in if null name
         then [Left input]
         else case afterGap of
           '=' : afterEquals ->
             let (padding, valueStart) = span isSpace afterEquals
                 prefix = space ++ name ++ gap ++ "=" ++ padding
                 protected = map toLower name `elem` ["title", "alt"]
                 valuePart value = if protected then Right value else Left value
             in case valueStart of
               quote : afterQuote | quote == '\'' || quote == '"' ->
                 let (value, ending) = break (== quote) afterQuote
                 in case ending of
                   _ : following -> Left (prefix ++ [quote]) : valuePart value : Left [quote] : attributes following
                   [] -> [Left input]
               _ -> let (value, following) = span (\c -> not (isSpace c) && c /= '>') valueStart
                    in Left prefix : valuePart value : attributes following
           _ -> Left (space ++ name ++ gap) : attributes afterGap

rawTextTags :: [String]
rawTextTags = ["script", "style", "textarea", "title", "xmp", "iframe", "noembed", "noframes", "plaintext"]

-- Distinguish literal mathematical '<' from HTML. Partial tag-looking syntax
-- is conservative: malformed-tag repair rules stay in the structural pass.
containsHTMLTag :: String -> Bool
containsHTMLTag input = not (null $ snd $ textBeforeTag input)

-- Only complete, balanced phrasing-markup replacements are prose rules.
-- Partial tag repairs and paragraph/list/figure rewrites keep their existing
-- whole-fragment behavior. Anchors have a separate exclusion policy.
balancedInlineHTMLReplacement :: String -> Bool
balancedInlineHTMLReplacement = go False []
  where
    inline = ["em", "strong", "sup", "sub", "span", "code", "s", "small", "mark", "i", "b", "u", "del", "ins", "q", "abbr", "cite", "kbd", "samp", "var", "br", "wbr"]
    go seen stack input = case snd (textBeforeTag input) of
      [] -> seen && null stack
      remaining -> case scanTag remaining of
        Complete _ name closing rest
          | name `notElem` inline -> False
          | name `elem` ["br", "wbr"] -> not closing && go True stack rest
          | closing -> case stack of
              top : others | top == name -> go True others rest
              _ -> False
          | otherwise -> go True (name : stack) rest
        _ -> False

mapHTMLText :: (String -> String) -> String -> String
mapHTMLText = mapHTMLTextExcept []

mapHTMLTextOutsideLinks :: (String -> String) -> String -> String
mapHTMLTextOutsideLinks = mapHTMLTextExcept ["a"]

mapHTMLTextExcept :: [String] -> (String -> String) -> String -> String
mapHTMLTextExcept extra rewrite = go []
  where
    protected = extra ++ ["code", "pre", "svg", "math", "select", "option", "button"]

    go _ [] = []
    go stack input =
      let (prose, remaining) = textBeforeTag input
          output = if null stack then rewrite prose else prose
      in output ++ case remaining of
        [] -> []
        _ -> case scanTag remaining of
          Incomplete -> remaining -- ambiguous/missing closing quote: leave the rest alone
          NotTag -> remaining -- textBeforeTag already consumed non-tag '<' characters
          Complete tag name closing rest
            | not closing && (name `elem` ["svg", "math"] || any (`elem` ["svg", "math"]) stack)
              && take 2 (reverse tag) == ">/" -> tag ++ go stack rest
            | not closing && name `elem` rawTextTags ->
                let (body, following) = throughRawClose name rest
                in tag ++ body ++ go stack following
            | closing -> tag ++ go (close name stack) rest
            | name `elem` protected -> tag ++ go (name : stack) rest
            | otherwise -> tag ++ go stack rest

    close name (top : rest) | name == top = rest
    close _ stack = stack

-- Only a plausible tag starts protected markup. In ordinary prose, '< 5' is
-- text; an unfinished '<a ...' is ambiguous and must not be rewritten.
textBeforeTag :: String -> (String, String)
textBeforeTag = collect []
  where
    collect acc [] = (reverse acc, [])
    collect acc input@('<' : rest) = case scanTag input of
      NotTag -> collect ('<' : acc) rest
      _ -> (reverse acc, input)
    collect acc (c : rest) = collect (c : acc) rest

data ScannedTag = NotTag | Incomplete | Complete String String Bool String

scanTag :: String -> ScannedTag
scanTag input
  | "<!--" `isPrefixOf` input = special "-->" 4
  | "<![CDATA[" `isPrefixOf` input = special "]]>" 9
  | "<?" `isPrefixOf` input = special "?>" 2
  | "<!" `isPrefixOf` input = quotedTag "<!" "" False (drop 2 input)
  | otherwise = case input of
      '<' : '/' : c : rest | isAlpha c -> ordinary True (c : rest)
      '<' : c : rest | isAlpha c -> ordinary False (c : rest)
      _ -> NotTag
  where
    ordinary closing chars =
      let (name, afterName) = span (\c -> isAlphaNum c || c `elem` (":-_" :: String)) chars
      in case afterName of
        [] -> Incomplete
        c : _ | isSpace c || c `elem` ("/>" :: String) ->
          quotedTag ("<" ++ [ '/' | closing ] ++ name) (map toLower name) closing afterName
        _ -> NotTag

    special terminator offset = case consumeThrough terminator (drop offset input) of
      Nothing -> Incomplete
      Just (body, rest) -> Complete (take offset input ++ body) "" False rest

    quotedTag prefix name closing = seek (reverse prefix) Nothing
      where
        seek _ _ [] = Incomplete
        seek acc (Just quote) (c : rest)
          | c == quote = seek (c : acc) Nothing rest
          | otherwise = seek (c : acc) (Just quote) rest
        seek acc Nothing ('>' : rest) = Complete (reverse ('>' : acc)) name closing rest
        seek acc Nothing (c : rest)
          | c == '\'' || c == '"' = seek (c : acc) (Just c) rest
          | otherwise = seek (c : acc) Nothing rest

consumeThrough :: String -> String -> Maybe (String, String)
consumeThrough terminator = collect []
  where
    collect _ [] = Nothing
    collect acc input
      | terminator `isPrefixOf` input = Just (reverse acc ++ terminator, drop (length terminator) input)
    collect acc (c : rest) = collect (c : acc) rest

-- Raw-text contents can contain '<' and arbitrary quotes. Only their own end
-- tag terminates them; do not interpret apparent anchors in JavaScript/CSS.
throughRawClose :: String -> String -> (String, String)
throughRawClose "plaintext" input = (input, [])
throughRawClose name source = collect [] source
  where
    collect acc [] = (reverse acc, [])
    collect acc input@('<' : rest) = case scanTag input of
      Complete tag closingName True following | closingName == name ->
        (reverse acc ++ tag, following)
      _ -> collect ('<' : acc) rest
    collect acc (c : rest) = collect (c : acc) rest
