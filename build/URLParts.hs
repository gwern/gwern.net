{-# LANGUAGE OverloadedStrings #-}
-- | Where a URL's path, '?query' & '#fragment' begin & end: the only place which looks for a '?' or '#' in one (#26).
--
-- The rules which code cutting at a character by hand gets wrong:
--
-- - The fragment begins at the *first* '#', & everything after it is fragment: 'Chess_annotation_symbols#?!_(Dubious_move)' has no query.
--   So the fragment has to be cut off before looking for a '?'.
-- - A '#fragment' never changes which document is fetched, but a '?query' on another site can ('watch?v=…', 'forum?id=…').
--   This site is static files, so there it never does. `dropFragment` is thus right for any URL, & `dropSuffix` only for a file
--   (what is its name, or extension?) or a link known to be to this site. For a database key, use `Metadata.LinkKey.pageOf`.
-- - An escaped '%23' or '%3F' is part of a name, so cut first & decode afterwards.
--
-- Everything is lossless: the parts keep their '?' & '#', so that 'a', 'a#' & 'a?' stay distinct, & `joinURL . splitURL` is `id`.
-- `SourceScan.suffixCeilings` keeps new code from doing without this module.
module URLParts (dropFragment, dropSuffix, fragmentOf, hasFragment, joinURL, pagePart, splitFragment, splitSuffix, splitURL, urlPartsTestCases,
                 withFragment, URLParts(URLParts)) where

import qualified Data.Text as T (any, break, breakOn, drop, elem, isPrefixOf, null, Text)

data URLParts = URLParts { urlBase     :: T.Text   -- ^ scheme, host & path
                         , urlQuery    :: T.Text   -- ^ with its '?', or empty
                         , urlFragment :: T.Text } -- ^ with its '#', or empty
  deriving (Eq, Show)

splitURL :: T.Text -> URLParts
splitURL url = URLParts base query fragment
  where (document, fragment) = splitFragment url
        (base, query)        = T.breakOn "?" document

joinURL :: URLParts -> T.Text
joinURL (URLParts base query fragment) = base <> query <> fragment

-- | > splitFragment "/a.pdf?v=1#page=2" → ("/a.pdf?v=1", "#page=2")
splitFragment :: T.Text -> (T.Text, T.Text)
splitFragment = T.breakOn "#"

-- | > splitSuffix "/a.pdf?v=1#page=2" → ("/a.pdf", "?v=1#page=2")
splitSuffix :: T.Text -> (T.Text, T.Text)
splitSuffix = T.break (`T.elem` "?#")

dropFragment, dropSuffix :: T.Text -> T.Text
dropFragment = fst . splitFragment
dropSuffix   = fst . splitSuffix

-- | The document which a link is to: what is left without the parts which cannot select another one.
-- > pagePart "/gpt-3?x=1#prompts" → "/gpt-3"; pagePart "https://a.com/watch?v=1#t" → "https://a.com/watch?v=1"
pagePart :: T.Text -> T.Text
pagePart url | "/" `T.isPrefixOf` url && not ("//" `T.isPrefixOf` url) = dropSuffix url
             | otherwise                                             = dropFragment url

-- | The name of the anchor, without its '#'. A bare '#' names nothing.
fragmentOf :: T.Text -> Maybe T.Text
fragmentOf url = case T.drop 1 (snd (splitFragment url)) of
  ident | T.null ident -> Nothing
        | otherwise    -> Just ident

-- | Is there a '#' at all, even a bare one?
hasFragment :: T.Text -> Bool
hasFragment = T.any (== '#')

-- | The link to an anchor of a document, in place of any it already has.
withFragment :: T.Text -> T.Text -> T.Text
withFragment url ident = dropFragment url <> "#" <> ident

-- | `(input, parts)`: run by `site-path-tests`.
urlPartsTestCases :: [(T.Text, URLParts)]
urlPartsTestCases =
  [ ("",                            URLParts "" "" "")
  , ("/a.pdf",                      URLParts "/a.pdf" "" "")
  , ("/a.pdf#page=2",               URLParts "/a.pdf" "" "#page=2")
  , ("/a.pdf?v=1#page=2",           URLParts "/a.pdf" "?v=1" "#page=2")
  , ("/a#",                         URLParts "/a" "" "#")
  , ("/a?",                         URLParts "/a" "?" "")
  , ("#b",                          URLParts "" "" "#b")
  , ("/a##b",                       URLParts "/a" "" "##b")
  , ("/hash%23name%3F.png#b",       URLParts "/hash%23name%3F.png" "" "#b")
  , ("https://a.com/b?u=/c?d#e?f#g", URLParts "https://a.com/b" "?u=/c?d" "#e?f#g")
  , ("https://en.wikipedia.org/wiki/Chess_annotation_symbols#?!_(Dubious_move_/_Inaccuracy)",
     URLParts "https://en.wikipedia.org/wiki/Chess_annotation_symbols" "" "#?!_(Dubious_move_/_Inaccuracy)")
  ]
