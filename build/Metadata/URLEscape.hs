{-# LANGUAGE OverloadedStrings #-}
{- Metadata.URLEscape: the one spelling of a URL's percent-escapes (#26).

'J%C3%BCrgen', 'J%c3%bcrgen' & 'Jürgen', or '%7Efoo' & '~foo', name 1 resource under several keys. The rule (RFC 3986 §6.2.2,
with non-ASCII text in its readable IRI form, as browsers display it & Pandoc writes it):

- an escape of an unreserved character (ASCII letters, digits, '-', '.', '_', '~') is decoded;
- a run of escapes which is valid UTF-8 for visible non-ASCII characters is decoded;
- but non-ASCII text which is not in Unicode normal form C (a decomposed 'é': 'e' & a combining accent) is escaped, never
  raw & never normalized. Normalizing would change the bytes sent, & some servers do store such names
  ('…/Go%CC%88ldner_TypPp_9….pdf', uploaded from a Mac: the NFC spelling is a 404); raw, it is indistinguishable from the
  composed spelling. So raw non-ASCII text is always NFC, & the oddity stays visible. (This needs `unicode-transforms`,
  which Pandoc depends on, exposed to the bare-`ghc` builds of the sync & tests: a 'package-id' line in
  '~/.ghc/*/environments/default'.)
- every other escape is kept, with upper-case hex: it stands for a reserved character ('%2F', '%23', '%3F', '%26', '%20'…),
  a control or space character, or bytes which are not UTF-8, & decoding it would change what the URL names or break it.

The scheme & host, which are case-insensitive, are put in lower case.

A raw reserved character is likewise left as it is: whether '(' & '%28' are the same resource is up to the host (for
Wikipedia, `WikipediaURL` decides). Idempotent. Imports only libraries, so that any module may use it.

An invisible non-ASCII character (a zero-width space, word joiner, soft hyphen, bidirectional mark, C1 control…) is
never part of a real URL: it is typography or a copy-paste accident which leaked in, raw or escaped
('193%E2%80%8B9_VFL_Grand_Final'). The canonical spelling cannot repair that (deleting it is a guess at what the URL was
meant to be), so `invisibleCharacters` reports them & `Metadata.URLKey.invalidURL` rejects such a URL outright. The
exception is an *escaped* space (a no-break or ideographic space, like '%20'), which real page names do contain.

Likewise a URL whose escapes are not UTF-8 text ('Jau%9Aovec', from Windows-1250) or not escapes at all ('100%'): RFC 3986 allows
the former, so `Network.URI` accepts it, but JavaScript's `decodeURIComponent` throws an exception, which breaks the page. So
`undecodable` finds them, `invalidURL` rejects them, & `lintMarkdown` reports them. -}
module Metadata.URLEscape (canonicalEscapes, canonicalEscapesTestCases, invisibleCharacters, invisibleCharactersTestCases, isInvisible, isReadable,
                           undecodable, undecodableTestCases) where

import qualified Data.ByteString as B (pack, unpack)
import Data.Char (chr, digitToInt, generalCategory, intToDigit, isAscii, isAsciiLower, isAsciiUpper, isDigit, isHexDigit, toUpper,
                  GeneralCategory(Control, Format, LineSeparator, NotAssigned, ParagraphSeparator, PrivateUse, Space, Surrogate))
import Data.Either (isLeft)
import qualified Data.Text as T (all, any, break, breakOn, concat, drop, elem, filter, null, singleton, span, stripPrefix, take, takeEnd, toLower, toUpper,
                                 uncons, unpack, Text)
import qualified Data.Text.Encoding as TE (decodeUtf8', encodeUtf8)
import Data.Word (Word8)

import Data.Text.Normalize (normalize, NormalizationMode(NFC))

canonicalEscapes :: T.Text -> T.Text
canonicalEscapes = lowerCaseHost . canonicalEscapes'

-- | The scheme & host in lower case: both are case-insensitive (RFC 3986 §3.1, §3.2.2), unlike everything after them.
-- (Not if there is a 'user:password@', which is case-sensitive, nor a non-ASCII host.)
lowerCaseHost :: T.Text -> T.Text
lowerCaseHost url = case T.breakOn "://" url of
  (scheme, rest) | not (T.null rest) && not (T.null scheme) && T.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `T.elem` "+-.") scheme ->
    let (authority, path) = T.break (`T.elem` "/?#") (T.drop 3 rest)
    in if T.all (\c -> isAscii c && c /= '@') authority && T.any isAsciiUpper (scheme <> authority)
       then T.toLower scheme <> "://" <> T.toLower authority <> path else url
  _ -> url

canonicalEscapes' :: T.Text -> T.Text
canonicalEscapes' url
  | T.all (\c -> isAscii c && c /= '%') url = url
  | otherwise = T.concat $ escapeUnnormalized $ T.concat $ go url
  where
    go :: T.Text -> [T.Text]
    go t = let (before, s) = T.break (=='%') t in before : case escapedByte s of
      _ | T.null s -> []
      Nothing      -> "%" : go (T.drop 1 s) -- a stray '%'
      Just (byte, rest)
        | byte >= 0x80 -> highRun s
        | unreserved c -> T.singleton c : go rest
        | otherwise    -> T.toUpper (T.take 3 s) : go rest
        where c = chr (fromIntegral byte)
    -- a maximal run of escaped non-ASCII bytes: text, if it is UTF-8 for readable characters; else kept (in upper case)
    highRun s = let (bytes, rest) = spanHigh s
                in case TE.decodeUtf8' (B.pack bytes) of
                     Right t | T.all isReadable t -> t : go rest
                     _ -> map escape bytes ++ go rest
    -- a run of non-ASCII text (with the ASCII character before it, which a combining mark would attach to) not in NFC: escaped
    escapeUnnormalized :: T.Text -> [T.Text]
    escapeUnnormalized s
      | T.null s  = []
      | otherwise = let (ascii, s')  = T.span isAscii s
                        (run, rest)  = T.break isAscii s'
                        context      = T.takeEnd 1 ascii <> run
                    in ascii : (if normalize NFC context == context then [run] else map escape (B.unpack (TE.encodeUtf8 run))) ++ escapeUnnormalized rest
    escape :: Word8 -> T.Text
    escape byte = "%" <> hexDigit (byte `div` 16) <> hexDigit (byte `mod` 16)
    hexDigit = T.singleton . toUpper . intToDigit . fromIntegral
    unreserved c = isAsciiLower c || isAsciiUpper c || isDigit c || c `T.elem` "-._~"

-- the byte of a percent-escape at the start of the text, & what follows it
escapedByte :: T.Text -> Maybe (Word8, T.Text)
escapedByte t = do
  (a, t') <- T.uncons =<< T.stripPrefix "%" t
  (b, rest) <- T.uncons t'
  if isHexDigit a && isHexDigit b then Just (hexByte a b, rest) else Nothing

-- a maximal run of escaped non-ASCII bytes, & what follows it
spanHigh :: T.Text -> ([Word8], T.Text)
spanHigh t = case escapedByte t of
  Just (byte, rest) | byte >= 0x80 -> let (bytes, rest') = spanHigh rest in (byte : bytes, rest')
  _ -> ([], t)

hexByte :: Char -> Char -> Word8
hexByte a b = fromIntegral (16 * digitToInt a + digitToInt b)

-- | The invisible non-ASCII characters of a URL which are never legitimate: any which is raw, & a percent-escaped
-- format or control character. (An escaped space, ASCII or not, is ordinary; private-use & unassigned code points are
-- not judged, since what is 'unassigned' depends on the compiler's Unicode version.)
invisibleCharacters :: T.Text -> String
invisibleCharacters url
  | T.all isAscii url && T.all (/= '%') url = []
  | otherwise = T.unpack $ T.concat $ go url -- OK: the offenders, for an error message
  where
    go t = let (before, s) = T.break (=='%') t
               (bytes, rest) = spanHigh s
           in T.filter isInvisible before :
              if T.null s then [] else
                if null bytes then go' s else
                  either (const "") (T.filter (\c -> isInvisible c && generalCategory c /= Space)) (TE.decodeUtf8' (B.pack bytes)) : go rest
    go' = go . T.drop 1 -- (an ASCII escape, or a stray '%')

-- | Would JavaScript's `decodeURIComponent` throw a `URIError`? It does if a '%' does not begin an escape, or if escaped bytes are not UTF-8.
undecodable :: T.Text -> Bool
undecodable url = case T.break (=='%') url of
  (_, "") -> False
  (_, s)  -> case (spanHigh s, escapedByte s) of
    (([], _), Nothing)        -> True -- a stray '%'
    (([], _), Just (_, rest)) -> undecodable rest
    ((bytes, rest), _)        -> isLeft (TE.decodeUtf8' (B.pack bytes)) || undecodable rest

-- | `(URL, is it undecodable?)`: run by `Test.testAll`.
undecodableTestCases :: [(T.Text, Bool)]
undecodableTestCases =
  [ ("http://jtoomim.org/files/Jau%9Aovec%20-%202012.pdf", True) -- Windows-1250 'š'
  , ("https://example.com/%E2%80", True) -- truncated UTF-8
  , ("https://example.com/%E2a%80%93", True) -- interrupted UTF-8
  , ("https://example.com/%C0%AF", True) -- overlong UTF-8
  , ("https://example.com/%ED%A0%80", True) -- a surrogate
  , ("https://example.com/100%", True), ("https://example.com/100%zz", True), ("https://example.com/100%2", True)
  , ("https://example.com/100%25", False), ("https://example.com/a%2Fb%20c%0A", False)
  , ("https://example.com/Jau%C5%A1ovec", False), ("https://example.com/Jau%c5%a1ovec", False), ("https://example.com/Jaušovec", False)
  , ("https://example.com/%F0%9F%98%80", False), ("/doc/www/misc/%25D0%25BA.html", False), ("", False)
  ]

isInvisible :: Char -> Bool
isInvisible c = not (isAscii c) && generalCategory c `elem` [Control, Format, Space, LineSeparator, ParagraphSeparator]

-- | `(URL, the invisible characters in it)`: run by `Test.testAll`.
invisibleCharactersTestCases :: [(T.Text, String)]
invisibleCharactersTestCases =
  [ ("https://example.com/Jürgen_(x)?q=a%20b%0A#Yūgen", "")
  , ("https://en.wikipedia.org/wiki/193%E2%80%8B9_VFL_Grand_Final", "\x200B") -- zero-width space
  , ("https://en.wikipedia.org/wiki/U.%e2%81%a0S._National_Institutes_of_Health", "\x2060") -- word joiner
  , ("https://example.com/a\x200B\&b\x00AD\&c\x00A0\&d", "\x200B\x00AD\x00A0") -- raw: zero-width space, soft hyphen, no-break space
  , ("https://example.com/Nation%C2%92s/odaxelagnia%E2%80%AC/", "\x0092\x202C") -- a C1 control (Windows-1252 '’'), pop directional formatting
  , ("https://example.com/Jau%9Aovec/%E2%80", "") -- not UTF-8: not characters at all
  , ("\xFEFF/doc/foo.pdf", "\xFEFF")
  , ("https://example.com/2011/%E6%9C%80%E7%B5%82%E8%80%83%E5%AF%9F%E3%80%80%E3%81%86/a%C2%A0b", "") -- escaped ideographic & no-break spaces: legitimate, like '%20'
  ]

-- (The em dash is the 1 visible exception: a raw '—' in a URL is nearly always the typography pass rewriting a '---' or
-- '--' which was part of the URL, & `LinkMetadata.readLinkMetadataSlowAndHarshlyCheck` rejects it as broken. The few real
-- ones (''—All You Zombies—'') therefore stay escaped, so that the check keeps its meaning.)
-- | A non-ASCII character which may stand unescaped in a URL: visible, so neither a space, a control or format character
-- (zero-width joiners, bidirectional marks), a surrogate, a private-use nor an unassigned code point.
isReadable :: Char -> Bool
isReadable c = not (isAscii c) && c /= '—' && generalCategory c `notElem`
  [Control, Format, Surrogate, PrivateUse, NotAssigned, Space, LineSeparator, ParagraphSeparator]

-- | `(input, expected)`: run by `Test.testAll`, which also checks idempotence.
canonicalEscapesTestCases :: [(T.Text, T.Text)]
canonicalEscapesTestCases =
  [ ("https://example.com/J%C3%BCrgen", "https://example.com/Jürgen")
  , ("https://example.com/J%c3%bcrgen", "https://example.com/Jürgen")
  , ("https://example.com/Jürgen", "https://example.com/Jürgen")
  , ("https://www.cs.cmu.edu/%7Eafyshe/a.pdf", "https://www.cs.cmu.edu/~afyshe/a.pdf")
  , ("https://www.google.com/search?q=site%3Agwern%2Enet", "https://www.google.com/search?q=site%3Agwern.net")
  , ("https://example.com/a%2fb%23c%3fd%26e%20f%25", "https://example.com/a%2Fb%23c%3Fd%26e%20f%25") -- reserved: kept, upper-cased
  , ("https://example.com/Foo_%28bar%29", "https://example.com/Foo_%28bar%29") -- '(' is reserved: the host decides
  , ("https://example.com/Foo_(bar)", "https://example.com/Foo_(bar)")
  , ("https://example.com/a%E2%80%93b#Y%C5%ABgen", "https://example.com/a–b#Yūgen")
  , ("https://example.com/a%e2%80%94b", "https://example.com/a%E2%80%94b") -- an em dash stays escaped: raw, it is a typography accident
  , ("https://example.com/a%C2%A0b%E2%80%8Bc", "https://example.com/a%C2%A0b%E2%80%8Bc") -- no-break & zero-width spaces: invisible, kept
  , ("https://example.com/Ju\x0308rgen", "https://example.com/Ju%CC%88rgen") -- decomposed: escaped, not normalized (another resource to a byte-exact server)
  , ("https://example.com/Ju%cc%88rgen", "https://example.com/Ju%CC%88rgen")
  , ("https://example.com/%E0%A4%B9%E0%A4%BF%E0%A4%A8%E0%A5%8D%E0%A4%A6%E0%A5%80", "https://example.com/हिन्दी") -- combining marks in NFC text are ordinary
  , ("https://example.com/Jau%9aovec", "https://example.com/Jau%9Aovec") -- not UTF-8 (Windows-1250): kept
  , ("https://example.com/%E2%80", "https://example.com/%E2%80") -- truncated UTF-8: kept
  , ("https://example.com/100%", "https://example.com/100%") -- a stray '%'
  , ("https://example.com/100%zz", "https://example.com/100%zz")
  , ("/doc/foo.pdf#page=3", "/doc/foo.pdf#page=3")
  , ("HTTPS://Www.Example.COM:8080/Path/File.PDF?Q=A#Frag", "https://www.example.com:8080/Path/File.PDF?Q=A#Frag") -- scheme & host only
  , ("https://User:Pass@Example.com/a", "https://User:Pass@Example.com/a") -- userinfo is case-sensitive: left alone
  , ("/doc/a?u=HTTP://Example.com/", "/doc/a?u=HTTP://Example.com/")
  ]
