{-# LANGUAGE OverloadedStrings #-}
{- Metadata.URLEscape: the one spelling of a URL's percent-escapes (#26).

'J%C3%BCrgen', 'J%c3%bcrgen' & 'Jürgen', or '%7Efoo' & '~foo', name 1 resource under several keys. The rule (RFC 3986 §6.2.2,
with non-ASCII text in its readable IRI form, as browsers display it & Pandoc writes it):

- an escape of an unreserved character (ASCII letters, digits, '-', '.', '_', '~') is decoded;
- a run of escapes which is valid UTF-8 for visible non-ASCII characters is decoded. (TODO: also put non-ASCII text in NFC,
  so that a composed & a decomposed 'é' are 1 spelling. That needs a normalization package which the bare-`ghc` builds
  of the sync & tests can see; none of theirs has one, & no key is unnormalized as of 2026-12.)
- every other escape is kept, with upper-case hex: it stands for a reserved character ('%2F', '%23', '%3F', '%26', '%20'…),
  a control or space character, or bytes which are not UTF-8, & decoding it would change what the URL names or break it.

A raw reserved character is likewise left as it is: whether '(' & '%28' are the same resource is up to the host (for
Wikipedia, `WikipediaURL` decides). Idempotent. Imports only libraries, so that any module may use it. -}
module Metadata.URLEscape (canonicalEscapes, isReadable, canonicalEscapesTestCases) where

import qualified Data.ByteString as B (pack)
import Data.Char (GeneralCategory(..), chr, digitToInt, generalCategory, intToDigit, isAscii, isAsciiLower, isAsciiUpper, isDigit, isHexDigit, toUpper)
import qualified Data.Text as T (Text, all, pack, unpack)
import qualified Data.Text.Encoding as TE (decodeUtf8')
import Data.Word (Word8)

canonicalEscapes :: T.Text -> T.Text
canonicalEscapes url
  | T.all (\c -> isAscii c && c /= '%') url = url
  | otherwise = T.pack $ go $ T.unpack url -- OK: a scan over escaped bytes, which are not characters until decoded
  where
    go :: String -> String
    go s@('%':a:b:rest)
      | isHexDigit a && isHexDigit b =
          let byte = hexByte a b
          in if byte >= 0x80 then highRun s
             else let c = chr (fromIntegral byte) in if unreserved c then c : go rest else '%' : toUpper a : toUpper b : go rest
    go (c:rest) = c : go rest
    go [] = []
    -- a maximal run of escaped non-ASCII bytes: text, if it is UTF-8 for readable characters; else kept (in upper case)
    highRun s = let (bytes, rest) = spanHigh s
                in case TE.decodeUtf8' (B.pack bytes) of
                     Right t | T.all isReadable t -> T.unpack t ++ go rest -- OK: decoded bytes rejoin the scan
                     _ -> concatMap escape bytes ++ go rest
    spanHigh :: String -> ([Word8], String)
    spanHigh ('%':a:b:rest) | isHexDigit a && isHexDigit b, let byte = hexByte a b, byte >= 0x80 =
      let (bytes, rest') = spanHigh rest in (byte : bytes, rest')
    spanHigh rest = ([], rest)
    hexByte a b = fromIntegral (16 * digitToInt a + digitToInt b) :: Word8
    escape byte = ['%', toUpper (intToDigit (fromIntegral byte `div` 16)), toUpper (intToDigit (fromIntegral byte `mod` 16))]
    unreserved c = isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-._~" :: String)

-- | A non-ASCII character which may stand unescaped in a URL: visible, so neither a space, a control or format character
-- (zero-width joiners, bidirectional marks), a surrogate, a private-use nor an unassigned code point.
isReadable :: Char -> Bool
isReadable c = not (isAscii c) && generalCategory c `notElem`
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
  , ("https://example.com/a%E2%80%94b#Y%C5%ABgen", "https://example.com/a—b#Yūgen")
  , ("https://example.com/a%C2%A0b%E2%80%8Bc", "https://example.com/a%C2%A0b%E2%80%8Bc") -- no-break & zero-width spaces: invisible, kept
  , ("https://example.com/Jau%9aovec", "https://example.com/Jau%9Aovec") -- not UTF-8 (Windows-1250): kept
  , ("https://example.com/%E2%80", "https://example.com/%E2%80") -- truncated UTF-8: kept
  , ("https://example.com/100%", "https://example.com/100%") -- a stray '%'
  , ("https://example.com/100%zz", "https://example.com/100%zz")
  , ("/doc/foo.pdf#page=3", "/doc/foo.pdf#page=3")
  ]
