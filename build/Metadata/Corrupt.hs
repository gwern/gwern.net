{-# LANGUAGE OverloadedStrings #-}
{- Metadata.Corrupt: characters which are never deliberate in the site's own text (essays & metadata).

The site uses many invisible characters on purpose: no-break, thin & hair spaces, zero-width spaces & word joiners to
steer line-breaking, joiners inside emoji, invisible operators in converted math. These are not judged here (but none
may be in a URL: `Metadata.URLEscape.invisibleCharacters`). What is left is damage from a scrape, paste or bad decoding:

- control characters: C0 other than tab & newline, DEL, & C1. A C1 control is nearly always Windows-1252 read as
  Latin-1 ('Lloyd\x92s' for 'Lloyd’s', '\x93private regime\x94'), or the tail of doubly-decoded UTF-8 ('â€\x9d');
- bidirectional controls (marks, embeddings, overrides, isolates): copied from app-store & video titles, they are
  invisible, break string matching ('\x200E\&Challenges' is not 'Challenges'), & can reorder the text shown;
- a byte-order mark, line & paragraph separators, tag characters;
- U+FFFD, which is what a decoder leaves where the real character was lost.

Checked by `lintMarkdown` (each essay's source, in every sync) & `Test.testAll` (every field of every GTX record).
Imports only libraries. -}
module Metadata.Corrupt (corruptCharacters, corruptLines, isCorrupt, corruptCharactersTestCases) where

import Data.Char (isControl, ord)
import qualified Data.Text as T (Text, any, filter, lines, unpack)

isCorrupt :: Char -> Bool
isCorrupt c = (isControl c && c /= '\n' && c /= '\t') -- C0, DEL, C1
  || o == 0x200E || o == 0x200F || o == 0x061C || (o >= 0x202A && o <= 0x202E) || (o >= 0x2066 && o <= 0x2069) -- bidirectional controls
  || o == 0xFEFF || o == 0x2028 || o == 0x2029 || o == 0xFFFD
  || (o >= 0xE0000 && o <= 0xE007F) -- tag characters
  where o = ord c

corruptCharacters :: T.Text -> String
corruptCharacters t = if T.any isCorrupt t then T.unpack (T.filter isCorrupt t) else [] -- OK: the offenders, for an error message

-- | `(line number, offenders)` of each line with any.
corruptLines :: T.Text -> [(Int, String)]
corruptLines t = if not (T.any isCorrupt t) then [] else
  [(n, bad) | (n, line) <- zip [1..] (T.lines t), let bad = corruptCharacters line, not (null bad)]

-- | `(text, the corrupt characters in it)`: run by `Test.testAll`.
corruptCharactersTestCases :: [(T.Text, String)]
corruptCharactersTestCases =
  [ ("Plain text,\twith a tab\n& a newline; caf\233, \8220quotes\8221, 1\8201\&000, a\160\&b, zero\8203width, U.\8288S., \129335\8205\9794\65039.", "")
  , ("Lloyd\8217s as a \147private regime\148", "\147\148")
  , ("\226\8364\339Messing with the mind\226\8364\157", "\157")
  , ("\8206Challenges and Solutions", "\8206")
  , ("\8234FelineMusicYey\8236", "\8234\8236")
  , ("\65279# Title\r\n", "\65279\r")
  , ("la prune de Cyth\65533re\8232", "\65533\8232")
  ]
