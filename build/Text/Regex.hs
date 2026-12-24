{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -fno-warn-name-shadowing #-}

------
-- GWERN.NET: VENDORED FROM <https://hackage.haskell.org/package/regex-compat-tdfa-0.95.1.4/docs/src/Text-Regex.html> DUE TO CABAL DEPENDENCY VERSIONING PROBLEMS
------

-----------------------------------------------------------------------------
-- |
-- Module      :  Text.Regex
-- Copyright   :  (c) Chris Kuklewicz 2006, (c) shelarcy 2012, derived from (c) The University of Glasgow 2001
-- License     :  BSD-style (see the file LICENSE)
--
-- Maintainer  :  libraries@haskell.org
-- Stability   :  experimental
-- Portability :  non-portable (regex-base needs MPTC+FD)
--
-- Regular expression matching.  Uses the POSIX regular expression
-- interface in "Text.Regex.TDFA".
--
---------------------------------------------------------------------------

--
-- Modified by Chris Kuklewicz to be a thin layer over the regex-posix
-- package, and moved into a regex-compat package.
-- Gwern.net: on `Data.Text` only; the `String` functions (`matchRegex`, `subRegex`, `splitRegex`) are deleted.
--
module Text.Regex (
    -- * Regular expressions
    Regex,
    mkRegex,
    mkRegexWithOpts,
    Template,
    compileTemplate,
    subRegexTemplate,
    matchTestT
  ) where

import Data.Array (Array, bounds, inRange, (!))
import Text.Regex.Base(RegexMaker(makeRegexOpts),defaultCompOpt,defaultExecOpt,RegexLike(matchAll,matchTest))
import Text.Regex.TDFA(Regex,caseSensitive,multiline,newSyntax)
import Text.Regex.TDFA.Text () -- instances: compiling a `Regex` from, & matching it against, `Data.Text`
import Data.Char (digitToInt, isDigit)
import qualified Data.Text as T (Text, breakOn, concat, drop, empty, foldl', null, span, stripPrefix, take)

-- | Makes a regular expression with the default options (multi-line,
-- case-sensitive).  The syntax of regular expressions is
-- otherwise that of @egrep@ (ie. POSIX \"extended\" regular
-- expressions).
mkRegex :: T.Text -> Regex
mkRegex = makeRegexOpts opt defaultExecOpt
  where opt = defaultCompOpt { newSyntax = True, multiline = True }

-- | Makes a regular expression, where the multi-line and
-- case-sensitive options can be changed from the default settings.
mkRegexWithOpts
   :: T.Text  -- ^ The regular expression to compile
   -> Bool    -- ^ 'True' @\<=>@ @\'^\'@ and @\'$\'@ match the beginning and
              -- end of individual lines respectively, and @\'.\'@ does /not/
              -- match the newline character.
   -> Bool    -- ^ 'True' @\<=>@ matching is case-sensitive
   -> Regex   -- ^ Returns: the compiled regular expression

mkRegexWithOpts s single_line case_sensitive
  = let opt = defaultCompOpt
                { multiline    = single_line
                , caseSensitive = case_sensitive
                , newSyntax     = True }
    in makeRegexOpts opt defaultExecOpt s

-- The grammar supplies a nonempty run of digits. Reading straight into Int
-- could silently wrap an invalid reference into a different, valid group.
groupNumber :: T.Text -> Int
groupNumber digits
  | n <= toInteger (maxBound :: Int) = fromInteger n
  | otherwise = error $ "Regex group number too large: " ++ show digits
 where n = T.foldl' (\acc c -> acc * 10 + toInteger (digitToInt c)) 0 digits :: Integer

capture :: Array Int a -> Int -> a
capture groups i
  | inRange (bounds groups) i = groups ! i
  | otherwise = error $ "Unknown regex group " ++ show i ++ " in match with bounds " ++ show (bounds groups)

-- Match offsets on `Text` are in characters (not bytes).

-- | A replacement string, parsed once: literal text interleaved with references to match groups (0 = the entire match).
type Template = [Either T.Text Int]

-- | Parse a replacement string: @\\N@ (a backslash & 1 or more digits) refers to group N, @\\\\@ (2 backslashes) is a
-- literal backslash, and anything else (including a backslash followed by another character) is literal.
compileTemplate :: T.Text -> Template
compileTemplate = go ""
  where go :: T.Text -> T.Text -> Template
        go literal t
          | T.null rest                                   = flush (literal <> before) []
          | Just rest' <- T.stripPrefix "\\\\" rest       = go (literal <> before <> "\\") rest'
          | not (T.null digits)                           = flush (literal <> before) (Right (groupNumber digits) : go "" afterDigits)
          | otherwise                                     = go (literal <> before <> "\\") (T.drop 1 rest)
          where (before, rest) = T.breakOn "\\" t
                (digits, afterDigits) = T.span isDigit (T.drop 1 rest)
        flush literal template = if T.null literal then template else Left literal : template

-- | Replace every match, with a pre-parsed replacement. It keeps the quirks of the original `subRegex`: an empty input is
-- returned as-is (even if the regex matches the empty string), and matching stops once the end of the input has been consumed
-- (so a second, empty, match at the very end is not replaced).
subRegexTemplate :: Regex -> Template -> T.Text -> T.Text
subRegexTemplate regexp template inp
  | T.null inp = inp
  -- Fast path: most rules do not match most strings, and merely testing for a match (no capture groups to track) is several
  -- times cheaper than `matchAll` discovering that there are none. No match ⇒ `matchAll` is `[]` ⇒ the input, unchanged.
  | not (matchTest regexp inp) = inp
  | otherwise  = T.concat (go 0 inp (matchAll regexp inp))
  where go _ str []     = [str]
        go i str (m:ms) =
          let (off,len) = m ! 0
              i'        = off+len
              pre       = T.take (off-i) str
              str'      = T.drop (i'-i) str
              -- extract groups relative to the unconsumed remainder (cheap), instead of from the start of the input:
              group x   = let (goff,glen) = capture m x in if goff < 0 then T.empty else T.take glen (T.drop (goff-i) str)
              expanded  = map (either id group) template
          in if T.null str' then pre : expanded
             else pre : expanded ++ go i' str' ms

-- | Does the regex match anywhere in the `Text`? (No capture groups are tracked, so this is the cheapest question to ask.)
matchTestT :: Regex -> T.Text -> Bool
matchTestT = matchTest
