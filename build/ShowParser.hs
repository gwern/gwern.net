-- | Fast parsing of our `show`n databases (metadata/backlinks.hs, metadata/archive.hs): values built from lists, tuples, string
-- literals, & a few constructors, written out by `Text.Show.Pretty.ppShow`.
-- `Read` parses these correctly but extremely slowly, through `String`: `readMaybe` took ~15s on the 18MB backlinks database &
-- ~2s on the archive database, on every run of every tool which uses them; these parsers take ~0.3s & ~0.1s.
-- They accept exactly the layout we write (any whitespace between tokens); on anything else they return `Nothing`, & callers
-- fall back to `readMaybe`, so nothing which `Read` accepted is ever rejected.
module ShowParser (list, natural, pair, parseAll, pathLit, ppValue, string, symbol, vString, vText, word, Value(Con, Integer, List, Neg, Tuple)) where

import Data.Char (isAlphaNum)
import qualified Data.Text as T (break, drop, null, pack, stripPrefix, stripStart, take, uncons, unpack, Text)
import qualified Data.Text.Read as TR (decimal)
import Text.Read (readMaybe)

import Text.Show.Pretty (valToStr, Value(Con, Integer, List, Neg, String, Tuple))

import Path (parsePath, Path)

-- * Writing
--
-- `ppShow x` is `show x`, re-parsed by pretty-show into its `Value` tree, & then laid out. Building the `Value` directly skips
-- the show & re-parse, which is most of the time (backlinks.hs: 11s → 2s), and gives byte-for-byte the same file, since the
-- layout is done by the same code on the same tree.

-- | Lay out a `Value` exactly as `ppShow` would lay out the Haskell value it describes.
ppValue :: Value -> T.Text
ppValue = T.pack . valToStr -- OK: pretty-show is a `String` API

-- | A string literal.
vText :: T.Text -> Value
vText = vString . T.unpack -- OK: pretty-show is a `String` API
vString :: String -> Value
vString = String . show

-- * Reading

-- | Consume a prefix of the input (after any whitespace), returning a value & the rest; `Nothing` if it does not match.
type Parser a = T.Text -> Maybe (a, T.Text)

-- | Run a parser on a whole input: only trailing whitespace may remain.
parseAll :: Parser a -> T.Text -> Maybe a
parseAll p input = case p input of
                     Just (x, rest) | T.null (T.stripStart rest) -> Just x
                     _                                           -> Nothing

-- | 1 punctuation character: `[`, `(`, `,` etc.
symbol :: Char -> T.Text -> Maybe T.Text
symbol c t = case T.uncons (T.stripStart t) of
               Just (c', rest) | c == c' -> Just rest
               _                         -> Nothing

-- | A constructor name such as `Left` or `Nothing` (which must not run on into a longer identifier).
word :: T.Text -> T.Text -> Maybe T.Text
word w t = case T.stripPrefix w (T.stripStart t) of
             Just rest | maybe True (not . isAlphaNum . fst) (T.uncons rest) -> Just rest
             _                                                              -> Nothing

-- | A string literal. One with no backslash is sliced out of the input; one with escapes is handed to `read`, so all of
-- Haskell's escapes are understood.
string :: Parser T.Text
string t = do afterQuote <- symbol '"' t
              let (plain, rest) = T.break (\c -> c == '"' || c == '\\') afterQuote
              case T.uncons rest of
                Just ('"', rest') -> Just (plain, rest')
                Just _            -> do n <- literalLength 0 afterQuote
                                        s <- readMaybe ('"' : T.unpack (T.take n afterQuote) ++ "\"") :: Maybe String -- OK: `read` is a `String` API
                                        Just (T.pack s, T.drop (n+1) afterQuote) -- OK: (as above)
                Nothing           -> Nothing
  where -- length of the literal's body, up to its closing quote (a backslash always escapes the character after it):
        literalLength :: Int -> T.Text -> Maybe Int
        literalLength n u = case T.uncons u of
                              Nothing         -> Nothing
                              Just ('"', _)   -> Just n
                              Just ('\\', u') -> literalLength (n+2) (T.drop 1 u')
                              Just (_, u')    -> literalLength (n+1) u'

-- | The literal of a URL, which is never empty.
pathLit :: Parser Path
pathLit t = do (text, rest) <- string t
               target <- parsePath text
               Just (target, rest)

-- | A non-negative integer literal. (A negative one is `show`n in parentheses, & is left to the `readMaybe` fallback.)
natural :: Parser Integer
natural t = case TR.decimal (T.stripStart t) of
              Right (n, rest) -> Just (n, rest)
              Left _          -> Nothing

pair :: Parser a -> Parser b -> Parser (a,b)
pair pa pb t = do (a, t2) <- pa =<< symbol '(' t
                  (b, t3) <- pb =<< symbol ',' t2
                  t4      <- symbol ')' t3
                  Just ((a,b), t4)

list :: Parser a -> Parser [a]
list p t = do t1 <- symbol '[' t
              case symbol ']' t1 of
                Just rest -> Just ([], rest)
                Nothing   -> items [] t1
  where items acc u = do (x, u') <- p u
                         case symbol ',' u' of
                           Just u'' -> items (x:acc) u''
                           Nothing  -> do rest <- symbol ']' u'
                                          Just (reverse (x:acc), rest)
