-- | Counting `String`↔`Text` conversions in Haskell source, for the ratchet in `Test.testRewriteLists` (#24).
--
-- Only real calls are counted: a `T.pack`/`T.unpack` token in code, not one mentioned in a comment or a string literal
-- (the check's own messages name both), nor a longer identifier which begins the same way (`T.packCString`), nor another
-- module's function (`BT.pack`). Only the `T.` qualifier is recognized: it is the one this codebase imports "Data.Text" under.
--
-- A call is /justified/ by a line comment `-- OK: reason` on its line; a marker without a reason does not count as one.
-- The marker covers its whole line, so 2 calls on a marked line are both justified: put a call which is not on its own line.
module SourceScan (backendSources, stringConversions, stringConversionsTestCases, stringConversionsTest) where

import Control.Monad (forM)
import Data.Char (isAlphaNum, isSpace)
import Data.List (isPrefixOf, sort, tails)
import System.Directory (doesDirectoryExist, listDirectory, pathIsSymbolicLink)
import System.FilePath ((</>), takeExtension)

-- Return relative names so a temporary fixture and the real tree use the same
-- discovery logic. Skip generated files, retired scripts and test fixtures.
backendSources :: FilePath -> IO [FilePath]
backendSources root = sort <$> descend ""
  where
    descend dir = do
      names <- listDirectory (root </> dir)
      fmap concat $ forM names $ \name -> do
        let path = dir </> name
            file = root </> path
        link <- pathIsSymbolicLink file
        if link || "." `isPrefixOf` name || name `elem` ["old","test","dist","dist-newstyle"]
          then pure []
          else do
            directory <- doesDirectoryExist file
            if directory then descend path else pure [path | takeExtension name == ".hs"]

-- | `(unmarked, justified)`: the numbers of conversion calls on lines without & with a justification.
stringConversions :: String -> (Int, Int)
stringConversions source = (sum [ n | (n, False) <- perLine ], sum [ n | (n, True) <- perLine ])
  where perLine = [ (calls code, justified comment) | (code, comment) <- codeAndComments source ]

-- A `-- OK: reason` anywhere in the line comment (which begins with its own dashes).
justified :: String -> Bool
justified comment = any (\rest -> "-- OK: " `isPrefixOf` rest && any (not . isSpace) (drop 7 rest)) (tails comment)

-- Calls in a line of code which has had its comments & literals blanked.
calls :: String -> Int
calls code = length [ () | (before, rest) <- zip (' ' : code) (tails code), not (identifier before)
                         , name <- ["T.pack", "T.unpack"], name `isPrefixOf` rest
                         , not (any identifier (take 1 (drop (length name) rest))) ]

identifier :: Char -> Bool
identifier c = isAlphaNum c || c == '_' || c == '\''

-- Each line as (its code, its line comment): string & character literals, and block comments (which nest, & span lines),
-- are replaced by spaces. A lexer for the purpose, not for the language: it knows escapes, string gaps, primes in names,
-- and that `-->` or `|--` is an operator and not a comment.
codeAndComments :: String -> [(String, String)]
codeAndComments = code ' ' [] where
  line done rest = (reverse done, "") : rest
  code :: Char -> String -> String -> [(String, String)]
  code _ done [] = [(reverse done, "") | not (null done)]
  code prev done input@(c:cs) = case input of
    '\n':_                                     -> line done (code ' ' [] cs)
    '"':_                                      -> string (' ':done) cs
    '{':'-':rest                               -> block (1 :: Int) (' ':' ':done) rest
    '-':'-':_ | not (symbol prev), not (any symbol (take 1 (dropWhile (=='-') input)))
                                               -> let (comment, rest) = break (=='\n') input
                                                  in (reverse done, comment) : code ' ' [] (drop 1 rest)
    '\'':'\\':rest | not (identifier prev)     -> let afterEscape = drop 1 (dropWhile (/='\'') (drop 1 rest)) -- '\n', '\'', '\x41'
                                                  in code ' ' (' ':done) afterEscape
    '\'':_:'\'':rest | not (identifier prev)   -> code ' ' (' ':done) rest                                    -- 'a', '"'
    _                                          -> code c (c:done) cs
  string done input = case input of
    []                              -> [(reverse done, "")]
    '"':rest                        -> code ' ' (' ':done) rest
    '\\':c:rest | isSpace c         -> gap done (c:rest)       -- a string gap: backslash, whitespace (& line breaks), backslash
                | otherwise         -> string (' ':done) rest
    '\n':rest                       -> line done (code ' ' [] rest) -- unterminated: do not swallow the rest of the file
    _:rest                          -> string (' ':done) rest
  gap done input = case input of
    []          -> [(reverse done, "")]
    '\\':rest   -> string done rest
    '\n':rest   -> line done (gap [] rest)
    _:rest      -> gap (' ':done) rest
  block n done input = case input of
    []            -> [(reverse done, "")]
    '-':'}':rest  -> if n == 1 then code ' ' (' ':' ':done) rest else block (n-1) (' ':' ':done) rest
    '{':'-':rest  -> block (n+1) (' ':' ':done) rest
    '\n':rest     -> line done (block n [] rest)
    _:rest        -> block n (' ':done) rest
  symbol = (`elem` ("!#$%&*+./<=>?@\\^|-~:" :: String))

-- | `(source, (unmarked, justified))`.
stringConversionsTestCases :: [(String, (Int, Int))]
stringConversionsTestCases =
  [ ("f = T.pack x", (1,0))
  , ("f = T.unpack (T.pack x)", (2,0))                                    -- 2 calls on 1 line
  , ("  where g = T.unpack . h $ T.pack y", (2,0))                        -- indentation, composition
  , ("f=T.pack.show", (1,0))
  , ("f = T.pack x -- OK: a file path", (0,1))
  , ("f = T.unpack (T.pack x) -- OK: `read` is a `String` API", (0,2))    -- a marker covers its line
  , ("f = T.pack x -- OK", (1,0))                                         -- no reason: not a justification
  , ("f = T.pack x -- OK: ", (1,0))
  , ("f = T.pack x -- OK:reason", (1,0))
  , ("f = T.pack x -- fine. -- OK: process argument", (0,1))              -- marker later in the comment
  , ("f = T.pack x -- O(n) OK: 1 item's tags", (1,0))                     -- another lint's marker
  , ("f = T.pack x\ng = T.unpack y -- OK: reason", (1,1))                 -- the marker is for its own line only
  , ("-- f = T.pack x", (0,0))                                            -- comments
  , ("f = x -- was: T.pack x", (0,0))
  , ("{- f = T.pack x -}", (0,0))
  , ("{- a\n   T.pack {- nested T.unpack -}\n   T.pack -} f = T.pack x", (1,0))
  , ("{-# INLINE f #-}\nf = T.unpack", (1,0))
  , ("f = error \"use T.pack, not T.unpack\"", (0,0))                     -- string literals
  , ("f = error (\"-- OK: not a comment\" ++ T.unpack x)", (1,0))         -- a comment marker inside a string
  , ("f = g \"a \\\" T.pack \\\\\" (T.pack x)", (1,0))                    -- escaped quote & backslash
  , ("f = \"a \\\n     \\ T.pack\" ++ T.unpack x", (1,0))                 -- string gap (O(n) OK: not a list difference)
  , ("f = \"{- \" ++ T.pack x ++ \" -}\"", (1,0))                         -- comment brackets inside strings
  , ("f c = c == '\"' || T.pack [c] == \"\\\"\"", (1,0))                  -- a quote as a character literal
  , ("f c = c == '\\'' || g (T.pack [c])", (1,0))
  , ("f x' = T.pack x' -- OK: prime in a name", (0,1))                    -- primes are not character literals
  , ("f' = g' (T.unpack x'') where g' = id", (1,0))
  , ("f = T.packCString x", (0,0))                                        -- a longer identifier
  , ("f = T.unpackCString# x", (0,0))
  , ("f = T.pack' x", (0,0))
  , ("f = BT.pack x ++ ST.unpack y", (0,0))                               -- another module's
  , ("f = Text.pack x", (0,0))                                            -- (only the `T.` qualifier is recognized)
  , ("import qualified Data.Text as T (pack, unpack)", (0,0))
  , ("f = x --> T.pack y", (1,0))                                         -- `-->` is an operator, not a comment
  , ("f = x |-- T.pack y", (1,0))
  , ("f = x --- T.pack y", (0,0))                                         -- 3 dashes are a comment
  , ("f = map T.pack xs\n\n\ng = fmap T.unpack ys -- OK: reason\n", (1,1))
  , ("", (0,0))
  ]

-- | The failing test-cases, as `(source, expected, actual)`; empty is a pass.
stringConversionsTest :: [(String, (Int, Int), (Int, Int))]
stringConversionsTest = [ (source, expected, actual) | (source, expected) <- stringConversionsTestCases
                                                    , let actual = stringConversions source, actual /= expected ]
