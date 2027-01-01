{-# LANGUAGE OverloadedStrings #-}
-- | Counting `String`↔`Text` conversions in Haskell source, for the ratchet in `Test.testRewriteLists` (#24).
--
-- Only real calls are counted: a `T.pack`/`T.unpack` token in code, not one mentioned in a comment or a string literal
-- (the check's own messages name both), nor a longer identifier which begins the same way (`T.packCString`), nor another
-- module's function (`BT.pack`). Only the `T.` qualifier is recognized: it is the one this codebase imports "Data.Text" under.
--
-- A call is /justified/ by a line comment `-- OK: reason` on its line; a marker without a reason does not count as one.
-- The marker covers its whole line, so 2 calls on a marked line are both justified: put a call which is not on its own line.
module SourceScan (backendSources, messageFunctionsTest, messageFunctionsUnknown, originGrowth, originUses, stringConversions, stringConversionsTest,
                   stringGrowth, stringUses, suffixGrowth) where

import Control.Monad (forM)
import Data.Char (isAlpha, isAlphaNum, isSpace, isUpper)
import Data.List (isPrefixOf, sort)
import qualified Data.Map.Strict as M (findWithDefault, fromList, keys, Map)
import qualified Data.Text as T (any, break, breakOnAll, concat, count, drop, dropWhile, elem, isInfixOf, isPrefixOf, last, length, lines, null, replace,
                                 singleton, strip, stripPrefix, stripStart, take, takeEnd, takeWhile, uncons, Text)
import System.Directory (doesDirectoryExist, listDirectory, pathIsSymbolicLink)
import System.FilePath (takeExtension, (</>))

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
stringConversions :: T.Text -> (Int, Int)
stringConversions source = (sum [ n | (n, False) <- perLine ], sum [ n | (n, True) <- perLine ])
  where perLine = [ (sum (map (`occurrences` code) ["T.pack", "T.unpack"]), justified comment) | (code, comment) <- codeAndComments source ]

-- | What counting conversions cannot see: code written on `String` throughout, & bytes unpacked into one (as Latin-1).
-- Counts the name `String` (type or constructor, but not the usual error type `Either String`) & `Char8`'s `unpack`.
stringUses :: T.Text -> Int
stringUses source = sum [ occurrences name (T.replace "Either String" "Either" (T.replace "Data.String" "Data" code))
                        | (code, _) <- codeAndComments source, name <- ["String", "C8.unpack", "B8.unpack", "Char8.unpack"] ]

-- | The files which use `String` more than `stringCeilings` permits, `(file, ceiling, uses)`; & those which no longer need
-- their entry (0 uses, or deleted).
stringGrowth :: [(FilePath, T.Text)] -> ([(FilePath, Int, Int)], [FilePath])
stringGrowth sources = growth stringCeilings [ (file, stringUses source) | (file, source) <- sources, file /= "Boundary.hs" ]

growth :: M.Map FilePath Int -> [(FilePath, Int)] -> ([(FilePath, Int, Int)], [FilePath])
growth ceilings uses = ( [ (file, ceiling', n) | (file, n) <- uses, let ceiling' = M.findWithDefault 0 file ceilings, n > ceiling' ]
                       , [ file | file <- M.keys ceilings, M.findWithDefault 0 file (M.fromList uses) == 0 ] )

-- | Literals which are only this site's origin ("https://gwern.net/"): nearly always there to be cut from a link or compared
-- with one, by code which respells URLs its own way instead of using `Metadata.LinkKey.toKey` or `RepoFile` (#26).
originUses :: T.Text -> Int
originUses source = sum [ count line - count comment | (line, (_, comment)) <- zip (T.lines source) (codeAndComments source) ]
  where count t = sum [ T.count ("\"" <> scheme <> "//gwern.net" <> slash <> "\"") t | scheme <- ["https:", "http:", ""], slash <- ["", "/"] ]

-- | As `stringGrowth`, for `originUses`. The modules which define the spelling are exempt.
originGrowth :: [(FilePath, T.Text)] -> ([(FilePath, Int, Int)], [FilePath])
originGrowth sources = growth originCeilings [ (file, originUses source) | (file, source) <- sources, file `notElem` ["Metadata/URLCruft.hs", "SourceScan.hs"] ]

-- | Lines which cut something at a '#' or '?': mostly code looking for a URL's fragment or query by hand, which is easy to get
-- wrong & should use `URLParts` (#26). The others cut `Foo#bar` author disambiguations, or a `String`: hence the ceilings.
-- (A mere test for a leading '#' is fine, & not counted.)
suffixUses :: T.Text -> Int
suffixUses source = length [ () | (line, (code, _)) <- zip (T.lines source) (codeAndComments source)
                                , any ((> 0) . (`occurrences` code)) ["takeWhile", "dropWhile", "break", "breakOn", "breakOnEnd", "span", "splitOn"]
                                , any (`T.isInfixOf` line) ["'#'", "'?'", "\"#\"", "\"?\"", "\"?#\"", "\"#?\""] ]

-- | As `stringGrowth`, for `suffixUses`.
suffixGrowth :: [(FilePath, T.Text)] -> ([(FilePath, Int, Int)], [FilePath])
suffixGrowth sources = growth suffixCeilings [ (file, suffixUses source) | (file, source) <- sources, file `notElem` ["URLParts.hs", "SourceScan.hs"] ]

-- | The calls of `Utils.logError` & co. which name a function that their file does not define at top level (eg. since renamed):
-- `(line number, function)`. A name which is not a literal on the same line as the call is not checked.
messageFunctionsUnknown :: T.Text -> [(Int, T.Text)]
messageFunctionsUnknown source = [ (n, name) | (n, line, (code, _)) <- zip3 [1..] sourceLines (codeAndComments source)
                                             , call <- ["logError", "logWarning", "logInfo", "traceWarning"], occurrences call code > 0
                                             , (_, rest) <- T.breakOnAll call line
                                             , Just literal <- [T.stripPrefix "\"" (T.stripStart (dropTopic (T.stripStart (T.drop (T.length call) rest))))]
                                             , let name = T.takeWhile (/= '"') literal, not (any (defines name) sourceLines) ]
  where sourceLines = T.lines source
        dropTopic t = if T.any isUpper (T.take 1 t) then T.dropWhile isAlpha t else t -- (`logInfo` has none)
        defines name line = case T.stripPrefix name line of
          Just rest -> not (T.null name) && not (T.any identifier (T.take 1 rest))
          Nothing   -> False

-- | The failing test-cases, as `(source, expected, actual)`; empty is a pass.
messageFunctionsTest :: [(T.Text, [(Int, T.Text)], [(Int, T.Text)])]
messageFunctionsTest = [ (source, expected, actual) | (source, expected) <- cases, let actual = messageFunctionsUnknown source, actual /= expected ]
  where cases = [ ("foo :: IO ()\nfoo = logError File \"foo\" \"x\" []", [])
                , ("foo = when b (logWarning File \"bar\" \"x\" [])", [(1,"bar")])
                , ("foo' = logInfo \"foo\" \"x\" []", [(1,"foo")])                       -- a prefix of another name
                , ("foo = a\n  where bar = traceWarning File \"bar\" \"x\" []", [(2,"bar")])   -- top-level names only
                , ("foo = f (logError File \"foo\" \"x\" []) (logError Url \"bar\" \"x\" [])", [(1,"bar")])
                , ("-- logError File \"bar\" \"x\" []\nfoo = logError File name \"x\" []", []) ]

-- A `-- OK: reason` anywhere in the line comment (which begins with its own dashes).
justified :: T.Text -> Bool
justified comment = or [ not (T.null (T.strip (T.drop 7 rest))) | (_, rest) <- T.breakOnAll "-- OK: " comment ]

-- Uses of a name in a line of code which has had its comments & literals blanked: whole identifiers only.
occurrences :: T.Text -> T.Text -> Int
occurrences name code = length [ () | (before, rest) <- T.breakOnAll name code
                                    , not (T.any identifier (T.takeEnd 1 before))
                                    , not (T.any identifier (T.take 1 (T.drop (T.length name) rest))) ]

identifier :: Char -> Bool
identifier c = isAlphaNum c || c == '_' || c == '\''

-- Each line as (its code, its line comment): string & character literals, and block comments (which nest, & span lines),
-- are replaced by a space. A lexer for the purpose, not for the language: it knows escapes, string gaps, primes in names,
-- and that `-->` or `|--` is an operator and not a comment.
data Piece = Code T.Text | Comment T.Text | LineBreak

codeAndComments :: T.Text -> [(T.Text, T.Text)]
codeAndComments = gather . code ' ' where
  gather pieces = case break isLineBreak pieces of
    (line, rest) -> (T.concat [ t | Code t <- line ], T.concat [ t | Comment t <- line ]) : if null rest then [] else gather (drop 1 rest)
  isLineBreak piece = case piece of LineBreak -> True; _ -> False
  blank = Code " "
  -- (`prev` is the character before the input: is a quote a prime, or a dash part of an operator?)
  code :: Char -> T.Text -> [Piece]
  code prev input = case T.uncons input of
    Nothing                                           -> []
    Just ('\n', rest)                                 -> LineBreak : code ' ' rest
    Just ('"', rest)                                  -> blank : string rest
    Just ('{', _) | Just rest <- T.stripPrefix "{-" input -> blank : block (1 :: Int) rest
    Just ('-', _) | "--" `T.isPrefixOf` input, not (symbol prev), not (T.any symbol (T.take 1 (T.dropWhile (=='-') input)))
                                                      -> let (comment, rest) = T.break (=='\n') input in Comment comment : code ' ' rest
    Just ('\'', rest) | not (identifier prev)
                      , Just rest' <- characterLiteral rest -> blank : code ' ' rest'
    Just (c, rest) | special c                        -> Code (T.singleton c) : code c rest
    _                                                 -> let (plain, rest) = T.break special input in Code plain : code (T.last plain) rest
  special c = c `T.elem` "\n\"{-'"
  characterLiteral t = case T.uncons t of
    Just ('\\', escape) -> Just (T.drop 1 (T.dropWhile (/='\'') (T.drop 1 escape))) -- '\n', '\'', '\x41'
    Just (_, rest)      -> T.stripPrefix "'" rest                                  -- 'a', '"'
    Nothing             -> Nothing
  string input = let rest = T.dropWhile (not . (`T.elem` "\"\\\n")) input in case T.uncons rest of
    Nothing         -> []
    Just ('"', t)   -> code ' ' t
    Just ('\\', t) | T.any isSpace (T.take 1 t) -> gap t     -- a string gap: backslash, whitespace (& line breaks), backslash
                   | otherwise                  -> string (T.drop 1 t)
    Just (_, t)     -> LineBreak : code ' ' t                 -- unterminated: do not swallow the rest of the file
  gap input = let rest = T.dropWhile (not . (`T.elem` "\\\n")) input in case T.uncons rest of
    Nothing        -> []
    Just ('\\', t) -> string t
    Just (_, t)    -> LineBreak : gap t
  block n input = case T.uncons input of
    Nothing                                         -> []
    Just ('\n', t)                                  -> LineBreak : block n t
    _ | Just t <- T.stripPrefix "-}" input          -> if n == 1 then blank : code ' ' t else block (n-1) t
      | Just t <- T.stripPrefix "{-" input          -> block (n+1) t
      | otherwise                                   -> block n (T.dropWhile (not . (`T.elem` "\n-{")) (T.drop 1 input))
  symbol = (`T.elem` "!#$%&*+./<=>?@\\^|-~:")

-- | `(source, (unmarked, justified))`.
stringConversionsTestCases :: [(T.Text, (Int, Int))]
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
stringConversionsTest :: [(T.Text, (Int, Int), (Int, Int))]
stringConversionsTest = [ (source, expected, actual) | (source, expected) <- stringConversionsTestCases
                                                    , let actual = stringConversions source, actual /= expected ]

-- | The `originUses` which remain: lower a number when its file improves, & delete it at 0.
originCeilings :: M.Map FilePath Int
originCeilings = M.fromList
  [ ("Annotation/Gwernnet.hs",3), ("GenerateBacklinks.hs",1), ("Image.hs",5), ("LinkID.hs",1), ("LinkLive.hs",2)
  , ("LinkMetadata.hs",3), ("LinkMetadataTypes.hs",2), ("Metadata/Edit.hs",3), ("Metadata/Format.hs",2), ("Metadata/TagEdit.hs",2)
  , ("RedirectGuesser.hs",3), ("app/Command/LinkSuggester.hs",1), ("app/MissingFiles.hs",1)
  ]

-- | The `suffixUses` which remain: lower a number when its file improves, & delete it at 0.
suffixCeilings :: M.Map FilePath Int
suffixCeilings = M.fromList
  [ ("LinkID.hs",1), ("Metadata/Author.hs",3), ("RedirectGuesser.hs",3), ("app/Command/EssayDates.hs",1) ]

-- | The `String` uses which remain (`stringUses`): a file may drop below its number but not exceed it, & a new file gets none.
-- Lower a number when its file improves & delete it at 0; raise one only for a library which demands `String`.
stringCeilings :: M.Map FilePath Int
stringCeilings = M.fromList
  [ ("Annotation/Video.hs",18), ("Blog.hs",1), ("Config/LinkMetadata.hs",1), ("Config/Misc.hs",1)
  , ("Config/XOfTheDay.hs",1), ("Count.hs",2), ("Cycle.hs",1), ("GenerateSimilar.hs",8)
  , ("GenerateSimilar/Limits.hs",1), ("Inflation.hs",1), ("LinkBacklink.hs",1)
  , ("LinkID.hs",1), ("LinkIcon.hs",1), ("Metadata/Calendar.hs",1), ("Metadata/Corrupt.hs",3)
  , ("Metadata/Date.hs",1), ("Metadata/Edit.hs",1), ("Metadata/Format.hs",8), ("Metadata/URLEscape.hs",2)
  , ("Page.hs",47), ("PageHeader.hs",1), ("PageMetadata.hs",1), ("RedirectGuesser.hs",46)
  , ("ShowParser.hs",4), ("Test.hs",4), ("Typography.hs",6), ("Unique.hs",2)
  , ("Utils.hs",9), ("app/GTXRecords.hs",1), ("app/Command/ChangeMetadata.hs",5)
  , ("app/Command/EssayDates.hs",1), ("app/Command/GenerateSimilarLinks.hs",1), ("app/Command/LinkExtractor.hs",1), ("app/Command/LinkTitler.hs",1)
  , ("app/Command/RedirectGuesser.hs",14), ("duplicatequotesitefinder.hs",2), ("rename.hs",2)
  ]
