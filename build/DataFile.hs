{-# LANGUAGE OverloadedStrings #-}
-- | Large config tables, kept as `.tsv` files beside the `Config.*` module which documents & exports them, rather than as
-- Haskell lists: past a few thousand entries, GHC compiles a list slowly & then not at all ("Trying to allocate more than
-- 129024 bytes", <https://gitlab.haskell.org/ghc/ghc/issues/4505>; `Config.Interwiki` hit this when profiled, 2026-12-28).
-- Being read at runtime, they can also be edited without recompiling anything.
--
-- Format: 1 entry per line, fields separated by 1 tab. Blank lines & lines starting with @#@ are skipped; a last field
-- starting with @# @ is a comment (so URLs may contain @#@). Anything else malformed is a fatal error naming the line:
-- a silently dropped rule would be much harder to notice.
module DataFile (loadTSV, parseTSV) where

import qualified Data.ByteString as B (readFile)
import qualified Data.Text as T (isPrefixOf, lines, null, splitOn, strip, Text)
import Data.Text.Encoding (decodeUtf8') -- not `TIO.readFile`, which depends on the locale
import System.Directory (doesFileExist)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.User (getEffectiveUserID, getUserEntryForID, homeDirectory)

-- | The rows of a table in `static/build/`, each of exactly the given number of fields. Pure, so that a config value stays a
-- plain constant for its callers; bind it to a top-level @NOINLINE@ name, to read the file once per run.
loadTSV :: Int -> FilePath -> [[T.Text]]
loadTSV arity file = unsafePerformIO $ do
  home  <- homeDirectory <$> (getUserEntryForID =<< getEffectiveUserID) -- not `$HOME` (`Config.Misc.root`), which many tests point at an empty temporary directory
  path  <- locate ["static/build/" ++ file, file, home ++ "/wiki/static/build/" ++ file]
  bytes <- B.readFile path
  either (\e -> error ("DataFile.loadTSV: " ++ path ++ ": " ++ e)) return $
    either (Left . show) (parseTSV arity) (decodeUtf8' bytes)
  where
    -- the checkout which we are run in (its root, or `static/build/`) comes before `~/wiki/`, for tests in another worktree:
    locate []     = error $ "DataFile.loadTSV: cannot find " ++ file ++ " from the current directory or ~/wiki/static/build/"
    locate (p:ps) = do exists <- doesFileExist p
                       if exists then return p else locate ps
{-# NOINLINE loadTSV #-}

parseTSV :: Int -> T.Text -> Either String [[T.Text]]
parseTSV arity = fmap concat . traverse row . zip [1 :: Int ..] . T.lines
  where
    row (n, line)
      | T.null line || "#" `T.isPrefixOf` line = Right []
      | length fields /= arity = Left $ "line " ++ show n ++ ": expected " ++ show arity ++ " tab-separated field(s), got " ++ show fields
      | any (\f -> T.null f || T.strip f /= f) fields = Left $ "line " ++ show n ++ ": empty field, or stray whitespace: " ++ show fields
      | otherwise = Right [fields]
      where fields = case break ("# " `T.isPrefixOf`) (T.splitOn "\t" line) of
                       (fs, [_]) -> fs
                       _         -> T.splitOn "\t" line
