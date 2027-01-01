{-# LANGUAGE OverloadedStrings #-}
-- | What every helper which classifies, respells, or opens a link makes of the same awkward inputs (#26).
-- The expected answers are test/fixtures/site-paths.tsv, 1 row per input & 1 column per helper, so that a change
-- to any of them is a visible 1-line diff, & so that disagreements between helpers can be read off a row.
-- '!' is a fatal `error`, '-' is `Nothing`/not a file. To regenerate after an intended change (from `static/`):
-- > cabal run tests -- site-path-tests --print > test/fixtures/site-paths.tsv
module SitePathTest (main) where

import Control.Exception (evaluate, try, SomeException)
import Control.Monad (unless)
import qualified Data.Text as T (intercalate, length, lines, pack, unlines, Text)
import qualified Data.Text.IO as TIO (putStr, readFile)
import System.Directory (doesFileExist)
import System.Environment (getArgs)

import Image (canonicalImagePath)
import LinkBibliography (essaySourcePath)
import LinkMetadata (localSizeFile)
import LinkMetadataTypes (isPagePath)
import Metadata.Format (preferredSource)
import Metadata.LinkKey (pageOf, pageText, toKey)
import Metadata.URLCruft (canonicalURL)
import Metadata.URLKey (invalidURL)
import Path (parsePath)
import PathLiteral ()
import RepoFile (repoFilePath, siteImageFile, sitePathToFile, RepoFile)
import URLParts (joinURL, splitURL, urlPartsTestCases)
import Utils (isLocal, tshow)

columns :: [(T.Text, T.Text -> T.Text)]
columns =
  [ ("isLocal",        tshow . isLocal)
  , ("isPagePath",     tshow . isPagePath)
  , ("invalidURL",     tshow . invalidURL)
  , ("canonicalURL",   canonicalURL)
  , ("preferredSource", preferredSource)
  , ("page",           pageText . pageOf . toKey)
  , ("canonicalImagePath", canonicalImagePath)
  , ("file",           maybe "-" file . sitePathToFile)
  , ("sizeFile",       maybe "-" (either (("essay:" <>) . file) (("file:" <>) . file)) . (localSizeFile =<<) . parsePath)
  , ("imageFile",      maybe "-" file . siteImageFile)
  , ("essaySource",    file . essaySourcePath) ]
  where file = T.pack . repoFilePath :: RepoFile -> T.Text

inputs :: [T.Text]
inputs =
  [ -- essays
    "/", "/index", "/gpt-3", "/gpt-3#", "/gpt-3#prompts", "/gpt-3#section-1.5", "/gpt-3?x=1.5", "/gpt-3?x=1.5#a.b", "/gpt-3/", "/gpt-3.md", "/gpt-3.5"
  , "/doc/ai/index", "/doc/ai/", "/doc/personal/2011-gwern-yourmorals.org/index", "/newsletter/2022/01#fiction"
    -- files
  , "/doc/a.pdf", "/doc/a.pdf#", "/doc/a.pdf#page=3", "/doc/a.pdf?v=1#page=2", "/doc/a.pdf#page=3&org=x", "/doc/a.b/c.pdf#x.y", "/doc/a.pdf##b"
  , "/doc/a%20b.png", "/doc/hash%23name.png#openai", "/doc/percent%2523.png", "/doc/na%C3%AFve.png", "/doc/na\239ve.png", "/doc/plot.svg#view", "/doc/plot.svg?v=1"
  , "/metadata/thumbnail/530px/%252Fdoc%252Fai%252Fa.png", "/static/build/sync", "/static/build/foo.unknown", "/doc/www/example.org/abc.pdf#page=6"
    -- not in canonical form, or not a site path
  , "doc/a.pdf", "./doc/a.pdf", "../doc/a.pdf", "/./doc/a.pdf", "/doc/../a.pdf", "/doc//a.pdf", "//example.org/a.png", "//gwern.net/doc/a.png", "///doc/a.pdf"
  , "https://gwern.net", "https://gwern.net/", "https://gwern.net/doc/a.pdf#page=3", "http://gwern.net/gpt-3", "https://www.gwern.net/gpt-3", "https://gwern.net.example.com/x"
  , "#top", "", "/doc/a b.pdf", "/ref/smith-2020", "/blog/2025/good-ai-samples"
    -- elsewhere
  , "https://example.org/a.png#b", "https://example.org/a.png?w=2", "HTTPS://Example.ORG/A", "https://en.wikipedia.org/wiki/J%C3%BCrgen", "https://example.org/?u=/doc/a.pdf"
  , "mailto:gwern@gwern.net", "irc://irc.libera.chat/x" ]

table :: IO T.Text
table = do
  rows <- mapM (\u -> (tshow u :) <$> mapM (cell u . snd) columns) inputs
  pure $ T.unlines $ map (T.intercalate "\t") (("input" : map fst columns) : rows)
  where cell u f = either failed id <$> try (let r = f u in evaluate (T.length r) >> pure r)
        failed :: SomeException -> T.Text
        failed _ = "!"

main :: IO ()
main = do
  let misread = [(url, parts, splitURL url) | (url, parts) <- urlPartsTestCases, splitURL url /= parts]
      lossy   = [url | url <- inputs ++ map fst urlPartsTestCases, joinURL (splitURL url) /= url]
  unless (null misread && null lossy) $ error $ "SitePathTest: URLParts: " ++ show (misread, lossy)
  actual <- table
  args <- getArgs
  if args == ["--print"] then TIO.putStr actual else do
    let candidates = ["build/test/fixtures/site-paths.tsv", "test/fixtures/site-paths.tsv", "static/build/test/fixtures/site-paths.tsv"]
    found <- mapM doesFileExist candidates
    expected <- case [file | (file, True) <- zip candidates found] of
      file:_ -> TIO.readFile file
      []     -> error "SitePathTest: cannot find site-paths.tsv"
    let changed = [(e, a) | (e, a) <- zip (T.lines expected) (T.lines actual), e /= a]
    unless (expected == actual) $ error $ "SitePathTest: path handling changed; (expected, actual): " ++ show changed
