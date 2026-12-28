{-# LANGUAGE OverloadedStrings #-}
-- dependencies: libghc-pandoc-dev

-- usage: 'linkExtractor [--print-filenames] [file]'; prints out a newline-delimited list of hyperlinks found in
-- targeted Pandoc Markdown .md files (or simple Pandoc-readable HTML .html files) when parsed.
-- Local anchor links are rewritten assuming Gwern.net-style paths of Markdown .md files (ie. a link like `[discriminator ranking](#discriminator-ranking)` in ~/wiki/face.md will be parsed to `/face#discriminator-ranking`). Interwiki links are rewritten to their full URLs.
--
-- If no filename arguments, link-extractor will instead read stdin as Markdown and attempt to parse that instead (falling back to HTML if no URLs are parsed).
-- This makes it easy to pipe in arbitrary sections of pages or annotations, such as `$ xclip -o | linkExtractor`.
--
-- Hyperlinks are not necessarily to the WWW but can be internal or interwiki hyperlinks (eg.
-- '/local/file.pdf' or '!W').
-- This reads multiple files and processes them one by one, so is not parallelized, but you can parallelize it at the process level with eg. `parallel --max-args=500 --jobs 30` to use 30 cores, more or less.

module Command.LinkExtractor (main) where

import Control.Monad (unless)
import Data.List (isSuffixOf)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Text as T (isPrefixOf, pack, unlines)
import qualified Data.Text.IO as TIO (getContents, putStr, putStrLn, readFile)
import System.Directory (canonicalizePath, doesFileExist, makeAbsolute)
import System.Environment (getArgs)
import System.FilePath (isRelative, makeRelative, normalise, splitDirectories, takeBaseName)

import LinkMetadataTypes (markdownRoute)
import Query (extractLinks)

import qualified Config.Misc as C (root)

data Labels = Plain | WithFilename
data Input = Stdin | Files Labels (NonEmpty FilePath)

parseInput :: [String] -> Input
parseInput ("--print-filenames":xs) = files WithFilename xs
parseInput xs = files Plain xs

files :: Labels -> [FilePath] -> Input
files _ [] = Stdin -- There is no filename to prefix on piped input.
files labels (f:fs) = Files labels (f :| fs)

main :: IO ()
main = do
  input <- parseInput <$> getArgs
  case input of
    Stdin -> do
      text <- TIO.getContents
      let links = extractLinks True text
      mapM_ TIO.putStrLn (if null links then extractLinks False text else links)
    Files labels paths -> mapM_ (printURLs labels) paths

-- Use the same route as Hakyll for Markdown under the wiki, including
-- paths supplied from a subdirectory. Never expose an absolute local path
-- in a standalone document's self-links. Preserve HTML basename behavior.
selfRoute :: FilePath -> IO FilePath
selfRoute file
  | ".md" `isSuffixOf` file = do
      absolute <- if ".." `elem` splitDirectories file then canonicalizePath file else makeAbsolute file
      let relative = makeRelative C.root (normalise absolute)
      -- A portable checkout may also supply site-relative names from
      -- its own root. Do not turn ../ paths into public routes.
      let supplied = normalise file
      pure $ if isRelative relative then markdownRoute relative
             else if isRelative supplied && length (splitDirectories supplied) > 1 &&
                     ".." `notElem` splitDirectories supplied
                  then markdownRoute supplied
                  else takeBaseName file
  | otherwise = pure (takeBaseName file)

printURLs :: Labels -> FilePath -> IO ()
printURLs labels file = do
  exists <- doesFileExist file
  unless exists $ ioError $ userError ("File does not exist: " ++ file)
  input <- TIO.readFile file
  route <- selfRoute file
  let selfPrefix = "/" <> T.pack route -- OK: file name
      label = case labels of
        Plain -> ""
        WithFilename -> T.pack file <> ":" -- OK: file name
      render u = label <> (if "#" `T.isPrefixOf` u then selfPrefix <> u else u)
  TIO.putStr $ T.unlines $ map render (extractLinks (".md" `isSuffixOf` file) input)
