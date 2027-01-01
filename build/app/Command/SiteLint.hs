{-# LANGUAGE OverloadedStrings #-}
-- Checks & chores which `sync.sh` used to run through `ghci -e`/`runghc`, spending most of their time interpreting the
-- parsers of the GTX & backlinks databases. They share 1 executable because each statically-linked one is ~200MB.
--
-- Run from the wiki root: `site-lint COMMAND [ARGS]`. Findings go to stdout, 1 per line, & no findings means no output,
-- so that `sync.sh` can filter them by line.
module Command.SiteLint (main) where

import qualified Data.Text as T (intercalate, justifyLeft, unpack, Text)
import qualified Data.Text.IO as TIO (hPutStrLn, putStrLn)
import Numeric.Natural (Natural)
import System.Exit (exitFailure)
import System.IO (stderr)

import Boundary (getArgsT)
import Columns (printLists)
import LinkBacklink (readBacklinksDB, suggestAnchorsToSplitOut)
import LinkIcon (linkIconPrioritize)
import LinkLive (linkLivePrioritize, linkLiveTestHeaders, linkLiveTestHeadersBad)
import LinkMetadata (readLinkMetadata)
import LinkMetadataTypes (metadataRows)
import LinkPrioritize (linkPrioritize)
import Metadata.Author (authorsUnlinked)
import MissingFiles (missingFiles)
import Paragraph (warnParagraphizeGTX)
import Path (pathText)
import Utils (tshow)
import XOfTheDay (aotd, qotd, sitePrioritize, sotd)

-- name, description, action (`Nothing` if it was given the wrong arguments)
type Command = (T.Text, T.Text, [T.Text] -> Maybe (IO ()))

commands :: [Command]
commands =
  [ ("annotation-of-the-day", "pick & write the next annotation-of-the-day", none (readLinkMetadata >>= aotd))
  , ("quote-of-the-day",      "pick & write the next quote-of-the-day", none qotd)
  , ("site-of-the-day",       "pick & write the next site-of-the-day", none sotd)
  , ("anchors",               "popular page sections which could be split out into pages", none (suggestAnchorsToSplitOut >>= counts))
  , ("authors-unlinked",      "authors without a bio link, by weighted frequency", none (authorsUnlinked <$> readLinkMetadata <*> readBacklinksDB >>= counts))
  , ("columns",               "FILE…: files with long lists which could be multi-column", Just . mapM_ (printLists True . T.unpack)) -- OK: file paths
  , ("link-icons",            "domains which could use a link-icon", none (linkIconPrioritize >>= counts))
  , ("link-live",             "domains needing live-link testing (also adds a test-case to /lorem-link)", none (linkLivePrioritize >>= counts))
  , ("link-live-good",        "fetch the whitelisted live links; do they still work?", none linkLiveTestHeaders)
  , ("link-live-bad",         "fetch the blacklisted live links; do any work now?", none linkLiveTestHeadersBad)
  , ("links",                 "[N]: the N most-used links without a good annotation (default: all)", linkPrioritize)
  , ("missing-files",         "PAGE…: local links in these pages & all annotations whose file does not exist", Just . missingFiles . map T.unpack) -- OK: file paths
  , ("paragraphs",            "GTX-FILE: annotations which need to be split into paragraphs", one (warnParagraphizeGTX . T.unpack)) -- OK: a file path
  , ("sites",                 "candidates for site-of-the-day", none (sitePrioritize >>= mapM_ TIO.putStrLn))
  , ("titles",                "every annotation, as 'URL : title : authors'", none titles)
  ]
  where none action args = if null args then Just action else Nothing
        one action args = case args of { [x] -> Just (action x); _ -> Nothing }

counts :: [(Natural, T.Text)] -> IO ()
counts = mapM_ (\(n,x) -> TIO.putStrLn (tshow n <> " " <> x))

titles :: IO ()
titles = do md <- readLinkMetadata
            mapM_ (\(url,(title,authors,_,_,_,_,_)) -> TIO.putStrLn (pathText url <> " : " <> title <> " : " <> authors)) $ metadataRows md

main :: IO ()
main = do
  args <- getArgsT
  case args of
    ["--help"] -> TIO.putStrLn usage
    (name:rest) | (action:_) <- [a | (n,_,command) <- commands, n == name, Just a <- [command rest]] -> action
    _ -> TIO.hPutStrLn stderr usage >> exitFailure

usage :: T.Text
usage = T.intercalate "\n" $ "Usage (from the wiki root): site-lint COMMAND [ARGS]" :
          [ "  " <> T.justifyLeft 23 ' ' name <> description | (name,description,_) <- commands ]
