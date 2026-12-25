{-# LANGUAGE OverloadedStrings #-}
-- Checks & chores which `sync.sh` used to run through `ghci -e`/`runghc`, spending most of their time interpreting the
-- parsers of the GTX & backlinks databases. They share 1 executable because each statically-linked one is ~200MB.
--
-- Run from the wiki root: `site-lint COMMAND [ARGS]`. Findings go to stdout, 1 per line, & no findings means no output,
-- so that `sync.sh` can filter them by line.
module Main (main) where

import Data.List (intercalate)
import qualified Data.Map.Strict as M (toList)
import qualified Data.Text as T (Text)
import qualified Data.Text.IO as TIO (putStrLn)
import Numeric.Natural (Natural)
import System.Environment (getArgs)
import System.Exit (die)

import Columns (printLists)
import LinkBacklink (suggestAnchorsToSplitOut)
import LinkIcon (linkIconPrioritize)
import LinkLive (linkLivePrioritize, linkLiveTestHeaders, linkLiveTestHeadersBad)
import LinkMetadata (readLinkMetadata)
import LinkPrioritize (linkPrioritize)
import Metadata.Author (authorBrowseTopN)
import Paragraph (warnParagraphizeGTX)
import Utils (tshow)
import XOfTheDay (aotd, qotd, sitePrioritize, sotd)

-- name, description, action (`Nothing` if it was given the wrong arguments)
type Command = (String, String, [String] -> Maybe (IO ()))

commands :: [Command]
commands =
  [ ("annotation-of-the-day", "pick & write the next annotation-of-the-day", none (readLinkMetadata >>= aotd))
  , ("quote-of-the-day",      "pick & write the next quote-of-the-day", none qotd)
  , ("site-of-the-day",       "pick & write the next site-of-the-day", none sotd)
  , ("anchors",               "popular page sections which could be split out into pages", none (suggestAnchorsToSplitOut >>= counts))
  , ("authors-browse",        "open web searches for the top 4 authors without a bio link", none (readLinkMetadata >>= \md -> authorBrowseTopN md 4))
  , ("columns",               "FILE…: files with long lists which could be multi-column", Just . mapM_ (printLists True))
  , ("link-icons",            "domains which could use a link-icon", none (linkIconPrioritize >>= counts))
  , ("link-live",             "domains needing live-link testing (also adds a test-case to /lorem-link)", none (linkLivePrioritize >>= counts))
  , ("link-live-good",        "fetch the whitelisted live links; do they still work?", none linkLiveTestHeaders)
  , ("link-live-bad",         "fetch the blacklisted live links; do any work now?", none linkLiveTestHeadersBad)
  , ("links",                 "[N]: the N most-used links without a good annotation (default: all)", linkPrioritize)
  , ("paragraphs",            "GTX-FILE: annotations which need to be split into paragraphs", one warnParagraphizeGTX)
  , ("sites",                 "candidates for site-of-the-day", none (sitePrioritize >>= mapM_ TIO.putStrLn))
  , ("titles",                "every annotation, as 'URL : title : authors'", none titles)
  ]
  where none action args = if null args then Just action else Nothing
        one action args = case args of { [x] -> Just (action x); _ -> Nothing }

counts :: [(Natural, T.Text)] -> IO ()
counts = mapM_ (\(n,x) -> TIO.putStrLn (tshow n <> " " <> x))

titles :: IO ()
titles = do md <- readLinkMetadata
            mapM_ (\(url,(title,authors,_,_,_,_,_)) -> TIO.putStrLn (url <> " : " <> title <> " : " <> authors)) $ M.toList md

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--help"] -> putStrLn usage
    (name:rest) | (action:_) <- [a | (n,_,command) <- commands, n == name, Just a <- [command rest]] -> action
    _ -> die usage

usage :: String
usage = intercalate "\n" $ "Usage (from the wiki root): site-lint COMMAND [ARGS]" :
          [ "  " ++ name ++ replicate (23 - length name) ' ' ++ description | (name,description,_) <- commands ]
