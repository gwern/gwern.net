{-# LANGUAGE OverloadedStrings #-}
-- | The threaded commands, in 1 executable: see `Dispatch`.
module Main (main) where

import qualified Command.ChangeMetadata (main)
import qualified Command.ChangeTag (main)
import qualified Command.GenerateLinkBibliography (main)
import qualified Command.GenerateSimilarLinks (main)
import qualified Command.LinkExtractor (main)
import qualified Command.LinkSuggester (main)
import qualified Command.LinkTitler (main)
import qualified Command.RedirectGuesser (main)
import qualified Command.SiteLint (main)
import qualified Command.SuggestTags (main)
import qualified GenerateBacklinks (main)
import qualified GenerateDirectory (main)
import Dispatch (dispatch)

main :: IO ()
main = dispatch
  [ ("changeMetadata",           Command.ChangeMetadata.main)
  , ("changeTag",                Command.ChangeTag.main)
  , ("generateBacklinks",        GenerateBacklinks.main)
  , ("generateDirectory",        GenerateDirectory.main)
  , ("generateLinkBibliography", Command.GenerateLinkBibliography.main)
  , ("generateSimilarLinks",     Command.GenerateSimilarLinks.main)
  , ("linkExtractor",            Command.LinkExtractor.main)
  , ("linkSuggester",            Command.LinkSuggester.main)
  , ("linkTitler",               Command.LinkTitler.main)
  , ("redirectGuesser",          Command.RedirectGuesser.main)
  , ("site-lint",                Command.SiteLint.main)
  , ("suggest-tags",             Command.SuggestTags.main)
  ]
