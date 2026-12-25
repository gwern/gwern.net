{-# LANGUAGE OverloadedStrings #-}
-- From the wiki root, print JSON Lines for manual review. Never embed,
-- mutate metadata or interpret similarity as a probability.
module Command.SuggestTags (main) where

import Control.Monad (forM_, unless)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (die)
import Boundary (fileT)
import Config.GenerateSimilar (embeddingsPath)
import GenerateSimilar (readEmbeddingsPath)
import GenerateSimilar.TagSuggestions (Evidence(..), preparePool, queries, suggest)
import LinkMetadata (readLinkMetadata)

main :: IO ()
main = do
  args <- map fileT <$> getArgs
  let usage = "Usage from the wiki root: suggest-tags [URL ...] (default: all eligible untagged queries)"
  if args == ["--help"] then putStrLn usage else do
    local <- (&&) <$> doesFileExist "metadata/me.gtx" <*> doesFileExist embeddingsPath
    unless (local && not (any ("-" `T.isPrefixOf`) args)) $ die usage
    pool <- preparePool <$> readLinkMetadata <*> readEmbeddingsPath embeddingsPath
    let eligible = queries pool
        evidence (Evidence tag hits) = object ["tag" .= tag, "support" .=
          [object ["url" .= path, "distance" .= distance] | (path,distance) <- hits]]
    forM_ (if null args then M.keys eligible else args) $ \p -> do
      let report = case M.lookup p eligible of
            Nothing -> ["eligible" .= False]
            Just q -> ["eligible" .= True, "suggestions" .= map evidence (suggest pool q)]
      BL.putStrLn $ encode $ object ("url" .= p : report)
