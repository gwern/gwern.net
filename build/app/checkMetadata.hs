module Main where

import Control.Monad (void)

import System.Environment (getArgs)
import LinkMetadata (checkReferenceIDs, readLinkMetadataAndCheck)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> void readLinkMetadataAndCheck
    ["--reference-ids"] -> checkReferenceIDs
    _ -> fail "Usage: checkMetadata [--reference-ids]"
