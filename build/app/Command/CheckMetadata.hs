module Command.CheckMetadata where

import Control.Monad (void)

import System.Environment (getArgs)
import System.Exit (exitWith)
import System.Process (rawSystem)
import qualified Data.Text as T
import Config.LinkID (affiliationAnchors)
import LinkMetadata (checkReferenceIDs, readLinkMetadataAndCheck)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> void readLinkMetadataAndCheck
    ["--reference-ids"] -> checkReferenceIDs
    -- The checker reads the rendered page list on stdin. Share the site's
    -- affiliation vocabulary without parsing Haskell source in Python.
    ["--pdf-fragments"] -> rawSystem "python3"
      (["-B", "static/build/pdf_fragments.py"] ++ map T.unpack affiliationAnchors) >>= exitWith -- OK: argv
    _ -> fail "Usage: checkMetadata [--reference-ids|--pdf-fragments]"
