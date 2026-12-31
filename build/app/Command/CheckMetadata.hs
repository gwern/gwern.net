module Command.CheckMetadata (main) where

import Control.Monad (void)
import qualified Data.Text as T (unpack)
import System.Directory (getXdgDirectory, XdgDirectory(XdgCache))
import System.Environment (getArgs)
import System.Exit (exitWith)
import System.Process (rawSystem)

import LinkBibliography (checkEssayAnchors)
import LinkMetadata (checkReferenceIDs, readLinkMetadataAndCheck)

import Config.LinkID (affiliationAnchors)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> void readLinkMetadataAndCheck
    ["--reference-ids"] -> do
      md <- checkReferenceIDs
      cache <- getXdgDirectory XdgCache "gwernnet/essay-anchors"
      checkEssayAnchors cache md
    -- The checker reads the rendered page list on stdin. Share the site's
    -- affiliation vocabulary without parsing Haskell source in Python.
    ["--pdf-fragments"] -> rawSystem "python3"
      (["-B", "static/build/pdf_fragments.py"] ++ map T.unpack affiliationAnchors) >>= exitWith -- OK: argv
    _ -> fail "Usage: checkMetadata [--reference-ids|--pdf-fragments]"
