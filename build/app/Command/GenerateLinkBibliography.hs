module Command.GenerateLinkBibliography (main) where

import System.Environment (getArgs)

import LinkArchive (readArchiveMetadata)
import LinkBibliography (writeBibliographies)
import LinkMetadata (readLinkMetadata)

main :: IO ()
main = do args <- getArgs
          rebuild <- case args of
            [] -> return False
            ["--rebuild"] -> return True
            _ -> fail "Usage: generateLinkBibliography [--rebuild]"
          md <- readLinkMetadata
          am <- readArchiveMetadata
          writeBibliographies rebuild am md
