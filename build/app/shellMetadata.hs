-- Small command-line entry points used by mvuri and crossref.
module Main where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified LinkArchive
import qualified Metadata.Author
import System.Environment (getArgs)

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["check-archive-url", url] ->
            LinkArchive.checkArchiveImport (T.pack url) -- OK: `getArgs` yields `String`
        ["archive", path, url] ->
            LinkArchive.insertLinkIntoDB (LinkArchive.Imported path) (T.pack url) -- OK: `getArgs` yields `String`
        ["authors"] ->
            TIO.getContents >>= Metadata.Author.authorsUnknownPrint . T.strip
        _ -> fail "Expected archive PATH URL, check-archive-url URL or authors"
