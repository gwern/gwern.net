{-# LANGUAGE OverloadedStrings #-}
-- Small command-line entry points used by mvuri and crossref.
module Main (main) where

import qualified Data.Text as T (pack, strip, unpack)
import qualified Data.Text.IO as TIO (getContents)
import System.Environment (getArgs)

import qualified LinkArchive (checkArchiveImport, insertLinkIntoDB, Addition(Imported))
import LinkArchive.Ref (parseArchiveRef)
import qualified Metadata.Author (authorsUnknownPrint)

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["check-archive-url", url] ->
            LinkArchive.checkArchiveImport (T.pack url) -- OK: `getArgs` yields `String`
        ["archive", path, url] ->
            either (fail . T.unpack) (\ref -> LinkArchive.insertLinkIntoDB (LinkArchive.Imported ref) (T.pack url)) $ -- OK: `getArgs` yields `String`
                parseArchiveRef (T.pack path) -- OK: `getArgs` yields `String`
        ["authors"] ->
            TIO.getContents >>= Metadata.Author.authorsUnknownPrint "" . T.strip
        _ -> fail "Expected archive PATH URL, check-archive-url URL or authors"
