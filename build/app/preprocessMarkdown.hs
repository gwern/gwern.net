{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Monad (unless, void)
import qualified Data.Text as T (pack, replace, unpack, isInfixOf)
import qualified Data.Text.IO as TIO (getContents)

import Text.Pandoc (def, runPure, readerExtensions, readMarkdown, writeHtml5String, Pandoc)

import LinkMetadata (cleanAbstractsHTML)
import Interwiki (convertInterwikiLinks, isWPArticle, isWPDisambig)
import qualified GenerateSimilar as GS (singleShotRecommendations)
import Utils (markdownExtensions, replace, safeHtmlWriterOptions, sed)
import qualified Config.Misc as C (cd)
import Query (extractURLs)

main :: IO ()
main = do originalMarkdown <- TIO.getContents

          let pandocCleanEither = runPure $ do
                pandoc      <- readMarkdown def{readerExtensions=markdownExtensions} originalMarkdown
                let pandoc'  = convertInterwikiLinks pandoc
                return pandoc'
          case pandocCleanEither of
            Left       e           -> error $ show e ++ ": " ++ show originalMarkdown
            Right      pandocClean ->
              do void $ checkWP pandocClean
                 let clean = runPure $ writeHtml5String safeHtmlWriterOptions pandocClean
                 let html = case clean of
                       Left       e -> error $ show e ++ ": " ++ show originalMarkdown
                       Right output -> T.unpack $ cleanAbstractsHTML output
                 putStrLn $ replace " class=\"link-live\"" "" html

                 -- guarantee we are in the right working directory to read the various metadata databases for extracting recommendations from:
                 C.cd

                 matchList <- GS.singleShotRecommendations (T.pack html)
                 unless (matchList == "") $ putStrLn $ "<div class=\"aux-links-append see-also-append collapse\">\n\n<p><strong>See Also</strong>:</p>\n\n" ++
                   T.unpack (T.replace "'" "’" $ sed "'(.*)'" "‘\\1’" $ sed "<span>(.*)</span>" "\\1" matchList) ++
                   "\n</div>"

-- Quickly validate Wikipedia links in a newly-processed annotation, to avoid finding out much later that an assumed article or redirect didn't exist:
checkWP :: Pandoc -> IO ()
checkWP p = do let links = filter ("wikipedia.org"`T.isInfixOf`) $ extractURLs p
               mapM_ (isWPArticle True) links
               mapM_ isWPDisambig links
