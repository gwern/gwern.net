{-# LANGUAGE OverloadedStrings #-}
module Command.PreprocessMarkdown (main) where

import Control.Monad (unless, void)
import qualified Data.Text as T (isInfixOf, replace)
import qualified Data.Text.IO as TIO (getContents, putStrLn)

import Text.Pandoc (def, readerExtensions, readMarkdown, runPure, writeHtml5String, Pandoc)

import qualified GenerateSimilar as GS (singleShotRecommendations)
import Interwiki (convertInterwikiLinks, isWPArticle, isWPDisambig)
import LinkMetadata (cleanAbstractsHTML)
import Paragraph (unwrapInlineLists)
import Query (extractURLs)
import Utils (markdownExtensions, safeHtmlWriterOptions, sed)

import qualified Config.Misc as C (cd)

main :: IO ()
main = do originalMarkdown <- TIO.getContents

          let pandocCleanEither = runPure $ do
                pandoc      <- readMarkdown def{readerExtensions=markdownExtensions} originalMarkdown
                let pandoc'  = convertInterwikiLinks $ unwrapInlineLists pandoc
                return pandoc'
          case pandocCleanEither of
            Left       e           -> error $ show e ++ ": " ++ show originalMarkdown
            Right      pandocClean ->
              do void $ checkWP pandocClean
                 let clean = runPure $ writeHtml5String safeHtmlWriterOptions pandocClean
                 let html = case clean of
                       Left       e -> error $ show e ++ ": " ++ show originalMarkdown
                       Right output -> cleanAbstractsHTML output
                 TIO.putStrLn $ T.replace " class=\"link-live\"" "" html

                 -- guarantee we are in the right working directory to read the various metadata databases for extracting recommendations from:
                 C.cd

                 matchList <- GS.singleShotRecommendations html
                 unless (matchList == "") $ TIO.putStrLn $ "<div class=\"aux-links-append see-also-append collapse\">\n\n<p><strong>See Also</strong>:</p>\n\n" <>
                   T.replace "'" "’" (sed "'(.*)'" "‘\\1’" $ sed "<span>(.*)</span>" "\\1" matchList) <>
                   "\n</div>"

-- Quickly validate Wikipedia links in a newly-processed annotation, to avoid finding out much later that an assumed article or redirect didn't exist:
checkWP :: Pandoc -> IO ()
checkWP p = do let links = filter ("wikipedia.org"`T.isInfixOf`) $ extractURLs p
               mapM_ (isWPArticle True) links
               mapM_ isWPDisambig links
