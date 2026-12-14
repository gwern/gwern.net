{-# LANGUAGE OverloadedStrings #-}
module Annotation.OpenReview where

import qualified Data.Text as T (concat, intercalate, lines, unlines, unpack, replace)
import System.Exit (ExitCode(ExitFailure))
import Data.FileStore.Utils (runShellCommand)

import LinkMetadataTypes (Metadata, MetadataItem, Failure(..), Path)
import Metadata.Format (cleanAbstractsHTML, trimTitle, checkURL)
import Metadata.Author (cleanAuthors)

import Utils (outputText, trim, printRed)
import Paragraph (processParagraphizer)

import Annotation.Arxiv (processArxivAbstract)

openreview :: Metadata -> Path -> IO (Either Failure (Path, MetadataItem))
openreview md p =
               do checkURL p
                  let p' = T.replace "/pdf?id=" "/forum?id=" p
                  (status,_,bs) <- runShellCommand "./" Nothing "openReviewAbstract.sh" [T.unpack p']
                  case status of
                      ExitFailure _ -> printRed ("OpenReview download failed: " ++ T.unpack p) >> return (Left Permanent)
                      _ -> do
                             let results = T.lines $ outputText bs
                             case results of
                               (title:author:date:tldr:desc:keywords) -> do
                                    let keywords'
                                           | null keywords || keywords == [""] = ""
                                           | length keywords > 1 =
                                             T.unlines (init keywords) <> "\n<!-- [Keywords: " <> last keywords <> "] -->"
                                           | otherwise = "<!-- [Keywords: " <> T.concat keywords <> "] -->"
                                    let tldr' = cleanAbstractsHTML $ processArxivAbstract tldr
                                    let desc' = cleanAbstractsHTML $ processArxivAbstract desc
                                    abstract <- processParagraphizer md p' $ cleanAbstractsHTML $ processArxivAbstract keywords'
                                    let abstractCombined = trim $ T.intercalate "\n" [tldr', desc', abstract]
                                    return $ Right (p, (trimTitle title, cleanAuthors $ trim author, date, "", [], [],
                                                        -- due to pseudo-LaTeX
                                                          abstractCombined))
                               _ -> printRed ("OpenReview failed to parse enough metadata fields? " ++ T.unpack (T.unlines results)) >> return (Left Permanent)
