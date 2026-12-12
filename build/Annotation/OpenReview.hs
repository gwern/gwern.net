{-# LANGUAGE OverloadedStrings #-}
module Annotation.OpenReview where

import qualified Data.Text as T (intercalate, pack, unpack)
import System.Exit (ExitCode(ExitFailure))
import qualified Data.ByteString.Lazy.UTF8 as U (toString) -- TODO: why doesn't using U.toString fix the Unicode problems?
import Data.FileStore.Utils (runShellCommand)

import LinkMetadataTypes (Metadata, MetadataItem, Failure(..), Path)
import Metadata.Format (cleanAbstractsHTML, trimTitle, checkURL)
import Metadata.Author (cleanAuthors)

import Utils (replaceT, trimT, printRed)
import Paragraph (processParagraphizer)

import Annotation.Arxiv (processArxivAbstract)

openreview :: Metadata -> Path -> IO (Either Failure (Path, MetadataItem))
openreview md p =
               do checkURL p
                  let p' = replaceT "/pdf?id=" "/forum?id=" p
                  (status,_,bs) <- runShellCommand "./" Nothing "openReviewAbstract.sh" [T.unpack p']
                  case status of
                      ExitFailure _ -> printRed ("OpenReview download failed: " ++ T.unpack p) >> return (Left Permanent)
                      _ -> do
                             let results = lines $ U.toString bs
                             case results of
                               (title:author:date:tldr:desc:keywords) -> do
                                    let keywords'
                                           | null keywords || keywords == [""] = ""
                                           | length keywords > 1 =
                                             unlines (init keywords) ++ "\n<!-- [Keywords: " ++ last keywords ++ "] -->"
                                           | otherwise = "<!-- [Keywords: " ++ concat keywords ++ "] -->"
                                    let tldr' = cleanAbstractsHTML $ processArxivAbstract $ T.pack tldr
                                    let desc' = cleanAbstractsHTML $ processArxivAbstract $ T.pack desc
                                    abstract <- processParagraphizer md p' $ cleanAbstractsHTML $ processArxivAbstract $ T.pack keywords'
                                    let abstractCombined = trimT $ T.intercalate "\n" [tldr', desc', abstract]
                                    return $ Right (p, (trimTitle $ T.pack title, cleanAuthors $ trimT $ T.pack author, T.pack date, "", [], [],
                                                        -- due to pseudo-LaTeX
                                                          abstractCombined))
                               _ -> printRed ("OpenReview failed to parse enough metadata fields? " ++ unlines results) >> return (Left Permanent)
