{-# LANGUAGE OverloadedStrings #-}
-- The archive is part of an old-style paper's identity. A version belongs
-- to the API request, while query parameters and fragments belong to neither.
module Metadata.Arxiv (arxivDOI, checkArxivDOI, parseArxiv, ArxivId) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Char (isAsciiLower, isDigit)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T (all, breakOn, breakOnEnd, drop, dropEnd, isPrefixOf, isSuffixOf, length, null, splitOn, stripPrefix, stripSuffix, take,
                                 toLower, uncons, Text)

import URLParts (dropSuffix)

data ArxivId = Legacy T.Text T.Text | Modern T.Text deriving (Eq, Show)

parseArxiv :: T.Text -> Maybe (ArxivId, T.Text)
parseArxiv url = do
  hostPath <- T.stripPrefix "https://" url <|> T.stripPrefix "http://" url
  path <- T.stripPrefix "arxiv.org/" hostPath <|> T.stripPrefix "www.arxiv.org/" hostPath
  let (kind,rest) = T.breakOn "/" path
      name = dropSuffix (T.drop 1 rest)
      -- Older GTX links sometimes attach &org= directly to a PDF.
      -- Recognize this specific form without accepting arbitrary suffixes.
      pdf = case T.breakOn "&org=" name of
        (file,org) | ".pdf" `T.isSuffixOf` file && T.length org > 5 -> file
        _ -> name
      request = if kind == "pdf" then fromMaybe pdf (T.stripSuffix ".pdf" pdf) else name
      (prefix,number) = T.breakOnEnd "/" request
      (ident,version) = T.breakOn "v" number
      month = T.take 2 (T.drop 2 ident)
      digits n t = T.length t == n && T.all isDigit t
  guard (kind `elem` ["abs","pdf","html"] && month >= "01" && month <= "12")
  guard (T.null version || case T.uncons (T.drop 1 version) of
           Just (d,ds) -> d /= '0' && isDigit d && T.all isDigit ds
           Nothing -> False)
  paper <- if T.null prefix then do
      let (ym,serial) = T.breakOn "." ident
      guard (digits 4 ym && T.length serial `elem` [5,6] && T.all isDigit (T.drop 1 serial))
      pure (Modern ident)
    else do
      let archive = T.dropEnd 1 prefix
      guard (digits 7 ident && all (\p -> not (T.null p) && T.all isAsciiLower p) (T.splitOn "-" archive))
      pure (Legacy archive ident)
  pure (paper,request)

arxivDOI :: ArxivId -> T.Text
arxivDOI paper = "10.48550/arXiv." <> case paper of
  Legacy archive serial -> archive <> "/" <> serial
  Modern serial -> serial

-- A journal DOI need not resemble the arXiv URL. A discrepancy between
-- two arXiv identities requires review: either field could be wrong.
checkArxivDOI :: T.Text -> Maybe T.Text -> Either T.Text ()
checkArxivDOI url (Just doi)
  | "10.48550/arxiv." `T.isPrefixOf` T.toLower doi
  , Just (paper,_) <- parseArxiv url
  , T.toLower doi /= T.toLower (arxivDOI paper) =
      Left ("arXiv DOI and URL disagree: " <> doi <> " / " <> url)
checkArxivDOI _ _ = Right ()
