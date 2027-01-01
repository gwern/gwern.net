{-# LANGUAGE OverloadedStrings #-}
module Annotation.OpenReview (openreview) where

import Control.Monad (guard)
import qualified Data.Text as T (intercalate, null, replace, strip, unwords, words, Text)
import Data.Time (Day)

import Data.Aeson (eitherDecode, withObject, FromJSON(parseJSON), (.!=), (.:), (.:?))

import Annotation.Arxiv (parseArxivAbstract)
import Annotation.Probe (runProbe, ProbeError(Malformed), ProbeResult(..))
import LinkMetadataTypes (Metadata, MetadataItem)
import Metadata.Author (cleanAuthors)
import Metadata.Format (checkURL, trimTitle)
import Path (pathText, Path)
import Utils (sed, tshow)

data Note = Note T.Text T.Text Day T.Text T.Text

instance FromJSON Note where
  parseJSON = withObject "OpenReview note" $ \o -> do
    title <- trimTitle . singleLine <$> o .: "title"
    authors <- map singleLine <$> o .: "authors"
    date <- o .: "date"
    short <- o .:? "tldr" .!= ""
    body <- o .: "abstract"
    let byline = cleanAuthors (T.intercalate ", " authors)
    guard (not (any T.null (title : byline : T.strip body : authors)))
    pure (Note title byline date short body)
    where singleLine = T.unwords . T.words

-- Keep free text inside its own field through TeX processing. A trailing
-- hyphen or a line break must never consume the next field.
renderNote :: Note -> Either T.Text MetadataItem
renderNote (Note title byline day short body) = do
  let render = parseArxivAbstract . sed "\\\\citep?\\{([^{}]+)\\}" "(\\\\texttt{\\1})"
                                  . T.replace "\\mbox{" "\\emph{" . T.replace "-\n" ""
  summary <- render short
  description <- render body
  if T.null (T.strip description) then Left "empty abstract"
    else Right (title, byline, tshow day, "", [], [], T.intercalate "\n" (filter (not . T.null) [summary,description]))

openreview :: Metadata -> Path -> IO (ProbeResult (Path, MetadataItem))
openreview _ path = do
  checkURL (pathText path)
  result <- runProbe "openReviewAbstract.sh" ["--json", T.replace "/pdf?id=" "/forum?id=" (pathText path)]
  pure $ case result of
    ProbeFailed e -> ProbeFailed e
    NoMetadata -> NoMetadata
    Found bytes | Right note <- eitherDecode bytes, Right item <- renderNote note -> Found (path,item)
                | otherwise -> ProbeFailed (Malformed "OpenReview note")
