{-# LANGUAGE OverloadedStrings #-}
module Annotation.OpenReview (openreview) where

import Control.Monad (guard)
import Data.Aeson (FromJSON(..), eitherDecode, withObject, (.:), (.:?), (.!=))
import qualified Data.Text as T
import Data.Time (Day)

import Annotation.Arxiv (parseArxivAbstract)
import Annotation.Probe (ProbeError(..), ProbeResult(..), runProbe)
import LinkMetadataTypes (Metadata, MetadataItem, Path)
import Metadata.Format (trimTitle, checkURL)
import Metadata.Author (cleanAuthors)
import Utils (tshow, sed)

data Note = Note T.Text T.Text Day T.Text T.Text [T.Text]

instance FromJSON Note where
  parseJSON = withObject "OpenReview note" $ \o -> do
    title <- trimTitle . singleLine <$> o .: "title"
    authors <- map singleLine <$> o .: "authors"
    date <- o .: "date"
    short <- o .:? "tldr" .!= ""
    body <- o .: "abstract"
    keywords <- map singleLine <$> o .:? "keywords" .!= []
    let byline = cleanAuthors (T.intercalate ", " authors)
    guard (not (any T.null (title : byline : T.strip body : authors)))
    pure (Note title byline date short body keywords)
    where singleLine = T.unwords . T.words

-- Keep free text inside its own field through TeX processing. A trailing
-- hyphen or a line break must never consume the next field.
renderNote :: Note -> Either T.Text MetadataItem
renderNote (Note title byline day short body keywords) = do
  let render = parseArxivAbstract . sed "\\\\citep?\\{([^{}]+)\\}" "(\\\\texttt{\\1})"
                                  . T.replace "\\mbox{" "\\emph{" . T.replace "-\n" ""
      comment = case filter (not . T.null) keywords of
        [] -> ""
        ks -> "<!-- [Keywords: " <> T.replace ">" "&gt;" (T.intercalate ", " ks) <> "] -->"
  summary <- render short
  description <- render body
  if T.null (T.strip description) then Left "empty abstract"
    else Right (title, byline, tshow day, "", [], [], T.intercalate "\n" (filter (not . T.null) [summary,description,comment]))

openreview :: Metadata -> Path -> IO (ProbeResult (Path, MetadataItem))
openreview _ path = do
  checkURL path
  result <- runProbe "openReviewAbstract.sh" ["--json", T.replace "/pdf?id=" "/forum?id=" path]
  pure $ case result of
    ProbeFailed e -> ProbeFailed e
    NoMetadata -> NoMetadata
    Found bytes | Right note <- eitherDecode bytes, Right item <- renderNote note -> Found (path,item)
                | otherwise -> ProbeFailed (Malformed "OpenReview note")
