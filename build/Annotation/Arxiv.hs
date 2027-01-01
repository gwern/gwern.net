{-# LANGUAGE OverloadedStrings #-}
module Annotation.Arxiv (arxiv, arxivDownloadWith, arxivEntry, arxivEntryFromAbstractPage, arxivFields, parseArxivAbstract,
                         EntryError(IncompleteEntry, NoEntry, WrongPaper)) where

import Control.Concurrent (threadDelay)
import Control.Monad (unless, (>=>))
import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE (nonEmpty, toList)
import qualified Data.Text as T (breakOn, drop, filter, intercalate, isPrefixOf, length, null, replace, strip, stripStart, unpack, Text)
import Data.Time (utctDay, Day)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import System.Exit (ExitCode(ExitSuccess))
import System.IO.Unsafe (unsafePerformIO)

import Data.FileStore.Utils (runShellCommand)

import Text.HTML.TagSoup (isTagCloseName, isTagOpenName, parseTags, Tag(TagOpen, TagText))

import Text.Pandoc (def, defaultMathJaxURL, pandocExtensions, readerExtensions, readLaTeX, runPure, writeHtml5String, writerHTMLMathMethod, writerWrapText,
                    HTMLMathMethod(MathJax), WrapOption(WrapNone))
import Text.Pandoc.Walk (walk)

import LinkMetadataTypes (Failure(Temporary), Metadata, MetadataItem)
import Metadata.Arxiv (checkArxivDOI, parseArxiv, ArxivId)
import Metadata.Author (cleanAuthors)
import Metadata.Format (checkURL, cleanAbstractsHTML, cleanTitleHTML, processDOI, processDOIArxiv, trimTitle)
import qualified Metadata.Misc as Misc (entry)
import Paragraph (processParagraphizer)
import Path (pathText, toPath, Path)
import Utils (delete, errorT, inlineMath2Text, logError, logInfo, outputText, replaceMany, safeHtmlWriterOptions, sedMany, showT, tshow, tshowPretty, Topic(Web))

import qualified Config.Misc as C (arxivAbstractFixedRewrites, arxivAbstractRegexps, cd, cleanArxivAbstracts)

arxiv :: Metadata -> Path -> IO (Either Failure (Path, MetadataItem))
arxiv md original = do
  let url = T.replace "https://www.arxiv.org" "https://arxiv.org" $ T.replace "http://" "https://" (pathText original)
  checkURL url
  response <- arxivDownloadWith fetch (threadDelay 3000000) (toPath url)
  case response of
    Left problem -> do
      logError Web "arxiv" "scrape failed" [showT url <> ": " <> tshow problem]
      pure (Left Temporary)
    Right entry -> do
      logInfo "arxiv" "processing metadata" [showT url]
      C.cd -- inline math uses latex2unicode.py
      let (raw,names,published,journal,summary) = arxivFields entry
          title = delete "<p>" $ delete "</p>" $ cleanTitleHTML $ processArxivAbstract $ trimTitle raw
          authors = cleanAuthors $ T.intercalate ", " names
          doi = if T.null journal then processDOIArxiv url else processDOI journal
      abst <- processParagraphizer md $ cleanAbstractsHTML $ cleanAbstractsHTML $ processArxivAbstract summary
      if any (T.null . T.strip) [title,authors,abst] || authors == "arXiv api core" || title == "Error"
        then pure (Left Temporary)
        else pure $ Right (toPath url,(title,authors,published,"",[("doi",doi)],[],abst))

fetch :: T.Text -> IO (ExitCode, T.Text)
fetch u = do
  (status,err,body) <- runShellCommand "./" Nothing "curl"
      ["--location","--silent","--show-error","--fail","--connect-timeout","10","--max-time","30",
       "--user-agent","gwern+arxivscraping@gwern.net", T.unpack u] -- OK: process argument
  pure (status, outputText (if status == ExitSuccess then body else err))

data EntryError = NoEntry | IncompleteEntry | WrongPaper | FetchFailed ExitCode deriving (Eq,Show)
data ArxivEntry = ArxivEntry T.Text (NonEmpty T.Text) Day T.Text T.Text (Maybe ArxivId) deriving (Eq,Show)

arxivFields :: ArxivEntry -> (T.Text, [T.Text], T.Text, T.Text, T.Text)
arxivFields (ArxivEntry title authors day doi summary _) = (title,NE.toList authors,tshow day,doi,summary)

-- The abstract page is consulted on malformed API success responses too.
arxivDownloadWith :: (T.Text -> IO (ExitCode,T.Text)) -> IO () -> Path -> IO (Either EntryError ArxivEntry)
arxivDownloadWith get pause url = case parseArxiv (pathText url) of
  Nothing -> pure (Left WrongPaper)
  Just (paper,request) -> do
    let readResponse parser endpoint = do
          (status,raw) <- get ("https://export.arxiv.org/" <> endpoint <> request)
          pure $ if status /= ExitSuccess then Left (FetchFailed status) else do
            entry@(ArxivEntry _ _ _ doi _ identity) <- parser raw
            unless (maybe True (==paper) identity && checkArxivDOI (pathText url) (if T.null doi then Nothing else Just (processDOI doi)) == Right ()) $
              Left WrongPaper
            pure entry
    api <- readResponse arxivEntry "api/query?id_list="
    case api of
      Right _ -> pure api
      Left _ -> pause >> readResponse arxivEntryFromAbstractPage "abs/"

-- Both adapters must produce the same complete record. Repetition of a
-- singleton is harmless only when the values agree. Keep raw summary spacing.
single :: [T.Text] -> Either EntryError T.Text
single (x:xs) | not (T.null (T.strip x)) && all (==x) xs = Right x
single _ = Left IncompleteEntry

checkedEntry :: [T.Text] -> [T.Text] -> [T.Text] -> [T.Text] -> [T.Text] -> [T.Text]
             -> Either EntryError ArxivEntry
checkedEntry titles names dates dois summaries ids = do
  title <- single titles
  summary <- single summaries
  unless (all (not . T.null . T.strip) names && title /= "Error" && names /= ["arXiv api core"]) $
    Left IncompleteEntry
  authors <- maybe (Left IncompleteEntry) Right (NE.nonEmpty names)
  raw <- single dates
  day <- maybe (Left IncompleteEntry) Right $
    if T.length raw == 10 then iso8601ParseM (T.unpack raw) -- OK: ISO parser
    else utctDay <$> iso8601ParseM (T.unpack raw) -- OK: ISO parser
  doi <- if null dois then pure "" else single (map T.strip dois)
  unless (T.null doi || isRight (Misc.entry "doi" (processDOI doi))) $ Left IncompleteEntry
  identity <- case ids of
    [] -> pure Nothing
    _ -> do
      url <- single ids
      maybe (Left WrongPaper) (pure . Just . fst) (parseArxiv url)
  pure (ArxivEntry title authors day doi summary identity)

-- TagSoup recovers unclosed elements. Reject those instead of returning
-- the first available text from a truncated response.
elements :: T.Text -> [Tag T.Text] -> Either EntryError [[Tag T.Text]]
elements name = go
  where
    go [] = Right []
    go (t:ts)
      | isTagCloseName name t = Left IncompleteEntry
      | isTagOpenName name t = case break (isTagCloseName name) ts of
          (body,_:rest) | not (any (isTagOpenName name) body) -> (body:) <$> go rest
          _ -> Left IncompleteEntry
      | otherwise = go ts

arxivEntry :: T.Text -> Either EntryError ArxivEntry
arxivEntry raw = do
  let soup = parseTags raw
  _ <- elements "feed" soup
  entries <- elements "entry" soup
  entry <- case entries of
    [] -> Left NoEntry
    [e] -> Right e
    _ -> Left IncompleteEntry
  let texts name tags = mapM plain =<< elements name tags
      plain [TagText x] = Right x
      plain _ = Left IncompleteEntry
      field name = texts name entry
  authors <- elements "author" entry >>= mapM (texts "name" >=> single)
  titles <- field "title"
  dates <- field "published"
  dois <- field "arxiv:doi"
  summaries <- field "summary"
  ids <- field "id"
  checkedEntry titles (mergeFragments authors) dates dois summaries ids

-- The API splits parenthesized nicknames into adjacent space-prefixed
-- fragments, eg. " Zijian" and " Guo". Preserve the existing repair.
mergeFragments :: [T.Text] -> [T.Text]
mergeFragments (a:b:rest) | " " `T.isPrefixOf` a && " " `T.isPrefixOf` b =
  (T.stripStart a <> " " <> T.stripStart b) : mergeFragments rest
mergeFragments (a:rest) = a : mergeFragments rest
mergeFragments [] = []

arxivEntryFromAbstractPage :: T.Text -> Either EntryError ArxivEntry
arxivEntryFromAbstractPage page =
  let soup = parseTags page
      meta n = [v | TagOpen "meta" attrs <- soup, lookup "name" attrs == Just ("citation_" <> n),
                    Just v <- [lookup "content" attrs]]
      author s = case T.breakOn "," s of
                   (_, "")          -> s
                   (surname, given) -> T.stripStart (T.drop 1 given) <> " " <> surname
  in if all (null . meta) ["title","author","date","abstract"] then Left NoEntry else
       checkedEntry (meta "title") (map author (meta "author")) (map (T.replace "/" "-") (meta "date"))
                    (meta "doi") (meta "abstract") (map ("https://arxiv.org/abs/" <>) (meta "arxiv_id"))

-- Arxiv makes multi-paragraph abstracts hard because the 'HTML' is actually LaTeX, so we need to special Pandoc preprocessing (for paragraph breaks, among other issues):
processArxivAbstract :: T.Text -> T.Text
processArxivAbstract = either errorT id . parseArxivAbstract

-- Other sources use the same TeX conventions, but a broken response
-- should fail just that probe.
parseArxivAbstract :: T.Text -> Either T.Text T.Text
parseArxivAbstract a = let cleaned = runPure $ do
                                     -- if we don't escape dollar signs, it breaks abstracts with dollar amounts like "a $700 GPU"; crude heuristic, if only 1 '$', then it's not being used for LaTeX math (eg. in <https://arxiv.org/abs/2108.05818#tencent>)
                                     -- TODO: the heuristic misses abstracts with ≥2 dollar amounts ("a $700 GPU and a $1,000 CPU"): Pandoc pairs the two '$' and the prose between them ("700 GPU and a ") becomes inline math, which `inlineMath2Text` sends to `latex2unicode.py`; that now repeats non-math input verbatim (whitespace included), so the prose comes out typeset as a math span with both '$' gone. Deciding which '$' are currency needs care, as real math can start with a digit (`$10 \times 5$`).
                                    let dollarSignsN = T.length $ T.filter (=='$') a
                                    let tex = sedMany C.arxivAbstractRegexps $
                                              replaceMany C.arxivAbstractFixedRewrites
                                                          $ (if dollarSignsN == 1 then replaceMany [("$", "\\$")] else id) a

                                    pandoc <- readLaTeX def{ readerExtensions = pandocExtensions } tex
                                      -- NOTE: an Arxiv API abstract can have any of '%', '\%', or '$\%$' in it. All of these are dangerous and potentially breaking downstream LaTeX parsers.

                                    writeHtml5String safeHtmlWriterOptions{writerWrapText=WrapNone, writerHTMLMathMethod = MathJax defaultMathJaxURL} $ walk (unsafePerformIO . inlineMath2Text) pandoc
              in case cleaned of
                 Left e -> Left $ " : " <> tshowPretty e <> " : " <> a
                 Right output -> Right $ cleanAbstractsHTML $ replaceMany C.cleanArxivAbstracts output
