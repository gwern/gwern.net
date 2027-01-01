{-# LANGUAGE OverloadedStrings #-}
module Annotation.PDF (crossrefByline, crossrefDownload, isPDFSoftwareAuthor, pdf, pdfProbe) where

import qualified Data.ByteString.Lazy as BL (empty, ByteString)
import Data.Char (isDigit)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T (all, any, elem, intercalate, isInfixOf, length, map, null, pack, replace, splitOn, strip, toLower, unwords, words, Text)

import Data.Aeson (eitherDecode, withObject, FromJSON(parseJSON), Object, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser)

import Annotation.Probe (asScraper, combine, runProbe, ProbeResult(Found))
import LinkMetadataTypes (Failure, Metadata, MetadataItem, Path)
import Metadata.Author (cleanAuthors, isAuthor)
import Metadata.Format (cleanAbstractsHTML, cleanTitleHTML, filterMeta, pageNumberParse, processDOI, trimTitle)
import Metadata.Title (normalizeTitle)
import Paragraph (processParagraphizer)
import RepoFile (existingFile, repoFilePath, sitePathToFile)
import Utils (errorT, logError, logInfo, outputText, runShell, showT, trim, Topic(Web))

import qualified Config.Misc as C (cd)

pdf :: Metadata -> Path -> IO (Either Failure (Path, MetadataItem))
pdf md p = asScraper <$> pdfProbe md p

pdfProbe :: Metadata -> Path -> IO (ProbeResult (Path, MetadataItem))
pdfProbe _ "" = error "Annotation.PDF.pdfProbe: called on empty string argument; this should never happen."
pdfProbe md p = do
              C.cd
              p' <- maybe (errorT $ "Annotation.PDF.pdfProbe: PDF file doesn't exist? Tried to query " <> p) (pure . repoFilePath) =<< existingFile (sitePathToFile p)
              let pageNumber = pageNumberParse p
              let pageNumber' = if pageNumber == p then "" else pageNumber

              let probe args = runProbe "exiftool" (args ++ [T.pack p']) -- OK: exiftool takes a filename
                  output (Found bytes) = bytes
                  output _ = BL.empty
              titleResult <- probe ["-printFormat","$Title","-Title"]
              authorResult <- probe ["-printFormat","$Author","-Author"]
              creatorResult <- probe ["-printFormat","$Creator","-Creator"]
              dateResult <- probe ["-printFormat","$Date","-dateFormat","%F","-Date"]
              doiResult <- probe ["-printFormat","$DOI","-DOI"]
              let results = [titleResult,authorResult,creatorResult,dateResult,doiResult]
                  mbTitle = output titleResult
                  mbAuthor = output authorResult
                  mbCreator = output creatorResult
                  mbDate = output dateResult
                  mbDoi = output doiResult
              let titleBase = filterMeta (normalizeTitle $ trimTitle $ cleanTitleHTML $ outputText mbTitle) -- house style, as for scraped titles: PDF titles copied from publisher XML carry the same spacing artifacts ("<em>p</em> -values")
              let title = titleBase <> (if T.null pageNumber' || T.null titleBase then "" else " § pg" <> pageNumber')
              let edoi = trim $ outputText mbDoi
              let edoi' = if T.null edoi then "" else processDOI edoi
              let edoi'' = if T.null edoi' then [] else [("doi", edoi')]
              -- PDFs have both a 'Creator' and 'Author' metadata field sometimes. Usually Creator refers to the (single) person who created the specific PDF file in question, and Author refers to the (often many) authors of the content; however, sometimes PDFs will reverse it: 'Author' means the PDF-maker and 'Creators' the writers. If the 'Creator' field is longer than the 'Author' field, then it's a reversed PDF and we want to use that field instead of omitting possibly scores of authors from our annotation.
              let ecreator = filterMeta $ outputText mbCreator
              let eauthor' = filterMeta $ outputText mbAuthor
              let author = cleanAbstractsHTML $ cleanAuthors $ trim $ if T.length eauthor' > T.length ecreator || isPDFSoftware ecreator then eauthor' else ecreator
              let author' = if isPDFSoftwareAuthor author || isPDFAccount author then "" else author -- (the 'Author' field can be software too: "Xerox WorkCentre 5645")
              let ts = [] -- TODO (<=2023-02-12): replace with ML call to infer tags
              logInfo "pdfProbe" "PDF & DOI" [showT p <> " " <> showT edoi']
              (people, abstrct) <- doi2Crossref md edoi'
              let at = fromMaybe "" abstrct
              let author'' = crossrefByline author' people
              let date = outputText mbDate
              return $ combine results $
                if T.null (title <> author'' <> date <> edoi') then Nothing
                else Just (p, (title, author'', trim $ T.replace ":" "-" date, "", edoi'', ts, at))

-- | Is a PDF 'Creator' field the software which made the file ("PubLink Inc. Version 15.50", "Microsoft® Word 2016",
-- "LaTeX with hyperref"), rather than reversed author metadata? Then it must never displace a shorter real 'Author'.
isPDFSoftware :: T.Text -> Bool
isPDFSoftware c = isPDFSoftwareAuthor c || any (`elem` ["inc", "inc."]) (T.words $ T.toLower c)

-- | Is the author of a PDF only 1 word ("TMeyer", "Mike", "polar")? Then it is the account which made the file, or at best a truncated
-- byline, unless it is a name we already know ("FDA"). (So `filterMeta` need not blacklist every such account name one by one.)
isPDFAccount :: T.Text -> Bool
isPDFAccount a = length (T.words a) == 1 && not (isAuthor a)

-- | The same for an 'Author' field, where "Inc" is no sign of software: a company may well be the author ("American Governance Foundation Inc").
isPDFSoftwareAuthor :: T.Text -> Bool
isPDFSoftwareAuthor c = any (`T.isInfixOf` lc) pdfSoftwareInfixes || any (`elem` pdfSoftwareWords) ws || any isVersion ws
  where lc = T.toLower c
        ws = T.words $ T.map (\x -> if x `T.elem` ",;:()®™" then ' ' else x) lc
        isVersion w = T.any isDigit w && T.any (== '.') w && T.all (\x -> isDigit x || x `T.elem` ".-_v") w -- "15.50", "v2.1"

pdfSoftwareInfixes, pdfSoftwareWords :: [T.Text]
pdfSoftwareInfixes = ["version", "acrobat", "adobe", "distiller", "microsoft", "latex", "pdftex", "hyperref", "indesign", "quarkxpress"
                     , "arbortext", "ghostscript", "pscript", "dvips", "publink"]
pdfSoftwareWords = ["word", "pdf", "tex", "scan", "scanner", "xerox", "canon", "printer", "writer", "3b2"]

---

-- The authors (people only, not institutions) & abstract of a Crossref record: 'jq .message.abstract'
data Crossref = Crossref [T.Text] (Maybe T.Text) deriving (Show, Eq)
instance FromJSON Crossref where
  parseJSON = withObject "response" $ \o -> do
    m <- o .: "message"
    Crossref <$> (concat <$> (m .:? "author" .!= [] >>= mapM person)) <*> m .:? "abstract"
    where person :: Object -> Parser [T.Text]
          person a = do given <- a .:? "given" .!= ""
                        family <- a .:? "family" .!= ""
                        suffix <- a .:? "suffix" .!= ""
                        return [ T.unwords $ T.words $ T.unwords [given, family, suffix] | not (T.null (T.strip given) || T.null (T.strip family)) ]

-- | Many PDFs name only their first author (or none), which looks like a valid byline, so nothing downstream would catch it: take
-- Crossref's authors if there are more of them & they include the PDF's first author. (>50 is usually the members of a consortium.)
-- Existing annotations are checked by `crossref-checker.py bylines`.
crossrefByline :: T.Text -> [T.Text] -> T.Text
crossrefByline byline people
  | length people > length ours && length people <= 50 && (T.null byline || firstListed) = cleanAuthors $ T.intercalate ", " people
  | otherwise = byline
  where ours = filter (not . T.null) $ T.splitOn ", " byline
        firstListed = case map (reverse . T.words . T.toLower) ours of
          ((surname:_):_) -> any ((surname `elem`) . T.words . T.toLower) people
          _               -> False

-- The raw JSON for a DOI, or else an error message (eg. "Resource not found."). Also used by `Annotation.Biorxiv`.
crossrefDownload :: T.Text -> IO BL.ByteString
crossrefDownload doi = do (_,_,bs) <- runShell "curl" ["--location", "--silent", "https://api.crossref.org/works/" <> doi, "--user-agent", "gwern+crossrefscraping@gwern.net"]
                          return bs
doi2Crossref :: Metadata -> T.Text -> IO ([T.Text], Maybe T.Text)
doi2Crossref md doi = if T.length doi < 7 then return ([], Nothing)
                   else do bs <- crossrefDownload doi
                           if bs=="Resource not found." then return ([], Nothing)
                           else case eitherDecode bs of
                                    Left e -> logError Web "doi2Crossref" "Crossref request failed" [showT doi, T.pack e] >> return ([], Nothing) -- OK: Aeson's error message
                                    Right (Crossref people abstrct) -> do trimmedAbstract <- mapM (fmap cleanAbstractsHTML . processParagraphizer md . cleanAbstractsHTML) abstrct
                                                                          return (people, trimmedAbstract)
