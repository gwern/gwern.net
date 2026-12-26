{-# LANGUAGE DeriveGeneric, OverloadedStrings #-}
module Annotation.PDF where

import System.Directory (doesFileExist)
import Control.Monad (unless)
import Data.Maybe (fromMaybe)
import Data.Char (isDigit)
import Data.Aeson (eitherDecode, FromJSON)
import Annotation.Probe (ProbeResult(..), runProbe, asScraper, combine)
import GHC.Generics (Generic)
import qualified Data.ByteString.Lazy as BL (empty, ByteString)
import qualified Data.Text as T (elem, pack, length, null, Text, replace, isInfixOf, toLower, words, map, any, all)

import LinkMetadataTypes (Metadata, MetadataItem, Path, Failure)
import Metadata.Format (cleanAbstractsHTML, cleanTitleHTML, trimTitle, filterMeta, processDOI, pageNumberParse)
import Metadata.Title (normalizeTitle)
import Metadata.Author (cleanAuthors)
import Paragraph (processParagraphizer)
import Utils (runShell, errorT, outputText, printGreen, printRed, trim)
import qualified Config.Misc as C (cd)
import Boundary (sitePathToFile)

pdf :: Metadata -> Path -> IO (Either Failure (Path, MetadataItem))
pdf md p = asScraper <$> pdfProbe md p

pdfProbe :: Metadata -> Path -> IO (ProbeResult (Path, MetadataItem))
pdfProbe _ "" = error "Fatal error: `Annotation.PDF.pdf` called on empty string argument; this should never happen."
pdfProbe md p = do
              C.cd
              let p' = sitePathToFile p
              existsp <- doesFileExist p'
              unless existsp $ errorT $ "PDF file doesn't exist? Tried to query " <> p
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
              let author' = if isPDFSoftwareAuthor author then "" else author -- (the 'Author' field can be software too: "Xerox WorkCentre 5645")
              let ts = [] -- TODO (<=2023-02-12): replace with ML call to infer tags
              printGreen $ "PDF: " <> p <> " DOI: " <> edoi'
              at <- fmap (fromMaybe "") $ doi2Abstract md edoi'
              let date = outputText mbDate
              return $ combine results $
                if T.null (title <> author' <> date <> edoi') then Nothing
                else Just (p, (title, author', trim $ T.replace ":" "-" date, "", edoi'', ts, at))

-- | Is a PDF 'Creator' field the software which made the file ("PubLink Inc. Version 15.50", "Microsoft® Word 2016",
-- "LaTeX with hyperref"), rather than reversed author metadata? Then it must never displace a shorter real 'Author'.
isPDFSoftware :: T.Text -> Bool
isPDFSoftware c = isPDFSoftwareAuthor c || any (`elem` ["inc", "inc."]) (T.words $ T.toLower c)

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

-- nested JSON object: eg. 'jq .message.abstract'
newtype Crossref = Crossref { message :: Message } deriving (Show,Generic)
instance FromJSON Crossref
newtype Message = Message { abstract :: Maybe T.Text } deriving (Show,Generic)
instance FromJSON Message
-- The raw JSON for a DOI, or else an error message (eg. "Resource not found."). Also used by `Annotation.Biorxiv`.
crossrefDownload :: T.Text -> IO BL.ByteString
crossrefDownload doi = do (_,_,bs) <- runShell "curl" ["--location", "--silent", "https://api.crossref.org/works/" <> doi, "--user-agent", "gwern+crossrefscraping@gwern.net"]
                          return bs
doi2Abstract :: Metadata -> T.Text -> IO (Maybe T.Text)
doi2Abstract md doi = if T.length doi < 7 then return Nothing
                   else do bs <- crossrefDownload doi
                           if bs=="Resource not found." then return Nothing
                           else let j = eitherDecode bs :: Either String Crossref
                                in case j of -- start unwrapping...
                                    Left e -> printRed ("Error: Crossref request failed: " <> doi <> " " <> T.pack e) >> return Nothing -- OK: Aeson's error message
                                    Right j' -> let j'' = abstract $ message j' in
                                      case j'' of
                                       Nothing -> return Nothing
                                       Just a -> do trimmedAbstract <- fmap cleanAbstractsHTML $ processParagraphizer md doi $ cleanAbstractsHTML a
                                                    return $ Just trimmedAbstract
