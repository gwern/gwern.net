{-# LANGUAGE OverloadedStrings #-}
module Annotation.Biorxiv where

import qualified Data.Text as T (concat, intercalate, isInfixOf, null, unpack, replace, Text)
import Data.FileStore.Utils (runShellCommand)
import Text.HTML.TagSoup (isTagOpenName, parseTags, Tag(TagOpen))
import Text.Show.Pretty (ppShow)
import System.Exit (ExitCode(ExitFailure))

import LinkMetadataTypes (Failure(..), MetadataItem, Path, Metadata)
import Metadata.Format (checkURL, cleanAbstractsHTML, processDOI)
import Metadata.Author (cleanAuthors)
import Utils (outputText, printRed)
import Paragraph (processParagraphizer)

-- handles medRxiv too (same codebase)
biorxiv  :: Metadata -> Path -> IO (Either Failure (Path, MetadataItem))
biorxiv md p =
            do checkURL p
               if ".pdf" `T.isInfixOf` p then return (Right (p, ("", "", "", "", [], [], ""))) else
                do (status,_,bs) <- runShellCommand "./" Nothing "curl" ["--location", "--silent", T.unpack p, "--user-agent", "gwern+biorxivscraping@gwern.net"]
                   case status of
                     ExitFailure _ -> printRed ("BioRxiv download failed: " ++ T.unpack p) >> return (Left Permanent)
                     _ -> do
                            let f = parseTags (outputText bs)
                            let metas = filter (isTagOpenName "meta") f
                            let (title, date, doiRaw, authorRaw, abstractRaw, abstractRaw') = biorxivFields metas
                            if title=="" then printRed ("BioRxiv parsing failed: " ++ T.unpack p ++ " : parsed metadata: " ++ ppShow metas ++ "\nParsed tags: " ++ show f) >> return (Left Permanent)
                              else do
                                     let doi     = processDOI doiRaw
                                     let author  = cleanAuthors authorRaw
                                     abstrct <- processParagraphizer md p $
                                                T.replace "9s" "s" $ -- BUG: BioRxiv abstracts have broken quote encoding. I reported this to them 2 years ago and they still have not fixed it.
                                                cleanAbstractsHTML abstractRaw'
                                     let ts = [] -- TODO: replace with ML call to infer tags
                                     if abstrct == "" then do printRed "BioRxiv parsing failed"
                                                              print ("Metas: " ++ show metas)
                                                              print abstractRaw
                                                              print abstractRaw'
                                                              return (Left Temporary)
                                       else
                                                       return $ Right (p, (title, author, date, "", [("doi",doi)], ts, abstrct))

-- The raw fields of a page's `<meta>` tags: (title, date, DOI, authors, `citation_abstract`, the abstract to use: that one, or
-- else `DC.Description`). Pure, so that it can be tested on a saved page.
biorxivFields :: [Tag T.Text] -> (T.Text, T.Text, T.Text, T.Text, T.Text, T.Text)
biorxivFields metas = (first "DC.Title", first "DC.Date", first "citation_doi",
                       T.intercalate ", " $ filter (/="") $ parseMetadataTagsoup "DC.Contributor" metas,
                       abstractRaw, if not (T.null abstractRaw) then abstractRaw else first "DC.Description")
  where
    first key = T.concat $ parseMetadataTagsoup key metas
    abstractRaw = T.concat $ parseMetadataTagsoupSecond "citation_abstract" metas

    parseMetadataTagsoup, parseMetadataTagsoupSecond :: T.Text -> [Tag T.Text] -> [T.Text]
    parseMetadataTagsoup key = map (safeKeyList key)
      -- 'TagOpen "meta" [("name","citation_abstract"),("lang","en"),("content","<h3>ABSTRACT</h3>\n<p>The vast majority of human mutations have minor allele frequencies (MAF) under 1%, with the plurality observed only once (ie. \8220singletons\8221). While Mendelian diseases are predominantly caused by rare alleles, their role in complex phenotypes remains largely unknown. We develop and rigorously validate an approach to jointly estimate the contribution of alleles with different frequencies, including singletons, to phenotypic variation. We apply our approach to transcriptional regulation, an intermediate between genetic variation and complex disease. Using whole genome DNA and RNA sequencing data from 360 European individuals, we find that singletons alone contribute ~23% of all <i>cis</i>-heritability across genes (dwarfing the contributions of other frequencies). We then integrate external estimates of global MAF from worldwide samples to improve our inference, and find that average <i>cis</i>-heritability is 15.3%. Strikingly, 50.9% of <i>cis</i>-heritability is contributed by globally rare variants (MAF&lt;0.1%), implicating purifying selection as a pervasive force shaping the regulatory architecture of most human genes.</p><h3>One Sentence Summary</h3>\n<p>The vast majority of variants so far discovered in humans are rare, and together they have a substantial impact on gene regulation.</p>")]'
    parseMetadataTagsoupSecond key = map (safeKeyList2 key)

    safeKeyList :: T.Text -> Tag T.Text -> T.Text
    safeKeyList key' (TagOpen _ (a:b)) = if snd a == key' then snd $ head b else ""
    safeKeyList key' x = error $ "Annotation.Biorxiv.safeKeyList: Tags malformed? original: " ++ show x ++ " : " ++ show key'

    safeKeyList2 key'' (TagOpen _ (a:b)) =  if snd a == key'' then snd $ b!!1 else ""
    safeKeyList2 key'' x = error $ "Annotation.Biorxiv.safeKeyList2: Tags malformed? original: " ++ show x ++ " : " ++ show key''
