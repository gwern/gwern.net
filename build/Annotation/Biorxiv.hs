{-# LANGUAGE OverloadedStrings #-}
-- BioRxiv & medRxiv preprints, through the Crossref API, where both deposit full metadata for every preprint. Their own pages
-- can't be scraped: Cloudflare answers `curl` with HTTP 429 ("error code: 1015"). (They also have an API, `https://api.biorxiv.org/details/`,
-- but it abbreviates authors to initials, sometimes in the wrong order, & strips all formatting from the abstract.)
module Annotation.Biorxiv where

import Data.Aeson (eitherDecode, withObject, (.:), (.:?), (.!=), Object)
import Data.Aeson.Types (parseEither, Parser)
import Data.Char (isAlpha, isDigit)
import Data.Maybe (catMaybes)
import qualified Data.ByteString.Lazy as BL (ByteString)
import qualified Data.Text as T (breakOn, concat, drop, dropWhile, dropWhileEnd, filter, intercalate, justifyRight, length, null, pack, replace, splitOn, strip, stripPrefix, stripStart, takeWhile, toLower, unwords, words, Text)

import Annotation.PDF (crossrefDownload)
import LinkMetadataTypes (Failure(..), MetadataItem, Path, Metadata)
import Metadata.Format (checkURL, cleanAbstractsHTML, cleanTitleHTML)
import Metadata.Author (cleanAuthors)
import Utils (tshow, printRed)
import Paragraph (processParagraphizer)

-- handles medRxiv too (same DOI prefixes & URL scheme)
biorxiv  :: Metadata -> Path -> IO (Either Failure (Path, MetadataItem))
biorxiv md p =
  do checkURL p
     case biorxivDOI p of
       Nothing  -> return $ Right (p, ("", "", "", "", [], [], "")) -- PDFs, supplements etc.
       Just doi -> do
         bs <- crossrefDownload doi
         case biorxivFields bs of
           -- Always `Temporary`: rate-limiting, or a new preprint not deposited yet. `Permanent` would write a blank annotation, never to be retried.
           Left err -> printRed ("BioRxiv: Crossref lookup failed: " <> p <> " : " <> T.pack err <> " : " <> tshow bs) >> return (Left Temporary) -- OK: Aeson's error message
           Right (title, date, authors, abstract) -> do
             abstrct <- processParagraphizer md p $ cleanAbstractsHTML abstract
             if T.null abstrct then printRed ("BioRxiv: no abstract: " <> p) >> return (Left Temporary)
               else return $ Right (p, (cleanTitleHTML title, cleanAuthors authors, date, "", [("doi",doi)], [], abstrct))

-- "https://www.biorxiv.org/content/10.64898/2026.11.30.770408v1.full" → "10.64898/2026.11.30.770408": the DOI has no version.
biorxivDOI :: Path -> Maybe T.Text
biorxivDOI p | not (T.null pdf) || T.null suffix = Nothing
             | otherwise = Just (prefix <> "/" <> suffix)
  where (_, pdf) = T.breakOn ".pdf" p
        (prefix, rest) = T.breakOn "/" $ "10." <> T.drop (T.length "/content/10.") (snd $ T.breakOn "/content/10." p)
        suffix = T.dropWhileEnd (== '.') $ T.takeWhile (\c -> isDigit c || c == '.') $ T.drop 1 rest

-- (title, date first posted, authors, abstract) of a Crossref response. Pure, so that it can be tested on saved responses.
biorxivFields :: BL.ByteString -> Either String (T.Text, T.Text, T.Text, T.Text)
biorxivFields bs = eitherDecode bs >>= parseEither (withObject "response" $ \o -> o .: "message" >>= fields)
  where
    fields :: Object -> Parser (T.Text, T.Text, T.Text, T.Text)
    fields m = do title    <- T.concat . take 1 <$> m .: "title"
                  dates    <- m .: "posted" >>= (.: "date-parts") :: Parser [[Int]]
                  authors  <- m .:? "author" .!= [] >>= mapM name
                  abstract <- m .:? "abstract" .!= ""
                  return ( collapse title, T.intercalate "-" $ map (T.justifyRight 2 '0' . tshow) $ concat $ take 1 dates
                         , T.intercalate ", " authors, jatsAbstract abstract)
    -- people have given/family names; consortiums have a 'name'
    name :: Object -> Parser T.Text
    name a = T.unwords . catMaybes <$> mapM (a .:?) ["given", "family", "suffix", "name"]

collapse :: T.Text -> T.Text
collapse = T.unwords . T.words

-- Crossref pretty-prints abstracts, putting each inline element on its own line: "3.19×10\n  <jats:sup>−25</jats:sup>\n  )". So
-- a space beside an element may be spurious; it must be before a super/subscript, or between an element & its punctuation.
-- (Otherwise it is kept: "H<sub>2</sub> O" is undetectable.)
-- Section titles become run-in headings, as `<p><strong>Background</strong>: …`, except for 'Abstract' itself.
jatsAbstract :: T.Text -> T.Text
jatsAbstract = T.strip . T.replace "<jats:p></jats:p>" "" . headings . tighten . collapse . unwrap . element "fig" "" . element "inline-formula" "[formula]"
  where
    tighten t = foldr (\(before, after) -> T.replace before after) t $
      [ (" <jats:" <> e <> ">", "<jats:" <> e <> ">") | e <- ["sup", "sub"] ] ++
      [ (close <> " " <> c, close <> c) | close <- "[formula]" : [ "</jats:" <> e <> ">" | e <- ["sup", "sub", "italic", "bold"] ], c <- [")", "]", ",", ".", ";", ":", "%", "’"] ] ++
      [ (open <> " <jats:", open <> "<jats:") | open <- ["(", "["] ] ++
      [ (open <> " ", open) | open <- ["<jats:p>", "<jats:title>"] ] ++ [ (" " <> close, close) | close <- ["</jats:p>", "</jats:title>"] ]
    -- replace an element & its contents: equations & graphical abstracts are only images, which we can't show
    element e with t = case T.splitOn ("<jats:" <> e) t of
      []     -> ""
      (x:xs) -> T.concat (x : map ((with <>) . T.drop (T.length close) . snd . T.breakOn close) xs)
      where close = "</jats:" <> e <> ">"
    -- drop the tags which `cleanAbstractsHTML` can't convert (eg. `<jats:ext-link xmlns:xlink=… xlink:href=…>NCT01234567</jats:ext-link>`), keeping their text
    unwrap t = foldl unwrapTag t ["<jats:", "</jats:"]
    unwrapTag t open = case T.splitOn open t of
      []     -> ""
      (x:xs) -> T.concat (x : [ if T.takeWhile isAlpha y `elem` ["p", "title", "sec", "bold", "italic", "sup", "sub"] then open <> y else T.drop 1 (T.dropWhile (/= '>') y) | y <- xs ])
    headings t = case T.splitOn "<jats:title>" t of
      []     -> ""
      (x:xs) -> T.concat (x : map heading xs)
    heading s = let (title, rest) = T.breakOn "</jats:title>" s
                    body = T.drop (T.length "</jats:title>") rest
                    title' = T.dropWhileEnd (`elem` (":. " :: String)) title -- NOTE: 'A<jats:sc>bstract</jats:sc>' is by now 'A bstract'
                in if T.toLower (T.filter (/=' ') title') `elem` ["abstract", "graphicalabstract", "summary", ""] then body
                   else case T.stripPrefix "<jats:p>" (T.stripStart body) of
                          Just b  -> "<jats:p><jats:bold>" <> title' <> "</jats:bold>: " <> b
                          Nothing -> "<jats:p><jats:bold>" <> title' <> "</jats:bold></jats:p>" <> body
