{-# LANGUAGE OverloadedStrings #-}
-- BioRxiv & medRxiv preprints, through the Crossref API, where both deposit full metadata for every preprint. Their own pages
-- can't be scraped: Cloudflare answers `curl` with HTTP 429 ("error code: 1015"). (They also have an API, `https://api.biorxiv.org/details/`,
-- but it abbreviates authors to initials, sometimes in the wrong order, & strips all formatting from the abstract.)
module Annotation.Biorxiv (biorxiv, biorxivDOI, biorxivFields, checkedFields, jatsAbstract) where

import Control.Monad (when)
import qualified Data.ByteString.Lazy as BL (ByteString)
import Data.Char (isAlpha, isDigit)
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Text as T (all, breakOn, concat, drop, dropWhile, dropWhileEnd, elem, filter, intercalate, isInfixOf, isSuffixOf, justifyRight, length,
                                 null, pack, replace, splitOn, strip, stripPrefix, stripStart, stripSuffix, takeWhile, toLower, unwords, words, Text)

import Data.Aeson (eitherDecode, withObject, Object, (.!=), (.:), (.:?))
import Data.Aeson.Types (parseEither, Parser)
import Text.HTML.TagSoup (parseTags, renderTags, Tag(TagClose, TagOpen, TagText))

import Annotation.PDF (crossrefDownload)
import LinkMetadataTypes (Failure(Temporary), Metadata, MetadataItem)
import Metadata.Author (cleanAuthors)
import qualified Metadata.Calendar as Calendar (parseDate, renderDate, PartialDate)
import Metadata.Format (checkURL, cleanAbstractsHTML, cleanTitleHTML)
import Paragraph (processParagraphizer)
import Path (pathText, Path)
import URLParts (dropSuffix)
import Utils (logError, showT, tshow, Topic(Metadata, Web))

-- handles medRxiv too (same DOI prefixes & URL scheme)
biorxiv  :: Metadata -> Path -> IO (Either Failure (Path, MetadataItem))
biorxiv md p =
  do checkURL (pathText p)
     case preprintTarget p of
       Asset -> return $ Right (p, ("", "", "", "", [], [], "")) -- PDFs, supplements etc.
       Unsupported -> return (Left Temporary)
       Preprint doi -> do
         bs <- crossrefDownload doi
         case checkedFields (Just doi) bs of
           -- Always `Temporary`: rate-limiting, or a new preprint not deposited yet. `Permanent` would write a blank annotation, never to be retried.
           Left err -> logError Web "biorxiv" "Crossref lookup failed" [showT (pathText p), T.pack err, tshow bs] >> return (Left Temporary) -- OK: Aeson's error message
           Right (PreprintFields title posted authors abstract) -> do
             abstrct <- processParagraphizer md $ cleanAbstractsHTML abstract
             if T.null abstrct then logError Metadata "biorxiv" "no abstract" [showT (pathText p)] >> return (Left Temporary)
               else return $ Right (p, (cleanTitleHTML title, cleanAuthors authors, Calendar.renderDate posted, "", [("doi",doi)], [], abstrct))

-- "https://www.biorxiv.org/content/10.64898/2026.11.30.770408.full" → "10.64898/2026.11.30.770408": the DOI has no version.
data PreprintTarget = Preprint T.Text | Asset | Unsupported deriving (Eq,Show)

preprintTarget :: Path -> PreprintTarget
preprintTarget url
  | ".pdf" `T.isSuffixOf` path || "/suppl/" `T.isInfixOf` path || "/DC1/" `T.isInfixOf` path = Asset
  | ["early",y,m,d,serial] <- T.splitOn "/" path, validSuffix [y,m,d,serial] =
      Preprint ("10.1101/" <> serial)
  | [prefix,file] <- T.splitOn "/" path, prefix `elem` ["10.1101","10.64898"]
  , let base = fromMaybe file (T.stripSuffix ".full" file)
        (suffix,version) = T.breakOn "v" base
  , T.null version || digits (T.drop 1 version)
  , validSuffix (T.splitOn "." suffix) = Preprint (prefix <> "/" <> suffix)
  | otherwise = Unsupported
  where
    path = T.drop (T.length "/content/") $ snd $ T.breakOn "/content/" $ dropSuffix (pathText url)
    digits t = not (T.null t) && T.all isDigit t
    validSuffix [serial] = digits serial
    validSuffix [y,m,d,serial] = map T.length [y,m,d] == [4,2,2] && all digits [y,m,d,serial]
    validSuffix _ = False

biorxivDOI :: Path -> Maybe T.Text
biorxivDOI p = case preprintTarget p of
  Preprint doi -> Just doi
  _ -> Nothing

data PreprintFields = PreprintFields T.Text Calendar.PartialDate T.Text T.Text

-- Keep the plain field view for offline callers. Only check DOI identity
-- on the actual response, never against an edited GTX entry.
biorxivFields :: BL.ByteString -> Either String (T.Text, T.Text, T.Text, T.Text)
biorxivFields bs = do
  PreprintFields title posted authors abstract <- checkedFields Nothing bs
  pure (title, Calendar.renderDate posted, authors, abstract)

checkedFields :: Maybe T.Text -> BL.ByteString -> Either String PreprintFields
checkedFields expected bs = eitherDecode bs >>= parseEither (withObject "response" $ \o -> o .: "message" >>= fields)
  where
    fields :: Object -> Parser PreprintFields
    fields m = do
      supplied <- m .:? "DOI"
      case (expected,supplied) of
        (Just doi,Just actual) | T.toLower actual /= T.toLower doi -> fail "Crossref DOI mismatch"
        _ -> pure ()
      titles <- m .: "title"
      title <- case titles of
        first:_ | not (T.null (cleanTitleHTML (collapse first))) -> pure (collapse first)
        _ -> fail "missing title"
      dates <- m .: "posted" >>= (.: "date-parts") :: Parser [[Int]]
      posted <- case dates of
        [parts] | length parts `elem` [1,2,3] ->
          let date = T.intercalate "-" (map (T.justifyRight 2 '0' . tshow) parts)
          in either (const (fail "invalid posting date")) pure (Calendar.parseDate date)
        _ -> fail "invalid date-parts"
      authors <- m .:? "author" .!= [] >>= mapM name
      abstract <- jatsAbstract <$> m .: "abstract"
      when (T.null abstract) (fail "missing abstract")
      pure (PreprintFields title posted (T.intercalate ", " authors) abstract)
    name :: Object -> Parser T.Text
    name a = do
      parts <- catMaybes <$> mapM (a .:?) ["given", "family", "name"]
      suffix <- a .:? "suffix" .!= ""
      if T.null (collapse (T.unwords parts)) then fail "nameless author"
        else pure $ collapse (T.unwords (parts ++ [suffix]))

collapse :: T.Text -> T.Text
collapse = T.unwords . T.words

-- Crossref pretty-prints abstracts, putting each inline element on its own line: "3.19×10\n  <jats:sup>−25</jats:sup>\n  )". So
-- a space beside an element may be spurious; it must be before a super/subscript, or between an element & its punctuation.
-- (Otherwise it is kept: "H<sub>2</sub> O" is undetectable.)
-- Section titles become run-in headings, as `<p><strong>Background</strong>: …`, except for 'Abstract' itself.
jatsAbstract :: T.Text -> T.Text
jatsAbstract = T.strip . T.replace "<jats:p></jats:p>" "" . headings . tighten . collapse . unwrap . element "fig" "" . element "inline-formula" "[formula]"
  where
    tighten t = foldr (uncurry T.replace) t $
      [ (" <jats:" <> e <> ">", "<jats:" <> e <> ">") | e <- ["sup", "sub"] ] ++
      [ (close <> " " <> c, close <> c) | close <- "[formula]" : [ "</jats:" <> e <> ">" | e <- ["sup", "sub", "italic", "bold"] ], c <- [")", "]", ",", ".", ";", ":", "%", "’"] ] ++
      [ (open <> " <jats:", open <> "<jats:") | open <- ["(", "["] ] ++
      [ (open <> " ", open) | open <- ["<jats:p>", "<jats:title>"] ] ++ [ (" " <> close, close) | close <- ["</jats:p>", "</jats:title>"] ]
    -- replace an element & its contents: equations & graphical abstracts are only images, which we can't show
    -- TagSoup pairs self-closing elements. A missing closing tag must
    -- not cause all following paragraphs to disappear.
    element e with t
      | not (("<" <> tag) `T.isInfixOf` t) = t
      | otherwise = renderTags (remove (parseTags t))
      where
        tag = "jats:" <> e
        remove [] = []
        remove (TagOpen n _:rest) | n == tag =
          case dropWhile (/= TagClose tag) rest of
            [] -> remove rest
            _:after -> TagText with : remove after
        remove (x:xs) = x : remove xs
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
                    title' = T.dropWhileEnd (`T.elem` ":. ") title -- NOTE: 'A<jats:sc>bstract</jats:sc>' is by now 'A bstract'
                in if T.toLower (T.filter (/=' ') title') `elem` ["abstract", "graphicalabstract", "summary", ""] then body
                   else case T.stripPrefix "<jats:p>" (T.stripStart body) of
                          Just b  -> "<jats:p><jats:bold>" <> title' <> "</jats:bold>: " <> b
                          Nothing -> "<jats:p><jats:bold>" <> title' <> "</jats:bold></jats:p>" <> body
