{-# LANGUAGE OverloadedStrings #-}
module Annotation.Gwernnet where

import Control.Monad (when)
import Data.Maybe (fromMaybe)
import Data.Char (isSpace, toLower)
import qualified Data.ByteString.Lazy as BL (ByteString)
import qualified Data.ByteString.Lazy.Char8 as Char8 (length, splitAt)
-- import Text.HTML.TagSoup (isTagOpenName, parseTags, renderOptions, renderTags, renderTagsOptions, Tag(TagClose, TagOpen, TagText))
import qualified Data.Text as T (all, unlines, toCaseFold, cons, any, isInfixOf, isPrefixOf, isSuffixOf, map, null, replace, splitOn, takeWhile, toLower, unpack, unwords, words, Text)
import System.Exit (ExitCode(ExitFailure))
-- import Text.Pandoc (runPure, nullMeta, writeHtml5String, Pandoc(..))
import Text.Regex.TDFA ((=~))

import Annotation.Probe (ProbeResult(..), ProbeError(..), runProbe, fromScraper)
import Annotation.PDF (pdf)
import Config.FileExtension (fileExtensions)
import Image (imageMagickDimensionsInt, pixelWidth, pixelHeight, imageInversionClasses, thumbnailFilePath)
import LinkMetadataTypes (Metadata, MetadataItem, Failure(..), Path, MetadataFields(..), metadataItem)
import Metadata.Format (checkURL, cleanTitleHTML, sectionAnonymousRegex, footnoteRegex)
import Metadata.Author (cleanAuthors)
import Metadata.Calendar (PartialDate, parseDate, renderDate)
import Metadata.HTMLStructure (balancedHTMLFragment)
import Utils (pathDirectory, tshow, errorT, outputText, pathExtension, anyInfixT, anySuffixT, anyPrefixT, printGreen, printRed, sed, trim, delete) -- safeHtmlWriterOptions, sedMany
import Tags (listTagDirectoriesAll, abbreviateTag)
-- import Query (truncateTOCHTML)

import Text.HTML.TagSoup (renderTags, parseTags, isTagOpenName, Tag(TagClose, TagOpen, TagText))

-- Read the same parsed body as the abstract. Attributes and class tokens
-- have no required order, and a malformed TOC must not replace good data.
findDivContent :: [Tag T.Text] -> Either ProbeError (Maybe T.Text)
findDivContent tags = case dropWhile (not . target) tags of
  [] -> Right Nothing
  _:rest -> Just . renderTags <$> divContents rest
  where
    target (TagOpen "div" attrs) = lookup "id" attrs == Just "TOC" &&
      maybe False (elem "TOC" . T.words) (lookup "class" attrs)
    target _ = False

gwern :: Metadata -> Path -> IO (Either Failure (Path, MetadataItem))
gwern md p = asAnnotation <$> refreshEssay md p

-- Only an explicit opt-out on a successfully parsed page authorizes erasure.
-- A skipped URL, missing page or failed request cannot invalidate a previous scrape.
data DateField = Missing | Invalid T.Text | Observed PartialDate deriving (Eq, Show)

dateField :: T.Text -> DateField
dateField raw
  | raw `elem` ["", "N/A", "2009-01-01"] = Missing
  | otherwise = either (const (Invalid raw)) Observed (parseDate raw)

data EssayUpdate = SuppressAbstract
                 | Scraped Path (MetadataFields [(T.Text,T.Text)] DateField)
                 | OtherSource (Path, MetadataItem)

-- The historical fallback is only for constructing a new annotation.
dateOr :: T.Text -> DateField -> T.Text
dateOr _ (Observed d) = renderDate d
dateOr fallback _ = fallback

mergeRefresh :: (Path, MetadataItem) -> EssayUpdate -> IO (Path, MetadataItem)
mergeRefresh old@(p,(t,a,d,m,kv,tags,_)) update = case update of
  SuppressAbstract -> pure (p,(t,a,d,m,kv,tags,""))
  OtherSource (_, (title,author,issued,modified,_,_,body))
    | not (T.null body) -> pure (p,(title,author,issued,modified,kv,tags,body))
  Scraped _ (MetadataFields title author issued modified _ _ body)
    | not (T.null body) -> do
      let warn field raw = printRed ("Keeping stored " <> field <> " for " <> p <> " (received " <> raw <> ")")
          observed field previous value = case value of
            Invalid raw -> warn field raw >> pure previous
            _ -> pure (dateOr previous value)
      publication <- observed "publication date" d issued
      revision <- observed "modification date" m modified
      let conflict = not (T.null d) && d /= publication
      when conflict (warn "first publication date" publication)
      let byline = if T.null (trim author) || author == "N/A" then a else author
      pure (p,(title,byline,if conflict then d else publication,revision,kv,tags,body))
  _ -> pure old

asAnnotation :: ProbeResult EssayUpdate -> Either Failure (Path, MetadataItem)
asAnnotation (Found (OtherSource item)) = Right item
asAnnotation (Found (Scraped p fields)) =
  let issued = dateOr "" (publishedOn fields)
      modified = dateOr issued (addedOrModifiedOn fields)
  in Right (p, metadataItem fields { publishedOn = issued, addedOrModifiedOn = modified })
asAnnotation (ProbeFailed _) = Left Temporary
asAnnotation _ = Left Permanent

refreshEssay :: Metadata -> Path -> IO (ProbeResult EssayUpdate)
refreshEssay = scrapeWith download
  where
    -- Do not follow redirects. A redirect would duplicate the target's annotation.
    download page = do
      response <- runProbe "curl" ["--silent", "--max-filesize", "100000000",
                    "--write-out", "%{http_code}", "https://gwern.net/" <> page,
                    "--user-agent", "gwern+gwernscraping@gwern.net"]
      pure $ case response of
        Found bytes -> case Char8.splitAt (Char8.length bytes - 3) bytes of
          (body,"200") -> Found body
          (_,"404") -> NoMetadata
          (_,"410") -> NoMetadata
          _ -> ProbeFailed ServiceUnavailable
        other -> other

-- Saved-page adapter. No HTTP status trailer on an offline fixture.
gwernWith :: (T.Text -> IO (ExitCode, BL.ByteString)) -> Metadata -> Path -> IO (Either Failure (Path, MetadataItem))
gwernWith fetch md p = asAnnotation <$> scrapeWith saved md p
  where saved page = do
          (status, bytes) <- fetch page
          pure $ case status of
            ExitFailure _ -> ProbeFailed ServiceUnavailable
            _ -> Found bytes

legacyResult :: Either Failure (Path, MetadataItem) -> ProbeResult EssayUpdate
legacyResult = fromScraper . fmap OtherSource

scrapeWith :: (T.Text -> IO (ProbeResult BL.ByteString)) -> Metadata -> Path -> IO (ProbeResult EssayUpdate)
scrapeWith fetch md p
        | p == "/doc/index" || p == "doc/index" = legacyResult <$> gwerntoplevelDocAbstract
        | p == "/" || p == "" = return NoMetadata
        | ext == "pdf" = legacyResult <$> pdf md p
        -- skip potentially very large archives or files which cannot be parsed as HTML later on
        -- (a new kind of file is added in `Config.FileExtension`, not here)
        | T.cons '.' ext `elem` map T.toLower fileExtensions = return NoMetadata
        | anyPrefixT p ["metadata", "/metadata", "/blog/2", "blog/2"] ||
          anySuffixT p ["#external-links", "#see-also", "#see-also", "#see-alsos", "#see-also-1"
                       , "#see-also-2", "#footnotes", "#links", "#misc", "#miscellaneous", "#appendix"
                       , "#appendices", "#conclusion", "#conclusion-1", "#conclusion-2", "#media"
                       , "#writings", "#filmtv", "#music", "#books"] ||
          anyInfixT p ["index.html", "/index#"] ||
          ("/index#" `T.isInfixOf` p && "-section" `T.isSuffixOf` p)  = return NoMetadata
        | "/newsletter/" `T.isPrefixOf` p && T.any (== '#') p = return NoMetadata -- newsletter sections like '/newsletter/2022/01#fiction' do not have abstracts
        | p =~ sectionAnonymousRegex = return NoMetadata -- unnamed sections are unstable, and also will never have abstracts because they would've gotten a name as part of writing it.
        | p =~ footnoteRegex= return NoMetadata -- shortcut optimization: footnotes will never have abstracts (right? that would just be crazy hahaha ・・；)
        | T.any (== '.') p = errorT $ "Annotation.Gwernnet: attempted to scrape a file, as indicated by a period in its URL? This should be impossible as all file-types should be excluded, and essays aren't allowed to have periods in their name. Look into this. Path was: " <> p
        | otherwise =
            do let p' = sed "^/" "" $ delete "https://gwern.net/" p
               let indexP = "doc/" `T.isPrefixOf` p' && "/index" `T.isInfixOf` p'
               printGreen p'
               checkURL p
               result <- fetch p'
               case result of
                 ProbeFailed err -> printRed ("Gwern.net download failed: " <> p) >> pure (ProbeFailed err)
                 NoMetadata -> pure NoMetadata
                 Found bs
                   | Char8.length bs > 100000000 -> pure (ProbeFailed (Malformed "oversized essay"))
                   | otherwise -> parsePage p' indexP (outputText bs)
        where
          parsePage p' indexP b
            | TagClose "body" `notElem` f || not (any (isTagOpenName "body") f) =
                pure (ProbeFailed (Malformed "incomplete essay"))
            | Left err <- parsed = pure (ProbeFailed err)
            | Right (essay,sectTitle,abstract,toc) <- parsed = do
                let title = cleanTitleHTML (essayTitle essay)
                    date = dateField (essayIssued essay)
                    -- Field 5 records page modification for Gwern.net essays.
                    dateModified = dateField (essayModified essay)
                    description = descriptionHTML (essayDescription essay)
                    keywordTags = if "#" `T.isInfixOf` p then [] else essayKeywords essay
                    author' = if indexP then "" else cleanAuthors (essayAuthor essay)
                    thumbnail = fromMaybe "" (essayThumbnail essay)
                    thumbnail' = if "https://gwern.net/static/img/logo/logo-whitebg-large-border.png" `T.isPrefixOf` thumbnail
                                 then "" else delete "https://gwern.net/" thumbnail
                    thumbnailText = fromMaybe "" (essayThumbnailAlt essay)
                    thumbnailCSS = essayThumbnailClasses essay
                when (not (T.null thumbnail') && T.null thumbnailText) $
                  print ("Minor Warning: no thumbnail-text alt text defined for URL " <> p)

                dimensions <- if T.null thumbnail' then return Nothing else Just <$> imageMagickDimensionsInt (thumbnailFilePath (T.unpack thumbnail')) -- OK: a file
                -- Do not turn an unreviewed color heuristic into a manual
                -- invert-not override: leave unknown thumbnails unclassified.
                let thumbnailClasses = imageInversionClasses md (T.cons '/' thumbnail') thumbnailCSS
                let thumbnailFigure = case dimensions of
                     Nothing -> ""
                     Just dims ->
                      let imgClass =  "class=\"float-right page-thumbnail " <> T.unwords thumbnailClasses <> "\""
                      in ("<figure><img " <> imgClass <> " height=\"" <> tshow (pixelHeight dims) <> "\" width=\"" <> tshow (pixelWidth dims) <> "\" src=\"/" <> thumbnail' <> "\" title=\"" <> thumbnailText <> "\" alt=\"\"></figure>")

                let doi = [] -- I explored the idea but DOIs are too expensive & ultimately do little useful
                -- let footnotesP = "<section class=\"footnotes\"" `isInfixOf` b

                let toc' = case toc of
                      Nothing -> ""
                      Just t -> let t' = trim t in if t' == "" then "" else "<div class=\"columns TOC\">" <> t <> "</div>"

                let gabstract = gwernAbstract p' description toc' abstract
                let title' = if T.null sectTitle then title else title <> " § " <> sectTitle

                let combinedAnnotation = (if "</figure>" `T.isInfixOf` gabstract || "<img>" `T.isInfixOf` gabstract || T.null gabstract then "" else thumbnailFigure) <> -- some pages like /question have an image inside the abstract; preserve that if it's there
                                         gabstract

                pure $ case abstract of
                  _ | T.null title -> ProbeFailed (Malformed "missing essay title")
                    | title == "404 Not Found" || gabstract == "404 Not Found Error: no page by this name!" -> NoMetadata
                  OptOut -> Found SuppressAbstract
                  _ | T.null gabstract && null keywordTags -> NoMetadata
                  _ -> Found (Scraped p (MetadataFields title' author' date dateModified doi keywordTags combinedAnnotation))
            where
              f = stripDateAnnotations $ unwrapFigures $ parseTags b
              parsed = do
                essay <- parseEssayMetadata (takeWhile dropToBody f)
                (title,abstract) <- scopedAbstract (scopeOf p') f
                toc <- findDivContent $ takeWhile (/= TagClose "body") $ dropWhile dropToBody f
                pure (essay,title,abstract,toc)

          ext :: T.Text
          ext =  T.map toLower $ delete "." $ pathExtension $ T.takeWhile (/='#') p

-- The HTML adapter and a future local-source reader can share the fields
-- that drive annotation generation. A missing optional tag differs from a
-- malformed one. Read only recognized head metadata, never body examples.
data EssayMetadata = EssayMetadata
  { essayTitle :: T.Text
  , essayAuthor :: T.Text
  , essayIssued :: T.Text
  , essayModified :: T.Text
  , essayDescription :: Description
  , essayKeywords :: [T.Text]
  , essayThumbnail :: Maybe T.Text
  , essayThumbnailAlt :: Maybe T.Text
  , essayThumbnailClasses :: [T.Text]
  } deriving (Eq, Show)

-- TagSoup decodes entities in attributes. The live plain description
-- must be escaped exactly once when it becomes HTML. An active legacy
-- description-raw tag already carries markup. A comment is neither.
data Description = PlainDescription T.Text | LegacyHTML T.Text deriving (Eq, Show)

descriptionHTML :: Description -> T.Text
descriptionHTML (PlainDescription t) = renderTags [TagText t]
descriptionHTML (LegacyHTML t) = t

parseEssayMetadata :: [Tag T.Text] -> Either ProbeError EssayMetadata
parseEssayMetadata tags = do
  title <- named "title"
  when (T.null (trim title)) $ Left (Malformed "missing essay title")
  keywords <- named "keywords"
  raw <- field "name" "description-raw"
  description <- case raw of
    Just t | not (T.null t) -> pure (LegacyHTML t)
    _ -> PlainDescription <$> named "description"
  EssayMetadata title <$> named "author" <*> named "dc.date.issued" <*> named "dcterms.modified"
    <*> pure description <*> pure (if T.null keywords then [] else T.splitOn ", " keywords)
    <*> field "property" "og:image" <*> field "property" "og:image:alt"
    <*> (maybe [] T.words <$> field "property" "gwern:thumbnail:css-classes")
  where
    metas = [[(T.toCaseFold key,value) | (key,value) <- attrs]
            | TagOpen tag attrs <- tags, T.toCaseFold tag == "meta"]
    named key = fromMaybe "" <$> field "name" key
    field attr key = do
      values <- traverse readContent [attrs | attrs <- metas, (attr,key) `elem` attrs]
      case values of
        [] -> Right Nothing
        v:vs | all (==v) vs -> Right (Just v)
             | otherwise -> Left (Malformed ("conflicting " ++ show key))
      where
        readContent attrs = case ([v | (k,v) <- attrs, k == attr], [v | ("content",v) <- attrs]) of
          ([_],[v]) -> Right v
          _ -> Left (Malformed ("malformed " ++ show key))

-- skip the complex gwernAbstract logic: /doc/index is special because it has only subdirectories, is not tagged, and is the entry point. We just generate the ToC directly from a recursive tree of subdirectories with 'index.md' entries:
gwerntoplevelDocAbstract :: IO (Either Failure (Path, MetadataItem))
gwerntoplevelDocAbstract = do allDirs <- listTagDirectoriesAll ["doc/"]
                              let allDirLinks = T.unlines $ map (\d -> "<li><a class='link-page link-tag directory-indexes-downwards link-annotated' data-link-icon='arrow-down' data-link-icon-type='svg' rel='tag' href=\"" <> d <> "\">" <> abbreviateTag (delete "/doc/" $ pathDirectory d) <> "</a></li>") allDirs
                              return $ Right ("/doc/index", ("doc tag","N/A","","",[],[], "<p>Bibliography for tag <em>doc</em>, most recent first: " <> tshow (length allDirs) <> " tags (<a href='/index' class='link-page link-tag directory-indexes-upwards link-annotated' data-link-icon='arrow-up-left' data-link-icon-type='svg' rel='tag' title='Link to parent directory'>parent</a>).</p> <div class=\"columns TOC\"> <ul>" <> allDirLinks <> "</ul> </div>"))

data Scope = WholePage | NamedSection T.Text deriving (Eq, Show)
data Abstract = Absent | OptOut | Present [Tag T.Text] deriving (Eq, Show)

scopeOf :: T.Text -> Scope
scopeOf path = case T.splitOn "#" path of
  _:anchor:_ -> NamedSection anchor
  _ -> WholePage

-- Only a complete abstract belonging to this page or this specific section
-- may opt out. A nested section's policy must never clear its parent.
scopedAbstract :: Scope -> [Tag T.Text] -> Either ProbeError (T.Text, Abstract)
scopedAbstract scope tags = do
  let body = takeWhile (/= TagClose "body") $ dropWhile dropToBody tags
      heading tag = tag `elem` ["h1","h2","h3","h4","h5","h6"]
      (title,within) = case scope of
        WholePage -> ("",takeWhile dropToSectionEnd body)
        NamedSection anchor -> case dropWhile (dropToID anchor) body of
          start@(TagOpen tag _) : rest | tag == "section" || heading tag ->
            let section = takeWhile dropToSectionEnd rest
            in (sectionTitle anchor (start : section),section)
          _ -> ("",[])
      classes = maybe [] T.words . lookup "class"
      matches (TagOpen "div" attrs) = any (`elem` classes attrs) ["abstract","abstract-collapse","abstract-collapse-only"]
      -- Older pages can put IDs directly on headings without a section
      -- wrapper. Stop the search there, but keep headings inside a found div.
      matches (TagOpen tag attrs) = heading tag && lookup "id" attrs /= Nothing
      matches _ = False
  result <- case dropWhile (not . matches) within of
    TagOpen "div" attrs : rest -> do
      content <- divContents rest
      pure $ if "scrape-abstract-not" `elem` classes attrs then OptOut else Present content
    _ -> pure Absent
  pure (title,result)

-- Input starts immediately after the opening div. Check the contents
-- before trusting an opt-out, even if none of that HTML would be displayed.
divContents :: [Tag T.Text] -> Either ProbeError [Tag T.Text]
divContents = go (1 :: Int) []
  where
    go _ _ [] = Left (Malformed "unterminated div")
    go 1 acc (TagClose "div" : _) =
      let inside = reverse acc
      in if balancedHTMLFragment (renderTags inside)
           then Right inside else Left (Malformed "unbalanced div contents")
    go n acc (t:ts) = go (case t of TagOpen "div" _ -> n+1; TagClose "div" -> n-1; _ -> n) (t:acc) ts

gwernAbstract :: T.Text -> T.Text -> T.Text -> Abstract -> T.Text
gwernAbstract p' description toc abstract =
  let baseURL = T.takeWhile (/= '#') p'
      abstrct = case abstract of
        Present ts -> trim $ renderTags $ unwrapAbstract ts
        _ -> ""
      block = anyPrefixT abstrct ["<p>", "<p ", "<figure", "<div", "<blockquote", "<ul", "<ol", "<table", "<pre", "<dl"]
      content | T.null abstrct || block = abstrct
              | otherwise = "<p>" <> abstrct <> "</p>"
      abstrct' = trim (content <> " " <> toc)
      -- combine description + abstract; if there's no abstract, settle for the description:
      abstrct'' | description /= "" && abstrct' /= "" = "<div class=\"page-description-annotation\"><p>"<>description<>"</p></div>"<>
                                                              abstrct'
                | description == "" && abstrct' /= "" = abstrct'
                | description /= "" && abstrct' == "" = "<p>"<>description<>"</p>"
                | otherwise = ""
      abstrct''' = delete "<p><span class=\"print-mode-not reader-mode-not\"><strong>Note</strong>: to hide apparatus like the links, you can use reader-mode (<span class=\"reader-mode-selector-inline\"><!-- non-empty span placeholder --></span>).</div></p>" $
                   trim $ T.replace "href=\"#" ("href=\"/"<>baseURL<>"#") abstrct'' -- turn relative anchor paths into absolute paths
      abstrct'''' = sed " id=\"fnref[0-9]+\"" "" abstrct''' -- rm footnote IDs - cause problems when transcluded
  in if "#" `T.isInfixOf` p' && T.null abstrct then "" else abstrct''''

-- The conventional outer blockquote is editorial wrapping. Keep nested
-- admonitions, separate quotations and any content following those blocks.
unwrapAbstract :: [Tag T.Text] -> [Tag T.Text]
unwrapAbstract tags = case dropWhile blank tags of
  TagOpen "blockquote" [] : rest -> case dropWhile blank (reverse rest) of
    TagClose "blockquote" : rev | let inside = reverse rev, balancedHTMLFragment (renderTags inside) -> inside
    _ -> tags
  _ -> tags
  where
    blank (TagText t) = T.all isSpace t
    blank _ = False

-- Our compiled pages wrap a figure's image & caption in paragraphs, `<figure><p><img></p><figcaption><p>Foo</p></figcaption></figure>`,
-- but annotations do not (& `sync.sh` lints for it), so we convert them when scraping our pages. A caption of several paragraphs is left alone.
unwrapFigures :: [Tag T.Text] -> [Tag T.Text]
unwrapFigures (TagOpen "p" [] : img@(TagOpen "img" _) : TagClose "p" : ts) = img : unwrapFigures ts
unwrapFigures (caption@(TagOpen "figcaption" _) : TagOpen "p" [] : ts)
  | (contents, TagClose "p" : ts'@(TagClose "figcaption" : _)) <- break (== TagClose "p") ts = caption : contents ++ unwrapFigures ts'
unwrapFigures (t : ts) = t : unwrapFigures ts
unwrapFigures [] = []

-- Undo `Metadata.Date.dateRangeDuration`. A page shows dates with durations & the years elapsed, as of that compile:
-- `<span class="date-range">1976<sub><span title="1976 was 50 years ago.">50ya</span></sub></span>`, or
-- `<span class="date-range" title="The date range 1788–1858 lasted 70 years, ending 168 years ago.">1788<span class="subsup"><sub>70</sub><sup>–</sup></span>1858<sub>…</sub></span>`.
-- None of that may be stored in an annotation: it would be wrong by next year, and compiling the annotation adds it again,
-- so that ranges were annotated twice ("2012–2013 13ya 13ya").
stripDateAnnotations :: [Tag T.Text] -> [Tag T.Text]
stripDateAnnotations = go []
  where
    -- the stack records, for each open span, whether it is a date-range (and so is dropped):
    go stack (TagOpen "sub" _ : TagOpen "span" as : ts)
      | maybe False (" ago." `T.isSuffixOf`) (lookup "title" as) = go stack $ drop 1 $ dropWhile (/= TagClose "sub") ts
    go stack (TagOpen "span" [("class","subsup")] : TagOpen "sub" _ : TagText _ : TagClose "sub" : TagOpen "sup" _ : TagText "–" : TagClose "sup" : TagClose "span" : ts)
      | or stack = TagText "–" : go stack ts
    go stack (t@(TagOpen "span" as) : ts) = let date = lookup "class" as == Just "date-range" in [t | not date] ++ go (date:stack) ts
    go (date:stack) (t@(TagClose "span") : ts) = [t | not date] ++ go stack ts
    go stack (t : ts) = t : go stack ts
    go _ [] = []

-- The title (inline HTML) of the section with a given ID, from the page's tags starting at the element with that ID: the contents
-- of the self-link which every heading has, `<section id="foo"><h1><a href="#foo">_Foo_ Bar</a></h1>`.
--
-- An anchor need not be a section: it may be a `<span id="foo">` in the middle of a paragraph, which has no title, so the
-- result is then "". (We used to take whatever link came next after the anchor, which labeled such annotations with unrelated
-- text like 'Radiance: A Novel § 75</sup>', from a footnote link.) The contents are kept whole, aside from removing
-- presentational spans *with* their closing tags: skipping to the first text dropped any tag which opened the heading but not
-- its closing tag, eg. "`srcset` Mobile Optimization" → 'srcset</code> Mobile Optimization'.
sectionTitle :: T.Text -> [Tag T.Text] -> T.Text
sectionTitle anchor = go
  where go (TagOpen h as : rest)
          | h `elem` ["h1", "h2", "h3", "h4", "h5", "h6"] || (h == "p" && lookup "class" as == Just "heading") -- (there is no <h7>, so deeper headings are paragraphs)
          , (TagOpen _ attrs : link) <- dropWhile (not . isTagOpenName "a") $ takeWhile (/= TagClose h) rest
          , lookup "href" attrs == Just ("#" <> anchor)
              = T.unwords $ T.words $ renderTags $ unspan [] $ takeWhile (/= TagClose "a") link
        go (_ : rest) = go rest
        go []         = ""
        -- the stack records, for each open span, whether it was kept:
        unspan :: [Bool] -> [Tag T.Text] -> [Tag T.Text]
        unspan stack (t@(TagOpen "span" attrs) : ts) = let kept = maybe (not $ null attrs) (`notElem` ["smallcaps", "link-auto-first"]) (lookup "class" attrs)
                                                       in [t | kept] ++ unspan (kept:stack) ts
        unspan (kept:stack) (t@(TagClose "span") : ts) = [t | kept] ++ unspan stack ts
        unspan stack (t : ts) = t : unspan stack ts
        unspan _ [] = []

dropToBody, dropToSectionEnd :: Tag T.Text -> Bool
dropToID :: T.Text -> Tag T.Text -> Bool
dropToID    i (TagOpen _ attrs) = case lookup "id" attrs of
                                             Nothing -> True
                                             Just id' -> i /= id'
dropToID _ _                               = True
dropToBody (TagOpen "body" _) = False
dropToBody _ = True
dropToSectionEnd (TagClose "section") = False
dropToSectionEnd (TagOpen "section" _) = False -- sections are recursively nested, and we want just the *current* section, not all the nested subsections as well!
dropToSectionEnd _ = True

-- gwernTOC :: Bool -> Bool -> String -> [Tag String] -> String
-- gwernTOC footnotesP indexP p' f =
--    -- Pandoc declines to add an ID to footnotes section; on Gwern.net, we override this by at compile-time rewriting the <section> to have `#footnotes`:
--   (\tc'' -> if not footnotesP then tc'' else sed "</ul>\n? *</div>$" "<li><a href=\"#footnotes\">Footnotes</a></li></ul></div>" tc'') $
--  -- for tags, condense the ToC by removing the See Also & Miscellaneous <h1>s, and the Links wrapper around the individual entries:
--  (\tc' -> if not indexP then tc'
--    else sedMany [("</li>\n          \n        </ul>",""),
--                  ("<li>\n            <a class=\"id-not\" href=\"#miscellaneous\"><span>Miscellaneous</span></a>\n          </li>", ""),
--                  ("<li>\n            <a class=\"id-not\" href=\"#miscellaneous\">Miscellaneous</a>\n          </li>", ""),
--                  ("<li>\n            <a class=\"id-not\" href=\"#links\"><span>Links</span></a>\n            <ul>", ""),
--                  ("<li>\n            <a class=\"id-not\" href=\"#links\">Links</a>\n            <ul>", ""),
--                  ("<li>\n            <a class=\"id-not\" href=\"#see-also\"><span>See Also</span></a>\n          </li>", ""),
--                  ("<li>\n            <a class=\"id-not\" href=\"#see-also\">See Also</a>\n          </li>", ""),
--                  ("<li>\n            <a class=\"id-not\" href=\"#link-bibliography\"><span>Bibliography</span></a>\n          </li>", ""),
--                  ("<li>\n            <a class=\"id-not\" href=\"#link-bibliography\">Bibliography</a>\n          </li>", ""),
--                  ("class=\"footnote-ref\" role=\"doc-noteref\"", "")
--                 ] tc') $
--  (\tc -> -- add columns class to condense it in popups/tags
--         (if indexP then id else replace "<div class=\"columns\"><div class=\"TOC\">" "<div class=\"columns TOC\">") $
--         -- WARNING: Pandoc generates redundant <span></span> wrappers by abusing the span wrapper trick while removing header self-links <https://github.com/jgm/pandoc/issues/8020>; so since those are the only <span>s which should be in ToCs (...right? [EDIT: no, the subscript citations are]), we'll remove them. TODO (<=2024-04-07): should be fixed in Pandoc HEAD, so remove this after a full upgrade.
--         sed "<span>(.*)</span>" "\\1" $
--         (if '#'`elem`p' then (\t -> let toc = truncateTOC p' t in if toc /= "" then "<div class=\"columns TOC\">" ++ toc ++ "</div>" else "") else replace "<a href=" "<a class=\"id-not\" href=") $
--         -- NOTE: we strip the `id="TOC"`, and all other link IDs on TOC subentries, deliberately because the ID will cause HTML validation problems when abstracts get transcluded into tags/link-bibliographies/backlinks.
--         sed " id=\"[a-z0-9-]+\">" ">" $ delete " id=\"markdownBody\"" $ delete " id=\"TOC\"" "") index
--         where
--           index = if length indexType1 > length indexType2 then indexType1 else indexType2
--           indexType1 = delete "markdownBody" $ delete "directory-indexes" $ replace "columns" "columns TOC" $ renderTagsOptions renderOptions $
--             takeWhile (\e' -> e' /= TagClose "div") $ dropWhile (\e -> e /=  TagOpen "div" [("id","markdownBody"),("class","markdownBody directory-indexes columns")]) f
--           indexType2 = renderTagsOptions renderOptions $
--                        [TagOpen "div" [("class","columns")]] ++
--                        (takeWhile (\e' -> e' /= TagClose "div")  $ dropWhile (\e -> e /= TagOpen "div" [("id","TOC"), ("class","TOC")]) f) ++
--                        [TagClose "div"]

-- truncateTOC :: String -> String -> String
-- truncateTOC p' toc = let pndc = truncateTOCHTML (T.pack (sed ".*#" "" p')) (T.pack toc) in
--                        if null pndc then "" else
--                            case runPure $ writeHtml5String safeHtmlWriterOptions (Pandoc nullMeta (init pndc)) of
--                              Left e -> error ("Failed to compile truncated ToC: " ++ show p' ++ show toc ++ show e)
--                              Right text -> T.unpack text
