{-# LANGUAGE OverloadedStrings #-}
module Annotation.Gwernnet where

import Control.Monad (when)
import Data.Char (toLower)
import qualified Data.ByteString.Lazy as BL (ByteString)
import qualified Data.ByteString.Lazy.Char8 as Char8 (length, splitAt)
-- import Text.HTML.TagSoup (isTagOpenName, parseTags, renderOptions, renderTags, renderTagsOptions, Tag(TagClose, TagOpen, TagText))
import qualified Data.Text as T (unlines, toUpper, cons, any, concat, isInfixOf, isPrefixOf, isSuffixOf, map, null, replace, splitOn, takeWhile, unpack, unwords, words, Text)
import System.Exit (ExitCode(ExitFailure))
-- import Text.Pandoc (runPure, nullMeta, writeHtml5String, Pandoc(..))
import Text.Regex.TDFA ((=~))

import Annotation.Probe (ProbeResult(..), ProbeError(..), runProbe, fromScraper)
import Annotation.PDF (pdf)
import Image (imageMagickDimensionsInt, pixelWidth, pixelHeight, imageInversionClasses, thumbnailFilePath)
import LinkMetadataTypes (Metadata, MetadataItem, Failure(..), Path)
import Metadata.Format (checkURL, cleanTitleHTML, sectionAnonymousRegex, footnoteRegex)
import Metadata.Author (cleanAuthors)
import Metadata.Date (isDate)
import Utils (pathDirectory, tshow, errorT, outputText, pathExtension, anyInfixT, anySuffixT, anyPrefixT, printGreen, printRed, sed, trim, delete) -- safeHtmlWriterOptions, sedMany
import Tags (listTagDirectoriesAll, abbreviateTag)
-- import Query (truncateTOCHTML)

import Text.HTML.TagSoup (renderTags, parseTags, isTagOpenName, Tag(TagClose, TagOpen))

-- | Extracts the content of the first div with the specified id and class.
findDivContent :: T.Text -> Maybe T.Text
findDivContent html = renderTags <$> extractDivContents 0 (parseTags html)
  where
    targetOpenTag = TagOpen "div" [("id", "TOC"), ("class", "TOC")]

    -- Recursively search for the target div, tracking nesting level to find the matching closing tag.
    extractDivContents :: Int -> [Tag T.Text] -> Maybe [Tag T.Text]
    extractDivContents _ [] = Nothing  -- End of tags, target not found.
    extractDivContents level (tag:tags)
      | tag == targetOpenTag && level == 0 = Just $ takeContent 1 tags
      | otherwise = extractDivContents level tags

    -- Take tags until the matching closing tag for the target div is found, considering nested divs.
    takeContent :: Int -> [Tag T.Text] -> [Tag T.Text]
    takeContent 0 _ = []  -- Closed target div.
    takeContent level (tag:tags)
      | tag == TagOpen "div" [] = tag : takeContent (level + 1) tags  -- Found a nested open div.
      | tag == TagClose "div" && level == 1 = []  -- Found the closing tag of target div.
      | tag == TagClose "div" = tag : takeContent (level - 1) tags  -- Found a closing tag of a nested div.
      | otherwise = tag : takeContent level tags  -- Continue with the next tag.
    takeContent x y = error $ "Gwernnet.hs: findDivContent: takeContent: pattern-match failed, which should be impossible: " ++ show x ++ " : " ++ show y

gwern :: Metadata -> Path -> IO (Either Failure (Path, MetadataItem))
gwern md p = asAnnotation <$> refreshEssay md p

-- Only an explicit opt-out on a successfully parsed page authorizes erasure.
-- A skipped URL, missing page or failed request cannot invalidate a previous scrape.
data EssayUpdate = SuppressAbstract | Scraped (Path, MetadataItem)

asAnnotation :: ProbeResult EssayUpdate -> Either Failure (Path, MetadataItem)
asAnnotation (Found (Scraped item)) = Right item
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
legacyResult = fromScraper . fmap Scraped

scrapeWith :: (T.Text -> IO (ProbeResult BL.ByteString)) -> Metadata -> Path -> IO (ProbeResult EssayUpdate)
scrapeWith fetch md p
        | p == "/doc/index" || p == "doc/index" = legacyResult <$> gwerntoplevelDocAbstract
        | p == "/" || p == "" = return NoMetadata
        | ext == "pdf" = legacyResult <$> pdf md p
        -- skip potentially very large archives or files which cannot be parsed as HTML later on
        -- REMINDER: add new formats to LinkIcon!
        -- TODO: figure out somewhere sensible to factor out all the redundant lists of file extensions.
        | ext `elem` ["avi", "bmp", "conf", "css", "csv", "doc", "docx", "ebt", "epub"
                     , "gif", "hi", "hs", "htm", "html", "ico", "idx", "img"
                     , "jpeg", "jpg", "js", "json", "jsonl", "maff", "mdb", "mht"
                     , "mp3", "mp4", "mkv", "o", "ods", "opml", "pack", "md", "patch"
                     , "php", "png", "r", "rm", "sh", "svg", "swf", "tar", "ttf", "txt"
                     , "wav", "webm", "xcf", "xls", "xlsx", "xml", "xz", "zip", "sqlite"
                     , "par2", "pkl", "h5", "t7", "weights", "el", "py", "lean", "srt", "ass"
                     ] = return NoMetadata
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
            | otherwise = do
                        let title = cleanTitleHTML $ T.concat $ map safeTitle metas
                        let date = let dateTmp = T.concat $ map safeDateIssued metas
                                       in if dateTmp=="N/A" || dateTmp=="2009-01-01" || not (isDate dateTmp) then "" else dateTmp
                        -- GTX field 5 intentionally tracks page modification, not annotation addition, for Gwern.net pages.
                        -- Keep this separate from the first-public-release date above; see GTX.hs for the source-dependent semantics.
                        let dateModified = let dateTmp = T.concat $ map safeDateModified metas
                                       in if dateTmp=="N/A" || dateTmp=="2009-01-01" || not (isDate dateTmp) then date else dateTmp
                        let description = T.concat $ map safeDescription metas
                        let keywordTags = if "#" `T.isInfixOf` p then [] else
                                            concatMap safeKeywords metas
                        let author = cleanAuthors $ T.concat $ map safeAuthor metas
                        let author' = if indexP then "" else author
                        let thumbnail = if not (any filterThumbnail metas) then "" else
                                          safeContent $ head $ filter filterThumbnail metas
                        let thumbnail' = if "https://gwern.net/static/img/logo/logo-whitebg-large-border.png" `T.isPrefixOf` thumbnail then "" else delete "https://gwern.net/" thumbnail
                        let thumbnailText = if not (any filterThumbnailText metas) then "" else -- WARNING: if there is no thumbnail-text, then bad things will happen downstream as the thumbnail gets rendered as solely an <img> rather than a <figure><img>. We will assume the author will always have a thumbnail-text set.
                                          safeContent $ head $ filter filterThumbnailText metas
                        when (T.null thumbnailText) $ print ("Minor Warning: no thumbnail-text alt text defined for URL " <> p)
                        let thumbnailCSS = T.words $ safeContent $ head $ filter filterThumbnailCSS metas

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

                        let toc = findDivContent b
                        let toc' = case toc of
                              Nothing -> ""
                              Just t -> let t' = trim t in if t' == "" then "" else "<div class=\"columns TOC\">" <> t <> "</div>"

                        let (sectTitle,body) = gwernAbstract ("/index" `T.isSuffixOf` p' || "newsletter/" `T.isPrefixOf` p') p' description toc' f

                        let gabstract = maybe "" id body
                        let title' = if T.null sectTitle then title else title <> " § " <> sectTitle

                        let combinedAnnotation = (if "</figure>" `T.isInfixOf` gabstract || "<img>" `T.isInfixOf` gabstract || T.null gabstract then "" else thumbnailFigure) <> -- some pages like /question have an image inside the abstract; preserve that if it's there
                                                 gabstract

                        pure $ case body of
                          _ | T.null title -> ProbeFailed (Malformed "missing essay title")
                            | title == "404 Not Found" || gabstract == "404 Not Found Error: no page by this name!" -> NoMetadata
                          Nothing -> Found SuppressAbstract
                          Just "" | null keywordTags -> NoMetadata
                          Just _ -> Found (Scraped (p, (title', author', date, dateModified, doi, keywordTags, combinedAnnotation)))
            where
              f = unwrapFigures $ parseTags b
              metas = filter (isTagOpenName "meta") f

          ext :: T.Text
          ext =  T.map toLower $ delete "." $ pathExtension $ T.takeWhile (/='#') p

          filterThumbnail, filterThumbnailText, filterThumbnailCSS :: Tag T.Text -> Bool
          filterThumbnail     = isMetaTag "og:image"
          filterThumbnailText = isMetaTag "og:image:alt"
          filterThumbnailCSS  = isMetaTag "gwern:thumbnail:css-classes"

          isMetaTag :: T.Text -> Tag T.Text -> Bool
          isMetaTag prop (TagOpen "meta" [("property", p'), _]) = p' == prop
          isMetaTag _ _ = False

          safeTitle, safeDateIssued, safeDateModified, safeDescription, safeAuthor, safeContent :: Tag T.Text -> T.Text
          safeKeywords :: Tag T.Text -> [T.Text]

          safeTitle        = safeTagContent "title"
          safeDateIssued   = safeTagContent "dc.date.issued"
          safeDateModified = safeTagContent "dcterms.modified"
          safeDescription  = safeTagContent "description-raw"
          safeAuthor       = safeTagContent "author"
          safeContent      = safeMetaContent

          safeKeywords (TagOpen _ (x:y)) = if snd x == "keywords" && not (T.null (snd (head y))) then T.splitOn ", " $ snd $ head y else []
          safeKeywords x = errorT $ malformedError "safeKeywords" x

          safeTagContent :: T.Text -> Tag T.Text -> T.Text
          safeTagContent key (TagOpen _ (k:v)) = if snd k == key then snd $ head v else ""
          safeTagContent key x = errorT $ malformedError ("safe" <> T.toUpper key) x

          safeMetaContent :: Tag T.Text -> T.Text
          safeMetaContent (TagOpen _ [_, ("content", content)]) = content
          safeMetaContent x = errorT $ malformedError "safeContent" x

          malformedError :: T.Text -> Tag T.Text -> T.Text
          malformedError func x = "Annotation.Gwernnet." <> func <> ": malformed tags failed to be TagOpen? original: " <> tshow x

-- skip the complex gwernAbstract logic: /doc/index is special because it has only subdirectories, is not tagged, and is the entry point. We just generate the ToC directly from a recursive tree of subdirectories with 'index.md' entries:
gwerntoplevelDocAbstract :: IO (Either Failure (Path, MetadataItem))
gwerntoplevelDocAbstract = do allDirs <- listTagDirectoriesAll ["doc/"]
                              let allDirLinks = T.unlines $ map (\d -> "<li><a class='link-page link-tag directory-indexes-downwards link-annotated' data-link-icon='arrow-down' data-link-icon-type='svg' rel='tag' href=\"" <> d <> "\">" <> abbreviateTag (delete "/doc/" $ pathDirectory d) <> "</a></li>") allDirs
                              return $ Right ("/doc/index", ("doc tag","N/A","","",[],[], "<p>Bibliography for tag <em>doc</em>, most recent first: " <> tshow (length allDirs) <> " tags (<a href='/index' class='link-page link-tag directory-indexes-upwards link-annotated' data-link-icon='arrow-up-left' data-link-icon-type='svg' rel='tag' title='Link to parent directory'>parent</a>).</p> <div class=\"columns TOC\"> <ul>" <> allDirLinks <> "</ul> </div>"))

gwernAbstract :: Bool -> T.Text -> T.Text -> T.Text -> [Tag T.Text] -> (T.Text,Maybe T.Text)
gwernAbstract _ p' description toc f =
  let anchor  = sed ".*#" "" p'
      baseURL = sed "#.*" "" p'
      (t,abstrctRw, abstrct) = if not ("#" `T.isInfixOf` p') then ("", takeWhile takeToAbstract $ dropWhile dropToAbstract $ dropWhile dropToBody f, trim $ renderTags $ filter filterAbstract $ takeWhile takeToAbstract $ dropWhile dropToAbstract $ dropWhile dropToBody f)
        -- if there is an anchor, then there may be an abstract after it which is a better annotation than the first abstract on the page.
        -- Examples of this are appendices like /Timing#reverse-salients, which have not been split out to a standalone page, but also have their own abstract which is more relevant than the top-level abstract of /Timing.
                else let
                         beginning = dropWhile (dropToID anchor) $ dropWhile dropToBody f
                         titleClean = sectionTitle anchor beginning
                         abstractRaw = takeWhile takeToAbstract $ dropWhile dropToAbstract $ takeWhile dropToSectionEnd $ drop 1 beginning
                         restofpageAbstract = delete "<p><span class=\"print-mode-not reader-mode-not\"><strong>Note</strong>: to hide apparatus like the links, you can use reader-mode (<span class=\"reader-mode-selector-inline\"><!-- non-empty span placeholder --></span>).</div></p>" $
                                              trim $ renderTags $ filter filterAbstract abstractRaw
                         in (titleClean, abstractRaw, restofpageAbstract)
      abstrct'  = (if anyPrefixT abstrct ["<p>", "<p>", "<figure>"] then abstrct
                    else if T.null abstrct then "" else "<p>"<>abstrct<>"</p>") <> " " <> toc
      -- combine description + abstract; if there's no abstract, settle for the description:
      abstrct'' | description /= "" && abstrct' /= "" = "<div class=\"page-description-annotation\"><p>"<>description<>"</p></div>"<>
                                                              abstrct'
                | description == "" && abstrct' /= "" = abstrct'
                | description /= "" && abstrct' == "" = "<p>"<>description<>"</p>"
                | otherwise = ""
      abstrct''' = delete "<p><span class=\"print-mode-not reader-mode-not\"><strong>Note</strong>: to hide apparatus like the links, you can use reader-mode (<span class=\"reader-mode-selector-inline\"><!-- non-empty span placeholder --></span>).</div></p>" $
                   trim $ T.replace "href=\"#" ("href=\"/"<>baseURL<>"#") abstrct'' -- turn relative anchor paths into absolute paths
      abstrct'''' = sed " id=\"fnref[0-9]+\"" "" abstrct''' -- rm footnote IDs - cause problems when transcluded
      suppressed = case abstrctRw of
        TagOpen "div" attrs : _ -> maybe False (elem "scrape-abstract-not" . T.words) (lookup "class" attrs)
        _ -> False
  in (t, if suppressed then Nothing else
           Just (if "#" `T.isInfixOf` p' && T.null abstrct then "" else abstrct''''))

-- Our compiled pages wrap a figure's image & caption in paragraphs, `<figure><p><img></p><figcaption><p>Foo</p></figcaption></figure>`,
-- but annotations do not (& `sync.sh` lints for it), so we convert them when scraping our pages. A caption of several paragraphs is left alone.
unwrapFigures :: [Tag T.Text] -> [Tag T.Text]
unwrapFigures (TagOpen "p" [] : img@(TagOpen "img" _) : TagClose "p" : ts) = img : unwrapFigures ts
unwrapFigures (caption@(TagOpen "figcaption" _) : TagOpen "p" [] : ts)
  | (contents, TagClose "p" : ts'@(TagClose "figcaption" : _)) <- break (== TagClose "p") ts = caption : contents ++ unwrapFigures ts'
unwrapFigures (t : ts) = t : unwrapFigures ts
unwrapFigures [] = []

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
              = T.unwords $ T.words $ renderTags $ unspan [] $ dropDateSubscripts $ takeWhile (/= TagClose "a") link
        go (_ : rest) = go rest
        go []         = ""
        -- A page shows dates with the years elapsed, as of that compile: `1976<sub><span title="1976 was 50 years ago.">50ya</span></sub>`.
        -- That must not be stored in a permanent title, where it would be wrong by next year.
        dropDateSubscripts :: [Tag T.Text] -> [Tag T.Text]
        dropDateSubscripts (TagOpen "sub" _ : TagOpen "span" attrs : ts)
          | maybe False (" ago." `T.isSuffixOf`) (lookup "title" attrs) = dropDateSubscripts $ drop 1 $ dropWhile (/= TagClose "sub") ts
        dropDateSubscripts (t : ts) = t : dropDateSubscripts ts
        dropDateSubscripts [] = []
        -- the stack records, for each open span, whether it was kept:
        unspan :: [Bool] -> [Tag T.Text] -> [Tag T.Text]
        unspan stack (t@(TagOpen "span" attrs) : ts) = let kept = maybe (not $ null attrs) (`notElem` ["smallcaps", "link-auto-first", "date-range"]) (lookup "class" attrs)
                                                       in [t | kept] ++ unspan (kept:stack) ts
        unspan (kept:stack) (t@(TagClose "span") : ts) = [t | kept] ++ unspan stack ts
        unspan stack (t : ts) = t : unspan stack ts
        unspan _ [] = []

dropToAbstract, takeToAbstract, filterAbstract, dropToBody, dropToSectionEnd :: Tag T.Text -> Bool
dropToClass, dropToID :: T.Text -> Tag T.Text -> Bool
dropToClass    i (TagOpen "div" attrs) = case lookup "class" attrs of
                                             Nothing -> True
                                             Just classes -> not (i `T.isInfixOf` classes)
dropToClass _ _                               = True
dropToAbstract = dropToClass "abstract" -- || dropToClass "abstract-small" t
dropToID    i (TagOpen _ attrs) = case lookup "id" attrs of
                                             Nothing -> True
                                             Just id' -> i /= id'
dropToID _ _                               = True
takeToAbstract (TagClose "div") = False
takeToAbstract _                = True
filterAbstract (TagOpen  "div" _)        = False
filterAbstract (TagClose "div")          = False
filterAbstract (TagOpen  "blockquote" _) = False
filterAbstract (TagClose "blockquote")   = False
filterAbstract _                         = True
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
--         -- WARNING: Pandoc generates redundant <span></span> wrappers by abusing the span wrapper trick while removing header self-links <https://github.com/jgm/pandoc/issues/8020>; so since those are the only <span>s which should be in ToCs (...right? [EDIT: no, the subscript citations are]), we'll remove them. TODO: should be fixed in Pandoc HEAD, so remove this after a full upgrade.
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
