{-# LANGUAGE OverloadedStrings #-}
-- | Compiling 1 Gwern.net page: the Pandoc transformation pipeline (`pandocTransform`), the Hakyll template context fields
-- (`postCtx`), and validation of a page's YAML metadata (`validateYAMLMetadata`).
-- This used to be part of app/hakyll.hs; it is a library module so that tests can call the real functions from compiled code,
-- instead of loading the whole site compiler into the interpreter (or copying pieces of its source text).
module Page where

import Control.Monad (void, when, unless, (<=<))
import Data.Char (toLower)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, group, sort)
import qualified Data.Map.Strict as M (lookup, notMember)
import Data.Maybe (isJust, isNothing, fromMaybe)
import qualified Data.Text as T (append, filter, isInfixOf, pack, unpack, length, strip, Text, words)
import Network.HTTP (urlEncode)
import System.Directory (doesFileExist)
import System.IO.Unsafe (unsafePerformIO)
import Hakyll (getRoute, noResult, unsafeCompiler, toFilePath, getMetadataField, lookupString, defaultHakyllWriterOptions, boolField, constField, dateField, defaultContext, field, mapContext, modificationTimeField, pathField, Compiler, Item(itemIdentifier), MonadMetadata(getMetadata), Context(..))
import qualified Hakyll (Metadata)
import Text.Pandoc (Inline(Str, Link, Note), nullAttr, compileTemplate, runPure, defaultMathJaxURL, readMarkdown, writeHtml5String, nullMeta, def, HTMLMathMethod(MathJax), ObfuscationMethod(NoObfuscation), ReaderOptions(readerExtensions), WriterOptions(writerEmailObfuscation, writerSectionDivs, writerTableOfContents, writerColumns, writerTemplate, writerTOCDepth, writerHTMLMathMethod), WithDefaultPartials(runWithDefaultPartials), Block(Plain, Para, Header), Pandoc(..))
import Text.Pandoc.Shared (stringify)
import Text.Pandoc.Walk (walk, walkM, query)

-- local custom modules:
import qualified Config.Misc as C (pageMetadataFieldsMandatory, pageTitleMaxWords, pageDescriptionMaxLength, pageDescriptionMinLength, yamlValidStatuses, yamlValidConfidences, yamlValidCssExtensions, currentYear, todayDayStringUnsafe, isOlderThan, isNewWithinNDays)
import Image (imageMagickDimensionsInt, pixelWidth, pixelHeight, addImgDimensions, applyImageInversion, applyImageInversionHTML, imageLinkHeightWidthSet, isImageFilename, thumbnailFilePath)
import Inflation (nominalToRealInflationAdjuster)
import Interwiki (convertInterwikiLinks)
import LinkArchive (ArchiveMetadata, localizeLink)
import LinkBacklink (Fragment, getBackLinkCheck, getLinkBibLinkCheck, getSimilarLinkCheck)
import Query (AnnotationLink(annotationTarget), extractAnnotationLinks)
import LinkMetadata (addPageLinkWalk, createAnnotationLinks, hasAnnotationPageWith, addCanPrefetch)
import LinkMetadataTypes (Metadata)
import qualified Metadata.Author as Author (AuthorDB, authorsCanonicalize, authorsLinkify, cleanAuthors)
import Metadata.Date (dateRangeDuration, isDatePossibleGwernnet)
import Tags (tagsToLinksDiv)
import Typography (linebreakingTransform, typographyTransformTemporary, titlecaseInline, completionProgressHTML)
import PageHeader (checkFields)
import PageMetadata (PageFlags(..), PageMode(..), parsePageFlags, plainEscaped, unicodeEscaped, literalEscaped, tagsPlainEscaped, importanceValid)
import Utils (tshow, plainHTMLMetadata, safeHtmlWriterOptions, toHTML, markdownExtensions, wrapInParagraphs, flattenLinksInInlines, inlinesToText, printRed, replace, deleteMany, replaceChecked)


woptions :: Text.Pandoc.WriterOptions
woptions = defaultHakyllWriterOptions{ writerSectionDivs = True,
                                       writerTableOfContents = True,
                                       writerColumns = 130,
                                       writerTemplate = Just tocTemplate,
                                       writerTOCDepth = 4,
                                       -- we use MathJax directly to bypass Texmath; this enables features like colored equations:
                                       -- https://docs.mathjax.org/en/latest/input/tex/extensions/color.html http://mirrors.ctan.org/macros/latex/required/graphics/color.pdf#page=4 eg. "Roses are $\color{red}{\text{beautiful red}}$, violets are $\color{blue}{\text{lovely blue}}$" or "${\color{red} x} + {\color{blue} y}$"
                                       writerHTMLMathMethod = MathJax defaultMathJaxURL,
                                       writerEmailObfuscation = NoObfuscation }
   where
    -- below copied from https://github.com/jaspervdj/hakyll/blob/e8ed369edaae1808dffcc22d1c8fb1df7880e065/web/site.hs#L73 because god knows I don't know what this type bullshit is either:
    -- "When did it get so hard to compile a string to a Pandoc template?"
    tocTemplate =
        either error id $ either (error . show) id $
        runPure $ runWithDefaultPartials $
        compileTemplate "" $ "<div id=\"TOC\" class=\"TOC\">$toc$</div> <div id=\"markdownBody\" class=\"markdownBody\">" <>
                              "$body$" -- we do the main $body$ substitution inside default.html so we can inject stuff inside the #markdownBody wrapper; the div is closed there

imgUrls :: Metadata -> Item String -> Compiler (Item String)
imgUrls md item = do
    rte <- getRoute $ itemIdentifier item
    case rte of
        Nothing -> return item
        Just _  -> traverse (unsafeCompiler . fmap T.unpack . addImgDimensions . applyImageInversionHTML md . T.pack) item -- OK: Hakyll's `Item String`; the page is converted once, for both passes
-- Hakyll's metadata fields & template fields are `String`s; the text between them is `Text`. These 2 are that boundary:
-- a page's metadata field, read as `Text`;
metadataText :: Item a -> String -> Compiler (Maybe T.Text)
metadataText item key = fmap T.pack <$> getMetadataField (itemIdentifier item) key -- OK: Hakyll metadata fields are `String`
-- & a template field computed as `Text`.
textField :: String -> (Item String -> Compiler T.Text) -> Context String
textField key f = field key (fmap T.unpack . f) -- OK: Hakyll field value

lookupAuthorCanonical :: Author.AuthorDB -> Item a -> Compiler T.Text
lookupAuthorCanonical db item = do
 metadataMaybe <- metadataText item "author"
 case metadataMaybe of
  Nothing -> noResult "no author field"
  Just "" -> noResult "empty author field"
  Just author -> return $ Author.authorsCanonicalize db $ Author.cleanAuthors author

authorPlainField :: Author.AuthorDB -> String -> Context String
authorPlainField db d = textField d (lookupAuthorCanonical db)

authorEscapedField :: Author.AuthorDB -> String -> Context String
authorEscapedField db d = field d $ \item ->
 unicodeEscaped <$> lookupAuthorCanonical db item

authorHTMLField :: Author.AuthorDB -> Metadata -> ArchiveMetadata -> PageMode -> String -> Context String
authorHTMLField db md am mode d = textField d $ \item -> do
 author <- lookupAuthorCanonical db item
 unsafeCompiler $ do
  let authorPandoc = Pandoc nullMeta [Plain $ Author.authorsLinkify author]
  authorPandoc' <- pandocTransform md am mode authorPandoc
  case runPure $ writeHtml5String safeHtmlWriterOptions authorPandoc' of
   Left e -> error ("Failed to compile author metadata to HTML fragment: " ++ show item ++ show author ++ show e)
   Right html -> return $ deleteMany ["<p>", "</p>", "&lt;p&gt;", "&lt;/p&gt;"] $ T.strip html

-- Intercept the reserved switches at the fallback itself. A false boolField
-- placed before defaultContext would fall through to the raw metadata string.
pageContext :: PageFlags -> Context String
pageContext flags = Context $ \key -> unContext (case key of
    "index"       -> boolField key (const $ pageMode flags == IndexPage)
    "error404"    -> boolField key (const $ pageError404 flags)
    "placeholder" -> boolField key (const $ pagePlaceholder flags)
    _             -> defaultContext) key

postCtx :: Author.AuthorDB -> Metadata -> ArchiveMetadata -> PageFlags -> String -> Context String
postCtx db md am flags rts =
    fieldsTagPlain md <>
    fieldsTagHTML  md <>
    authorPlainField db "author" <>
    authorEscapedField db "author-escaped" <>
    authorHTMLField db md am (pageMode flags) "author-HTML" <>
    titlePlainField "title-plain" <>
    thumbnailTextField "thumbnail-text-escaped" <>
    escapedMetadataField "thumbnail" "thumbnail-escaped" <>
    escapedMetadataField "thumbnail-css" "thumbnail-css-escaped" <>
    descField True "title" "title-escaped" <>
    descField False "title" "title" <>
    descField True "description" "description-escaped" <>
    descField False "description" "description" <>
    constField "refMapTimestamp" rts <>
    pageContext flags <>
    boolField "backlinks-yes" (check notNewsletterOrIndex getBackLinkCheck)    <>
    boolField "similars-yes"  (check notNewsletterOrIndex getSimilarLinkCheck) <>
    boolField "linkbib-yes"   (check (const True)         getLinkBibLinkCheck) <>
    dateRangeHTMLField "date-range-HTML" <>
    isNewField               <> -- CSS 'body.page-created-recently'
    dateField "created" "%F" <>
    -- constField "created" "N/A"  <> -- NOTE: we make 'created' a mandatory field by not setting a default, so template compilation will crash
    -- if no manually set last-modified time, fall back to checking file modification time:
    dateField "modified" "%F" <>
    modificationTimeField "modified" "%F" <>
    -- metadata:
    progressField "status" "status-plus-progress" <>
    constField "status" "notes" <>
    progressField "confidence" "confidence-plus-progress" <>
    constField "confidence" "log" <>
    knownImportanceField "importance-display" <>
    pageBodyClassesField     <> -- CSS classes shared by <body> and metadata
    constField "css-extension" defaultCssExtension <>
    constField "thumbnail-css-escaped" "" <> -- TODO: all uses of `thumbnail-css` should be migrated to GTX
    imageDimensionWidth "thumbnail-height" <>
    imageDimensionWidth "thumbnail-width" <>
    -- for use in templating, `<body class="page-$safe-url$">`, allowing page-specific CSS like `.page-sidenote` or `.page-slowing-moores-law`:
    escapedTitleField "safe-url" <>
    (mapContext (\p -> urlEncode $ concatMap (\t -> if t=='/'||t==':' then urlEncode [t] else [t]) ("/" ++ replaceChecked ".md" ".html" p)) . pathField) "escaped-url" -- for use with backlinks ie 'href="/metadata/annotation/backlink/$escaped-url$"', so 'bitcoin-is-worse-is-better.md' → '/metadata/annotation/backlink/%2Fbitcoin-is-worse-is-better.html', 'note/faster.md' → '/metadata/annotation/backlink/%2Fnote%2Ffaster.html'

pageBodyClassesField :: Context String
pageBodyClassesField = field "page-body-classes" $ \item -> do
    cssExtensionMaybe <- getMetadataField (itemIdentifier item) "css-extension"
    pageRecentlyCreated <- isPageCreatedRecently item
    let cssExtension = fromMaybe defaultCssExtension cssExtensionMaybe
    return $ unwords $ filter (not . null) $
        [ "page-" ++ safeURLClass (toFilePath $ itemIdentifier item)
        , cssExtension
        ] ++ [pageCreatedRecentlyClass | pageRecentlyCreated]
  where safeURLClass :: FilePath -> String
        safeURLClass = map toLower . replace "." "" . replace "/" "-" . replace ".md" ""

knownImportanceField :: String -> Context String
knownImportanceField d = textField d $ \item -> do
 metadataMaybe <- metadataText item "importance"
 case metadataMaybe of
   Nothing -> noResult "no importance field"
   Just importance -> do
     let importance' = T.strip importance
     if importance' `elem` ["", "N/A", "\"N/A\"", "'N/A'"]
       then noResult "importance is N/A"
       else return importance'

defaultCssExtension :: String
defaultCssExtension = "dropcaps-de-zs"

pageCreatedRecentlyClass :: String
pageCreatedRecentlyClass = "page-created-recently"

lookupTags :: Metadata -> Item a -> Compiler (Maybe [T.Text])
lookupTags m item = do
  let path = "/" ++ replace ".md" "" (toFilePath $ itemIdentifier item)
  case M.lookup (T.pack path) m of -- OK: a Hakyll identifier
    Nothing                 -> return Nothing
    Just (_,_,_,_,_,tags,_) -> return $ Just tags

fieldsTagHTML :: Metadata -> Context String
fieldsTagHTML m = textField "tagsHTML" $ \item -> do
  maybeTags <- lookupTags m item
  case maybeTags of
    Nothing   -> return "" -- noResult "no tag field"
    Just []   -> return ""
    Just [""] -> return ""
    Just tags -> case runPure $ writeHtml5String safeHtmlWriterOptions (Pandoc nullMeta [tagsToLinksDiv tags]) of
                   Left e -> error ("Failed to compile tags to HTML fragment: " ++ show item ++ show tags ++ show e)
                   Right html -> return html

fieldsTagPlain :: Metadata -> Context String
fieldsTagPlain m = field "tags-plain" $ \item -> do
    maybeTags <- lookupTags m item
    case maybeTags of
      Nothing -> return "" -- noResult "no tag field"
      Just tags -> return $ tagsPlainEscaped tags

-- should backlinks be in the metadata? We skip backlinks for newsletters & indexes (excluded from the backlink generation process as well) due to lack of any value of looking for backlinks to hose.
-- HACK: uses unsafePerformIO. Not sure how to check up front without IO... Read the backlinks DB and thread it all the way through `postCtx`, and `main`?
check :: (String -> Bool) -> (T.Text -> IO (Maybe Fragment)) -> Item a -> Bool
check filterfunc checkfunc i = unsafePerformIO $ do let p = pageIdentifierToPath i
                                                    found <- checkfunc (T.pack p) -- OK: a Hakyll identifier
                                                    return $ isJust found && filterfunc p
notNewsletterOrIndex :: String -> Bool
notNewsletterOrIndex p = not ("newsletter/" `isInfixOf` p || "index" `isSuffixOf` p)

pageIdentifierToPath :: Item a -> String
pageIdentifierToPath i = "/" ++ replace "." "" (replace ".md" "" (toFilePath (itemIdentifier i)))

imageDimensionWidth :: String -> Context String
imageDimensionWidth d = field d $ \item ->
  do
   metadataMaybe <- getMetadataField (itemIdentifier item) "thumbnail"
   let width = d == "thumbnail-width"
   case metadataMaybe of
     Nothing -> return (if width then "441" else "530")
     Just ('/':path) -> do
       dims <- unsafeCompiler $ imageMagickDimensionsInt (thumbnailFilePath path)
       return $ show $ if width then pixelWidth dims else pixelHeight dims
     Just path -> error ("hakyll.imageDimensionWidth: thumbnailPath is invalid. Was: " ++ show path)

escapedTitleField :: String -> Context String
escapedTitleField = mapContext (map toLower . replace "." "" . replace "/" "-" . replace ".md" "") . pathField

-- for 'title' metadata, they can have formatting like <em></em> italics; this would break when substituted into <title> or <meta> tags.
-- So we render a simplified ASCII version of every 'title' field, '$title-plain$', and use that in default.html when we need a non-display
-- title. The value is still HTML-escaped because every template use is an HTML text/attribute context.
titlePlainField :: String -> Context String
titlePlainField d = field d $ \item -> do
                  metadataMaybe <- metadataText item "title"
                  case metadataMaybe of
                    Nothing -> noResult "no title field"
                    Just t -> return (plainEscaped t)

-- Thumbnail descriptions may contain rich HTML, but og:image:alt is plain text
-- in a quoted attribute. Flatten complete HTML; preserve ambiguous literal
-- angle-bracket text such as Markdown autolinks. Escape either result.
thumbnailTextField :: String -> Context String
thumbnailTextField d = field d $ \item -> do
                  metadataMaybe <- metadataText item "thumbnail-text"
                  case metadataMaybe of
                    Nothing -> noResult "no thumbnail-text field"
                    Just t -> return (plainEscaped t)

-- Literal attribute-only fields are not HTML prose: do not parse or decode
-- them. Escaping preserves filenames, CSS class strings, and literal entities.
escapedMetadataField :: String -> String -> Context String
escapedMetadataField source destination = field destination $ \item -> do
                  metadataMaybe <- getMetadataField (itemIdentifier item) source
                  case metadataMaybe of
                    Nothing -> noResult ("no " ++ source ++ " field")
                    Just value -> return (literalEscaped value)

progressField :: String -> String -> Context String
progressField d d' = textField d' $ \item -> do
 metadataMaybe <- metadataText item d
 case metadataMaybe of
   Nothing -> noResult ""
   Just progress -> return $ completionProgressHTML progress

-- for 'page-created-recently' CSS body switch (eg. disable the recently-modified black-star link highlighting, which is a bad idea if many links on a page are 'new')
-- $page-created-recently$ → " page-created recently" when the page is ≤ 90 d old, else ""; we always insert this into `default.html`, we just return either a space-prefixed string (so it can be concatenated) or an empty string, and we skip trying to do a conditional at all.
isPageCreatedRecently :: Item a -> Compiler Bool
isPageCreatedRecently item = do
    mCreated <- metadataText item "created"
    case mCreated of
      Nothing -> pure False
      Just created -> do
        let createdIsNA = created == "N/A" || created == "\"N/A\"" || created == "'N/A'"
        pure $ not createdIsNA && not (C.isOlderThan C.isNewWithinNDays created C.todayDayStringUnsafe)

isNewField :: Context String
isNewField = field "page-created-recently" $ \item -> do
    recent <- isPageCreatedRecently item
    pure $ if recent then " " ++ pageCreatedRecentlyClass else ""

dateRangeHTMLField :: String -> Context String
dateRangeHTMLField d = textField d $ \item -> do
 metadataMaybe1 <- metadataText item "created"
 metadataMaybe2 <- metadataText item "modified"
 case (metadataMaybe1, metadataMaybe2) of
   (Just created, Just modified) -> let dateString = Str $ if created == modified then created else created <> "–" <> modified
                                        range = dateRangeDuration C.currentYear dateString
                                    in return (toHTML range)
   (_,_) -> noResult "missing created and/or modified field, so could not adjust the date range subscript."

descField :: Bool -> String -> String -> Context String
descField escape d d' = field d' $ \item -> do
                  metadata <- getMetadata (itemIdentifier item)
                  let descMaybe = lookupString d metadata
                  case descMaybe of
                    Nothing -> noResult "no description field"
                    Just descString
                      | escape ->
                          -- For <meta> tags (og:description, etc.): render to plain Unicode text
                          -- via Utext, stripping all HTML/Markdown formatting like <span> wrappers.
                          return $ unicodeEscaped desc
                      | otherwise ->
                          let cleanedDesc = runPure $ do
                                pandocDesc <- readMarkdown def{readerExtensions=markdownExtensions} desc
                                let pandocDesc' = convertInterwikiLinks $ linebreakingTransform pandocDesc
                                -- NOTE: we need 'safeHtmlWriterOptions' here because while descriptions are always very simple & will never have anything complex like tables, they *usually* are long enough to trigger line-wrapping, which causes problems for anyone parsing <meta> tags
                                writeHtml5String safeHtmlWriterOptions pandocDesc'
                          in case cleanedDesc of
                               Left _          -> noResult "no description field"
                               Right finalDesc -> return $ T.unpack $ deleteMany ["<p>", "</p>", "&lt;p&gt;", "&lt;/p&gt;"] finalDesc -- OK: Hakyll field value
                      where desc = T.pack descString -- OK: Hakyll metadata fields are `String`

pandocTransform :: Metadata -> ArchiveMetadata -> PageMode -> Pandoc -> IO Pandoc
pandocTransform md = pandocTransformWith (createAnnotationLinks md) md

-- Skip known entries on generated indexes. New links (including those on
-- handwritten indexes) still need the normal probe and tooltip handling.
pandocTransformWith :: ([AnnotationLink] -> IO ()) -> Metadata -> ArchiveMetadata -> PageMode -> Pandoc -> IO Pandoc
pandocTransformWith create md adb mode p =
  do
     let duplicateHeaders = duplicateTopHeaders p in
       unless (null duplicateHeaders) $
       error "Warning: Duplicate top-level headers found: " >> print duplicateHeaders
     let indexp = mode == IndexPage
     let pw
           = if indexp then convertInterwikiLinks p else
               walk footnoteAnchorChecker $ convertInterwikiLinks p
     let links = extractAnnotationLinks pw
     create $ if indexp then filter ((`M.notMember` md) . annotationTarget) links else links
     pandocTransformTail md adb pw

-- | The second half of `pandocTransform`, after the annotations have been created: annotate & localize links, clean up headers,
-- and set image dimensions. Separate so that it can be tested on a small `Metadata` without creating annotations
-- (test/FallbackLinkIDPipelineTest.hs).
pandocTransformTail :: Metadata -> ArchiveMetadata -> Pandoc -> IO Pandoc
pandocTransformTail md adb pw = do
     let pb = addPageLinkWalk pw  -- we walk local link twice: we need to run it before 'hasAnnotation' so essays don't get overridden, and then we need to add it later after all of the archives have been rewritten, as they will then be local links
     -- Allocate fallback occurrences after heading cleanup removes its discarded
     -- links, so the first surviving occurrence keeps the established base ID.
     pbth <- hasAnnotationPageWith md (\annotated -> do
               pbt <- fmap typographyTransformTemporary $ walkM (localizeLink adb) annotated
               return $ wrapInParagraphs $ addPageLinkWalk $ walk headerSelflinkAndSanitize pbt)
             -- Inflation pseudo-links must be resolved before the ID pass, including on indexes.
             $ walk (map nominalToRealInflationAdjuster) pb
     walkM (addCanPrefetch <=< imageLinkHeightWidthSet) $ walk (applyImageInversion md) pbth

-- | Validate YAML metadata for Gwern.net essays.
-- Checks: mandatory fields present, field value constraints, no unknown fields.
-- See <https://gwern.net/style-guide#page-metadata>
--
-- NOTE: We use Hakyll's Metadata (not Pandoc's Meta) because Hakyll strips YAML
-- before passing documents to Pandoc.
validateYAMLMetadata :: Hakyll.Metadata -> FilePath -> IO ()
validateYAMLMetadata fields path = void (validatePageMetadata fields path)

validatePageMetadata :: Hakyll.Metadata -> FilePath -> IO PageFlags
validatePageMetadata hakyllMeta filepath = do
  either (error . ((filepath ++ ": ") ++)) pure (checkFields hakyllMeta)
  flags <- either (error . ((filepath ++ ": ") ++)) pure (parsePageFlags hakyllMeta)
  let getString :: String -> Maybe String
      getString = flip lookupString hakyllMeta
      fieldText :: String -> T.Text
      fieldText = T.pack -- OK: Hakyll metadata fields are `String`
      plausibleDate :: String -> Bool
      plausibleDate = isDatePossibleGwernnet . fieldText

      missingMandatory = filter (isNothing . getString) C.pageMetadataFieldsMandatory

  unless (null missingMandatory || "/index.md" `isSuffixOf` filepath || "/abstract.md" `isSuffixOf` filepath || "newsletter/20"`isPrefixOf`filepath) $
    error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): missing mandatory fields: " ++ show missingMandatory ++ "; metadata was: " ++ show hakyllMeta

  case getString "title" of
    Nothing -> return ()
    Just title -> do
      let wordCount = length $ T.words $ plainHTMLMetadata $ fieldText title
      when (fromIntegral wordCount >= C.pageTitleMaxWords) $
        error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): 'title' must be <"++ show C.pageTitleMaxWords++" words, got " ++ show wordCount ++ ": " ++ title

  -- `description`: length range limits
  case getString "description" of
    Nothing -> return ()
    -- /blog/ posts are deliberate exceptions to the description rule, because they exist to be 'lightweight' pages which skip polish like descriptions. It would be nice if all blog posts had descriptions, and maybe at some point I'll make an LLM pass for that, but they don't.
    Just desc -> unless ("blog/" `isPrefixOf` filepath || "newsletter/20"`isPrefixOf`filepath || "/index.md" `isSuffixOf` filepath || "/abstract.md" `isSuffixOf` filepath) $ do
      when (fromIntegral (length desc) > C.pageDescriptionMaxLength) $
        error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): 'description' should be <"++show C.pageDescriptionMaxLength++" characters, was " ++ show (length desc) ++ " characters; string: " ++ show desc
      when (fromIntegral (length desc) < C.pageDescriptionMinLength) $
        error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): 'description' should be >"++show C.pageDescriptionMinLength++" characters: " ++ show desc

  -- `created`: YYYY-MM-DD or N/A
  case getString "created" of
    Nothing -> return ()
    Just created -> unless (plausibleDate created || created == "N/A") $
      error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): 'created' must be a plausible YYYY-MM-DD, got: " ++ created

  -- `modified`: YYYY-MM-DD (optional field)
  case getString "modified" of
    Nothing -> return ()
    Just modified -> unless (plausibleDate modified || modified == "N/A") $
      error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): 'modified' must be a plausible YYYY-MM-DD, got: " ++ modified

  -- Only compare exact dates. A partial date denotes a period and N/A
  -- is not a chronological observation.
  case (getString "created", getString "modified") of
    (Just c, Just m) | length c == 10, length m == 10, m < c ->
      error (filepath ++ ": modified " ++ m ++ " precedes created " ++ c)
    _ -> pure ()

  -- `status`: enumerated
  case getString "status" of
    Nothing -> return ()
    Just status -> unless (fieldText status `elem` C.yamlValidStatuses) $
      error $ "hakyll.validateYAMLMetadata C.yamlValidStatuses (" ++ filepath ++ "): 'status' must be one of " ++ show C.yamlValidStatuses ++ ", got: " ++ status

  -- `confidence`: Kesselman estimative word
  case getString "confidence" of
    Nothing -> return ()
    Just conf -> unless (fieldText conf `elem` C.yamlValidConfidences) $
      error $ "hakyll.validateYAMLMetadata C.yamlValidConfidences (" ++ filepath ++ "): 'confidence' must be a Kesselman word from " ++ show C.yamlValidConfidences ++ ", got: " ++ conf

  -- `importance`: N/A, 0–10
  case getString "importance" of
    Nothing -> return ()
    Just imp -> unless (importanceValid (fieldText imp)) $
           error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): 'importance' must be 0-10 or N/A, got: " ++ imp

  -- `css-extension`: known classes only
  case getString "css-extension" of
    Nothing -> return ()
    Just cssExt -> do
      let classes = T.words (fieldText cssExt)
          unknown = filter (`notElem` C.yamlValidCssExtensions) classes
      unless (null unknown) $
        error $ "hakyll.validateYAMLMetadata C.yamlValidCssExtensions (" ++ filepath ++ "): 'css-extension' has unknown classes: " ++ show unknown

  -- `thumbnail`: absolute path
  case getString "thumbnail" of
    Nothing -> return ()
    Just thumb -> do
      unless (not (null thumb) && head thumb == '/') $
        error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): 'thumbnail' must start with /, got: " ++ thumb
      existsp <- System.Directory.doesFileExist (thumbnailFilePath $ tail thumb)
      unless (existsp && Image.isImageFilename thumb) $
        error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): 'thumbnail' filename either not an image filename or doesn't exist, got: " ++ thumb

  -- `thumbnail-text` / `thumbnail-css`: only valid when `thumbnail` is defined, because otherwise, what are they styling...?
  case getString "thumbnail" of
    Just _  -> return ()
    Nothing -> do
      case getString "thumbnail-text" of
        Just tt -> error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): 'thumbnail-text' defined but no 'thumbnail' set: " ++ tt
        Nothing -> return ()
      case getString "thumbnail-css" of
        Just tc -> error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): 'thumbnail-css' defined but no 'thumbnail' set: " ++ tc
        Nothing -> return ()
  pure flags

-- | Make headers into links to themselves, so they can be clicked on or copy-pasted easily. Put the displayed text into title-case if not already.
--
-- While processing Headers, ensure that they have valid CSS IDs. (Pandoc will happily generate invalid HTML IDs, which contain CSS-forbidden characters like periods; this can cause fatal errors in JS/CSS without dangerous workarounds. So the author needs to manually add a period-less ID. This is an outstanding issue: <https://github.com/jgm/pandoc/issues/6553>.)
-- NOTE: We could instead require the author to manually assign an ID like `# Foo.bar {#foobar}`, which would be reliable & compatible with other Markdown systems, but this would not solve the problem on *generated* pages, like the tag-directories which put paper titles in headers & will routinely incur this problem. So we have to automate it as a Pandoc rewrite.
headerSelflinkAndSanitize :: Block -> Block
headerSelflinkAndSanitize x@(Header _ _ [Link{}]) = x
headerSelflinkAndSanitize x@(Header _ _ []) = error $ "hakyll.hs: headerSelflinkAndSanitize: Invalid header with no visible text‽ This should be impossible: " ++ show x
headerSelflinkAndSanitize x@(Header _ ("",_,_) _) = error $ "hakyll.hs: headerSelflinkAndSanitize: Invalid header with no specified ID‽ This should be impossible: " ++ show x
headerSelflinkAndSanitize x@(Header a (href,b,c) d) =
  let href' = T.filter (`notElem` ['.', '#', ':']) href in
    unsafePerformIO $ do
      when (href' /= href) $ printRed $ "hakyll.hs: headerSelflinkAndSanitize: Invalid ID for header after filtering! The header text must be changed or a valid ID manually set: " <> tshow x
      if href' == "" then error $ "hakyll.hs: headerSelflinkAndSanitize: Invalid ID for header after filtering! The header text must be changed or a valid ID manually set: " ++ show x else
        return $ Header a (href',b,c) [Link nullAttr (walk titlecaseInline $ flattenLinksInInlines d)
                                       ("#"`T.append`href', "Link to section: § '" `T.append` inlinesToText d `T.append` "'")]
headerSelflinkAndSanitize x = x

-- Check for footnotes which may be broken and rendering wrong, with the content inside the body rather than as a footnote. (An example was present for an embarrassingly long time in /gpt-3…)
footnoteAnchorChecker :: Inline -> Inline
footnoteAnchorChecker n@(Note [Para [Str s]]) = if " " `T.isInfixOf` s || T.length s > 10 then n else error ("Warning: a short spaceless footnote! May be a broken anchor (ie. swapping the intended '[^abc]:' for '^[abc]:'): " ++ show n)
footnoteAnchorChecker n = n

-- Look for duplicated top-level headers, which are almost always an error.
--
-- Example:
-- > runIOorExplode (readMarkdown def ("# test\n\n# test\n\n# unique" :: T.Text)) >>= print . duplicateTopHeaders
-- ["test"]
duplicateTopHeaders :: Pandoc -> [T.Text]
duplicateTopHeaders = duplicates . query topHeaderTexts
  where
    topHeaderTexts :: Block -> [T.Text]
    topHeaderTexts (Header 1 _ inls) = [normalize inls]
    topHeaderTexts _                 = []

    normalize = T.strip . stringify

    duplicates :: Ord a => [a] -> [a]
    duplicates = map head . filter ((>1) . length) . group . sort

