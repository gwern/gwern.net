#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings, GeneralizedNewtypeDeriving #-}

{- Hakyll file for building Gwern.net
Author: gwern
Date: 2010-10-01
When: Time-stamp: "2026-12-05 20:47:13 gwern"
License: CC-0

Debian dependencies:
$ sudo apt-get install libghc-hakyll-dev libghc-pandoc-dev libghc-filestore-dev libghc-tagsoup-dev imagemagick rsync git libghc-aeson-dev libghc-missingh-dev libghc-digest-dev tidy gridsite-clients

(GHC is needed for Haskell; Hakyll & Pandoc do the heavy lifting of compiling Markdown files to HTML; tag soup & ImageMagick are runtime dependencies used to help optimize images, and rsync for the server/git upload to hosting/Github respectively.)
Demo command (for the full script, with all static checks & generation & optimizations, see `sync.sh`). -}

import Control.Monad (when, unless, (<=<))
import Data.Char (toLower)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, group, sort)
import qualified Data.Map.Strict as M (lookup)
import Data.Maybe (isNothing, fromMaybe)
import System.Environment (getArgs, withArgs, lookupEnv)
import Hakyll (compile, customRoute, constField, fromGlob, -- symlinkFileCompiler,
               copyFileCompiler, dateField, defaultContext, defaultHakyllReaderOptions, field, getMetadata, getMetadataField, lookupString,
               defaultHakyllWriterOptions, getRoute, hakyllWithExitCode, idRoute, itemIdentifier,
               defaultConfiguration, Configuration(ignoreFile, destinationDirectory),
               loadAndApplyTemplate, match, modificationTimeField, mapContext,
               pandocCompilerWithTransformM, route, pathField, preprocess, boolField, toFilePath,
               templateCompiler, version, Compiler, Context, Item, unsafeCompiler, noResult, getUnderlying, escapeHtml, (.&&.), (.||.), complement)
import qualified Hakyll (Metadata)
import Text.Pandoc (nullAttr, runPure, runWithDefaultPartials, compileTemplate,
                    def, pandocExtensions, readerExtensions, readMarkdown, writeHtml5String, disableExtension,
                    Extension(Ext_grid_tables, Ext_line_blocks, Ext_example_lists, Ext_latex_macros, Ext_definition_lists),
                    Block(..), HTMLMathMethod(MathJax), defaultMathJaxURL, Inline(..),
                    ObfuscationMethod(NoObfuscation), Pandoc(..), WriterOptions(..), nullMeta) -- unMeta
import Text.Pandoc.Shared (stringify)
import Text.Pandoc.Walk (walk, walkM, query)
import Network.HTTP (urlEncode)
import System.IO.Unsafe (unsafePerformIO)
import System.Directory (doesFileExist, createFileLink, createDirectoryIfMissing, copyFileWithMetadata, removeFile)
import System.Exit (ExitCode(ExitSuccess), exitSuccess, exitWith)
import System.FilePath ((</>), takeDirectory)
import System.IO.Error (catchIOError)
import qualified Control.Monad.Parallel as Par (mapM_) -- monad-parallel
import Data.Containers.ListUtils (nubOrd)
import Hakyll.Core.Configuration (shouldIgnoreFile)
import Hakyll.Core.Util.File (getRecursiveContents)

import qualified Data.Text as T (append, filter, isInfixOf, pack, unpack, length, strip, Text, intercalate)

-- local custom modules:
import Image (imageMagickDimensions, addImgDimensions, applyImageInversion, applyImageInversionHTML, imageLinkHeightWidthSet, isImageFilename, thumbnailFilePath)
import Inflation (nominalToRealInflationAdjuster)
import Interwiki (convertInterwikiLinks)
import LinkArchive (localizeLink, readArchiveMetadataAndCheck, ArchiveMetadata)
import LinkBacklink (getBackLinkCheck, getLinkBibLinkCheck, getSimilarLinkCheck)
import LinkMetadata (addPageLinkWalk, readLinkMetadataSlow, writeAnnotationFragments, createAnnotations, hasAnnotationPageWith, addCanPrefetch, annotationSizeDB)
import LinkMetadataTypes (Metadata, SizeDB, markdownRoute)
import Tags (tagsToLinksDiv)
import Typography (linebreakingTransform, typographyTransformTemporary, titlecaseInline, completionProgressHTML)
import Utils (wrapInParagraphs, printGreen, printRed, replace, deleteMany, replaceChecked, safeHtmlWriterOptions, plainHTMLMetadata, preserveHTMLMetadata, inlinesToText, flattenLinksInInlines, toHTML, getMostRecentlyModifiedDir)
import Test (testAll)
import qualified Config.Misc as C (cd, currentYear, todayDayStringUnsafe, isOlderThan, isNewWithinNDays, pageMetadataFieldsMandatory, pageTitleMaxWords, pageDescriptionMaxLength, pageDescriptionMinLength, yamlValidStatuses, yamlValidConfidences, yamlValidCssExtensions, root)
import Metadata.Date (dateRangeDuration, isDate, isDatePossibleGwernnet)
import qualified Metadata.Author as Author (authorsCanonicalize, authorsLinkify, cleanAuthors)
import LinkID (writeOutID2URLdb)
import Blog (writeOutBlogEntries)
import Utext (rawMarkdown2Utext)

-- imports just to write 'symlinkFileCompiler':
import Hakyll.Core.Writable (Writable(write))
import Hakyll.Core.Item (Item(Item))
import Hakyll.Core.Compiler (makeItem)
import Data.Binary (Binary (..))
import Data.Typeable (Typeable)
import Hakyll.Core.Compiler.Internal (compilerProvider, compilerAsk)
import Hakyll.Core.Provider (resourceFilePath)

main :: IO ()
main =
 do arg <- System.Environment.lookupEnv "SLOW" -- whether to do the more expensive stuff; Hakyll eats the CLI arguments, so we pass it in as an exported environment variable instead
    let slow = "true" == fromMaybe "" arg
    args <- getArgs
    let args' = filter (/="build") args
    let annotationBuildAllForce = filter (=="--annotation-rebuild") args'
    let annotationOneShot       = filter (=="--annotation-missing-one-shot") args'

    C.cd

    printGreen ("Local archives parsing…" :: String)
    am           <- readArchiveMetadataAndCheck

    printGreen ("Popup annotations parsing…" :: String)
    meta <- readLinkMetadataSlow

    sizes <- annotationSizeDB meta am :: IO SizeDB

    printGreen ("Writing blog entries…" :: String)
    writeOutBlogEntries meta

    -- The 2 annotation-only modes compile no pages, so they do not need Hakyll at all (its startup alone, listing & stat-ing
    -- every file of the wiki, takes minutes):
    unless (null annotationBuildAllForce) $ do printGreen ("Rewriting all annotations…" :: String)
                                               writeAnnotationFragments am meta sizes False
                                               exitSuccess
    unless (null annotationOneShot) $ do printGreen ("Writing missing annotations…" :: String)
                                         writeAnnotationFragments am meta sizes True
                                         printGreen ("Finished writing missing annotations, and one-shot mode specified, so exiting now." :: String)
                                         exitSuccess

    -- NOTE: reset the `getArgs` to pass through just the first argument (ie. "build", converting it back to `hakyll build`), as `hakyll` internally calls `getArgs` and will fatally error out if we don't delete our own arguments:
    exitCode <- withArgs [head args] $ hakyllWithExitCode siteConfiguration $ do

               preprocess $ do printGreen ("Writing missing annotations…" :: String)
                               writeAnnotationFragments am meta sizes True

               when slow $ preprocess testAll

               -- for '/ref/' cache updating & expiring:
               preprocess $ writeOutID2URLdb meta
               timestamp <- preprocess $ getMostRecentlyModifiedDir "metadata/annotation/id/"

               preprocess $ printGreen ("Begin site compilation…" :: String)
               let targets = if null args' then fromGlob "**.md" .&&. complement "doc/www/**.md" .&&. complement "static/**.md" -- exclude any temporary Markdown files in /doc/www/misc/ or mirrored somehow, or meant for Github, but compile ones anywhere else
                              else fromGlob $ head args'
               unless (null args') $ preprocess (printGreen "Essay targets specified, so compiling just: " >> print targets)
               match targets $ do
                   -- strip extension since users shouldn't care if HTML3-5/XHTML/etc (cool URLs); delete apostrophes/commas & replace spaces with hyphens
                   -- as people keep screwing them up endlessly: (and in nginx, we auto-replace all EN DASH & EM DASH in URLs with hyphens)
                   route $ customRoute (markdownRoute . toFilePath)
                   -- <https://groups.google.com/forum/#!topic/pandoc-discuss/HVHY7-IOLSs>
                   -- Parsing the Markdown is >50% of a site build's CPU time, and Pandoc's parser tries every enabled block syntax at
                   -- every block; so we turn off the Pandoc extensions which no page uses (checked 2026-12-12: disabling any of
                   -- these changes the parse of none of the 1,324 pages). To use one of these syntaxes in a page, delete it here:
                   let readerOptions = defaultHakyllReaderOptions { readerExtensions = foldr disableExtension (readerExtensions defaultHakyllReaderOptions)
                                                                      [Ext_grid_tables, Ext_line_blocks, Ext_example_lists, Ext_latex_macros, Ext_definition_lists] }
                   compile $ do
                              ident <- getUnderlying
                              hakyllMeta <- getMetadata ident
                              indexpM <- getMetadataField ident "index"
                              let indexp = fromMaybe "" indexpM
                              unsafeCompiler $ validateYAMLMetadata hakyllMeta (toFilePath ident)
                              pandocCompilerWithTransformM readerOptions woptions (unsafeCompiler . pandocTransform meta am indexp)
                                >>= loadAndApplyTemplate "static/template/default.html" (postCtx meta am indexp timestamp)
                                >>= imgUrls meta

               let static        = route idRoute >> compile copyFileCompiler
               when (null args') $ version "static" $ mapM_ (`match` static) ["metadata/**"] -- we want to overwrite annotations in-place with various post-processing things

               -- handle the simple static non-.md files; we define this after the pages because the pages' compilation has side-effects which may create new static files (archives & downsized images)
               let staticSymlink = route idRoute >> compile symlinkFileCompiler -- WARNING: custom optimization requiring forked Hakyll installation; see https://github.com/jaspervdj/hakyll/issues/786
               -- NOTE: 1 `match` of the union of the patterns, not 1 `match` per pattern. See 'Hakyll glob-matching cost' below:
               -- the union stops at the first pattern which matches a file, so patterns matching the most files should come first.
               when (null args') $ version "static" $ (`match` staticSymlink) $ foldr1 (.||.) [
                                       "doc/**",
                                       "**.hs",
                                       "**.sh",
                                       "**.txt",
                                       "**.html",
                                       "**.md",
                                       "**.css",
                                       "**.R",
                                       "**.conf",
                                       "**.php",
                                       "**.svg",
                                       "**.png",
                                       "**.jpg",
                                       "**.lean",
                                       -- skip "static/build/**" because of the temporary files
                                       "static/css/**",
                                       "static/font/**",
                                       "static/img/**",
                                       "static/include/**",
                                       "static/nginx/**",
                                       "static/redirect/**",
                                       "static/template/**",
                                       "static/**.cabal",
                                       "static/**.conf",
                                       "static/**.css",
                                       "static/**.gif",
                                       "static/**.git",
                                       "static/**.gitignore",
                                       "static/**.hs",
                                       "static/**.html",
                                       "static/**.ico",
                                       "static/**.js",
                                       "static/**.net",
                                       "static/**.png",
                                       "static/**.R",
                                       "static/**.sh",
                                       "static/**.svg",
                                       "static/**.ttf",
                                       "static/**.otf",
                                       "static/**.php",
                                       "static/**.py",
                                       "static/**.wasm",
                                       "static/**.el",
                                       "static/LICENSE",
                                       "static/build/.htaccess",
                                       "static/build/upload",
                                       "static/build/newsletter-lint",
                                       "static/build/gwa",
                                       "static/build/crossref",
                                       "static/build/compressPDF",
                                       "static/build/compressJPG",
                                       "test-include",
                                       "atom.xml"] -- copy stub of deprecated RSS feed

               match "static/template/*.html" $ compile templateCompiler

    when (exitCode == ExitSuccess && null args') staticBulk
    exitWith exitCode

-- Hakyll glob-matching cost (measured 2026-12-12, Hakyll 4.16.2.0; unchanged in upstream 4.17.1.0):
-- The site is always built from scratch (the cache is deleted before every build), and Hakyll is slow per file it knows about:
-- 1. 'Creating provider': it lists & stats every file, and builds `String`-keyed maps of them (~2 minutes for ~344,000 files).
-- 2. every `match` pattern is tested against *every* file, ~10μs per test, with no first-match-wins: a file already claimed
--    by an earlier rule is tested by all later ones too, and the duplicates are thrown away afterwards. ~⅔ of the 10μs is
--    not the glob at all but `toFilePath`, which re-runs `System.FilePath.normalise` on the (already normalised) path for
--    each test; the rest is `**`/`*`, which materialise every split point of the path. Rules are evaluated lazily, so this
--    time is reported under 'Checking for out-of-date items' (~8.5 minutes for 62 patterns × 344,000 files); the
--    out-of-date check proper is ~1s per 80,000 files, also needless when there is no cache at all.
-- Altogether that was ~10.5 minutes before the first page was compiled, and a full build took 19–22 minutes.
-- Hence: few `match`es (1 union pattern for the static files), & as few files visible to Hakyll as possible.
-- 93% of the files are in 2 directories of static files which no page compilation reads through Hakyll:
-- the local archives (/doc/www/) & the annotation fragments (/metadata/annotation/).
-- So we hide those 2 directories from Hakyll, and put them into the site ourselves after it is done (`staticBulk`), exactly as
-- its rules did: /doc/www/ as 1 symbolic link per file, /metadata/annotation/ as copies.
-- WARNING: Hakyll's `ignoreFile` is given only the *name* of a file or directory, never its path; so a file or directory
-- named `www` or `annotation` anywhere else in the wiki would be silently left out of the site.
siteConfiguration :: Configuration
siteConfiguration = defaultConfiguration { ignoreFile = \name -> ignoreFile defaultConfiguration name || name `elem` ["www", "annotation"] }

staticBulk :: IO ()
staticBulk = do printGreen ("Linking /doc/www/ & copying /metadata/annotation/ into the site…" :: String)
                let ignore = shouldIgnoreFile defaultConfiguration -- what Hakyll itself would have skipped (dotfiles, editor backups)
                    place :: (FilePath -> FilePath -> IO ()) -> FilePath -> IO ()
                    place install dir = do
                      files <- map (dir </>) <$> getRecursiveContents ignore dir
                      let destination = (destinationDirectory defaultConfiguration </>)
                      mapM_ (createDirectoryIfMissing True . destination) (nubOrd (map takeDirectory files))
                      Par.mapM_ (mapM_ (\f -> install f (destination f))) (chunksOf 4096 files)
                    replacing action src dst = do removeFile dst `catchIOError` const (return ()) -- (a fragment new in this build is already there)
                                                  action src dst
                place (replacing (\src dst -> createFileLink (C.root ++ ("." </> src)) dst)) "doc/www"
                place (replacing copyFileWithMetadata) "metadata/annotation"
  where chunksOf :: Int -> [a] -> [[a]]
        chunksOf _ [] = []
        chunksOf n xs = let (a,b) = splitAt n xs in a : chunksOf n b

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
        compileTemplate "" $ T.pack $ "<div id=\"TOC\" class=\"TOC\">$toc$</div> <div id=\"markdownBody\" class=\"markdownBody\">" ++
                              "$body$" -- we do the main $body$ substitution inside default.html so we can inject stuff inside the #markdownBody wrapper; the div is closed there

imgUrls :: Metadata -> Item String -> Compiler (Item String)
imgUrls md item = do
    rte <- getRoute $ itemIdentifier item
    case rte of
        Nothing -> return item
        Just _  -> traverse (unsafeCompiler . addImgDimensions . applyImageInversionHTML md) item
lookupAuthorCanonical :: Item a -> Compiler String
lookupAuthorCanonical item = do
 metadataMaybe <- getMetadataField (itemIdentifier item) "author"
 case metadataMaybe of
  Nothing -> noResult "no author field"
  Just "" -> noResult "empty author field"
  Just author -> return $ T.unpack $ Author.authorsCanonicalize $ Author.cleanAuthors $ T.pack author -- (Hakyll metadata fields: `String`)

authorPlainField :: String -> Context String
authorPlainField d = field d lookupAuthorCanonical

authorEscapedField :: String -> Context String
authorEscapedField d = field d $ \item ->
 escapeHtml . unicodeHTMLMetadata <$> lookupAuthorCanonical item

authorHTMLField :: Metadata -> ArchiveMetadata -> String -> String -> Context String
authorHTMLField md am indexp d = field d $ \item -> do
 author <- lookupAuthorCanonical item
 unsafeCompiler $ do
  let authorPandoc = Pandoc nullMeta [Plain $ Author.authorsLinkify $ T.pack author]
  authorPandoc' <- pandocTransform md am indexp authorPandoc
  case runPure $ writeHtml5String safeHtmlWriterOptions authorPandoc' of
   Left e -> error ("Failed to compile author metadata to HTML fragment: " ++ show item ++ show author ++ show e)
   Right html -> return $ T.unpack $ deleteMany ["<p>", "</p>", "&lt;p&gt;", "&lt;/p&gt;"] $ T.strip html

postCtx :: Metadata -> ArchiveMetadata -> String -> String -> Context String
postCtx md am indexp rts =
    fieldsTagPlain md <>
    fieldsTagHTML  md <>
    authorPlainField "author" <>
    authorEscapedField "author-escaped" <>
    authorHTMLField md am indexp "author-HTML" <>
    titlePlainField "title-plain" <>
    thumbnailTextField "thumbnail-text-escaped" <>
    escapedMetadataField "thumbnail" "thumbnail-escaped" <>
    escapedMetadataField "thumbnail-css" "thumbnail-css-escaped" <>
    descField True "title" "title-escaped" <>
    descField False "title" "title" <>
    descField True "description" "description-escaped" <>
    descField False "description" "description" <>
    constField "refMapTimestamp" rts <>
    -- NOTE: as a hack to implement conditional loading of JS/metadata in /index, in default.html, we switch on an 'index' variable; this variable *must* be left empty (and not set using `constField "index" ""`)! (It is defined in the YAML front-matter of /index.md as `index: True` to set it to a non-null value.) Likewise, "error404" for generating the 404.html page.
    -- similarly, 'author': default.html has a conditional to set 'Gwern' as the author in the HTML metadata if 'author' is not defined, but if it is, then the HTML metadata switches to the defined author & the non-default author is exposed in the visible page metadata as well for the human readers.
    defaultContext <>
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
knownImportanceField d = field d $ \item -> do
 metadataMaybe <- getMetadataField (itemIdentifier item) "importance"
 case metadataMaybe of
   Nothing -> noResult "no importance field"
   Just importance -> do
     let importance' = T.unpack $ T.strip $ T.pack importance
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
  case M.lookup (T.pack path) m of
    Nothing                 -> return Nothing
    Just (_,_,_,_,_,tags,_) -> return $ Just tags

fieldsTagHTML :: Metadata -> Context String
fieldsTagHTML m = field "tagsHTML" $ \item -> do
  maybeTags <- lookupTags m item
  case maybeTags of
    Nothing   -> return "" -- noResult "no tag field"
    Just []   -> return ""
    Just [""] -> return ""
    Just tags -> case runPure $ writeHtml5String safeHtmlWriterOptions (Pandoc nullMeta [tagsToLinksDiv tags]) of
                   Left e -> error ("Failed to compile tags to HTML fragment: " ++ show item ++ show tags ++ show e)
                   Right html -> return (T.unpack html)

fieldsTagPlain :: Metadata -> Context String
fieldsTagPlain m = field "tags-plain" $ \item -> do
    maybeTags <- lookupTags m item
    case maybeTags of
      Nothing -> return "" -- noResult "no tag field"
      Just tags -> return $ escapeHtml $ T.unpack $ T.intercalate ", " tags

-- should backlinks be in the metadata? We skip backlinks for newsletters & indexes (excluded from the backlink generation process as well) due to lack of any value of looking for backlinks to hose.
-- HACK: uses unsafePerformIO. Not sure how to check up front without IO... Read the backlinks DB and thread it all the way through `postCtx`, and `main`?
check :: (String -> Bool) -> (T.Text -> IO (String, String)) -> Item a -> Bool
check filterfunc checkfunc i = unsafePerformIO $ do let p = pageIdentifierToPath i
                                                    (_,path) <- checkfunc (T.pack p)
                                                    return $ path /= "" && filterfunc p
notNewsletterOrIndex :: String -> Bool
notNewsletterOrIndex p = not ("newsletter/" `isInfixOf` p || "index" `isSuffixOf` p)

pageIdentifierToPath :: Item a -> String
pageIdentifierToPath i = "/" ++ replace "." "" (replace ".md" "" (toFilePath (itemIdentifier i)))

imageDimensionWidth :: String -> Context String
imageDimensionWidth d = field d $ \item ->
  do
   metadataMaybe <- getMetadataField (itemIdentifier item) "thumbnail"
   let (h,w) = case metadataMaybe of
         Nothing -> ("530","441")
         Just thumbnailPath -> if null thumbnailPath || head thumbnailPath /= '/'
           then error ("hakyll.imageDimensionWidth: thumbnailPath is invalid. Was: " ++ show thumbnailPath)
           else let x@(result,_) = unsafePerformIO $ imageMagickDimensions $ thumbnailFilePath $ tail thumbnailPath in
                  if result/="" then x
                  else error ("hakyll.imageDimensionWidth: Image.imageMagickDimensions failed to read dimensions of an image‽ " ++ show (tail thumbnailPath) ++ " : " ++ show x)
   if d == "thumbnail-width" then return w else return h

escapedTitleField :: String -> Context String
escapedTitleField = mapContext (map toLower . replace "." "" . replace "/" "-" . replace ".md" "") . pathField

-- for 'title' metadata, they can have formatting like <em></em> italics; this would break when substituted into <title> or <meta> tags.
-- So we render a simplified ASCII version of every 'title' field, '$title-plain$', and use that in default.html when we need a non-display
-- title. The value is still HTML-escaped because every template use is an HTML text/attribute context.
titlePlainField :: String -> Context String
titlePlainField d = field d $ \item -> do
                  metadataMaybe <- getMetadataField (itemIdentifier item) "title"
                  case metadataMaybe of
                    Nothing -> noResult "no title field"
                    Just t -> return (escapeHtml $ plainHTMLMetadata t)

-- Thumbnail descriptions may contain rich HTML, but og:image:alt is plain text
-- in a quoted attribute. Flatten complete HTML; preserve ambiguous literal
-- angle-bracket text such as Markdown autolinks. Escape either result.
thumbnailTextField :: String -> Context String
thumbnailTextField d = field d $ \item -> do
                  metadataMaybe <- getMetadataField (itemIdentifier item) "thumbnail-text"
                  case metadataMaybe of
                    Nothing -> noResult "no thumbnail-text field"
                    Just t -> return (escapeHtml $ plainHTMLMetadata t)

-- Literal attribute-only fields are not HTML prose: do not parse or decode
-- them. Escaping preserves filenames, CSS class strings, and literal entities.
escapedMetadataField :: String -> String -> Context String
escapedMetadataField source destination = field destination $ \item -> do
                  metadataMaybe <- getMetadataField (itemIdentifier item) source
                  case metadataMaybe of
                    Nothing -> noResult ("no " ++ source ++ " field")
                    Just value -> return (escapeHtml value)

progressField :: String -> String -> Context String
progressField d d' = field d' $ \item -> do
 metadataMaybe <- getMetadataField (itemIdentifier item) d
 case metadataMaybe of
   Nothing -> noResult ""
   Just progress -> return $ T.unpack $ completionProgressHTML $ T.pack progress

-- for 'page-created-recently' CSS body switch (eg. disable the recently-modified black-star link highlighting, which is a bad idea if many links on a page are 'new')
-- $page-created-recently$ → " page-created recently" when the page is ≤ 90 d old, else ""; we always insert this into `default.html`, we just return either a space-prefixed string (so it can be concatenated) or an empty string, and we skip trying to do a conditional at all.
isPageCreatedRecently :: Item a -> Compiler Bool
isPageCreatedRecently item = do
    mCreated <- getMetadataField (itemIdentifier item) "created"
    case mCreated of
      Nothing -> pure False
      Just created -> do
        let createdIsNA = created == "N/A" || created == "\"N/A\"" || created == "'N/A'"
        pure $ not createdIsNA && maybe False (\c -> not (C.isOlderThan C.isNewWithinNDays c C.todayDayStringUnsafe)) mCreated

isNewField :: Context String
isNewField = field "page-created-recently" $ \item -> do
    recent <- isPageCreatedRecently item
    pure $ if recent then " " ++ pageCreatedRecentlyClass else ""

dateRangeHTMLField :: String -> Context String
dateRangeHTMLField d = field d $ \item -> do
 metadataMaybe1 <- getMetadataField (itemIdentifier item) "created"
 metadataMaybe2 <- getMetadataField (itemIdentifier item) "modified"
 case (metadataMaybe1, metadataMaybe2) of
   (Just created, Just modified) -> let dateString = Str $ T.pack $ if created == modified then created else created ++ "–" ++ modified
                                        range = dateRangeDuration C.currentYear dateString
                                    in return (toHTML range)
   (_,_) -> noResult "missing created and/or modified field, so could not adjust the date range subscript."

-- Preserve literal angle-bracket text in native metadata when it cannot safely
-- be parsed as HTML. Complete HTML/Markdown retains the usual Utext styling.
unicodeHTMLMetadata :: String -> String
unicodeHTMLMetadata = preserveHTMLMetadata (T.unpack . rawMarkdown2Utext . T.pack)

descField :: Bool -> String -> String -> Context String
descField escape d d' = field d' $ \item -> do
                  metadata <- getMetadata (itemIdentifier item)
                  let descMaybe = lookupString d metadata
                  case descMaybe of
                    Nothing -> noResult "no description field"
                    Just desc
                      | escape ->
                          -- For <meta> tags (og:description, etc.): render to plain Unicode text
                          -- via Utext, stripping all HTML/Markdown formatting like <span> wrappers.
                          return $ escapeHtml $ unicodeHTMLMetadata desc
                      | otherwise ->
                          let cleanedDesc = runPure $ do
                                pandocDesc <- readMarkdown def{readerExtensions=pandocExtensions} (T.pack desc)
                                let pandocDesc' = convertInterwikiLinks $ linebreakingTransform pandocDesc
                                -- NOTE: we need 'safeHtmlWriterOptions' here because while descriptions are always very simple & will never have anything complex like tables, they *usually* are long enough to trigger line-wrapping, which causes problems for anyone parsing <meta> tags
                                htmlDesc <- writeHtml5String safeHtmlWriterOptions pandocDesc'
                                return $ T.unpack htmlDesc
                          in case cleanedDesc of
                               Left _          -> noResult "no description field"
                               Right finalDesc -> return $ T.unpack $ deleteMany ["<p>", "</p>", "&lt;p&gt;", "&lt;/p&gt;"] $ T.pack finalDesc

pandocTransform :: Metadata -> ArchiveMetadata -> String -> Pandoc -> IO Pandoc
pandocTransform md adb indexp' p =
                           -- tag-directories/link-bibliographies special-case: we don't need to run all the heavyweight passes, so we check to see if we are processing a document with 'index: True' set in the YAML metadata, and if we are, we slip several of the rewrite transformations:
  do
     let duplicateHeaders = duplicateTopHeaders p in
       unless (null duplicateHeaders) $
       error "Warning: Duplicate top-level headers found: " >> print duplicateHeaders
     let indexp = indexp' == "True"
     let pw
           = if indexp then convertInterwikiLinks p else
               walk footnoteAnchorChecker $ convertInterwikiLinks p
     unless indexp $ createAnnotations md pw
     let pb = addPageLinkWalk pw  -- we walk local link twice: we need to run it before 'hasAnnotation' so essays don't get overridden, and then we need to add it later after all of the archives have been rewritten, as they will then be local links
     -- Allocate fallback occurrences after heading cleanup removes its discarded
     -- links, so the first surviving occurrence keeps the established base ID.
     pbth <- hasAnnotationPageWith md (\annotated -> do
               pbt <- fmap typographyTransformTemporary $ walkM (localizeLink adb) annotated
               return $ wrapInParagraphs $ addPageLinkWalk $ walk headerSelflinkAndSanitize pbt)
             $ if indexp then pb else walk (map nominalToRealInflationAdjuster) pb
     walkM (addCanPrefetch <=< imageLinkHeightWidthSet) $ walk (applyImageInversion md) pbth

-- | Validate YAML metadata for Gwern.net essays.
-- Checks: mandatory fields present, field value constraints, no unknown fields.
-- See <https://gwern.net/style-guide#page-metadata>
--
-- NOTE: We use Hakyll's Metadata (not Pandoc's Meta) because Hakyll strips YAML
-- before passing documents to Pandoc.
validateYAMLMetadata :: Hakyll.Metadata -> FilePath -> IO ()
validateYAMLMetadata hakyllMeta filepath = do
  let getString :: String -> Maybe String
      getString = flip lookupString hakyllMeta
      plausibleDate :: String -> Bool
      plausibleDate d = let d' = T.pack d in isDate d' && isDatePossibleGwernnet d'

      -- NOTE: unknown field checking not implemented; would require extracting keys from Hakyll.Metadata

      missingMandatory = filter (isNothing . getString) C.pageMetadataFieldsMandatory

  unless (null missingMandatory || "/index.md" `isSuffixOf` filepath || "/abstract.md" `isSuffixOf` filepath || "newsletter/20"`isPrefixOf`filepath) $
    error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): missing mandatory fields: " ++ show missingMandatory ++ "; metadata was: " ++ show hakyllMeta

  case getString "title" of
    Nothing -> return ()
    Just title -> do
      let wordCount = length $ words $ plainHTMLMetadata title
      when (wordCount >= C.pageTitleMaxWords) $
        error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): 'title' must be <"++ show C.pageTitleMaxWords++" words, got " ++ show wordCount ++ ": " ++ title

  -- `description`: length range limits
  case getString "description" of
    Nothing -> return ()
    -- /blog/ posts are deliberate exceptions to the description rule, because they exist to be 'lightweight' pages which skip polish like descriptions. It would be nice if all blog posts had descriptions, and maybe at some point I'll make an LLM pass for that, but they don't.
    Just desc -> unless ("blog/" `isPrefixOf` filepath || "newsletter/20"`isPrefixOf`filepath || "/index.md" `isSuffixOf` filepath || "/abstract.md" `isSuffixOf` filepath) $ do
      when (length desc > C.pageDescriptionMaxLength) $
        error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): 'description' should be <"++show C.pageDescriptionMaxLength++" characters, was " ++ show (length desc) ++ " characters; string: " ++ show desc
      when (length desc < C.pageDescriptionMinLength) $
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

  -- `status`: enumerated
  case getString "status" of
    Nothing -> return ()
    Just status -> unless (status `elem` C.yamlValidStatuses) $
      error $ "hakyll.validateYAMLMetadata C.yamlValidStatuses (" ++ filepath ++ "): 'status' must be one of " ++ show C.yamlValidStatuses ++ ", got: " ++ status

  -- `confidence`: Kesselman estimative word
  case getString "confidence" of
    Nothing -> return ()
    Just conf -> unless (conf `elem` C.yamlValidConfidences) $
      error $ "hakyll.validateYAMLMetadata C.yamlValidConfidences (" ++ filepath ++ "): 'confidence' must be a Kesselman word from " ++ show C.yamlValidConfidences ++ ", got: " ++ conf

  -- `importance`: N/A, 0–10
  case getString "importance" of
    Nothing -> return ()
    Just "N/A" -> return ()
    Just imp -> case reads imp of
      [(n, "")] | n >= (0 :: Int) && n <= 10 -> return ()
      _ -> error $ "hakyll.validateYAMLMetadata (" ++ filepath ++ "): 'importance' must be 0-10 or N/A, got: " ++ imp

  -- `css-extension`: known classes only
  case getString "css-extension" of
    Nothing -> return ()
    Just cssExt -> do
      let classes = words cssExt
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
      when (href' /= href) $ printRed $ "hakyll.hs: headerSelflinkAndSanitize: Invalid ID for header after filtering! The header text must be changed or a valid ID manually set: " ++ show x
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
duplicateTopHeaders :: Pandoc -> [String]
duplicateTopHeaders = duplicates . query topHeaderTexts
  where
    topHeaderTexts :: Block -> [String]
    topHeaderTexts (Header 1 _ inls) = [normalize inls]
    topHeaderTexts _                 = []

    normalize = T.unpack . T.strip . stringify

    duplicates :: Ord a => [a] -> [a]
    duplicates = map head . filter ((>1) . length) . group . sort

--------------------------------------------------------------------------------
-- Efficient symlink static file compilation
-- | This will not copy a file but create a symlink, which can save space & time for static sites with many large static files which would normally be handled by `copyFileCompiler`. (Note: the user will need to make sure their sync method handles symbolic links correctly!) <https://github.com/jaspervdj/hakyll/issues/786>
newtype SymlinkFile = SymlinkFile FilePath
    deriving (Binary, Eq, Ord, Show, Typeable)
instance Writable SymlinkFile where
    write dst (Item _ (SymlinkFile src)) = createFileLink (C.root ++ src) dst
symlinkFileCompiler :: Compiler (Item SymlinkFile)
symlinkFileCompiler = do
    identifier <- getUnderlying
    provider   <- compilerProvider <$> compilerAsk
    makeItem $ SymlinkFile $ resourceFilePath provider identifier
