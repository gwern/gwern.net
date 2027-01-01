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

import Control.Monad (unless, when)
import Data.Binary (Binary)
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (fromMaybe)
import qualified Data.Text.IO as TIO (putStrLn)
import Data.Typeable (Typeable)
import System.Directory (copyFileWithMetadata, createDirectoryIfMissing, createFileLink, removeFile)
import System.Environment (getArgs, lookupEnv, withArgs)
import System.Exit (exitSuccess, exitWith, ExitCode(ExitSuccess))
import System.FilePath (takeDirectory, (</>))
import System.IO (hSetBuffering, stdout, BufferMode(LineBuffering))
import System.IO.Error (catchIOError)

import qualified Control.Monad.Parallel as Par (mapM_)

import Hakyll (compile, complement, copyFileCompiler, customRoute, defaultConfiguration, defaultHakyllReaderOptions, fromGlob, getResourceFilePath,
               getUnderlying, hakyllWithExitCode, idRoute, loadAndApplyTemplate, match, pandocCompilerWithTransformM, preprocess, route, templateCompiler,
               toFilePath, unsafeCompiler, version, Compiler, Configuration(destinationDirectory, ignoreFile), Item, MonadMetadata(getMetadata), (.&&.), (.||.))
import Hakyll.Core.Compiler (makeItem)
import Hakyll.Core.Compiler.Internal (compilerAsk, compilerProvider)
import Hakyll.Core.Configuration (shouldIgnoreFile)
import Hakyll.Core.Item (Item(Item))
import Hakyll.Core.Provider (resourceFilePath)
import Hakyll.Core.Util.File (getRecursiveContents)
import Hakyll.Core.Writable (Writable(write))
import Text.Pandoc (enableExtension, Extension(Ext_smart), ReaderOptions(readerExtensions))

import Blog (writeOutBlogEntries)
import Count (chunksOfCount, positiveSetting)
import LinkArchive (readArchiveMetadataAndCheck)
import LinkID (writeOutID2URLdb)
import LinkMetadata (annotationSizeDB, readLinkMetadata, readLinkMetadataWithAuthors, staleAnnotationControls, writeAnnotationFragments, writeWithControlChecks)
import LinkMetadataTypes (markdownRoute, SizeDB)
import Page (imgUrls, pandocTransform, postCtx, validatePageMetadata, woptions)
import PageHeader (checkSourceHeader)
import PageMetadata (pageMode)
import Path (pathText)
import Test (testAll)
import Utils (getMostRecentlyModifiedDir, logInfo, markdownExtensions, tshow)

import qualified Config.Misc as C (cd, root)


main :: IO ()
main =
 do hSetBuffering stdout LineBuffering -- piped into a log, it would be flushed in mid-line, & interrupted there by messages on stderr
    arg <- System.Environment.lookupEnv "SLOW" -- whether to do the more expensive stuff; Hakyll eats the CLI arguments, so we pass it in as an exported environment variable instead
    let slow = "true" == fromMaybe "" arg
    args <- getArgs
    let args' = filter (/="build") args
    let annotationBuildAllForce = filter (=="--annotation-rebuild") args'
    let annotationOneShot       = filter (=="--annotation-missing-one-shot") args'

    C.cd
    -- This audit must precede blog writes, archive checks and page builds.
    when (args' == ["--annotation-controls"]) $ do
      readLinkMetadata >>= staleAnnotationControls >>= mapM_ (TIO.putStrLn . pathText)
      exitSuccess

    logInfo "main" "local archives parsing…" []
    am           <- readArchiveMetadataAndCheck

    logInfo "main" "popup annotations parsing…" []
    (meta, authors) <- readLinkMetadataWithAuthors

    sizes <- annotationSizeDB meta am :: IO SizeDB

    logInfo "main" "writing blog entries…" []
    writeOutBlogEntries meta

    -- The 2 annotation-only modes compile no pages, so they do not need Hakyll at all (its startup alone, listing & stat-ing
    -- every file of the wiki, takes minutes):
    unless (null annotationBuildAllForce) $ do logInfo "main" "rewriting all annotations…" []
                                               writeAnnotationFragments am meta sizes False
                                               exitSuccess
    unless (null annotationOneShot) $ do logInfo "main" "writing missing annotations…" []
                                         writeAnnotationFragments am meta sizes True
                                         logInfo "main" "finished writing missing annotations, and one-shot mode specified, so exiting now" []
                                         exitSuccess

    -- NOTE: reset the `getArgs` to pass through just the first argument (ie. "build", converting it back to `hakyll build`), as `hakyll` internally calls `getArgs` and will fatally error out if we don't delete our own arguments:
    exitCode <- withArgs [head args] $ hakyllWithExitCode siteConfiguration $ do

               preprocess $ do logInfo "main" "writing missing annotations and refreshing changed controls…" []
                               writeWithControlChecks am meta sizes

               when slow $ preprocess testAll

               -- for '/ref/' cache updating & expiring:
               preprocess $ writeOutID2URLdb meta
               timestamp <- preprocess $ getMostRecentlyModifiedDir "metadata/annotation/id/"

               preprocess $ logInfo "main" "begin site compilation…" []
               let targets = if null args' then fromGlob "**.md" .&&. complement "doc/www/**.md" .&&. complement "static/**.md" -- exclude any temporary Markdown files in /doc/www/misc/ or mirrored somehow, or meant for Github, but compile ones anywhere else
                              else fromGlob $ head args'
               unless (null args') $ preprocess (logInfo "main" "essay targets specified, so compiling just" [tshow targets])
               match targets $ do
                   -- strip extension since users shouldn't care if HTML3-5/XHTML/etc (cool URLs); delete apostrophes/commas & replace spaces with hyphens
                   -- as people keep screwing them up endlessly: (and in nginx, we auto-replace all EN DASH & EM DASH in URLs with hyphens)
                   route $ customRoute (markdownRoute . toFilePath)
                   -- <https://groups.google.com/forum/#!topic/pandoc-discuss/HVHY7-IOLSs>
                   -- `Utils.markdownExtensions`: Pandoc Markdown minus the syntaxes no page uses (+ Hakyll's default of smart punctuation)
                   let readerOptions = defaultHakyllReaderOptions { readerExtensions = enableExtension Ext_smart markdownExtensions }
                   compile $ do
                              ident <- getUnderlying
                              getResourceFilePath >>= unsafeCompiler . checkSourceHeader
                              hakyllMeta <- getMetadata ident
                              flags <- unsafeCompiler $ validatePageMetadata hakyllMeta (toFilePath ident)
                              pandocCompilerWithTransformM readerOptions woptions (unsafeCompiler . pandocTransform meta am (pageMode flags))
                                >>= loadAndApplyTemplate "static/template/default.html" (postCtx authors meta am flags timestamp)
                                >>= imgUrls meta

               let static        = route idRoute >> compile copyFileCompiler
               when (null args') $ version "static" $ mapM_ (`match` static) ["metadata/**"] -- we want to overwrite annotations in-place with various post-processing things

               -- handle the simple static non-.md files; we define this after the pages because the pages' compilation has side-effects which may create new static files (archives & downsized images)
               let staticSymlink = route idRoute >> compile symlinkFileCompiler -- custom optimization, defined below; not in upstream Hakyll (as of 2026-12-22, 4.16.2.0): https://github.com/jaspervdj/hakyll/issues/786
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
                                       "static/build/newsletter-lint",
                                       "static/build/gwa",
                                       "static/build/crossref",
                                       "static/build/compressPDF",
                                       "static/build/compressJPG",
                                       "test-include"]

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
staticBulk = do logInfo "staticBulk" "linking /doc/www/ & copying /metadata/annotation/ into the site…" []
                let ignore = shouldIgnoreFile defaultConfiguration -- what Hakyll itself would have skipped (dotfiles, editor backups)
                    place :: (FilePath -> FilePath -> IO ()) -> FilePath -> IO ()
                    place install dir = do
                      files <- map (dir </>) <$> getRecursiveContents ignore dir
                      let destination = (destinationDirectory defaultConfiguration </>)
                      mapM_ (createDirectoryIfMissing True . destination) (nubOrd (map takeDirectory files))
                      Par.mapM_ (mapM_ (\f -> install f (destination f))) (chunksOfCount (positiveSetting "file batch size" 4096) files)
                    replacing action src dst = do removeFile dst `catchIOError` const (return ()) -- (a fragment new in this build is already there)
                                                  action src dst
                place (replacing (\src dst -> createFileLink (C.root ++ ("." </> src)) dst)) "doc/www"
                place (replacing copyFileWithMetadata) "metadata/annotation"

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
