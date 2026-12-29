{-# LANGUAGE OverloadedStrings #-}
-- transclude [--check|--html] [--depth=N|all] [--max-size=100kb] [--fail-on-cycle] PAGE.md
--
-- EXPERIMENTAL. Print a page with its include-links expanded (see the module `Transclude`), as Markdown by default, or HTML; what was
-- expanded, what was left for `transclude.js` & why, and which IDs clashed, goes to stderr. `--check` prints only that, to stdout.
--
-- By default, only what the browser would transclude at page load (`.include-strict`) is expanded.
-- `--depth=1` expands all of the page's includes, lazy or not, but none inside those; `--depth=2` also the ones in those, etc.
-- `--max-size=100kb` skips any include which would make the page larger than that; on its own, it implies `--depth=all`.
-- `--depth=all` requires a `--max-size`, as otherwise it could take forever: annotations transclude their backlinks, & so on.
-- `--fail-on-cycle`: cycles are always cut, but this instead prints them (1 per line, as `a → b → a`) & exits with an error.
module Command.Transclude (main) where

import Control.Monad (foldM, unless, when)
import Data.Char (isDigit)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (partition)
import qualified Data.Map.Strict as M (empty, insert, lookup)
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as T (breakOnEnd, drop, intercalate, isPrefixOf, pack, span, stripSuffix, toLower, unpack, Text)
import qualified Data.Text.IO as TIO (hPutStrLn, putStrLn, readFile)
import Data.Text.Read (decimal)
import System.Directory (doesFileExist, makeAbsolute, makeRelativeToCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)
import System.FilePath (splitDirectories)
import System.IO (stderr)

import Network.HTTP (urlDecode)
import Text.Pandoc (def, runPure, writeHtml5String, writeMarkdown, Block, Pandoc(Pandoc), PandocPure, WrapOption(WrapNone),
                    WriterOptions(writerExtensions, writerWrapText))
import Text.Pandoc.Walk (walk)

import qualified Config.Misc as C (cd)
import EssaySource (parseBody)
import Inflation (nominalToRealInflationAdjuster)
import Interwiki (convertInterwikiLinks)
import LinkArchive (readArchiveMetadata)
import LinkArchive.Ref (archiveHref)
import LinkBacklink (fragmentFile, fragmentFor, FragmentKind(Annotation))
import LinkLive (alreadyLive, linkLiveString)
import LinkMetadata (hasAnnotationPage, readLinkMetadata)
import Metadata.LinkKey (toKey)
import Transclude (defaultOptions, transclude, Extent(Depth, Everything), Options(extent, failOnCycle, maxBytes),
                   Site(annotationOf, fragmentOf, frameOf, pageOf, Site, textOf))
import Utils (markdownExtensions, safeHtmlWriterOptions, toPandoc, tshow)

main :: IO ()
main = do
    (flags, files) <- partition ("-" `T.isPrefixOf`) . map T.pack <$> getArgs -- OK: arguments
    options <- either (dieT . (<> usage)) return $ parseFlags flags
    file <- case files of [f] -> return f
                          _   -> dieT usage
    absolute <- makeAbsolute $ T.unpack file -- OK: a file name
    C.cd
    path <- T.pack <$> makeRelativeToCurrentDirectory absolute -- OK: a file name
    host <- maybe (dieT $ "Not a Markdown page: " <> file) (return . ("/" <>)) (T.stripSuffix ".md" path)
    metadata <- readLinkMetadata
    archive  <- readArchiveMetadata
    cache <- newIORef M.empty -- a page is often included several times, by section
    let load page = do
          cached <- M.lookup page <$> readIORef cache
          case cached of
            Just parsed -> return parsed
            Nothing -> do parsed <- fmap (hasAnnotationPage metadata . walk (map nominalToRealInflationAdjuster) . convertInterwikiLinks) <$> readPage page -- as in `Page`
                          modifyIORef' cache (M.insert page parsed)
                          return parsed
        site = Site { pageOf = load
                    , textOf = readLocal . localFile
                    , fragmentOf = fmap (fmap parseFragment) . readLocal . urlDecode . localFile
                    , annotationOf = fmap (fmap parseFragment) . readLocal . fragmentFile . fragmentFor Annotation . toKey
                    , frameOf = \url -> return $ case M.lookup (toKey url) archive of
                                          Just (Right (Just ref)) -> Just (archiveHref ref)
                                          _ | alreadyLive (linkLiveString url) -> Just url
                                            | otherwise -> Nothing }
    doc <- load host >>= maybe (dieT $ "No such page: " <> file) return
    result <- transclude options site host doc
    case result of
      Left loops -> do mapM_ (TIO.hPutStrLn stderr . T.intercalate " → ") loops
                       exitFailure
      Right (expanded, messages) -> do
        let check = "--check" `elem` flags
        mapM_ (if check then TIO.putStrLn else TIO.hPutStrLn stderr) messages
        unless check $ render (if "--html" `elem` flags then writeHtml5String safeHtmlWriterOptions expanded
                               else writeMarkdown def { writerExtensions = markdownExtensions, writerWrapText = WrapNone } expanded) >>= TIO.putStrLn

usage :: T.Text
usage = "Usage: transclude [--check|--html] [--depth=N|all] [--max-size=100kb] [--fail-on-cycle] PAGE.md"

dieT :: T.Text -> IO a
dieT message = TIO.hPutStrLn stderr message >> exitFailure

parseFlags :: [T.Text] -> Either T.Text Options
parseFlags flags = do
    options <- foldM flag defaultOptions $ filter (`notElem` ["--check", "--html"]) flags
    when ("--depth=all" `elem` flags && isNothing (maxBytes options)) $ Left "--depth=all needs a --max-size.\n"
    return $ if isJust (maxBytes options) && not (any ("--depth=" `T.isPrefixOf`) flags) then options { extent = Everything } else options
  where
    flag options x = maybe (Left $ "Bad option: " <> x <> "\n") Right $ case T.breakOnEnd "=" x of
      ("", "--fail-on-cycle") -> Just options { failOnCycle = True }
      ("--depth=", "all")     -> Just options { extent = Everything }
      ("--depth=", n)         -> (\n' -> options { extent = Depth n' }) <$> number n
      ("--max-size=", size)   -> let (digits, unit) = T.span isDigit size
                                 in (\n unit' -> options { maxBytes = Just (n * unit') }) <$> number digits <*>
                                      lookup (T.toLower unit) [("", 1), ("b", 1), ("k", 1000), ("kb", 1000), ("m", 1000000), ("mb", 1000000)]
      _ -> Nothing
    number x = case decimal x of Right (n, "") -> Just n
                                 _             -> Nothing

render :: PandocPure T.Text -> IO T.Text
render = either (dieT . tshow) return . runPure

parseFragment :: T.Text -> [Block]
parseFragment html = let Pandoc _ blocks = toPandoc html in blocks

readPage :: T.Text -> IO (Maybe Pandoc)
readPage page = readLocal (localFile $ page <> ".md") >>= traverse (either (\err -> die $ show page ++ ": " ++ err) return . parseBody)

localFile :: T.Text -> FilePath
localFile = T.unpack . T.drop 1 -- OK: a file name

readLocal :: FilePath -> IO (Maybe T.Text)
readLocal file = do
    exists <- if ".." `elem` splitDirectories file then return False else doesFileExist file
    if exists then Just <$> TIO.readFile file else return Nothing
