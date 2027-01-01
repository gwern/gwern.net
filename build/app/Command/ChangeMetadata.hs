-- Set GTX metadata (a key of the miscellaneous field, the abstract, or all fields of a draft) without scraping or normalizing unrelated fields.
-- From ~/wiki: changeMetadata invert=true /doc/example.png
--             changeMetadata --batch inversion.tsv
--             changeMetadata --gtx drafts.gtx
-- TSV rows are URL<TAB>KEY<TAB>VALUE (no header). See changeMetadata.md.
{-# LANGUAGE OverloadedStrings #-}
module Command.ChangeMetadata (main) where

import Control.Exception (bracket, bracketOnError, finally)
import Control.Monad (filterM, forM_, unless, when)
import qualified Data.ByteString as B (hPut, readFile, ByteString)
import Data.Foldable (toList)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Set as S (fromList, toList)
import qualified Data.Text as T (intercalate, pack, replace, unpack, Text)
import qualified Data.Text.IO as TIO (getContents, putStrLn, readFile)
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import System.Directory (copyPermissions, createDirectory, doesDirectoryExist, doesFileExist, getCurrentDirectory, getHomeDirectory, getPermissions,
                         makeAbsolute, removeFile, renameFile, writable)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (dropTrailingPathSeparator, takeFileName, (</>))
import System.IO (hClose, hFlush, openBinaryTempFile)
import System.Posix.IO (closeFd, handleToFd)
import System.Posix.Unistd (fileSynchronise)

import Boundary (formatDayT)
import Metadata.Edit (asEdit, canonicalizeURL, localInvertFiles, parseBatch, parseGTXEdits, planEditsBytes, validateEdit, Edit(Edit))
import Metadata.GTXLock (syncDirectory, tryGTXLock)
import Metadata.Stores (at, enumerate, filename, owners)

data Options = Options { optRoot :: Maybe FilePath, optDryRun :: Bool,
                         optBatch :: Maybe FilePath, optGTX :: Maybe FilePath, optDelete :: Maybe String,
                         optArgs :: [String] }

usage :: String
usage = unlines
  [ "Usage: changeMetadata [--root WIKI] [--dry-run] KEY=VALUE URL..."
  , "       changeMetadata [--root WIKI] [--dry-run] --batch FILE"
  , "       changeMetadata [--root WIKI] [--dry-run] --delete KEY URL..."
  , "       changeMetadata [--root WIKI] [--dry-run] --gtx FILE"
  , "--batch's FILE is headerless TSV: URL<TAB>KEY<TAB>VALUE; use - for stdin."
  , "--gtx's FILE is GTX records (eg. from metadata-finder.py --output): their non-empty fields replace those of the existing entries."
  , "KEY is a key of the miscellaneous field, or 'abstract'."
  , "Run from the wiki root, or supply --root. Falls back to ~/wiki."
  , "Examples: changeMetadata invert=true /doc/diagram.png"
  , "          changeMetadata invert=false https://gwern.net/doc/photo.jpg"
  , "          changeMetadata abstract='<p>We show…</p>' /doc/paper.pdf"
  ]

parseOptions :: [String] -> Either String Options
parseOptions = go $ Options Nothing False Nothing Nothing Nothing []
  where
    go o [] = Right o
    go o ("--root":p:xs) = go o { optRoot = Just p } xs
    go o ("--dry-run":xs) = go o { optDryRun = True } xs
    go o ("--batch":p:xs) = go o { optBatch = Just p } xs
    go o ("--gtx":p:xs) = go o { optGTX = Just p } xs
    go o ("--delete":k:xs) = go o { optDelete = Just k } xs
    go o ("--":xs) = Right o { optArgs = optArgs o ++ xs }
    go o (x:xs)
      | "--" `isPrefixOf` x = Left $ "Unknown or incomplete option: " ++ x
      | otherwise = go o { optArgs = optArgs o ++ [x] } xs

main :: IO ()
main = do
  args <- getArgs
  if args == ["--help"] || args == ["-h"] then putStr usage else run args

run :: [String] -> IO ()
run args = do
  o <- either (die . (++ "\n" ++ usage)) pure $ parseOptions args
  cwd <- getCurrentDirectory
  home <- getHomeDirectory
  local <- doesDirectoryExist (cwd </> "metadata")
  root <- fmap dropTrailingPathSeparator $ makeAbsolute $ fromMaybe (if local then cwd else home </> "wiki") $ optRoot o
  edits <- case (optBatch o, optGTX o, optDelete o) of
    (Just file, Nothing, Nothing) | null (optArgs o) -> either dieT pure . parseBatch root =<< readInput file
    (Nothing, Just file, Nothing) | null (optArgs o) -> either dieT pure . parseGTXEdits root =<< readInput file
    (Nothing, Nothing, Just key) -> either dieT pure $ mapM (urlEdit root key Nothing) (optArgs o)
    (Nothing, Nothing, Nothing) -> do
      let assignments = [a | a <- optArgs o, '=' `elem` a, not (isURL a)]
          urls = filter (`notElem` assignments) $ optArgs o
      when (null assignments || null urls) $ die usage
      let parseAssignment a = case break (== '=') a of
            (key,'=':value) -> Right (key,value)
            _ -> Left $ "Invalid assignment: " ++ a
      kvs <- either die pure $ mapM parseAssignment assignments
      either dieT pure $ sequence [urlEdit root key (Just value) u | u <- urls, (key,value) <- kvs]
    _ -> die $ "--batch, --gtx, --delete and positional assignments cannot be combined.\n" ++ usage
  when (null edits) $ die "No metadata edits supplied"
  localFiles <- either dieT (pure . S.toList . S.fromList . filter (not . null)) $ mapM (localInvertFiles root . asEdit) edits
  missing <- filterM (\candidates -> not . or <$> mapM doesFileExist candidates) localFiles
  unless (null missing) $ die $ unlines $
    "Cannot set local image inversion: files do not exist with the requested filename/case:" :
    map ("  " ++) (concat missing) ++ ["No GTX changes made."]
  let directory = root </> "metadata"
      paths = fmap ((directory </>) . filename) owners
  forM_ paths $ \p -> do
    exists <- doesFileExist p
    unless exists $ die $ "Missing GTX file: " ++ p
  tryGTXLock directory $ do
    -- Preserve the exact source bytes for the pre-install check. Check UTF-8
    -- once, independent of the locale, including files with CRLF endings.
    originals <- mapM B.readFile paths
    now <- getCurrentTime
    let today = formatDayT now
    changed <- either dieT pure $ planEditsBytes today edits originals
    -- Leave unchanged documents as slices of their input. Even for changed
    -- documents, a dry run needs only the count, never the rendered bytes.
    let backup = directory </> ("changeMetadata-backup-" ++ formatTime defaultTimeLocale "%Y%m%dT%H%M%S%q" now)
        updates = [(at owner paths,at owner originals,new) | (owner,Just new) <- toList (enumerate changed)]
    forM_ (map asEdit edits) $ \(Edit u k v) -> TIO.putStrLn $ T.intercalate "\t" [u, k, maybe "<delete>" (T.replace "\n" " ") v]
    unless (optDryRun o || null updates) $ do
      -- A writable directory permits replacing a read-only file by rename.
      -- Direct staging writes through an already open handle, so check each
      -- destination explicitly before backing up or staging the batch.
      forM_ updates $ \(p,_,_) -> do
        permissions <- getPermissions p
        unless (writable permissions) $ die $ "Cannot replace read-only GTX file: " ++ p
      -- All parsing and validation finished before any write. Stage every file,
      -- retain originals for recovery, and check for changes by another writer.
      createDirectory backup
      -- Back up the very bytes we parsed. Sync both levels of the new
      -- directory tree before installing even the first replacement.
      withStaged backup [(p,old) | (p,old,_) <- updates] $ \copies ->
        forM_ copies $ \(p,temp) -> renameFile temp (backup </> takeFileName p)
      syncDirectory backup
      syncDirectory directory
      withStaged directory [(p,new) | (p,_,new) <- updates] $ \staged -> do
        forM_ (enumerate originals) $ \(owner,old) -> do
          let p = at owner paths
          current <- B.readFile p
          unless (current == old) $ die "GTX changed while preparing edits; no edits installed. Retry after the other writer exits."
        -- Persist half.gtx before removing a promoted entry from auto.gtx.
        -- If a sync fails, stop here. Prior renames may already be visible.
        forM_ staged $ \(p,temporary) -> do
          renameFile temporary p
          syncDirectory directory
    putStrLn $ show (length updates) ++ " GTX file(s) changed" ++ if optDryRun o then " (dry run)" else ""
    unless (optDryRun o || null updates) $ putStrLn $ "Originals: " ++ backup
  where
    readInput file = if file == "-" then TIO.getContents else TIO.readFile file
    dieT :: T.Text -> IO a
    dieT = die . T.unpack -- OK: an exit message is a `String`
    isURL s = any (`isPrefixOf` s) ["/", "./", "doc/", "static/", "http://", "https://"]
    -- the command line's arguments become `Text` here, once:
    urlEdit root key value input = do
      url <- canonicalizeURL root (T.pack input) -- OK: CLI argument
      validateEdit $ Edit url (T.pack key) (fmap T.pack value) -- OK: CLI arguments

-- Write each replacement directly to its temporary file. Keep earlier
-- files under cleanup protection while staging subsequent replacements.
withStaged :: FilePath -> [(FilePath,B.ByteString)] -> ([(FilePath,FilePath)] -> IO ()) -> IO ()
withStaged _ [] install = install []
withStaged directory ((p,new):rest) install =
  bracketOnError (openBinaryTempFile directory (takeFileName p ++ ".changeMetadata-"))
                 cleanup $ \(temporary,handle) -> do
    B.hPut handle new
    hFlush handle
    copyPermissions p temporary
    -- Transfer the original writing descriptor to fsync, so that delayed
    -- write errors cannot be missed by closing and reopening the file.
    bracket (handleToFd handle) closeFd fileSynchronise
    withStaged directory rest $ \staged -> install ((p,temporary):staged)
  where
    cleanup (temporary,handle) = hClose handle `finally` do
      exists <- doesFileExist temporary
      when exists $ removeFile temporary
