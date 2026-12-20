{-# LANGUAGE OverloadedStrings #-}
-- Tag edits on the 4 GTX metadata files. Apply edits in order, writing each changed file once.
--
-- The scraper is passed in (as an `Annotator`), so that this module does not depend on the annotation pipeline
-- and the handling of new links can be tested without a network.
module Metadata.TagEdit
  ( Databases, hasEdits, Annotator, readDatabases, writeDatabases, runTagEdits, applyTagEdits, editKnown ) where

import Control.Monad (foldM, forM_, unless, void, when)
import Data.Foldable (toList)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.ByteString as B
import qualified Data.Text.Encoding as TE
import System.Directory (XdgDirectory(XdgCache), createDirectoryIfMissing, getXdgDirectory, renameFile)
import System.Environment (getExecutablePath)
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.IO (hClose)
import System.IO.Error (tryIOError)
import System.IO.Temp (withTempFile)
import System.Posix.Files (FileStatus, deviceID, fileID, fileSize, getFileStatus, modificationTimeHiRes, statusChangeTimeHiRes)
import qualified Data.Map.Strict as M (empty, findWithDefault, insert, Map)
import qualified Data.Text as T (breakOn, breakOnAll, cons, intercalate, isPrefixOf, isSuffixOf, null, pack, replace, splitOn, take, uncons, unwords, words, Text)

import GTX (parseGTXWith, readGTXFast, writeGTXLocked)
import Metadata.Stores (Owner(..), Stores, at, update, enumerate, filename, owners)
import qualified Data.Set as S (fromList, notMember)
import Metadata.GTXLock (withGTXLock, withGTXLockPausing)
import Metadata.Author (authorsCanonicalize)
import LinkMetadataTypes (MetadataList, Path)
import Annotation.Probe (AnnotationOutcome(..))
import Utils (errorT, printGreen)
import Boundary (doesFileExistT)

-- Create an annotation for a link which is in none of the 4 files (appending it to auto.gtx), returning the key
-- it was stored under: which need not be the key asked for (eg. the Arxiv scraper stores `http://arxiv.org/…` as `https://arxiv.org/…`).
type Annotator = Path -> IO AnnotationOutcome

-- Only edited stores need the final comparison, including a batch which
-- adds and then removes a tag. Keep the original through successive edits.
data Tracked a = Clean a | Edited a a
data Databases = Databases { stores :: Stores (Tracked MetadataList)
                           , promotions :: [Path]
                           , storedKeys :: M.Map Path Path }

current :: Tracked a -> a
current (Clean x) = x
current (Edited _ x) = x

change :: (a -> a) -> Tracked a -> Tracked a
change f (Clean x) = Edited x (f x)
change f (Edited old x) = Edited old (f x)

hasEdits :: Owner -> Databases -> Bool
hasEdits owner db = case at owner (stores db) of
    Clean _ -> False
    Edited _ _ -> True

storePath :: Owner -> FilePath
storePath owner = "metadata" </> filename owner

readDatabases :: IO Databases
readDatabases = do
    files <- traverse (fmap Clean . readGTXFast . storePath) owners
    pure (Databases files [] M.empty)

-- Decide promotions only after the last edit to each automatic record.
-- Preserve first-edit order and leave canceled edits in their original file.
promote :: Databases -> Stores (Tracked MetadataList)
promote db = case at Auto files of
    Clean _ -> files
    Edited old new ->
      let moved = [(p,item) | p <- nubOrd (reverse (promotions db)), Just item <- [lookup p new],
                             Just item /= lookup p old]
          keys = S.fromList (map fst moved)
      in if null moved then files else
           update Half (change (++ moved)) $
           update Auto (change (filter ((`S.notMember` keys) . fst))) files
  where files = stores db

-- half.gtx is written before auto.gtx: a promotion interrupted between the two leaves a duplicate (which the next
-- metadata check removes from auto.gtx), never a lost annotation.
--
-- 'Edited' is not 'changed': a tag added & then removed in the same run leaves the records as they were read, and the
-- normalizing writer must not then be run over the file (it would fill in blank dates, & re-serialize every other record).
-- So an edited file is written only if its records now differ from those read. (Compared only for edited files.)
writeDatabases :: Databases -> IO ()
writeDatabases db = withGTXLock "metadata" $ writeLocked db

writeLocked :: Databases -> IO ()
writeLocked db = forM_ (enumerate (promote db)) $ \(owner,file) -> case file of
    Edited original rows | original /= rows -> writeGTXLocked (storePath owner) rows
    _ -> pure ()

-- For a single link in a curated file, locate its record before parsing anything
-- else. Keep the ordinary path for batches, ambiguous records, promotions and
-- scraping. A second tag on the same link still costs just one lookup and write.
runTagEdits :: Annotator -> [(Path, T.Text)] -> IO ()
runTagEdits annotate edits = withGTXLockPausing "metadata" $ \outside -> do
    handled <- case edits of
        ((link,_):_) | T.words link == [link], all (\(p,t) -> p == link && valid t) edits,
                       "/" `T.isPrefixOf` link || "http" `T.isPrefixOf` link ->
            singleLink (T.replace "https://gwern.net/" "/" link) (map snd edits)
                       (map storePath [Me,Full,Half])
        _ -> pure False
    unless handled $ do
        db <- readDatabases
        applyLocked (outside . annotate) db edits >>= writeLocked
  where valid t = not (T.null t || "/" `T.isPrefixOf` t || "http" `T.isPrefixOf` t) && T.words t == [t]

singleLink :: Path -> [T.Text] -> [FilePath] -> IO Bool
singleLink _ _ [] = pure False
singleLink link tags (path:rest) = do
    initial <- getFileStatus path
    bytes <- B.readFile path
    let text = TE.decodeUtf8 bytes
        marker = "---\n" <> link <> "\n"
        matches = [(before, body) | (before, body) <- T.breakOnAll marker text,
                                    T.null before || "\n" `T.isSuffixOf` before]
    case matches of
        [] | T.null text || "---\n" `T.isPrefixOf` text -> singleLink link tags rest
        [(before,body)] -> do
          let (entry, after) = T.breakOn "\n---\n" body
          case T.splitOn "\n" entry of
            (sep:key:title:author:date:added:kv:old:more) | key == link -> do
                let orig = nubOrd (T.words old)
                    new = foldl editTags orig tags
                    changed = before <> T.intercalate "\n" (sep:key:title:author:date:added:kv:T.unwords new:more) <> after
                mapM_ (\tag -> printGreen ("Executing: " <> tag <> " tag on link: " <> link)) tags
                when (orig /= new) $ do
                    let updated = TE.encodeUtf8 changed
                    cached <- normalized path initial
                    if cached
                      then do
                        withTempFile (takeDirectory path) ".changeTag" $ \tmp handle -> do
                            B.hPut handle updated
                            hClose handle
                            latest <- getFileStatus path
                            unless (identity latest == identity initial) $ error ("changeTag: file changed during edit: " ++ path)
                            renameFile tmp path
                      else do
                        let ml = parseGTXWith authorsCanonicalize text
                        writeGTXLocked path (foldl (changeTag link) ml tags)
                    remember path updated
                pure True
            _ -> pure False
        _ -> pure False

-- A full write can also normalize other records (dates, authors, key/value
-- lists, URL spellings...). Only remember a file when the full writer agreed
-- byte for byte with changing this tag line alone. Any outside edit or rebuilt
-- executable invalidates the proof. Store no URLs or annotations. Failure to
-- read or publish this optional stamp simply costs another normalizing write.
stamp :: FilePath -> IO FilePath
stamp path = do
    dir <- getXdgDirectory XdgCache "gwernnet/changeTag"
    pure (dir </> takeFileName path)

-- On this Linux filesystem a rename changes the inode, and an in-place
-- rewrite changes ctime even if the size and modification time are restored.
identity :: FileStatus -> String
identity f = show (deviceID f, fileID f, fileSize f, modificationTimeHiRes f, statusChangeTimeHiRes f)

fingerprint :: FileStatus -> IO B.ByteString
fingerprint info = do
    program <- getExecutablePath
    -- An interpreter's identity says nothing about the source it just loaded.
    when (take 3 (takeFileName program) == "ghc") $ ioError (userError "interpreted changeTag")
    exe <- getFileStatus "/proc/self/exe"
    pure (TE.encodeUtf8 (T.pack (identity exe ++ identity info))) -- OK: `show` produces a `String`

normalized :: FilePath -> FileStatus -> IO Bool
normalized path initial = do
    r <- tryIOError $ do
        known <- stamp path >>= B.readFile
        (known ==) <$> fingerprint initial
    pure (r == Right True)

remember :: FilePath -> B.ByteString -> IO ()
remember path expected = void $ tryIOError $ do
    -- Capture the stamp BEFORE verifying the bytes. A concurrent change
    -- during or after the check must never authorize a different version.
    info <- getFileStatus path
    written <- B.readFile path
    when (written == expected) $ do
        file <- stamp path
        let dir = takeDirectory file
        createDirectoryIfMissing True dir
        withTempFile dir ".stamp" $ \tmp h -> do
            fingerprint info >>= B.hPut h
            hClose h
            renameFile tmp file

-- Apply (link, tag) edits in order; a tag prefixed with '-' is removed. The caller writes the result (`writeDatabases`).
applyTagEdits :: Annotator -> Databases -> [(Path, T.Text)] -> IO Databases
applyTagEdits annotate db edits = withGTXLockPausing "metadata" $ \outside ->
    applyLocked (outside . annotate) db edits

applyLocked :: Annotator -> Databases -> [(Path, T.Text)] -> IO Databases
applyLocked annotate = foldM (\db (link, tag) -> changeOneTag annotate db link tag)

changeOneTag :: Annotator -> Databases -> Path -> T.Text -> IO Databases
changeOneTag _ _ "" tag  = errorT $ "changeTag.changeOneTag: empty string; other was: " <> tag
changeOneTag _ _ link "" = errorT $ "changeTag.changeOneTag: empty string; other was: " <> link
changeOneTag annotate db link tag = do
          let link' = T.replace "https://gwern.net/" "/" link
          -- allow shortcut additions like 'changeTag.hs doc/foo.pdf psychology'
          link'' <- if "/" `T.isPrefixOf` link' || T.take 4 link' == "http" then return link' else
                     do existP <- doesFileExistT link'
                        if existP then return $ T.cons '/' link' else
                          errorT $ "File does not exist? : '" <> link' <> "'"
          when ("/" `T.isPrefixOf` tag || T.take 4 tag == "http") $ errorT $ "Arguments not 'changeTag.hs *tag* link'? : '" <> tag <> "'"
          printGreen ("Executing: " <> tag <> " tag on link: " <> link'')
          -- a link annotated earlier in this run is edited under the key it was stored as, not scraped a second time:
          let key = M.findWithDefault link'' link'' (storedKeys db)
          case editKnown db tag key of
            Just db' -> return db'
            Nothing  -> addNewLink annotate db tag key

-- Edit a link which is already in one of the files; `Nothing` if it is in none.
--
-- If an annotation is in me.gtx, we only want to write that; if it's in full.gtx/half.gtx,
-- likewise. If it's in auto.gtx, now that we've added a tag to it, it is no longer disposable and
-- must be preserved by moving it from auto.gtx to half.gtx.
editKnown :: Databases -> T.Text -> Path -> Maybe Databases
editKnown db t i = case [owner | (owner,file) <- toList (enumerate (stores db)), any ((== i) . fst) (current file)] of
  [] -> Nothing
  owner:_ | not (changesTag i (current (at owner (stores db))) t) -> Just db
          | otherwise -> Just db { stores = update owner (change (\rows -> changeTag i rows t)) (stores db)
                                 , promotions = if owner == Auto then i : promotions db else promotions db }

-- What if a link is completely new and is in none of the files? If we wrote it directly into half.gtx,
-- then for many links like Arxiv/BioRxiv, we'd skip creating an automatic annotation!
--
-- So instead we hook back into the main link annotation workflow, create a new annotation for that
-- (which will be in auto.gtx), and then edit *that* record (auto.gtx → half.gtx).
-- The annotation workflow reads & appends to the files itself: so first write out what we have changed, & read them afresh afterwards.
--
-- The record is edited under the key the annotator returned, exactly once: if it is not in the re-read files, that is an
-- error, not a reason to annotate again (retrying under the requested key scraped, & appended a duplicate, on every pass).
-- A permanent failure is tagged too: the annotation workflow records an empty entry for the link in auto.gtx, and that is the
-- record edited (& so promoted to half.gtx). (It used to be left untagged by the first tag of a run, but tagged by any later one.)
addNewLink :: Annotator -> Databases -> T.Text -> Path -> IO Databases
addNewLink annotate db tag p
  | T.null tag = errorT $ "changeTag.addNewLink: empty string passed in; other argument 'p' was: "   <> p
  | T.null p   = errorT $ "changeTag.addNewLink: empty string passed in; other argument 'tag' was: " <> tag
  -- The annotator runs outside the directory lock, which it needs for
  -- its own append. Flush first and reload only after reacquiring it.
  | otherwise  = do writeLocked db
                    returnValue <- annotate p
                    db' <- (\fresh -> fresh { storedKeys = storedKeys db }) <$> readDatabases
                    case returnValue of
                     Skipped -> error ("changeTag.addNewLink: link excluded from annotation: " ++ show p)
                     RetryLater -> error ("changeTag.addNewLink: LM.annotateLink returned a Temporary error! " ++ show tag ++ " : " ++ show p)
                     NegativeRecorded stored -> editStored db' "recorded a permanent failure" stored
                     Available stored _ ->
                       editStored (if stored == p then db' else db' { storedKeys = M.insert p stored (storedKeys db') }) "reported success" stored
  where editStored fresh outcome stored =
          case editKnown fresh tag stored of
            Just edited -> return edited
            Nothing     -> error $ "changeTag.addNewLink: annotating " ++ show p ++ " " ++ outcome ++ " under the key " ++ show stored ++
                                   ", but no such record is in metadata/{me,full,half,auto}.gtx as re-read; not annotating it again. (Tag: " ++ show tag ++ ")"

editTags :: [T.Text] -> T.Text -> [T.Text]
editTags tags tag = case T.uncons tag of
    Just ('-', t) -> filter (/= t) tags
    _ | tag `elem` tags -> tags
      | otherwise -> tags ++ [tag]

changeTag :: Path -> MetadataList -> T.Text -> MetadataList
changeTag i ml tag
  | T.null i || null ml || T.null tag = error $ "changeTag called with empty arguments: " ++ show i ++ ":" ++ show ml ++ ":" ++ show tag ++ "; this should never happen."
  | otherwise = map (\row@(path,(a,b,c,d,dc,e,f)) ->
                       if i /= path then row else (path,(a,b,c,d,dc,editTags e tag,f))) ml

-- Would `changeTag` change anything? (Decided from the item's own tags, so that a no-op does not rewrite, or even fully parse, its file.)
changesTag :: Path -> MetadataList -> T.Text -> Bool
changesTag i ml tag = case T.uncons tag of
                        Just ('-', tag') -> any (\(path,(_,_,_,_,_,e,_)) -> i == path && tag' `elem` e) ml -- O(n) OK: 1 item's tags
                        _                -> any (\(path,(_,_,_,_,_,e,_)) -> i == path && tag `notElem` e) ml -- O(n) OK: 1 item's tags
