{-# LANGUAGE OverloadedStrings #-}
-- Tag edits on the 4 GTX metadata files. Apply edits in order, writing each changed file once.
--
-- The scraper is passed in (as an `Annotator`), so that this module does not depend on the annotation pipeline
-- and the handling of new links can be tested without a network.
module Metadata.TagEdit (editKnown, hasEdits, parseTagEdit, planTagEdits, readDatabases, resolveTagEdit, runTagEdits, tagName, Annotator, TagEdit) where

import Control.Monad (forM_, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as B (hPut, readFile, ByteString)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import qualified Data.Map.Strict as M (empty, findWithDefault, insert, Map)
import qualified Data.Set as S (fromList, notMember)
import qualified Data.Text as T (breakOn, breakOnAll, cons, intercalate, isPrefixOf, isSuffixOf, null, replace, splitOn, take, uncons, unwords, words, Text)
import qualified Data.Text.Encoding as TE (decodeUtf8, encodeUtf8)
import System.Directory (createDirectoryIfMissing, getXdgDirectory, renameFile, XdgDirectory(XdgCache))
import System.Environment (getExecutablePath)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hClose)
import System.IO.Error (tryIOError)
import System.Posix.Files (deviceID, fileID, fileSize, getFileStatus, modificationTimeHiRes, statusChangeTimeHiRes, FileStatus)

import System.IO.Temp (withTempFile)

import Annotation.Probe (AnnotationOutcome(..))
import Boundary (doesFileExistT, tshow)
import GTX (parseGTX, runGTXTransaction, snapshotIn, snapshotRows, writeGTXIn, GTXTransaction)
import LinkMetadataTypes (MetadataList)
import Metadata.Stores (at, enumerate, filename, update, Owner(..), Stores)
import Metadata.URLCruft (deduplicateURL)
import Path (mapPath, pathText, toPath, Path)
import Tags (resolvedTag, resolveTag, validateTagSyntax)
import Utils (anyPrefixT, errorT, logInfo, showT)

-- Create an annotation for a link which is in none of the 4 files (appending it to auto.gtx), returning the key
-- it was stored under: which need not be the key asked for (eg. the Arxiv scraper stores `http://arxiv.org/…` as `https://arxiv.org/…`).
type Annotator = Path -> IO AnnotationOutcome

-- A leading minus is an operation, never part of a tag directory name.
newtype Tag = Tag T.Text deriving (Eq, Show)
data TagEdit = Add Tag | Remove Tag deriving (Eq, Show)

parseTagEdit :: (T.Text -> T.Text) -> T.Text -> Either T.Text TagEdit
parseTagEdit resolve = parseWith (Right . resolve)

resolveTagEdit :: [T.Text] -> T.Text -> Either T.Text TagEdit
resolveTagEdit tags = parseWith (\s -> resolvedTag s (resolveTag tags s))

parseWith :: (T.Text -> Either T.Text T.Text) -> T.Text -> Either T.Text TagEdit
parseWith resolve raw = case T.uncons raw of
    Just ('-', name) -> Remove <$> checked name
    _ -> Add <$> checked raw
  where
    checked name
      | T.null name || "-" `T.isPrefixOf` name = invalid
      | otherwise = do
          resolved <- resolve name
          if not (validateTagSyntax resolved) || "-" `T.isPrefixOf` resolved ||
             any (`elem` ["", ".", ".."]) (T.splitOn "/" resolved)
            then invalid else Right (Tag resolved)
      where invalid = Left ("Invalid tag " <> raw)

tagName :: TagEdit -> T.Text
tagName (Add (Tag name)) = name
tagName (Remove (Tag name)) = name

displayEdit :: TagEdit -> T.Text
displayEdit op@Add{} = tagName op
displayEdit op@Remove{} = "-" <> tagName op

planTagEdits :: [Path] -> [TagEdit] -> Either T.Text [(Path, TagEdit)]
planTagEdits _ [] = Left "Missing tags"
planTagEdits [] [Add a, Add b] = Right [(toPath (index a), Add b), (toPath (index b), Add a)]
  where index (Tag name) = "/doc/" <> name <> "/index"
planTagEdits [] [_,_] = Left "Reciprocal tagging requires two unsigned tags. Specify a link to remove a tag."
planTagEdits [] _ = Left "Missing links"
planTagEdits links tags = Right [(link, tag) | link <- links, tag <- tags]

-- Only edited stores need the final comparison, including a batch which
-- adds and then removes a tag. Keep the original through successive edits.
data Tracked a = Clean a | Edited a a
-- Only a unique automatic row can be moved. Curated duplicates are
-- intentionally edited in place together and never become candidates.
newtype PromotionCandidate = UniqueAuto Path deriving (Eq, Ord)

data Databases = Databases { stores :: Stores (Tracked MetadataList)
                           , promotions :: [PromotionCandidate]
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

readDatabases :: GTXTransaction Databases
readDatabases = do
    files <- fmap Clean . snapshotRows <$> snapshotIn
    pure (Databases files [] M.empty)

-- Decide promotions only after the last edit to each automatic record.
-- Preserve first-edit order and leave canceled edits in their original file.
promote :: Databases -> Stores (Tracked MetadataList)
promote db = case at Auto files of
    Clean _ -> files
    Edited old new ->
      let moved = [(p,item) | UniqueAuto p <- nubOrd (reverse (promotions db)), Just item <- [lookup p new],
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
writeLocked :: Databases -> GTXTransaction ()
writeLocked db = forM_ (enumerate (promote db)) $ \(owner,file) -> case file of
    Edited original rows | original /= rows -> writeGTXIn (storePath owner) rows
    _ -> pure ()

-- Only aliases and outstanding requests can cross the unlocked scrape.
-- The next transaction must read a fresh snapshot, even on a failed probe.
data BatchStep = Finished | NeedsAnnotation !(M.Map Path Path) Path TagEdit [(Path, TagEdit)]

runTagEdits :: Annotator -> [(Path, TagEdit)] -> IO ()
runTagEdits annotate inputs = runGTXTransaction "metadata" start >>= continue
  where
    edits = [(mapPath deduplicateURL link, tag) | (link,tag) <- inputs]
    start = do
      -- A single curated link can be edited without parsing the other records.
      handled <- case edits of
        ((link,_):_) | T.words (pathText link) == [pathText link], all ((== link) . fst) edits,
                       anyPrefixT (pathText link) ["/", "http"] ->
            singleLink (mapPath (T.replace "https://gwern.net/" "/") link) (map snd edits)
                       (map storePath [Me,Full,Half])
        _ -> pure False
      if handled then pure Finished else readDatabases >>= applyBatch edits

    continue Finished = pure ()
    continue (NeedsAnnotation aliases key tag rest) = do
      outcome <- annotate key
      next <- runGTXTransaction "metadata" $ do
        fresh <- readDatabases
        edited <- tagAnnotation fresh { storedKeys = aliases } tag key outcome
        applyBatch rest edited
      continue next

applyBatch :: [(Path, TagEdit)] -> Databases -> GTXTransaction BatchStep
applyBatch [] db = writeLocked db >> pure Finished
applyBatch ((link,tag):rest) db = do
    key <- liftIO $ resolveKey db link tag
    case editKnown db tag key of
      Just edited -> applyBatch rest edited
      Nothing -> do
        writeLocked db
        pure (NeedsAnnotation (storedKeys db) key tag rest)

singleLink :: Path -> [TagEdit] -> [FilePath] -> GTXTransaction Bool
singleLink _ _ [] = pure False
singleLink link tags (path:rest) = do
    initial <- liftIO $ getFileStatus path
    bytes <- liftIO $ B.readFile path
    let text = TE.decodeUtf8 bytes
        marker = "---\n" <> pathText link <> "\n"
        matches = [(before, body) | (before, body) <- T.breakOnAll marker text,
                                    T.null before || "\n" `T.isSuffixOf` before]
    case matches of
        [] | T.null text || "---\n" `T.isPrefixOf` text -> singleLink link tags rest
        [(before,body)] -> do
          let (entry, after) = T.breakOn "\n---\n" body
          case T.splitOn "\n" entry of
            (sep:key:title:author:date:added:kv:old:more) | key == pathText link -> do
                let orig = nubOrd (T.words old)
                    new = foldl editTags orig tags
                    changed = before <> T.intercalate "\n" (sep:key:title:author:date:added:kv:T.unwords new:more) <> after
                liftIO $ mapM_ (\tag -> logInfo "singleLink" "executing tag on link" [showT (displayEdit tag) <> " " <> showT (pathText link)]) tags
                when (orig /= new) $ do
                    let updated = TE.encodeUtf8 changed
                    cached <- liftIO $ normalized path initial
                    if cached
                      then liftIO $
                        withTempFile (takeDirectory path) ".changeTag" $ \tmp handle -> do
                            B.hPut handle updated
                            hClose handle
                            latest <- getFileStatus path
                            unless (identity latest == identity initial) $ error ("Metadata.TagEdit.singleLink: file changed during edit: " ++ path)
                            renameFile tmp path
                      else do
                        let ml = parseGTX text -- writeGTXIn resolves initials across all stores
                        writeGTXIn path (foldl (changeTag link) ml tags)
                    liftIO $ remember path updated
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
identity :: FileStatus -> T.Text
identity f = tshow (deviceID f, fileID f, fileSize f, modificationTimeHiRes f, statusChangeTimeHiRes f)

fingerprint :: FileStatus -> IO B.ByteString
fingerprint info = do
    program <- getExecutablePath
    -- An interpreter's identity says nothing about the source it just loaded.
    when (take 3 (takeFileName program) == "ghc") $ ioError (userError "interpreted changeTag")
    exe <- getFileStatus "/proc/self/exe"
    pure (TE.encodeUtf8 (identity exe <> identity info))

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

resolveKey :: Databases -> Path -> TagEdit -> IO Path
resolveKey db link tag = do
    let link' = T.replace "https://gwern.net/" "/" (pathText link)
    -- allow shortcut additions like 'changeTag.hs doc/foo.pdf psychology'
    link'' <- if "/" `T.isPrefixOf` link' || T.take 4 link' == "http" then return link' else
               do existP <- doesFileExistT link'
                  if existP then return $ T.cons '/' link' else
                    errorT $ "Metadata.TagEdit.resolveKey: File does not exist? : '" <> link' <> "'"
    logInfo "resolveKey" "executing tag on link" [showT (displayEdit tag) <> " " <> showT link'']
    -- a link annotated earlier in this run is edited under the key it was stored as, not scraped a second time:
    pure (M.findWithDefault (toPath link'') (toPath link'') (storedKeys db))

-- Edit a link which is already in one of the files; `Nothing` if it is in none.
--
-- If an annotation is in me.gtx, we only want to write that; if it's in full.gtx/half.gtx,
-- likewise. If it's in auto.gtx, now that we've added a tag to it, it is no longer disposable and
-- must be preserved by moving it from auto.gtx to half.gtx.
editKnown :: Databases -> TagEdit -> Path -> Maybe Databases
editKnown db t i = case [owner | (owner,file) <- toList (enumerate (stores db)), any ((== i) . fst) (current file)] of
  [] -> Nothing
  owner:_ | not (changesTag i (rows owner) t) -> Just db
  Auto:_ -> case filter ((== i) . fst) (rows Auto) of
              [_] -> edited Auto (UniqueAuto i : promotions db)
              _ -> error $ "Metadata.TagEdit.editKnown: ambiguous auto.gtx promotion for " ++ show i ++
                           ". Resolve duplicate records before editing."
  owner:_ -> edited owner (promotions db)
  where
    rows owner = current (at owner (stores db))
    edited owner pending = Just db { stores = update owner (change (\xs -> changeTag i xs t)) (stores db)
                                   , promotions = pending }

-- Use the actual stored key once. Even a permanent failure leaves a
-- taggable row. A missing row is an error, as retrying could duplicate it.
tagAnnotation :: Databases -> TagEdit -> Path -> AnnotationOutcome -> GTXTransaction Databases
tagAnnotation db tag p result = case result of
    Skipped -> error ("Metadata.TagEdit.tagAnnotation: link excluded from annotation: " ++ show p)
    RetryLater -> error ("Metadata.TagEdit.tagAnnotation: LM.annotateLink returned a Temporary error! " ++ show tag ++ " : " ++ show p)
    NegativeRecorded stored -> editStored db "recorded a permanent failure" stored
    Available stored _ ->
      let known = if stored == p then db else db { storedKeys = M.insert p stored (storedKeys db) }
      in editStored known "reported success" stored
  where editStored fresh outcome stored =
          case editKnown fresh tag stored of
            Just edited -> return edited
            Nothing     -> error $ "Metadata.TagEdit.tagAnnotation: annotating " ++ show p ++ " " ++ outcome ++ " under the key " ++ show stored ++
                                   ", but no such record is in metadata/{me,full,half,auto}.gtx as re-read; not annotating it again. (Tag: " ++ show tag ++ ")"

editTags :: [T.Text] -> TagEdit -> [T.Text]
editTags tags (Remove (Tag name)) = filter (/= name) tags
editTags tags (Add (Tag name))
    | name `elem` tags = tags
    | otherwise = tags ++ [name]

changeTag :: Path -> MetadataList -> TagEdit -> MetadataList
changeTag i ml tag = map changeRow ml
  where
    changeRow row@(path,(a,b,c,d,dc,e,f))
      | i == path = (path,(a,b,c,d,dc,editTags e tag,f))
      | otherwise = row

changesTag :: Path -> MetadataList -> TagEdit -> Bool
changesTag i ml tag = any (\(path,(_,_,_,_,_,tags,_)) -> i == path && editTags tags tag /= tags) ml
