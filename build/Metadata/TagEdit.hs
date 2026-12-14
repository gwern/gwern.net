{-# LANGUAGE OverloadedStrings #-}
-- Tag edits on the 4 GTX metadata files, as made by `changeTag`: the files are read once, every edit is applied
-- in memory (in the order given), and each changed file is written once.
--
-- The scraper is passed in (as an `Annotator`), so that this module does not depend on the annotation pipeline
-- and the handling of new links can be tested without a network.
module Metadata.TagEdit
  ( Databases(..), Annotator, readDatabases, writeDatabases, applyTagEdits, editKnown ) where

import Control.Monad (foldM, when)
import qualified Data.Map.Strict as M (empty, findWithDefault, insert, Map)
import qualified Data.Text as T (cons, isPrefixOf, null, replace, take, uncons, unpack, Text)
import System.Directory (doesFileExist)

import GTX (readGTXFast, writeGTX)
import LinkMetadataTypes (MetadataList, MetadataItem, Path, Failure(Temporary, Permanent))
import Utils (printGreen)

-- Create an annotation for a link which is in none of the 4 files (appending it to auto.gtx), returning the key
-- it was stored under: which need not be the key asked for (eg. the Arxiv scraper stores `http://arxiv.org/…` as `https://arxiv.org/…`).
type Annotator = Path -> IO (Either Failure (Path, MetadataItem))

-- me.gtx, full.gtx, half.gtx & auto.gtx, as last read or as edited since; whether each has been edited; each as last read;
-- and, for links annotated in this run, the key each was stored under where that differs from the one asked for.
data Databases = Databases { dbMe, dbFull, dbHalf, dbAuto :: MetadataList
                           , dirtyMe, dirtyFull, dirtyHalf, dirtyAuto :: Bool
                           , readMe, readFull, readHalf, readAuto :: MetadataList
                           , storedKeys :: M.Map Path Path }

readDatabases :: IO Databases
readDatabases = do [me,full,half,auto] <- mapM readGTXFast ["metadata/me.gtx", "metadata/full.gtx", "metadata/half.gtx", "metadata/auto.gtx"]
                   return (Databases me full half auto False False False False me full half auto M.empty)

-- half.gtx is written before auto.gtx: a promotion interrupted between the two leaves a duplicate (which the next
-- metadata check removes from auto.gtx), never a lost annotation.
--
-- 'Edited' is not 'changed': a tag added & then removed in the same run leaves the records as they were read, and the
-- normalizing writer must not then be run over the file (it would fill in blank dates, & re-serialize every other record).
-- So an edited file is written only if its records now differ from those read. (Compared only for edited files.)
writeDatabases :: Databases -> IO ()
writeDatabases db = do when (dirtyMe db   && dbMe db   /= readMe db)   $ writeGTX "metadata/me.gtx"   (dbMe db)
                       when (dirtyFull db && dbFull db /= readFull db) $ writeGTX "metadata/full.gtx" (dbFull db)
                       when (dirtyHalf db && dbHalf db /= readHalf db) $ writeGTX "metadata/half.gtx" (dbHalf db)
                       when (dirtyAuto db && dbAuto db /= readAuto db) $ writeGTX "metadata/auto.gtx" (dbAuto db)

-- Apply (link, tag) edits in order; a tag prefixed with '-' is removed. The caller writes the result (`writeDatabases`).
applyTagEdits :: Annotator -> Databases -> [(Path, T.Text)] -> IO Databases
applyTagEdits annotate = foldM (\db (link, tag) -> changeOneTag annotate db link tag)

changeOneTag :: Annotator -> Databases -> Path -> T.Text -> IO Databases
changeOneTag _ _ "" tag  = error $ "changeTag.changeOneTag: empty string; other was: " ++ T.unpack tag
changeOneTag _ _ link "" = error $ "changeTag.changeOneTag: empty string; other was: " ++ T.unpack link
changeOneTag annotate db link tag = do
          let link' = T.replace "https://gwern.net/" "/" link
          -- allow shortcut additions like 'changeTag.hs doc/foo.pdf psychology'
          link'' <- if "/" `T.isPrefixOf` link' || T.take 4 link' == "http" then return link' else
                     do existP <- doesFileExist (T.unpack link') -- OK: a file
                        if existP then return $ T.cons '/' link' else
                          error $ "File does not exist? : '" ++ T.unpack link' ++ "'"
          when ("/" `T.isPrefixOf` tag || T.take 4 tag == "http") $ error $ "Arguments not 'changeTag.hs *tag* link'? : '" ++ T.unpack tag ++ "'"
          printGreen ("Executing: " ++ T.unpack tag ++ " tag on link: " ++ T.unpack link'')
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
editKnown db t i
  | hasItem i (dbMe db)   = Just db { dbMe   = changeTag i (dbMe db) t,   dirtyMe   = dirtyMe db   || changesTag i (dbMe db) t }
  | hasItem i (dbFull db) = Just db { dbFull = changeTag i (dbFull db) t, dirtyFull = dirtyFull db || changesTag i (dbFull db) t }
  | hasItem i (dbHalf db) = Just db { dbHalf = changeTag i (dbHalf db) t, dirtyHalf = dirtyHalf db || changesTag i (dbHalf db) t }
  | otherwise             = case lookup i (dbAuto db) of
                              Just item -> Just db { dbAuto = filter (\(p,_) -> p /= i) (dbAuto db)
                                                   , dbHalf = changeTag i (dbHalf db ++ [(i, item)]) t, dirtyAuto = True, dirtyHalf = True }
                              Nothing   -> Nothing
  where hasItem k = any (\(p,_) -> p == k)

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
  | T.null tag = error $ "changeTag.addNewLink: empty string passed in; other argument 'p' was: "   ++ T.unpack p
  | T.null p   = error $ "changeTag.addNewLink: empty string passed in; other argument 'tag' was: " ++ T.unpack tag
  | otherwise  = do writeDatabases db
                    returnValue <- annotate p
                    db' <- (\fresh -> fresh { storedKeys = storedKeys db }) <$> readDatabases
                    case returnValue of
                     Left Temporary -> error ("changeTag.addNewLink: LM.annotateLink returned a Temporary error! " ++ show tag ++ " : " ++ show p)
                     Left Permanent -> editStored db' "recorded a permanent failure" p
                     Right (stored, _) ->
                       editStored (if stored == p then db' else db' { storedKeys = M.insert p stored (storedKeys db') }) "reported success" stored
  where editStored fresh outcome stored =
          case editKnown fresh tag stored of
            Just edited -> return edited
            Nothing     -> error $ "changeTag.addNewLink: annotating " ++ show p ++ " " ++ outcome ++ " under the key " ++ show stored ++
                                   ", but no such record is in metadata/{me,full,half,auto}.gtx as re-read; not annotating it again. (Tag: " ++ show tag ++ ")"

changeTag, addTag, removeTag :: Path -> MetadataList -> T.Text -> MetadataList
changeTag i ml tag
  | T.null i || null ml || T.null tag = error $ "changeTag called with empty arguments: " ++ show i ++ ":" ++ show ml ++ ":" ++ show tag ++ "; this should never happen."
  | otherwise = case T.uncons tag of
                  Just ('-', tag') -> removeTag i ml tag'
                  _                -> addTag i ml tag
addTag i ml tag = map (\(path,item@(a,b,c,d,dc,e,f)) -> if i /= path || (tag `elem` e) then (path,item) else -- O(n) OK: 1 item's tags
                                                      (path,(a,b,c,d,dc,e++[tag],f)) ) ml
removeTag i ml tag = map (\(path,item@(a,b,c,d,dc,e,f)) -> if i /= path || (tag `notElem` e) then (path,item) else -- O(n) OK: 1 item's tags
                                                      (path,(a,b,c,d,dc,filter (/= tag) e,f)) ) ml

-- Would `changeTag` change anything? (Decided from the item's own tags, so that a no-op does not rewrite, or even fully parse, its file.)
changesTag :: Path -> MetadataList -> T.Text -> Bool
changesTag i ml tag = case T.uncons tag of
                        Just ('-', tag') -> any (\(path,(_,_,_,_,_,e,_)) -> i == path && tag' `elem` e) ml -- O(n) OK: 1 item's tags
                        _                -> any (\(path,(_,_,_,_,_,e,_)) -> i == path && tag `notElem` e) ml -- O(n) OK: 1 item's tags
