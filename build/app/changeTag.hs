#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}

-- CLI tool to add/remove link-tags to specified URLs/paths. eg. to add one tag: 'changeTag.hs
-- "https://en.wikipedia.org/wiki/Experience_curve_effects" "economics/experience-curve"'
-- To remove the tag, negate with a hyphen '-' prefix: "-economics/experience-curve"

-- This supports multiple mixed arguments; if there are multiple links and/or multiple tags
-- specified (as identified by links starting with '/' or 'http', and tags not starting with those &
-- also the necessary tag existing on disk), then we change all tags on all links (order
-- irrelevant).
--
-- eg. '$ changeTag.hs "https://en.wikipedia.org/wiki/Experience_curve_effects"
-- "economics/experience-curve" "genetics/heritable"
-- "https://www.genome.gov/about-genomics/fact-sheets/DNA-Sequencing-Costs-Data"' would add both tags on both
-- links.
-- or piping in URLs:
--
--  $ echo 'https://en.wikipedia.org/wiki/Subvocalization' | changeTag.hs psychology/inner-monologue
-- # Executing: psychology/inner-monologue tag on link: https://en.wikipedia.org/wiki/Subvocalization
-- # https://en.wikipedia.org/wiki/Subvocalization : "https://en.wikipedia.org/wiki/Subvocalization" : ("https://en.wikipedia.org/wiki/Subvocalization",("Subvocalization","","","",[],""))
-- # https://en.wikipedia.org/wiki/Subvocalization : ( "Subvocalization" , "" , "" , "" , [] , "" )
-- # Executing: psychology/inner-monologue tag on link: https://en.wikipedia.org/wiki/Subvocalization
--
-- Tags can be tagged by tagging their directory-index file (`/doc/$TAG1/index`); to do a one-way tag (to make $TAG1 'see also' $TAG2),
-- one does `changeTag.hs $TAG1 /doc/$TAG2/index`. Since it's common to want tags to be reciprocal or bidirectional, this is a shortcut,
-- just `changeTag.hs $TAG1 $TAG2`.
module Main where

import Control.Monad (foldM, unless, when)
import Data.Maybe (isJust, fromJust)
import System.Environment (getArgs)
import System.Directory (doesDirectoryExist, doesFileExist)
import Text.Pandoc (Inline(Link), nullAttr)
import qualified Data.Text as T (cons, drop, filter, isPrefixOf, null, pack, replace, take, uncons, unpack, Text)

import qualified Config.Misc as C (root)
import LinkMetadata (annotateLink, readLinkMetadata)
import Metadata.Format (linkCanonicalize)
import GTX (readGTXFast, writeGTX)
import LinkMetadataTypes (MetadataList, MetadataItem, Path, Failure(Temporary, Permanent))
import Tags (guessTagFromShort, listTagsAll)
import Utils (printGreen, printRed, sed)

main :: IO ()
main = do
          -- read the regular CLI arguments (which become `Text` here, once)
          args <- map (normalizeArgument . T.pack) <$> getArgs

          when (null args) $ printRed "Error: 0 arguments (need 2)." >> error ""
          when (length args == 1) $ printRed "Error: only 1 argument (need ≥2): " >> error (show (head args))
          when ("gwt" `elem` args || "gwtag" `elem` args || "t" `elem` args) $ error "Invalid tag/URL 'gwt'/'gwtag'/'t' detected! Is this entire command malformed? Exiting immediately."

          let links = filter (\arg -> " " /= arg && "/" `T.isPrefixOf` arg || "http" `T.isPrefixOf` arg) args
          allTags <- listTagsAll
          let guess = guessTagFromShort [] allTags . T.filter (/=',') -- we store tags comma-separated so sometimes we might leave in a stray tag when copy-pasting
          let tags = map (\t -> case T.uncons t of
                                  Just ('-', t') -> T.cons '-' (guess t')
                                  Just _         -> guess t
                                  Nothing        -> error ("Error: empty argument? " ++ show args)) $
                filter (\t -> t `notElem` links && T.cons '-' t `notElem` links) args -- O(n) OK: CLI arguments

          when (null tags) $ error ("Error: Forgot tags? " ++ show args)
          mapM_ (\tag -> do filep <- doesDirectoryExist ("doc/" ++ T.unpack (untagged tag)) -- OK: a directory
                            unless filep $ error ("Error: Specified tag not defined? '" ++ T.unpack tag ++ "'")) tags
          edits <- if length tags == 2 && null links then
                     -- setting up a bidirectional tag, equivalent to: changeTag.hs /doc/$TAG1/index $TAG2 && changeTag.hs /doc/$TAG2/index $TAG1
                     return [("/doc/" <> head tags <> "/index", tags !! 1), ("/doc/" <> (tags !! 1) <> "/index", head tags)]
                    else do when (null links) $ error ("Error: Forgot links?" ++ show args)
                            return [ (link, tag) | link <- links, tag <- tags ]
          -- The 4 databases are read once, every edit is applied in memory (in the order given), and each changed
          -- file is written once. (They used to be read, & the owning file rewritten, once per link × tag.)
          db <- readDatabases
          foldM (\db' (link, tag) -> changeOneTag db' link tag) db edits >>= writeDatabases
  where untagged tag = if "-" `T.isPrefixOf` tag then T.drop 1 tag else tag

-- A link as typed: a URL, a site path, or a file in the wiki (absolute, or relative to it, with or without `.md`).
normalizeArgument :: T.Text -> T.Text
normalizeArgument = docShorthand . sed "\\.md$" "" . T.replace (T.pack C.root) "/" . linkCanonicalize -- OK: the wiki root is a `FilePath`
  where docShorthand a = let a' = if "//" `T.isPrefixOf` a then T.drop 1 a else a
                         in if "doc/" `T.isPrefixOf` a' then T.cons '/' a' else a'

-- me.gtx, full.gtx, half.gtx & auto.gtx, as last read or as edited since; and whether each has been edited.
data Databases = Databases { dbMe, dbFull, dbHalf, dbAuto :: MetadataList
                           , dirtyMe, dirtyFull, dirtyHalf, dirtyAuto :: Bool }

readDatabases :: IO Databases
readDatabases = do [me,full,half,auto] <- mapM readGTXFast ["metadata/me.gtx", "metadata/full.gtx", "metadata/half.gtx", "metadata/auto.gtx"]
                   return (Databases me full half auto False False False False)

-- half.gtx is written before auto.gtx: a promotion interrupted between the two leaves a duplicate (which the next
-- metadata check removes from auto.gtx), never a lost annotation.
writeDatabases :: Databases -> IO ()
writeDatabases db = do when (dirtyMe db)   $ writeGTX "metadata/me.gtx"   (dbMe db)
                       when (dirtyFull db) $ writeGTX "metadata/full.gtx" (dbFull db)
                       when (dirtyHalf db) $ writeGTX "metadata/half.gtx" (dbHalf db)
                       when (dirtyAuto db) $ writeGTX "metadata/auto.gtx" (dbAuto db)

changeOneTag :: Databases -> Path -> T.Text -> IO Databases
changeOneTag _ "" tag  = error $ "changeTag.changeOneTag: empty string; other was: " ++ T.unpack tag
changeOneTag _ link "" = error $ "changeTag.changeOneTag: empty string; other was: " ++ T.unpack link
changeOneTag db link tag = do
          let link' = T.replace "https://gwern.net/" "/" link
          -- allow shortcut additions like 'changeTag.hs doc/foo.pdf psychology'
          link'' <- if "/" `T.isPrefixOf` link' || T.take 4 link' == "http" then return link' else
                     do existP <- doesFileExist (T.unpack link') -- OK: a file
                        if existP then return $ T.cons '/' link' else
                          error $ "File does not exist? : '" ++ T.unpack link' ++ "'"
          when ("/" `T.isPrefixOf` tag || T.take 4 tag == "http") $ error $ "Arguments not 'changeTag.hs *tag* link'? : '" ++ T.unpack tag ++ "'"
          printGreen ("Executing: " ++ T.unpack tag ++ " tag on link: " ++ T.unpack link'')
          changeTags db tag link''

-- If an annotation is in me.gtx, we only want to write that; if it's in full.gtx/half.gtx,
-- likewise. If it's in auto.gtx, now that we've added a tag to it, it is no longer disposable and
-- must be preserved by moving it from auto.gtx to half.gtx. If it's not in any metadata file
-- (such as a Wikipedia link, which is normally suppressed), then we add it to half.gtx.
changeTags :: Databases -> T.Text -> Path -> IO Databases
changeTags db t i
  | hasItem i (dbMe db)   = return db { dbMe   = changeTag i (dbMe db) t,   dirtyMe   = dirtyMe db   || changesTag i (dbMe db) t }
  | hasItem i (dbFull db) = return db { dbFull = changeTag i (dbFull db) t, dirtyFull = dirtyFull db || changesTag i (dbFull db) t }
  | hasItem i (dbHalf db) = return db { dbHalf = changeTag i (dbHalf db) t, dirtyHalf = dirtyHalf db || changesTag i (dbHalf db) t }
  | hasItem i (dbAuto db) = let (autoNew,halfNew) = mvItem (dbAuto db) (dbHalf db) i
                            in return db { dbAuto = autoNew, dbHalf = changeTag i halfNew t, dirtyAuto = True, dirtyHalf = True }
  | otherwise             = addNewLink db t i

-- what if a link is completely new and is not in either full.gtx (handwritten) or auto.gtx
-- (often auto-annotated)? If we write it directly into half.gtx, then for many links like
-- Arxiv/BioRxiv, we'd skip creating an automatic annotation!
--
-- So instead we hook back into the main link annotation workflow, create a new annotation for that
-- (which will be in auto.gtx), and then run `changeOneTag` *again*, so this time it has an annotation
-- to work with (and will do auto.gtx → half.gtx).
-- The annotation workflow reads & appends to the files itself: so first write out what we have changed, & read them afresh afterwards.
addNewLink :: Databases -> T.Text -> Path -> IO Databases
addNewLink db tag p
  | T.null tag = error $ "changeTag.addNewLink: empty string passed in; other argument 'p' was: "   ++ T.unpack p
  | T.null p   = error $ "changeTag.addNewLink: empty string passed in; other argument 'tag' was: " ++ T.unpack tag
  | otherwise  = do writeDatabases db
                    md <- readLinkMetadata
                    returnValue <- annotateLink md (Link nullAttr [] (p, ""))
                    db' <- readDatabases
                    case returnValue of
                     Left Temporary -> error ("changeTag.addNewLink: LM.annotateLink returned a Temporary error! " ++ show tag ++ " : " ++ show p)
                     Left Permanent -> return db'
                     Right _        -> changeOneTag db' p tag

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

mvItem :: MetadataList -> MetadataList -> Path -> (MetadataList,MetadataList)
mvItem original new i = (removeItem original i,
                          new ++ [(i, fromJust $ getItem original i)])

getItem :: MetadataList -> Path -> Maybe MetadataItem
getItem ml i = lookup i ml

removeItem :: MetadataList -> Path -> MetadataList
removeItem ml i = filter (\(p,_) -> p /= i) ml

hasItem :: Path -> MetadataList -> Bool
hasItem i ml = isJust $ getItem ml i
