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

import Control.Monad (unless, when)
import System.Directory (doesDirectoryExist)
import Text.Pandoc (Inline(Link), nullAttr)
import qualified Data.Text as T (cons, drop, filter, isPrefixOf, pack, replace, splitOn, uncons, unpack, Text)

import qualified Config.Misc as C (cd, root)
import qualified Config.Tags as CT (tagListBlacklist, tagsShort2Long)
import LinkMetadata (annotateLink, readLinkMetadata)
import Metadata.Format (linkCanonicalize)
import Metadata.TagEdit (Annotator, runTagEdits)
import Tags (guessTagFromShort, listTagsAll, validateTagSyntax)
import Utils (anyInfixT, errorT, printRed, sed)
import Boundary (doesFileExistT, getArgsT)

main :: IO ()
main = do
          -- read the regular CLI arguments (which become `Text` here, once)
          args <- map normalizeArgument <$> getArgsT

          when (null args) $ printRed "Error: 0 arguments (need 2)." >> error ""
          when (length args == 1) $ printRed "Error: only 1 argument (need ≥2): " >> error (show (head args))
          when ("gwt" `elem` args || "gwtag" `elem` args || "t" `elem` args) $ error "Invalid tag/URL 'gwt'/'gwtag'/'t' detected! Is this entire command malformed? Exiting immediately."

          let links = filter (\arg -> " " /= arg && "/" `T.isPrefixOf` arg || "http" `T.isPrefixOf` arg) args
              raw = filter (\t -> t `notElem` links && T.cons '-' t `notElem` links) args -- O(n) OK: a few CLI arguments
              clean = T.filter (/=',') -- stray commas from copy-pasting
          C.cd
          choices <- mapM (directTag . T.replace "=" "-" . clean . untagged) raw
          allTags <- maybe listTagsAll pure (sequence choices)
          let guess = guessTagFromShort [] allTags . clean
          let tags = map (\t -> case T.uncons t of
                                  Just ('-', t') -> T.cons '-' (guess t')
                                  Just _         -> guess t
                                  Nothing        -> error ("Error: empty argument? " ++ show args)) raw

          when (null tags) $ error ("Error: Forgot tags? " ++ show args)
          mapM_ (\tag -> do filep <- doesDirectoryExist ("doc/" ++ T.unpack (untagged tag)) -- OK: a directory
                            unless filep $ errorT ("Error: Specified tag not defined? '" <> tag <> "'")) tags
          edits <- if length tags == 2 && null links then
                     -- setting up a bidirectional tag, equivalent to: changeTag.hs /doc/$TAG1/index $TAG2 && changeTag.hs /doc/$TAG2/index $TAG1
                     return [("/doc/" <> head tags <> "/index", tags !! 1), ("/doc/" <> (tags !! 1) <> "/index", head tags)]
                    else do when (null links) $ error ("Error: Forgot links?" ++ show args)
                            return [ (link, tag) | link <- links, tag <- tags ]
          runTagEdits annotate edits
  where untagged tag = if "-" `T.isPrefixOf` tag then T.drop 1 tag else tag

-- Exact names precede explicit shortcuts in guessTagFromShort. A complete
-- set of direct hits needs no fuzzy search. Check every ancestor index as
-- listTagsAll does, and keep using the normal guesser (including its blacklist).
-- An unknown, chained or partial name falls back to the full tag list.
directTag :: T.Text -> IO (Maybe T.Text)
directTag t = do
    exact <- indexed t
    if exact then pure (Just t) else case lookup t CT.tagsShort2Long of
        Nothing -> pure Nothing
        Just target -> do
            exists <- indexed target
            pure (if exists then Just target else Nothing)
  where
    indexed tag
      | not (validateTagSyntax tag) || any (`elem` ["", ".", ".."]) parts ||
        anyInfixT ("doc/" <> tag) CT.tagListBlacklist = pure False
      | otherwise = and <$> mapM (doesFileExistT . (<> "/index.md")) dirs
      where parts = T.splitOn "/" tag
            dirs = drop 1 $ scanl (\path part -> path <> "/" <> part) "doc" parts

-- A link as typed: a URL, a site path, or a file in the wiki (absolute, or relative to it, with or without `.md`).
normalizeArgument :: T.Text -> T.Text
normalizeArgument = docShorthand . sed "\\.md$" "" . T.replace (T.pack C.root) "/" . linkCanonicalize -- OK: the wiki root is a `FilePath`
  where docShorthand a = let a' = if "//" `T.isPrefixOf` a then T.drop 1 a else a
                         in if "doc/" `T.isPrefixOf` a' then T.cons '/' a' else a'

-- A new link is annotated by the main annotation workflow (which reads the metadata, and appends to auto.gtx, itself).
annotate :: Annotator
annotate p = do md <- readLinkMetadata
                annotateLink md (Link nullAttr [] (p, ""))
