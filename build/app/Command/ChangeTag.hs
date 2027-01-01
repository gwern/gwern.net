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
module Command.ChangeTag (main) where

import Control.Monad (unless, when)
import qualified Data.Text as T (cons, drop, filter, isPrefixOf, pack, replace, splitOn, unpack, Text)
import System.Directory (doesDirectoryExist)

import Boundary (doesFileExistT, getArgsT)
import LinkMetadata (annotateLink, readLinkMetadata)
import Metadata.Format (preferredSource)
import Metadata.TagEdit (planTagEdits, resolveTagEdit, runTagEdits, tagName, Annotator)
import Path (toPath)
import Query (AnnotationLink(AnnotationLink))
import Tags (listTagsAll, validateTagSyntax)
import Utils (anyInfixT, errorT, sed)

import qualified Config.Misc as C (cd, root)
import qualified Config.Tags as CT (tagListBlacklist, tagsShort2Long)

main :: IO ()
main = do
          -- read the regular CLI arguments (which become `Text` here, once)
          args <- map normalizeArgument <$> getArgsT

          when (null args) $ error "Command.ChangeTag.main: 0 arguments (need ≥2)"
          when (length args == 1) $ error ("Command.ChangeTag.main: only 1 argument (need ≥2): " ++ show (head args))
          when ("gwt" `elem` args || "gwtag" `elem` args || "t" `elem` args) $ error "Command.ChangeTag.main: Invalid tag/URL 'gwt'/'gwtag'/'t' detected! Is this entire command malformed? Exiting immediately."

          let links = filter (\arg -> " " /= arg && "/" `T.isPrefixOf` arg || "http" `T.isPrefixOf` arg) args
              raw = filter (\t -> t `notElem` links && T.cons '-' t `notElem` links) args -- O(n) OK: a few CLI arguments
              clean = T.filter (/=',') -- stray commas from copy-pasting
          C.cd
          choices <- mapM (directTag . T.replace "=" "-" . clean . untagged) raw
          allTags <- maybe listTagsAll pure (sequence choices)
          tags <- either errorT pure $ traverse (resolveTagEdit allTags . clean) raw
          edits <- either errorT pure $ planTagEdits (map toPath links) tags
          mapM_ (\tag -> do filep <- doesDirectoryExist ("doc/" ++ T.unpack (tagName tag)) -- OK: a directory
                            unless filep $ errorT ("Command.ChangeTag.main: Specified tag not defined? '" <> tagName tag <> "'")) tags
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
normalizeArgument = docShorthand . sed "\\.md$" "" . T.replace (T.pack C.root) "/" . preferredSource -- OK: the wiki root is a `FilePath`
  where docShorthand a = let a' = if "//" `T.isPrefixOf` a then T.drop 1 a else a
                         in if "doc/" `T.isPrefixOf` a' then T.cons '/' a' else a'

-- A new link is annotated by the main annotation workflow (which reads the metadata, and appends to auto.gtx, itself).
annotate :: Annotator
annotate p = do md <- readLinkMetadata
                annotateLink md (AnnotationLink p "")
