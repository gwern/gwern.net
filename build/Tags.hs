{-# LANGUAGE OverloadedStrings #-}
module Tags (abbreviateTag, guessTagFromShort, listTagDirectories, listTagDirectoriesAll, listTagsAll, pages2Tags, resolvedTag, resolveTag, tag2Default,
             tag2TagsWithDefault, tagsToLinksDiv, tagsToLinksSpan, testTags, uniqTags, validateTagsSyntax, validateTagSyntax) where

import Control.Monad (filterM, unless)
import Data.Char (isAlpha, isAlphaNum, isLower, toLower)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (fold)
import Data.List (intersperse, sort, tails)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Maybe (fromMaybe)
import qualified Data.Text as T (all, append, intercalate, isInfixOf, isPrefixOf, isSuffixOf, length, map, null, pack, replace, splitOn, unpack, Text)
import Numeric.Natural (Natural)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))

import Text.EditDistance (defaultEditCosts, restrictedDamerauLevenshteinDistance)

import Text.Pandoc (nullAttr, Block(Div, Para), Format(Format), Inline(Link, RawInline, Span, Str))

import Boundary (doesFileExistT)
import Count (naturalLimit)
import Cycle (assertCycleLess)
import Utils (anyInfixT, delete, errorT, pathDirectory, replaceCheckedT, replaceMany, rewriteOrderDependence, sed, sedMany, trim, tshow)

import qualified Config.Misc (cd)
import qualified Config.Tags as C (abbreviateTagTestCases, shortTagBlacklist, shortTagTestSuite, tagGuessBlacklist, tagListBlacklist, tagsLong2Short,
                                   tagsShort2Long, tagsShort2LongRewrites, tagTypoMaxDistance, urlTagDB, wholeTagRewritesRegexes)

-- inline `dir-traverse` package to remove dependency since it's so small, & hasn't changed since release:
-- original code: `import System.Directory.Recursive (getDirFiltered, getSubdirsRecursive) -- dir-traverse`
-- NOTE: removed `unsafeInterleaveIO` <https://hackage.haskell.org/package/base-4.19.1.0/docs/src/GHC.IO.Unsafe.html#unsafeInterleaveIO> because we read tags strictly, for immediate use, and there's no benefit to deferring it.

-- | Recursively get all subdirectories in the given directory.
getSubdirsRecursive :: FilePath -> IO [FilePath]
getSubdirsRecursive = getDirFiltered doesDirectoryExist

-- | Recursively get all files and subdirectories in the given directory that
-- satisfy the given predicate. Note that the content of subdirectories not
-- matching the filter is ignored. In particular, that means something like
-- @getDirFiltered doesFileExist@ will /not/ recursively return all files.
getDirFiltered :: (FilePath -> IO Bool) -- ^ Filepath filter
               -> FilePath
               -> IO [FilePath]
getDirFiltered p fp = do
    all' <- listDirectory fp
    all'' <- filterM p (mkRel <$> all')
    dirs <- filterM doesDirectoryExist all''
    case dirs of
        [] -> pure all''
        ds -> do
            next <- foldMapA (getDirFiltered p) ds
            pure $ all'' ++ next
    where mkRel = (fp </>)
          foldMapA = (fmap fold .) . traverse

-- Compile tags down into a Span containing a list of links to the respective /doc/ directory indexes which will contain a copy of all annotations corresponding to that tag/directory.
--
-- Simple version:
-- > tagsToLinksSpan "economics genetics/heritable psychology/writing"
-- →
-- Span ("",["link-tags"],[])
--   [Link ("",["link-tag"],[]) [Str "economics"] ("/doc/economics/index",""),Str ", ",
--     Link ("",["link-tag"],[]) [Str "genetics/heritable"] ("/doc/genetics/heritable/index",""),Str ", ",
--     Link ("",["link-tag"],[]) [Str "psychology/writing"] ("/doc/psychology/writing/index","")
--   ]
-- Markdown:
-- →
-- [[economics](/doc/economics/index){.link-tag}, [genetics/heritable](/doc/genetics/heritable/index){.link-tag}, [psychology/writing](/doc/psychology/writing/index){.link-tag}]{.link-tags}
-- HTML:
-- →
-- <span class="link-tags">
--   <a href="/doc/economics/index" class="link-tag">economics</a>,
--   <a href="/doc/genetics/heritable/index" class="link-tag">genetics/heritable</a>,
--   <a href="/doc/psychology/writing/index" class="link-tag">psychology/writing</a>
-- </span>
tagsToLinksSpan :: [T.Text] -> Inline
tagsToLinksSpan [] = Span nullAttr []
tagsToLinksSpan [""] = Span nullAttr []
tagsToLinksSpan ts =
                       Span ("", ["link-tags"], []) (tagsToLinks ts)
-- Ditto; but since a Div is a Block element, we copy-paste a separate function:
tagsToLinksDiv :: [T.Text] -> Block
tagsToLinksDiv [] = Div nullAttr []
tagsToLinksDiv [""] = Div nullAttr []
tagsToLinksDiv ts = Div ("", ["link-tags"], []) [Para $ tagsToLinks ts]
tagsToLinks :: [T.Text] -> [Inline]
tagsToLinks [] = []
tagsToLinks ts = let tags = sort ts in
                   intersperse (Str ", ") $
                   map (\tag ->
                          Link ("", ["link-tag", "link-page", "link-annotated", "icon-not"], [("rel","tag")]) [RawInline (Format "html") $ abbreviateTag tag] ("/doc/"`T.append`tag`T.append`"/index", "Link to "`T.append`tag`T.append`" tag index")
                       ) tags

-- if a local '/doc/*' file and no tags available, try extracting a tag from the path; eg. '/doc/ai/2021-santospata.pdf' → 'ai', '/doc/ai/anime/2021-golyadkin.pdf' → 'ai/anime' etc.; tags must be lowercase to map onto directory paths, but we accept uppercase variants (it's nicer to write 'economics sociology Japanese' than 'economics sociology japanese')
tag2TagsWithDefault :: T.Text -> T.Text -> [T.Text]
tag2TagsWithDefault path tags = let tags' = (\ts -> if T.null ts then [] else map (trim . T.map toLower) (T.splitOn " " ts)) $ delete "," tags -- NOTE: `T.splitOn` of an empty string is 1 empty field, not 0
                                    defTag = if ("/doc/" `T.isPrefixOf` path) && not (C.tagGuessBlacklist path) then tag2Default path else ""
                                in
                                  if defTag `elem` tags' || defTag == "" || defTag == "/doc" then tags' else defTag:tags'

tag2Default :: T.Text -> T.Text
tag2Default path = if "/doc/" `T.isPrefixOf` path && not ("/doc/" `T.isPrefixOf` path && ("/index" `T.isSuffixOf` path || "/index#" `T.isInfixOf` path)) then delete "/doc/" $ pathDirectory path else ""

-- de-duplicate tags: uniquefy, and remove the more general tags in favor of nested (more specific) tags. eg. ["ai", "ai/nn/transformer/gpt", "reinforcement-learning"] → ["ai/nn/transformer/gpt", "reinforcement-learning"]
uniqTags :: [T.Text] -> [T.Text]
uniqTags tags = nubOrd $ sort $ filter(\t -> not (any ((t<>"/") `T.isPrefixOf`) tags)) tags

-- guess tag based on URL
pages2Tags :: T.Text -> [T.Text] -> [T.Text]
pages2Tags path oldTags = url2Tags path ++ oldTags

-- We also do general-purpose heuristics on the path/URL: any page in a domain might be given a specific tag, or perhaps any URL with the string "deepmind" might be given a 'reinforcement-learning/deepmind' tag—that sort of thing.
url2Tags :: T.Text -> [T.Text]
url2Tags p = concatMap (\(match,tag) -> [tag | match p]) C.urlTagDB

-- Abbreviate displayed tag names to make tag lists more readable.
-- For some tags, like 'reinforcement-learning/*' or 'genetics/*', they might be used very heavily and densely, leading to cluttered unreadable tag lists, and discouraging use of meaningful directory names: 'reinforcement-learning/exploration, reinforcement-learning/alphago, reinforcement-learning/meta-learning, reinforcement-learning/...' would be quite difficult to read. But we also would rather not abbreviate the tag itself down to just 'rl/', as that is not machine-readable or explicit.
-- But every problem in CS can be solved by another layer of indirection, so we can abbreviate them just for 'display', while rendering the tags to Inline elements.
abbreviateTag :: T.Text -> T.Text
abbreviateTag = sedMany C.wholeTagRewritesRegexes . replaceMany C.tagsLong2Short . delete "/doc/"

-- Syntactically, a 'tag' is a lowercase alnum string with hyphens & forward-slashes (with dots grudgingly permitted for easier domain-mirroring), which semantically also exists as a valid tag-directory in the /doc/ hierarchy on disk.
-- Here we just cheaply check the former property (which is good for quickly verifying that the tag field didn't collide with the DOI or the abstract):
validateTagSyntax :: T.Text -> Bool
validateTagSyntax = T.all (\c -> if isAlpha c then isLower c else isAlphaNum c || c == '/' || c == '-' || c == '.')
validateTagsSyntax :: [T.Text] -> Bool
validateTagsSyntax = all validateTagSyntax

listTagsAll :: IO [T.Text]
listTagsAll = do Config.Misc.cd
                 tags <- fmap (map (delete "doc/") . sort . filter (\f' -> not $ anyInfixT f' C.tagListBlacklist) . map T.pack) $ getDirFiltered (\f -> doesFileExist (f++"/index.md")) "doc/" -- OK: directory names
                 let tagsBad = filter (not . validateTagSyntax) tags
                 if null tagsBad then return tags else error $ "Tags.listTagsAll: invalid tags found on-disk somehow? Bad tags were: " ++ show tagsBad ++ "; all tags were: " ++ show tags

-- given a list of ["doc/foo/index.md"] directories, convert them to what will be the final absolute path ("/doc/foo/index"), while checking they exist (typos are easy, eg. dropping 'doc/' is common).
-- Bool argument = whether to include all sub-directories recursively.
listTagDirectories :: Bool -> [T.Text] -> IO [T.Text]
listTagDirectories allp direntries' = do
                       directories <- if allp then mapM (fmap (map T.pack) . getSubdirsRecursive . T.unpack . tidy) direntries' -- OK: a directory & its sub-directories
                                      else return [map tidy direntries']
                       let directoriesMi = map (T.replace "//" "/" . (<>"/index")) (concat directories)
                       directoriesVerified <- filterM (\f -> doesFileExistT (f<>".md")) directoriesMi
                       return $ sort $ map ("/"<>) directoriesVerified
  where tidy :: T.Text -> T.Text
        tidy = sed "^/" "" . sed "/index$" "/" . replaceCheckedT "/index.md" "/"
-- a `listTagDirectories` which includes all sub-directory/children as well:
listTagDirectoriesAll :: [T.Text] -> IO [T.Text]
listTagDirectoriesAll = listTagDirectories True

-- Find the closest tag by edit distance (Damerau-Levenshtein: a transposition 'vidoe' → 'video' costs 1, not 2), if within
-- the max distance threshold. The threshold shrinks with the input's length (`typoMaxDistance`), since a no-guess is a
-- cheap error but a bad guess silently mistags.
-- If no whole tag is close enough, fall back to `closestSegmentTags`.
closestTags :: Natural -> [T.Text] -> T.Text -> [T.Text]
closestTags maxDist allTags s =
  let maxDist' = typoMaxDistance maxDist s
      distances = [(editDistance s tag, tag) | tag <- allTags]
  in case bestTags (filter (\(d, _) -> d > 0 && d <= maxDist') distances) of
       [] -> closestSegmentTags maxDist allTags s
       xs -> xs

editDistance :: T.Text -> T.Text -> Int
editDistance a b = restrictedDamerauLevenshteinDistance defaultEditCosts (T.unpack a) (T.unpack b) -- OK: a `String` library function

bestTags :: [(Int,T.Text)] -> [T.Text]
bestTags [] = []
bestTags xs = let best = minimum (map fst xs) in [tag | (d,tag) <- xs, d == best]

-- A typo is ~1 edit per few characters: any 5-letter string is within 4 edits of some 2-letter tag (eg. 'vidoe' → 'cs').
-- Deliberate abbreviations or misremembered names are not typos, & belong in `Config.Tags.tagsShort2Long` instead.
typoMaxDistance :: Natural -> T.Text -> Int
typoMaxDistance maxDist s = min (naturalLimit maxDist) (max 1 (T.length s `div` 3))

-- Typos are usually made in a shortened tag, and so are far from every whole tag: 'vidoe/generation' is 5 edits from
-- 'ai/video/generation', but only 1 (a transposition, under Damerau-Levenshtein) from its trailing path segments
-- 'video/generation'. So compare against every trailing segment-suffix of every tag ('a/b/c' → 'a/b/c', 'b/c', 'c').
-- Short/petname candidates are resolved to their long tag; if different long tags tie for the closest, it is ambiguous,
-- so retain all the best candidates until resolution.
closestSegmentTags :: Natural -> [T.Text] -> T.Text -> [T.Text]
closestSegmentTags maxDist allTags s =
  let segmentSuffixes tag = map (T.intercalate "/") $ init $ tails $ T.splitOn "/" tag
      canonical tag = fromMaybe tag (lookup tag C.tagsShort2Long)
      withinThreshold = [ (d, canonical tag) | tag <- nubOrd allTags, suffix <- segmentSuffixes tag
                                             , let d = editDistance s suffix
                                             , d <= typoMaxDistance maxDist s ]
  in bestTags withinThreshold

data Resolution = Exact T.Text | Alias T.Text | Suggested T.Text
                | Ambiguous (NonEmpty T.Text) | Unknown deriving (Eq, Show)

-- Resolve the first nonempty tier as a set. Several spellings may converge
-- on one real tag. A cycle or a dangling alias cannot count as a directory.
resolveTag :: [T.Text] -> T.Text -> Resolution
resolveTag input name
  | T.null normalized = Unknown
  | normalized `elem` tags = Exact normalized
  | normalized `elem` C.shortTagBlacklist = Unknown
  | otherwise = case nubOrd (sort (resolve [] normalized)) of
      [] -> Unknown
      [u] | Just _ <- lookup normalized aliases -> Alias u
          | otherwise -> Suggested u
      u:us -> Ambiguous (u :| us)
  where
    normalized = T.replace "=" "-" name
    tags = nubOrd (sort input)
    aliases = C.tagsShort2Long
    shorts = map fst aliases
    resolve seen t
      | t `elem` tags = [t]
      | t `elem` seen = []
      | Just target <- lookup t aliases = again target
      | otherwise = first
          [ filter (T.isSuffixOf ("/" <> t)) tags
          , filter (T.isInfixOf ("/" <> t <> "/")) tags
          , filter (T.isInfixOf (t <> "/")) tags
          , via (T.isSuffixOf t), via (T.isPrefixOf t), via (T.isInfixOf t)
          , filter (T.isSuffixOf t) tags, filter (T.isPrefixOf t) tags, filter (T.isInfixOf t) tags
          , [u | "." `T.isInfixOf` t, u <- again (T.replace "." "/" t)]
          , [u | "-" `T.isInfixOf` t, u <- again (T.replace "-" "/" t)]
          , concatMap again (closestTags C.tagTypoMaxDistance (tags ++ shorts) t)
          ]
      where
        again = resolve (t:seen)
        via matches = concatMap again (filter matches shorts)
    first [] = []
    first ([]:rest) = first rest
    first (xs:_) = xs

resolvedTag :: T.Text -> Resolution -> Either T.Text T.Text
resolvedTag _ (Exact u) = Right u
resolvedTag _ (Alias u) = Right u
resolvedTag _ (Suggested u) = Right u
resolvedTag name (Ambiguous (u :| us)) = Left ("Ambiguous tag " <> name <> ". Choose one of " <> T.intercalate ", " (u:us))
resolvedTag name Unknown = Left ("Unknown or blacklisted tag " <> name)

-- The GTX reader must retain unknown legacy tags for diagnosis.
guessTagFromShort :: [T.Text] -> [T.Text] -> T.Text -> T.Text
guessTagFromShort raw tags name = case resolveTag tags name of
  Unknown | name `notElem` C.shortTagBlacklist -> name
  result -> either (\msg -> errorT (msg <> " in " <> tshow raw)) id (resolvedTag name result)

shortTagTest ::[T.Text] -> [(T.Text, T.Text, T.Text)]
shortTagTest alltags = filter (\(_, realOutput, shouldbeOutput) -> realOutput /= shouldbeOutput) $
  map (\(input,output) -> (input, guessTagFromShort [] alltags input, output)) (C.shortTagTestSuite ++ selfTagTestSuite)
  where selfTagTestSuite :: [(T.Text,T.Text)] -- every long tag should rewrite to itself, of course
        selfTagTestSuite = zip alltags alltags

-- Explicit human-maintained aliases must not cycle.
-- Display-derived reverse aliases may contain harmless identity edges.
-- Resolution must terminate under guessTagFromShort.
testTags :: IO ()
testTags = do
  tags <- listTagsAll

  let results = shortTagTest tags
  unless (null results) $
    error ("Tags.testTags: shortTagTest test suite errored out with some rewrites going awry; results `[(input, current output, intended output)]`: " ++ show results)

  -- Automatic tags bypass the checks of tags entered by hand, so a renamed tag would go unnoticed here (as `humor/comics` did until 2027-01-01):
  let urlTagsMissing = filter (`notElem` tags) $ map snd C.urlTagDB
  unless (null urlTagsMissing) $
    error ("Tags.testTags: `Config.Tags.urlTagDB` assigns tags which do not exist: " ++ show urlTagsMissing)

  -- Should be genuinely acyclic.
  assertCycleLess "explicit tag aliases" C.tagsShort2LongRewrites

  -- `abbreviateTag`: fixed test-cases, and the regex rules (a `setLike`, so applied in a random order) must commute on every real tag,
  -- both raw & as they reach the regexes (ie. after the fixed `tagsLong2Short` rewrites):
  let abbreviations = filter (\(_, realOutput, shouldbeOutput) -> realOutput /= shouldbeOutput) $
                        map (\(input,output) -> (input, abbreviateTag input, output)) C.abbreviateTagTestCases
  unless (null abbreviations) $
    error ("Tags.testTags: abbreviateTag test-cases failed; results `[(input, current output, intended output)]`: " ++ show abbreviations)
  let tagsShortened = map (replaceMany C.tagsLong2Short . delete "/doc/") tags
      orderDependent = rewriteOrderDependence (uncurry sed) C.wholeTagRewritesRegexes (nubOrd (tags ++ tagsShortened ++ map fst C.abbreviateTagTestCases))
  unless (null orderDependent) $
    error ("Tags.testTags: `Config.Tags.wholeTagRewritesRegexes` is applied in a random order, but these rules give different results depending on which goes first; results `[(input, rule A, rule B, A-then-B, B-then-A)]`: " ++ show (take 20 orderDependent))

  -- Display-derived aliases need weaker checks:
  -- no duplicate keys, no bad syntax, targets exist, but identity loops are allowed/ignored.
  let nonIdentity = filter (uncurry (/=)) C.tagsShort2Long
  assertCycleLess "all non-identity tag aliases" nonIdentity
