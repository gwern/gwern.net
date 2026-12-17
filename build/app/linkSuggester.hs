#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- dependencies: libghc-pandoc-dev, Unique, monad-parallel, Interwiki.hs

-- usage: 'find . -name "*.md" -or -name "*.html" | linkSuggester'; like 'linkExtractor.hs'
--
-- This extracts URLs from Markdown/HTML files, but with a focus on compiling `(anchor/target, URL)`
-- pairs to be used for semi-automated link rewrites in Emacs.
--
-- Operations: it runs nightly at 04:00 from the user crontab, in `~/wiki`, using the *installed* `~/.cabal/bin/linkSuggester`,
-- so a source fix does nothing until that binary is rebuilt & installed. It writes `metadata/linkSuggestions-deleted.hs`
-- relative to the current directory (& the `.el` to its argument), so a test run must `cd` into a scratch directory with its
-- own `metadata/`. The full input (~760 essays & ~60k annotation fragments) takes over an hour & a lot of RAM: test on a
-- `shuf -n` sample first, check that 'Parsed all files for links: N' is nonzero, & keep outputs out of `/tmp`.

module Main where

import Data.List (isSuffixOf, maximumBy, sortOn)
import Data.Ord (comparing, Down(..))
import qualified Data.Map.Strict as M (difference, differenceWith, elems, filter, filterWithKey, fromListWith, keys, lookup, mapMaybe, mapWithKey, toList, map, union, Map)
import qualified Data.Set as S (fromList, map, member, Set)
import qualified Data.Text as T (append, count, dropWhile, dropWhileEnd, filter, head, length, lines, intercalate, map, toLower, uncons, Text, replace)
import Data.Char (generalCategory, isSpace, isUpper, isPunctuation, GeneralCategory(Format))
import qualified Data.Text.IO as TIO (readFile)
import System.Environment (getArgs)


import Control.Monad.Parallel as Par (mapM) -- 'monad-parallel' package

import Text.Pandoc.Definition (Inline(Link))
import Text.Pandoc.Walk (walk)

import Query (extractURLsAndAnchorTooltips, parseMarkdownOrHTML)
import Utils (differenceOrd, isURIT, tshowPretty, tshow, writeUpdatedFile, printGreen, repeated)
import qualified Config.LinkSuggester as C (anchorDominanceMinimum, filterURLs, whiteListDB, hitsMinimum, filterAnchors)

-- | Map over the filenames
main :: IO ()
main = do
  (outputTarget:_) <- getArgs
  fs         <- fmap lines getContents
  printGreen $ "Parsing all files for links… File count: " <> tshow (length fs)
  pairs <- fmap concat $ Par.mapM parseURLs fs
  printGreen $ "Parsed all files for links: " <> tshow (length pairs)

  -- blacklist bad URLs, which don't count
  let db = M.filterWithKey (\k _ -> (k /= "") && (T.head k == '/' || isURIT k) && not (C.filterURLs k)) $ M.fromListWith (++) pairs :: M.Map T.Text [T.Text]

  -- we de-duplicate *after* checking for minimum. Particularly for citations, each use counts, but we don't need each instance of 'Foo et al 2021' in the DB (`/usr/share/dict/words`), so we unique the list of anchors
  -- (we keep how often each anchor was used for each URL, to settle ambiguous anchors below)
  let dbCounts = M.map (M.fromListWith (+) . map (\t -> (t, 1::Int)) . cleanAnchors) $ M.filter (\texts -> fromIntegral (length texts) >= C.hitsMinimum) db
  let dbMinimumLess = M.union C.whiteListDB $ M.map M.keys dbCounts
  let dbFailedMinimum = ("Did not pass hitsMinimum filter",
                         db `M.difference` dbMinimumLess) -- NOTE: difference is not symmetrical: "Return elements of the first map not existing in the second map." so need to do OLD `M.difference` NEW

  -- We want to filter out any anchor text which is associated with more than 1 URL (those are too ambiguous to be useful), any text which is in the system dictionary, and anything in the blacklist patterns or list.
  -- But where nearly all uses of an anchor go to one URL (eg. 666 of 668 'reinforcement learning' links go to Wikipedia, and 2 to the subreddit), it is not ambiguous in practice: keep it for that URL.
  let anchorTextsDupes = S.fromList $ Utils.repeated $ concat $ M.elems dbMinimumLess
  let whiteListAnchors = S.fromList $ concat $ M.elems C.whiteListDB -- a hand-written anchor must not gain a second URL
  let dominantURLs = M.mapMaybe dominantURL $ M.fromListWith (++) [ (t, [(u, n)]) | (u, ts) <- M.toList dbCounts, (t, n) <- M.toList ts, S.member t anchorTextsDupes ]
  let unambiguous u t = not (S.member t anchorTextsDupes) || (not (S.member t whiteListAnchors) && M.lookup t dominantURLs == Just u)
  let dbTextDupeLess = M.union C.whiteListDB $ M.mapWithKey (filter . unambiguous) dbMinimumLess
  let dbFailedDupe = ("Did not pass anchorTextDupes filter"::T.Text,
                      dbMinimumLess `rejectedAnchors` dbTextDupeLess)

  dict <- dictionarySystem
  let dictLowered = S.map T.toLower dict
  -- a capitalized anchor whose lowercase form is not a word is a proper noun or acronym, which make good links: 'Tokyo', 'Lucretius', 'GitHub', 'BERT' (but not 'Cat' or 'Variance')
  let properNoun t = maybe False (isUpper . fst) (T.uncons t) && not (S.member (T.toLower t) dict)
  let dbDictLess = M.union C.whiteListDB $ M.map (filter (\t -> not (S.member (T.toLower t) dictLowered) || properNoun t)) dbTextDupeLess
  let dbFailedDict = ("Did not pass system dictionary filter"::T.Text,
                      dbTextDupeLess `rejectedAnchors` dbDictLess)

  let dbAnchorLess = M.union C.whiteListDB $ M.map (filter (not . C.filterAnchors)) dbDictLess
  let dbFailedAnchor = ("Did not pass anchor filter"::T.Text,
                        dbDictLess `rejectedAnchors` dbAnchorLess)

  let dbClean = M.union C.whiteListDB $ M.filter (not . null) dbAnchorLess

  -- swap [(URL,[Anchor])] to [(Anchor,URL)] (which we need for doing 'search-replace before after'), by expanding/flattening the list:
  let reversedDB = concatMap (\(url,ts) -> zip ts (repeat url)) $ M.toList dbClean
  -- sort by length of anchor text in descending length: longer matches should come first, for greater specificity in doing rewrites.
  -- (ties in length are broken by the anchor text. This must come after the merge, which returns its results in alphabetical order.)
  let reversedDBSortedMerged = sortOn (\(t,_) -> (Down (T.length t), t)) $ mergeAssocList $ sortOn fst reversedDB -- eg. `[("Semaglutide", "https://en.wikipedia.org/wiki/Semaglutide"), ..., ("semaglutide" "https://en.wikipedia.org/wiki/Semaglutide")]`
  let elispDB = haskellListToElispList reversedDBSortedMerged

  writeUpdatedFile "linkSuggestions.el.tmp" outputTarget elispDB
  writeUpdatedFile "linkSuggestions-deleted.hs.tmp" "metadata/linkSuggestions-deleted.hs" $ tshowPretty [dbFailedAnchor, dbFailedDupe, dbFailedDict, dbFailedMinimum]
  printGreen "Wrote out link suggestion database."

-- | The URL which has the great majority of an anchor's uses (enough uses to pass `hitsMinimum` by itself), if any.
dominantURL :: [(T.Text, Int)] -> Maybe T.Text
dominantURL uses = let total = sum $ map snd uses
                       (u, n) = maximumBy (comparing snd) uses
                   in if fromIntegral n >= C.hitsMinimum && fromIntegral n >= C.anchorDominanceMinimum * fromIntegral total then Just u else Nothing

-- | What did a filtering stage drop? The stages remove anchors but keep every URL, so comparing just the URLs would always report nothing.
rejectedAnchors :: M.Map T.Text [T.Text] -> M.Map T.Text [T.Text] -> M.Map T.Text [T.Text]
rejectedAnchors before after = M.filter (not . null) $ M.differenceWith (\old new -> Just (old `differenceOrd` new)) before after

-- | Merge anchors differing only in case, preferring the capitalized version. NOTE: returns them in alphabetical order.
mergeAssocList :: [(T.Text, a)] -> [(T.Text, a)]
mergeAssocList xs = M.elems mergedMap
  where
    mergedMap = M.fromListWith choose
                [ (T.toLower k, (k, v)) | (k, v) <- xs ]
    choose p1@(k1, _) p2@(k2, _) =
      case (isAllLower k1, isAllLower k2) of
        (True, False)  -> p2
        (False, True)  -> p1
        _              -> p1
    -- Checks if the string is completely lower-case.
    isAllLower :: T.Text -> Bool
    isAllLower s = s == T.toLower s

-- format the pairs in Elisp `(setq rewrites '((foo bar)) )` style so it can be read in & executed directly by Emacs's `load-file`.
haskellListToElispList :: [(T.Text, T.Text)] -> T.Text
haskellListToElispList xs = "(setq markdown-rewrites '(\n                 "
                            `T.append`
                            T.intercalate "\n                 " (map (\(t,u) -> "(" <> tshow t <> " " <> tshow u <> ")") xs)
                            `T.append`
                            "\n                 )\n      )\n"

-- | Compiled HTML links to our local archive copy (`/doc/www/…`) where there is one: undo that, because suggestions must use the original URL.
restoreOriginalURL :: Inline -> Inline
restoreOriginalURL x@(Link attr@(_,_,kvs) anchor (_,tooltip)) = case lookup "url-original" kvs of -- (Pandoc's HTML reader drops the `data-` prefix)
                                                                  Just url | url /= "" -> Link attr anchor (url, tooltip)
                                                                  _                    -> x
restoreOriginalURL x = x

-- clean/rewrite anchors to deal with whitespace/punctuation in links, eg. "RahXephon:" or "theanine," or "Bitcoin ".
cleanAnchors :: [T.Text] -> [T.Text]
cleanAnchors = map cleanAnchor
   where cleanAnchor :: T.Text -> T.Text
         cleanAnchor = closeParenthesis . T.dropWhileEnd trimText . T.dropWhile trimText . T.map normalizeSpace . T.filter ((/= Format) . generalCategory)
         -- compiled HTML has non-breaking & zero-width characters which are not in the Markdown sources, and so would never match:
         normalizeSpace c = if isSpace c then ' ' else c
         -- trimming "Depression (mood)" to "Depression (mood" would yield a broken rewrite:
         closeParenthesis t = if T.count "(" t == T.count ")" t + 1 then t <> ")" else t
         trimText c = isSpace c || isPunctuation c || c == '=' || c == '+'

-- (Returns the words as written, so proper nouns can be told apart; compare `T.toLower`ed for the dictionary test.)
-- We do case-insensitive matching to pick up dictionary words at beginning of sentence. We only look up entire phrases; if we split into words by whitespace and look up each word, then even when all words are in the dictionary, too many reasonable anchor texts would be filtered out.
dictionarySystem :: IO (S.Set T.Text)
dictionarySystem = fmap (S.fromList . T.lines) $ TIO.readFile "/usr/share/dict/words"

-- | Read 1 file and return its URL-pairs. (The annotation snippets must be parsed as HTML: the Markdown parser treats `<a>` as raw HTML, and finds no links.)
parseURLs :: FilePath -> IO [(T.Text, [T.Text])]
parseURLs file = do
  input <- TIO.readFile file
  let converted = extractURLsAndAnchorTooltips $ walk restoreOriginalURL $ parseMarkdownOrHTML (not $ ".html" `isSuffixOf` file) input
  return $ map (\(url, text) -> (T.replace "https://gwern.net/" "/" url, text)) converted
