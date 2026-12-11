{-# LANGUAGE OverloadedStrings #-}

{- Metadata.Author.hs: module for managing 'author' metadata & hyperlinking author names in annotations
Author: Gwern Branwen
Date: 2024-04-14
When:  Time-stamp: "2026-05-18 18:03:48 gwern"
License: CC-0

Authors are useful to hyperlink in annotations, but pose some problems: author names are often ambiguous in both colliding and having many non-canonical versions, are sometimes extremely high frequency & infeasible to link one by one, and there can be a large number of authors (sometimes hundreds or even thousands in some scientific fields).
Inserting an author link in the annotation body is highly unsatisfactory, because it doesn't generalize & is clumsy & confusing (a reader naturally expects the regular author name to be a hyperlink, not an odd editorial insertion in the abstract or summary), so we want to hyperlink author names themselves.

This requires multiple logically-separate phases:

1. the annotation format GTX backend allow the 'author' field to contain HTML, as long as it is still comma-separated; this is permitted by the frontend, so we can hyperlink author names arbitrarily in the original annotation as the first level.

    As simple HTML, we can use `<span>`-level collapsing to tame long lists of authors for the reader. And as simple HTML links, they benefit from all existing HTML processing; for example, the author link's URL may be an annotated URL, thereby creating a popup of its own. And such a link is also a standard backlink.

    So we get 'author bibliographies' for free in the form of backlinks: if author X is defined as URL Y, then the backlinks for URL Y are now a list of every URL with author X in the author list.
2. author names are unambiguously comma-separated, so we can parse author fields into lists of authors, and automatically link each one individually by a string match (using a database of name → URL) & rewrite. The author name is truncated at the '#' character to allow disambiguation.
3. canonicalize author names when loading metadata, following alias chains to a fixed point; writing annotations also persists the canonical names in GTX
4. the canonicalization & link rewrite can be overridden by the original annotation, and can themselves include black/whitelists as necessary.

So let's take a case like "Eliezer Yudkowsky".
This is sometimes written as "E. Yudkowsky", "Eliezer S. Yudkowsky", "E. S. Yudkowsky", or "esyudkowsky" (Twitter username); the canonicalizer rewrites them all to "Eliezer Yudkowsky".
The canonical name "Eliezer Yudkowsky" gets an auto-link to "https://yudkowsky.net", his homepage.
However, for an annotation of a LessWrong blog post, eg. it might be manually written inline as `<a href=http://lesswrong.com/user/Eliezer_Yudkowsky/>Eliezer Yudkowsky</a>`, or if it is a tweet, to `<a href=https://x.com/esyudkowsky>` etc.
If this is common for an author, it would be possible to define 'disambiguated' author names, using the familiar HTML anchor syntax trick we already use for disambiguating multiple annotations of the same URL: the annotation specifies an author name like "Eliezer Yudkowsky#Twitter", and the author link database specifies `("Eliezer Yudkowsky#Twitter", "https://x.com/esyudkowsky")`.
This can also be applied to multiple people of the same name, giving them a mnemonic disambiguation: "John Smith#genetics" vs "John Smith#venture-capital" etc.

The first set of author links was created by pinging Wikipedia for whether a non-disambiguation article existed for the exact author name.
(This resulted in many false positives, but so it goes.)
Subsequent author links can be prioritized by the usual approach of setting up a blacklist of author names, and then regularly reviewing the 𝑛 top author names by site-wide frequency.
This could further come with some browser automation like searching Wikipedia + Google + Google Scholar profile.
-}

module Metadata.Author where

import Control.Concurrent (forkIO)
import Control.Monad (filterM, void, unless)
import Data.Char (isLetter, toUpper)
import Data.List (intersperse)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as M (lookup, map, fromList, toList, unionWithKey, Map)
import qualified Data.Text as T (find, head, init, intercalate, last, length, null, pack, singleton, splitAt, splitOn, takeWhile, words, Text, append, unpack)
import Data.Maybe (isJust, isNothing, fromMaybe)
import Text.Pandoc (Inline(Link, Span, Space, Str, RawInline), Format(..), Pandoc(Pandoc), Block(Para), nullMeta)
import Network.HTTP (urlEncode)

import Data.FileStore.Utils (runShellCommand)
import Interwiki (toWikipediaEnURLSearch, toWikipediaEnURL, isWPArticle)
import LinkMetadataTypes (Metadata)
import Utils (frequency, trimT, replaceManyT, sedManyT, printRed, printGreen, fixedPoint, viaText)
import qualified LinkBacklink as BL
import Query (extractURLs)
import Cycle (testInfixRewriteLoops)
import Metadata.Format (filterMeta)

import qualified Config.Metadata.Author as CA

-- Convenience function for defining author aliases to map various ways of spelling or abbreviating an author's name, as papers & databases can be very inconsistent about how they handle first names & middle names. This avoids the manual toil of trying to catch every variant by hand.
--
-- The input must be a full name with 2–3 components like "Foo Bar" or "Foo Baz Bar" or "Foo B. Bar", "Foo Baz Quux Bar", <30 characters (very long names suggest errors like swapped metadata fields).
--
-- > name2Abbreviations "Ken Ong"
-- → [("K. Ong","Ken Ong"),("K Ong","Ken Ong")]
-- > name2Abbreviations "Ken J. Ong"
-- → [("K J. Ong","Ken J. Ong"),("K J Ong","Ken J. Ong"),("K. J. Ong","Ken J. Ong"),("K. J Ong","Ken J. Ong"),("K. Ong","Ken J. Ong"),("Ken Ong","Ken J. Ong"),("Ken J Ong","Ken J. Ong")]
-- > name2Abbreviations "Ingrid Sigfrid Melle"
-- → [("I S Melle","Ingrid Sigfrid Melle"),("I Sigfrid Melle","Ingrid Sigfrid Melle"),("I. Melle","Ingrid Sigfrid Melle"),("I. S. Melle","Ingrid Sigfrid Melle"),("I. Sigfrid Melle","Ingrid Sigfrid Melle"),("I.S. Melle","Ingrid Sigfrid Melle"),("IS Melle","Ingrid Sigfrid Melle"),("Ingrid Melle","Ingrid Sigfrid Melle"),("Ingrid S Melle","Ingrid Sigfrid Melle"),("Ingrid S. Melle","Ingrid Sigfrid Melle")]
name2Abbreviations :: T.Text -> [(T.Text, T.Text)]
name2Abbreviations fullName
  | T.null fullName                              = error $ "Author.name2Abbreviations: Name cannot be empty; input was: '" ++ T.unpack fullName ++ "'"
  | length nameParts < 2 || length nameParts > 3 = error $ "Author.name2Abbreviations: Name must have 2 or 3 parts; input was: '" ++ T.unpack fullName ++ "'"
  | any T.null nameParts                         = error $ "Author.name2Abbreviations: Name parts cannot be empty; input was: '" ++ T.unpack fullName ++ "'"
  | (not . all (isLetter . T.head)) nameParts    = error $ "Author.name2Abbreviations: Each name part must start with a letter; input was: '" ++ T.unpack fullName ++ "'"
  | any ((> 50) . T.length) nameParts            = error $ "Author.name2Abbreviations: Each name part must be 50 characters or less; input was: '" ++ T.unpack fullName ++ "'"
  | otherwise = case nameParts of
      [first, lastName] ->
        let iFirst = i first
        in [ (iFirst <> ". " <> lastName, fullName)
           , (iFirst <> " " <> lastName, fullName)
           ]
      [first, middle, lastName] ->
        let iFirst = i first
            middleIsInitial = T.length middle == 2 && T.last middle == '.'
            iMiddle = if middleIsInitial then middle else i middle
            middleAbbreviations = if middleIsInitial
                                  then [middle, T.init middle]
                                  else [iMiddle <> ".", iMiddle, middle]
        in nubOrd $ -- remove potential duplicates due to abbreviation punctuation of either first or middle name
           [ (iFirst <> " " <> m <> " " <> lastName, fullName) | m <- middleAbbreviations ] ++
           [ (iFirst <> ". " <> m <> " " <> lastName, fullName) | m <- middleAbbreviations ] ++
           [ (iFirst <> "." <> iMiddle <> ". " <> lastName, fullName) | T.length middle > 2 ] ++
           [ (iFirst <> ". " <> lastName, fullName)
           , (first <> " " <> lastName, fullName)
           ] ++
           [ (first <> " " <> m <> " " <> lastName, fullName) | m <- middleAbbreviations, m /= middle ]
      _ -> error $ "Author.name2Abbreviations: Unexpected number of name parts; input was: '" ++ T.unpack fullName ++ "'" -- This should never be reached due to earlier checks
  where
    nameParts :: [T.Text]
    nameParts = T.words fullName
    i :: T.Text -> T.Text
    i = T.singleton . toUpper . T.head

-- handle initials consistently as period+space-separated; delete titles; delete the occasional final Oxford 'and' cluttering up author lists; does *not* run 'filterMeta', because many junk 'authors' are also valid annotation authors (eg. 'Microsoft')
cleanAuthors :: T.Text -> T.Text
cleanAuthors = trimT . replaceManyT CA.cleanAuthorsFixedRewrites . sedManyT CA.cleanAuthorsRegexps

cleanAuthorsTest :: [(T.Text,T.Text,T.Text)]
cleanAuthorsTest = testInfixRewriteLoops CA.cleanAuthorsFixedRewrites cleanAuthors

-- A Twitter username is a 1–15 character alphanumeric/underscore string:
-- must handle both "https://x.com/grantslatton/status/1703913578036904431" and "https://x.com/grantslatton":
-- Unit-tests in `Config.Metadata.Format.extractTwitterUsernameTestSuite`.
extractTwitterUsername :: T.Text -> T.Text
extractTwitterUsername url = (\u -> if T.length u > 15 then error ("Metadata.Format.extractTwitterUsername: extracted username >15 characters in length, which is illegal; extracted: " ++ T.unpack u ++ "; URL:" ++ T.unpack url) else u) $
   sedManyT [("^https:\\/\\/x\\.com\\/([a-zA-Z0-9_]+)(/.*)?(\\?lang=[a-z]+)?$", "\\1")] url

-- Compact lists of authors to abbreviate personal names, but preserve the full name in a span tooltip for on-hover like usual.
--
-- eg. > authorsInitialize "J. Smith, Foo Bar"
-- → [Str "J. Smith",Str ", ",Span ("",[],[("title","Foo Bar")]) [Str "F. Bar"]]
--
-- > authorsInitialize "John Jacob Jingleheimer Schmidt"
-- → [Str "John Jacob Jingleheimer Schmidt"]
-- vs:
-- > authorsInitialize "John Jacob Jingleheimer Schmidt, John Jacob Jingleheimer Schmidt, John Jacob Jingleheimer Schmidt"
-- → [Span ("",[],[("title","John Jacob Jingleheimer Schmidt")]) [Str "J. Schmidt"],Str ", ",
--    Span ("",[],[("title","John Jacob Jingleheimer Schmidt")]) [Str "J. Schmidt"],Str ", ",
--    Span ("",[],[("title","John Jacob Jingleheimer Schmidt")]) [Str "J. Schmidt"]]
--
-- BUG: does not initialize names with Unicode. This is because the regex library with search-and-replace does not support Unicode, and the regex libraries which support Unicode do not provide search-and-replace. Presumably I can hack up a search-and-replace on the latter.
-- Example: > authorsInitialize "Robert Geirhos, Jörn-Henrik Jacobsen, Claudio Michaelis, ..."
-- → [Span ("",[],[("title","Robert Geirhos")]) [Str "R. Geirhos"],Str ", ",Str "J\246rn-Henrik Jacobsen", ...]
authorsInitialize :: T.Text -> [Inline]
authorsInitialize aut = let authors = if T.null aut then [] else T.splitOn ", " aut in
                          if length authors == 1 then [Str aut]
                          else
                              intersperse (Str ", ") $
                              map (\a -> let short = initialize a in
                                           if a==short then Str a else Span ("", [], [("title", a)]) [Str short]) authors
  where initialize = sedManyT (reverse [
                                               -- three middle-names:
                                                 ("^([A-Z.-])[A-za-z.-]+ [A-za-z.-]+ [A-za-z.-]+ [A-za-z.-]+ (.*)", "\\1. \\2")
                                               -- two middle-names:
                                               , ("^([A-Z.-])[A-za-z.-]+ [A-za-z.-]+ [A-za-z.-]+ (.*)", "\\1. \\2")
                                               -- one middle-name:
                                               , ("^([A-Z.-])[A-za-z.-]+ [A-za-z.-]+ (.*)", "\\1. \\2")
                                               -- no middle-name:
                                               , ("^([A-Z.-])[A-za-z.-]+ (.*)", "\\1. \\2")])

-- For link bibliographies / tag pages, better truncate author lists at a reasonable length.
--
-- (We can make it relatively short because the full author list will be preserved as part of it.)
-- This is a simple string-based author-list truncation, with no attempt to do inline-collapse:
-- take the first 100 characters + whatever is necessary to finish the next author
-- (as defined by the space-comma separation).
authorsTruncateString :: T.Text -> T.Text
authorsTruncateString a = let (before,after) = T.splitAt 100 a in before <> (if T.null after then "" else head $ T.splitOn ", " after)

authorCollapseTest :: [(T.Text, [Inline], [Inline])]
authorCollapseTest =
  [ (i, expected, actual)
  | (i, expected) <- CA.authorCollapseTestCases
  , let actual = authorCollapse i
  , actual /= expected
  ]

-- NOTE: we deliberately keep the displayed authors outside the span collapse abstract to avoid triggering the ordinal size indicator; this is because, unlike 'normal' span collapses, the length of an author list has little to do with the 'quality' or 'interest' of the author list and so it is not useful to know what percentage of the author list has been collapsed. (In fact, the longer the author list, the less interesting any name in it is, and the less you want to look at it. In a physics or GWAS paper with 1,000+ authors, any name but the first few, possibly is near-meaningless for anyone except a tenure committee.) All the reader needs to know is that the rest of the author list exists, and where to find it in the rare event they need it, but not its size.
authorCollapse :: T.Text -> [Inline]
authorCollapse aut
  | aut `elem` ["", "N/A", "N/\8203A"] = []
  | otherwise =
  let authors = intersperse (Str ", ") $ map linkify $ -- removes '#' disambiguation as well
                                               T.splitOn ", " aut

      authorSpan | length authors <= 2 = Span ("", ["author", "cite-author"], []) authors
                 | length authors < 8 =
                                                      Span ("", ["author"], []) authors
        -- at >4, we give up trying to display them all & show just the first 3 by default
        -- (so we 'snap back' to default 3 authors max, after allowing a bit of elasticity
        -- of up to 4, to avoid the situation where we have an inline-collapse with
        -- just 1 author tucked away in it—which is annoying because
        -- it means cognitive / visual overhead & effort, who is then disappointed to see
        -- just 1 author hidden—make it worth the reader's while to bother to uncollapse it!)
                                           | otherwise = let authorsInitial = take 5 authors
                                                             authorsRest = drop 5 authors
                                                         in Span ("", ["author"], [])
                                                            (authorsInitial ++
                                                            -- ellipsis to indicate the hidden authors will be handled by the span collapse JS code:
                                                             [Span ("",["collapse"],[]) authorsRest])
  in [Space, authorSpan]

authorsCanonicalize :: T.Text -> T.Text
authorsCanonicalize = T.intercalate ", " . map authorCanonicalize . T.splitOn ", "

authorCanonicalize :: T.Text -> T.Text
-- Alias targets may themselves be aliases; fixedPoint also detects cycles.
authorCanonicalize = fixedPoint $ \a -> fromMaybe a $ M.lookup a authorDB

isAuthor :: T.Text -> Bool
isAuthor "" = False
isAuthor a = let a' = cleanAuthors a in
               not (T.null a') &&
                 case M.lookup a' authorDB of
                 Nothing -> isJust $ M.lookup a' CA.authorLinkDB
                 Just _ -> True

-- convenience function for working with metadata to quickly see which authors are currently unknown; some of the authors might obviously have a Wikipedia or other easy URL to define.
authorsUnknown :: [T.Text] -> [T.Text]
authorsUnknown [] = error "Author.authorsUnknown: called with an empty list, but this should only ever be called on some specific author or authors, and so that should be impossible!"
authorsUnknown [""] = []
authorsUnknown auts = map trimT $ filter (\a -> not (isAuthor a || filterMeta (cleanAuthors a) == "")) auts

authorsUnknownPrint :: T.Text -> IO ()
authorsUnknownPrint "" = return ()
authorsUnknownPrint auts = do let missing = authorsUnknown $ T.splitOn ", " auts
                              missingInWikipedia <- filterM (isWPArticle True . toWikipediaEnURL) missing
                              unless (null missing) $ do printRed (if length missing == 1 then "Author unknown: " else "Authors unknown: ")
                                                         printGreen (T.unpack (T.intercalate ", " missing))
                              unless (null missingInWikipedia) $ do printGreen "Unknown authors possibly in Wikipedia:"
                                                                    let urls = map (T.unpack . toWikipediaEnURL) missingInWikipedia
                                                                    mapM_ putStrLn urls

                 -- and open in web browser, using forkIO to ensure we don't block the main Hakyll process:
                                                                    mapM_ (\aut -> forkIO $ void $ runShellCommand "./" Nothing "chromium" [aut]) urls

-- final database of alias→author rewrites: combine the handwritten with the generated.
-- WARNING: the two databases are required to be unique and non-overlapping; we could override generated with manual, but that kind of conflict indicates a semantic issue and must be dealt with by the user.
authorDB :: M.Map T.Text T.Text
authorDB = M.unionWithKey e
             (M.fromList CA.canonicals)
            (M.fromList (concatMap name2Abbreviations CA.canonicalsWithInitials))
  where e zero one _ = error $ "Author.authorDB: there were two overlapping canonicalized results (both '" ++ T.unpack one ++ "') for the input author name '" ++ T.unpack zero ++ "'"

-- we allow empty strings for convenience in processing annotations
authorsLinkify :: T.Text -> [Inline]
authorsLinkify "" = []
authorsLinkify a = intersperse (Str ", ") $ map linkify $ T.splitOn ", " a

-- process an author text field and just extract the generated URLs:
authorsLinkifyAndExtractURLs :: T.Text -> [T.Text]
authorsLinkifyAndExtractURLs "" = []
authorsLinkifyAndExtractURLs aut =  extractURLs $ Pandoc nullMeta [Para $ authorsLinkify aut]

linkify :: T.Text -> Inline
linkify ""  = Space
linkify " " = Space
linkify aut -- skip anything which might be HTML:
  | isJust (T.find (== '<') aut) || isJust (T.find (== '>') aut) = RawInline (Format "html") aut' -- TODO: my installation of text-1.2.4.1 doesn't provide `T.elem`, so we use a more convoluted `T.find` call until an upgrade
  | otherwise = case M.lookup aut CA.authorLinkDB of
                  Nothing -> Str aut'
                  Just u ->  Link ("",["id-not"],[]) [Str aut'] (u, "") -- TODO: authorsInitialize -- must be done inside the link-ification step, so skip for now; do we really want to initialize authors at all?
  where aut' :: T.Text
        aut' = T.takeWhile (/= '#') aut -- author disambiguation is done by appending an anchor-style disambig like '#foo'; once we have done the lookup, we no longer need it and delete it for display

authorPrioritize :: [T.Text] -> [(Int,T.Text)]
authorPrioritize auts = reverse $ frequency $ map fst $
  filter (\(_,b) -> isNothing b) $ map (\a -> (a, M.lookup a CA.authorLinkDB)) $
  filter (`notElem` CA.authorLinkBlacklist) auts

-- Compile a list of all authors, and calculate a weighted frequency list for them.
-- We weight authors by: # of annotations × # of backlinks (of each annotation).
-- This avoids the problem where some industrious geneticist or physicist winds up
-- in dozens of papers which have 100+ authors and gets prioritized at the top,
-- while some highly-influential author writes 2 URLs I link everywhere but
-- would languish forever at the bottom (despite a bio being highly useful
-- so it exposes the full set of backlinks).
-- Then open a set of search queries in a web browser to help define
-- the bio link of the ones without bio links.
authorBrowseTopN :: Metadata -> Int -> IO ()
authorBrowseTopN md n = do let mdl = M.toList md
                           bldb <- BL.readBacklinksDB
                           let bldbN = M.map (length . concatMap snd) bldb
                           let urlAuthorList = concatMap (\(u,(_,aut,_,_,_,_,_)) -> zip (repeat u) (if null aut then [] else T.splitOn ", " (T.pack aut))) mdl
                           let weightedList = map (\(u,a) -> (u, a, 1 + fromMaybe 0 (M.lookup (T.pack u) bldbN))) urlAuthorList
                           let unweightedList = concatMap (\(_,a,n') -> replicate n' a) weightedList
                           let authorsTop = take n $ map snd $ authorPrioritize unweightedList
                           authorBrowseSearchEngines authorsTop

-- search for an author in various search engines to conveniently define a URL for an author:
-- generally, we want the WP article first, then a GS profile is often second-best, and if we can't find anything there, something in the wild west of the general Internet may be the only option.
authorBrowseSearchEngines :: [T.Text] -> IO ()
authorBrowseSearchEngines []   = error "Metadata.Author.authorBrowseSearchEngines: passed an empty list; this should never happen!"
authorBrowseSearchEngines [""] = error "Metadata.Author.authorBrowseSearchEngines: passed an empty string; this should never happen!"
authorBrowseSearchEngines authors =
  let urls = concatMap authorURLs authors in
    void $ forkIO $ void $ runShellCommand "./" (Just [("DISPLAY", ":0")]) "chromium" (map T.unpack urls)
 where authorURLs :: T.Text -> [T.Text]
       authorURLs "" = error "Metadata.Author.authorURLs: passed an empty string for an author; this should never happen!"
       authorURLs author = let escapedAuthor = T.pack $ urlEncode $ T.unpack author
                               wpSearchURL = toWikipediaEnURLSearch author
                               gsURL = "https://scholar.google.com/scholar?q=" `T.append` escapedAuthor
                               gURL  = "https://www.google.com/search?q="      `T.append` escapedAuthor
                            in [wpSearchURL, gsURL, gURL]

-- TEMPORARY (#24): `String` versions (suffix `S`) of the above, for the callers which have not yet been converted to `Text`
-- (chiefly whatever handles the still-`String` metadata tuple). Delete each once it has no users.
cleanAuthorsS, authorsCanonicalizeS, authorsTruncateStringS, extractTwitterUsernameS :: String -> String
cleanAuthorsS           = viaText cleanAuthors
authorsCanonicalizeS    = viaText authorsCanonicalize
authorsTruncateStringS  = viaText authorsTruncateString
extractTwitterUsernameS = viaText extractTwitterUsername
isAuthorS :: String -> Bool
isAuthorS = isAuthor . T.pack
authorCollapseS :: String -> [Inline]
authorCollapseS = authorCollapse . T.pack
authorsUnknownPrintS :: String -> IO ()
authorsUnknownPrintS = authorsUnknownPrint . T.pack
