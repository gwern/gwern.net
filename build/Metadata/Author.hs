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

Author fields are cleaned on every read (`cleanAuthors`: "A.B. Smith" → "A. B. Smith", " & "/" and " → ", " etc.), which occasionally mangles a name which merely looks like one of those patterns, typically an organization: "U.S. Graphics Company" → "U. S. Graphics Company", "Revive & Restore" → "Revive, Restore" (2 'authors').
Such a name can be protected, without any parser exception, by breaking the match with a ZERO WIDTH SPACE (U+200B) in the metadata: "U.<ZWSP>S. Graphics Company", "Revive &<ZWSP> Restore".
(Any link-database key for that name must then include the ZWSP too.)

The first set of author links was created by pinging Wikipedia for whether a non-disambiguation article existed for the exact author name.
(This resulted in many false positives, but so it goes.)
Subsequent author links can be prioritized by the usual approach of setting up a blacklist of author names, and then regularly reviewing the 𝑛 top author names by site-wide frequency.
This could further come with some browser automation like searching Wikipedia + Google + Google Scholar profile.
-}

module Metadata.Author (abbreviationCandidates, authorAbbreviations, authorBrowseTopN, authorCanonicalize, authorCollapse, authorCollapseTest, authorDB,
                        authorNeedsLink, authorProfile, authorsCanonicalize, authorsLinkify, authorsLinkifyAndExtractURLs, authorsToBrowse,
                        authorsTruncateString, authorsUnknown, authorsUnknownPrint, cleanAuthors, cleanAuthorsTest, cleanAuthorsUnitTest,
                        cleanAuthorsWith, extractTwitterUsername, isAuthor, manualAuthorDB, needsBylines, uniqueAbbreviations, AuthorDB) where

import Control.Applicative ((<|>))
import Control.Concurrent (forkIO)
import Control.Monad (filterM, unless, void, when)
import Data.Char (isAlphaNum, isAscii, isLetter, toUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.List (intersperse, sort, sortOn)
import qualified Data.Map.Strict as M (fromList, fromListWith, keys, lookup, mapMaybe, member, notMember, toList, unionWith, unionWithKey, Map)
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Set as S (difference, fromList, member, singleton, toList, union, Set)
import qualified Data.Text as T (all, any, append, breakOnEnd, elem, filter, head, init, intercalate, isPrefixOf, isSuffixOf, last, length, null, replace,
                                 singleton, splitAt, splitOn, takeWhile, toLower, unlines, words, Text)
import Numeric.Natural (Natural)
import System.Exit (ExitCode(ExitFailure))

import Text.Pandoc (nullMeta, Block(Para), Format(Format), Inline(Link, RawInline, Space, Span, Str), Pandoc(Pandoc))

import Count (mkMachineCount, queryLimit, Count)
import Cycle (testInfixRewriteLoops)
import Interwiki (isWPArticle, toWikipediaEnURL, toWikipediaEnURLSearch)
import qualified LinkBacklink as BL (callersOf, readBacklinksDB, Backlinks)
import LinkMetadataTypes (metadataRows, Metadata)
import Metadata.Format (filterMeta)
import Metadata.LinkKey (toKey)
import Query (extractURLs)
import Utils (errorT, fixedPoint, host, logError, logInfo, logWarning, replaceMany, runShellEnv, sed, sedMany, showT, trim, urlEncodeT)

import qualified Config.Metadata.Author as CA (authorCollapseTestCases, authorLinkBlacklist, canonicals, canonicalsWithInitials, cleanAuthorsFixedRewrites,
                                               cleanAuthorsRegexps, cleanAuthorsTestCases)
import qualified Config.Metadata.AuthorLink as CL (authorLinkDB, authorWpMismatches, lessWrongSlugs)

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
  | T.null fullName                              = errorT $ "Metadata.Author.name2Abbreviations: Name cannot be empty; input was: '" <> fullName <> "'"
  | length nameParts < 2 || length nameParts > 3 = errorT $ "Metadata.Author.name2Abbreviations: Name must have 2 or 3 parts; input was: '" <> fullName <> "'"
  | any T.null nameParts                         = errorT $ "Metadata.Author.name2Abbreviations: Name parts cannot be empty; input was: '" <> fullName <> "'"
  | (not . all (isLetter . T.head)) nameParts    = errorT $ "Metadata.Author.name2Abbreviations: Each name part must start with a letter; input was: '" <> fullName <> "'"
  | any ((> 50) . T.length) nameParts            = errorT $ "Metadata.Author.name2Abbreviations: Each name part must be 50 characters or less; input was: '" <> fullName <> "'"
  | otherwise = abbreviationPairs False fullName
  where nameParts = T.words fullName

-- Also used on arbitrary author-link keys, which can be handles, organizations, etc.
-- T.words returns only nonempty parts. Only the opt-in list above requires strict validation.
abbreviationPairs :: Bool -> T.Text -> [(T.Text, T.Text)]
abbreviationPairs includeCompactInitials fullName = case T.words fullName of
      [first, lastName] ->
        let iFirst = i first
        in [ (iFirst <> ". " <> lastName, fullName)
           , (iFirst <> " " <> lastName, fullName)
           ]
      [first, middle, lastName] ->
        let iFirst = i first
            middleIsInitial = T.length middle == 2 && T.last middle == '.'
            iMiddle = i middle
            middleAbbreviations = if middleIsInitial
                                  then [middle, T.init middle]
                                  else [iMiddle <> ".", iMiddle, middle]
        in nubOrd $ -- remove potential duplicates due to abbreviation punctuation of either first or middle name
           [ (iFirst <> " " <> m <> " " <> lastName, fullName) | m <- middleAbbreviations ] ++
           [ (iFirst <> ". " <> m <> " " <> lastName, fullName) | m <- middleAbbreviations ] ++
           [ (iFirst <> "." <> iMiddle <> ". " <> lastName, fullName) | includeCompactInitials || T.length middle > 2 ] ++
           [ (iFirst <> ". " <> lastName, fullName)
           , (first <> " " <> lastName, fullName)
           ] ++
           [ (first <> " " <> m <> " " <> lastName, fullName) | m <- middleAbbreviations, m /= middle ]
      _ -> []
  where
    i :: T.Text -> T.Text
    i = T.singleton . toUpper . T.head

-- handle initials consistently as period+space-separated; delete titles; delete the occasional final Oxford 'and' cluttering up author lists; does *not* run 'filterMeta', because many junk 'authors' are also valid annotation authors (eg. 'Microsoft')
cleanAuthors :: T.Text -> T.Text
cleanAuthors = cleanAuthorsWith CA.cleanAuthorsRegexps CA.cleanAuthorsFixedRewrites

-- `cleanAuthors`, parameterized by its 2 rule lists (so that `Test.rewriteListsUnordered` can check that reordering them changes
-- nothing). The order of the rules in either list does not matter:
-- - the rules are applied repeatedly until nothing changes, so a rule whose input is produced by another rule gets it whichever
--   is listed first (a single pass gave "Joel Hawksley," for "Joel Hawksley MSc" in 1 order & "Joel Hawksley" in another);
-- - the fixed-string rules are applied longest-first, so " PhD,1" is tried before " PhD".
-- Likewise " and " is turned into ", " beforehand: the initials rules look at the following word, and would take the "and" of
-- "RAY LC and Jane Doe" for a surname ("RAY L. C., Jane Doe"). (The regexps must still run before the fixed strings in each
-- pass: the "Smith, J.; Doe, A." rules need the semicolons which the fixed strings then replace.)
-- A leading "By " is removed once, beforehand: it is not part of any name, and the initials rules (which need a preceding space)
-- must see the same text whether or not a byline had it.
cleanAuthorsWith :: [(T.Text,T.Text)] -> [(T.Text,T.Text)] -> T.Text -> T.Text
cleanAuthorsWith regexps fixed = fixedPoint (trim . replaceMany (sortOn (\(before, _) -> (T.length before, before)) fixed) . sedMany regexps) . T.replace " and " ", " . sed "^By " ""

cleanAuthorsTest :: [(T.Text,T.Text,T.Text)]
cleanAuthorsTest = testInfixRewriteLoops CA.cleanAuthorsFixedRewrites cleanAuthors

-- `(input, expected, actual)` for every `Config.Metadata.Author.cleanAuthorsTestCases` which fails; empty is a pass.
cleanAuthorsUnitTest :: [(T.Text,T.Text,T.Text)]
cleanAuthorsUnitTest = [ (i, o, r) | (i, o) <- CA.cleanAuthorsTestCases, let r = cleanAuthors i, r /= o ]

-- A Twitter username is a 1–15 character alphanumeric/underscore string:
-- must handle both "https://x.com/grantslatton/status/1703913578036904431" and "https://x.com/grantslatton":
-- Unit-tests in `Config.Metadata.Format.extractTwitterUsernameTestSuite`.
extractTwitterUsername :: T.Text -> T.Text
extractTwitterUsername url = (\u -> if T.length u > 15 then errorT ("Metadata.Author.extractTwitterUsername: extracted username >15 characters in length, which is illegal; extracted: " <> u <> "; URL:" <> url) else u) $
   sedMany [("^https:\\/\\/x\\.com\\/([a-zA-Z0-9_]+)(/.*)?(\\?lang=[a-z]+)?$", "\\1")] url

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
  , let actual = authorCollapse "" i
  , actual /= expected
  ]

-- NOTE: we deliberately keep the displayed authors outside the span collapse abstract to avoid triggering the ordinal size indicator; this is because, unlike 'normal' span collapses, the length of an author list has little to do with the 'quality' or 'interest' of the author list and so it is not useful to know what percentage of the author list has been collapsed. (In fact, the longer the author list, the less interesting any name in it is, and the less you want to look at it. In a physics or GWAS paper with 1,000+ authors, any name but the first few, possibly is near-meaningless for anyone except a tenure committee.) All the reader needs to know is that the rest of the author list exists, and where to find it in the rare event they need it, but not its size.
authorCollapse :: T.Text -> T.Text -> [Inline]
authorCollapse url aut
  | aut `elem` ["", "N/A", "N/\8203A"] = []
  | otherwise =
  let authors = authorsLinkify url aut -- removes '#' disambiguation as well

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

type AuthorDB = M.Map T.Text T.Text

authorsCanonicalize :: AuthorDB -> T.Text -> T.Text
authorsCanonicalize db = T.intercalate ", " . map (authorCanonicalize db) . T.splitOn ", "

-- Alias targets may themselves be aliases. fixedPoint also detects cycles.
authorCanonicalize :: AuthorDB -> T.Text -> T.Text
authorCanonicalize db = fixedPoint $ \a -> fromMaybe a $ M.lookup a db

isAuthor :: T.Text -> Bool
isAuthor "" = False
isAuthor a = let a' = cleanAuthors a in
               not (T.null a') &&
                 case M.lookup a' configuredAuthorDB of
                 Nothing -> isJust $ M.lookup a' CL.authorLinkDB
                 Just _ -> True

-- convenience function for working with metadata to quickly see which authors are currently unknown; some of the authors might obviously have a Wikipedia or other easy URL to define.
authorsUnknown :: T.Text -> [T.Text] -> [T.Text]
authorsUnknown _ [] = error "Metadata.Author.authorsUnknown: called with an empty list, but this should only ever be called on some specific author or authors, and so that should be impossible!"
authorsUnknown _ [""] = []
authorsUnknown url auts = [trim a | a <- auts, let name = cleanAuthors a,
                                not (isAuthor a || filterMeta name == "" || authorLinkExcluded name || isJust (authorProfile url (length auts == 1) name))]

authorsUnknownPrint :: T.Text -> T.Text -> IO ()
authorsUnknownPrint _ "" = return ()
authorsUnknownPrint url auts = do
                              let missing = authorsUnknown url $ T.splitOn ", " auts
                              -- skip single-word names: they are mostly bare surnames from citation tooltips ('Foo et al 2020' → "Foo") or Twitter handles, whose WP article is a disambiguation page or a namesake.
                              let candidates = [a | a <- missing, length (T.words a) > 1, a `notElem` CL.authorWpMismatches]
                              missingInWikipedia <- filterM (isWPArticle False . toWikipediaEnURL) candidates -- `False`: most authors have no article, so do not warn about each 404
                              unless (null missing) $ logWarning "authorsUnknownPrint" "authors unknown" [T.intercalate ", " (map showT missing)]
                              unless (null missingInWikipedia) $ do let urls = map toWikipediaEnURL missingInWikipedia
                                                                    logInfo "authorsUnknownPrint" "unknown authors possibly in Wikipedia" (map showT urls)

                 -- and open in web browser, using forkIO to ensure we don't block the main Hakyll process:
                                                                    void $ forkIO $ openInBrowser urls

-- | Open URLs as tabs of the running Chromium, in 1 launch: a launch per URL can start several browsers on 1 profile.
--
-- A launch finds the running browser by the profile's `SingletonLock` (a symlink to 'HOST-PID'). If that is missing or stale while a
-- browser runs, it would instead start a 2nd browser on the same profile, which can lose the tabs of the 1st; so then, skip it.
openInBrowser :: [T.Text] -> IO ()
openInBrowser urls = do
  (status, _, _) <- runShellEnv (Just [("DISPLAY", ":0")]) "bash" (["-c", script, "openInBrowser"] ++ urls)
  when (status == ExitFailure 75) $ logError "openInBrowser" "not opened: Chromium is running without its `SingletonLock`; quit every Chromium & start 1 to fix this" []
 where script = T.unlines
         [ "owner=$(readlink ~/snap/chromium/common/chromium/SingletonLock)"
         , "if ! kill -0 \"${owner##*-}\" 2>/dev/null &&"
         , "   pgrep -u \"$UID\" -af '^/snap/chromium/[^ ]*/chrome( |$)' | grep -qvE -e '--(type|user-data-dir)='; then exit 75; fi"
         , "exec chromium \"$@\"" ]

-- A name with a middle initial can block a compact spelling generated from
-- a full middle name (P. H. Lee#fiction vs Phil Hyoun Lee → P.H. Lee).
-- This only supplies competitors, so it never enables new expansions.
competingSpellings :: T.Text -> [T.Text]
competingSpellings name = name : map fst (abbreviationPairs True name)

-- Only opt-in names generate aliases. Other known names can veto a spelling, including
-- the visible part of a qualified name (eg. "Stephen Ross#psychiatry"). Keep all contenders
-- until after grouping: fromList would silently pick the last author in a shuffled list.
abbreviationCandidates :: [T.Text] -> [T.Text] -> M.Map T.Text (S.Set T.Text)
abbreviationCandidates enabled known = M.unionWith S.union generated competing
  where
    generated = M.fromListWith S.union [(alias, S.singleton name) | (alias, name) <- concatMap name2Abbreviations enabled]
    competing = M.fromListWith S.union
        [(alias, S.singleton key) | key <- enabled ++ known, let name = T.takeWhile (/= '#') key,
          alias <- competingSpellings name, M.member alias generated]

configuredAbbreviations :: M.Map T.Text (S.Set T.Text)
configuredAbbreviations = abbreviationCandidates CA.canonicalsWithInitials
    (M.keys CL.authorLinkDB ++ CA.authorLinkBlacklist ++ CL.authorWpMismatches)

-- Read the bylines before expanding any initials. A short form cannot veto its own
-- expansion, and a spelled-out middle name can itself abbreviate to the configured
-- name (Andrew David Grotzinger → Andrew D. Grotzinger). A # qualifier is always
-- separate evidence. Only build variants for surnames which can affect the map.
authorAbbreviations :: [T.Text] -> M.Map T.Text (S.Set T.Text)
authorAbbreviations bylines = M.unionWith combine configuredAbbreviations competing
  where
    surname = snd . T.breakOnEnd " "
    surnames = S.fromList (map surname CA.canonicalsWithInitials)
    competing = M.fromListWith S.union
        [(alias, S.singleton key)
        | byline <- bylines, raw <- T.splitOn ", " byline
        , let key = authorCanonicalize manualAuthorDB (trim raw)
        , let name = T.takeWhile (/= '#') key
        , S.member (surname name) surnames
        , M.notMember key configuredAbbreviations
        , alias <- competingSpellings name
        , M.member alias configuredAbbreviations]
    -- A single expansion of the same middle initial is compatible. Two different
    -- expansions (eg. Alice and Anne) are evidence of a collision even then.
    combine configured observed =
      case (S.toList configured, S.toList (S.difference observed configured)) of
        ([target], [other]) | sameMiddle target other -> configured
        _ -> S.union configured observed
    sameMiddle target other = case (T.words target, T.words other) of
      ([f,m,l], [f',m',l']) -> f == f' && l == l' && T.length m' > 2 &&
                               m == T.singleton (T.head m') <> "."
      _ -> False

uniqueAbbreviations :: M.Map T.Text (S.Set T.Text) -> M.Map T.Text T.Text
uniqueAbbreviations = M.mapMaybe (onlyOne . S.toList)
  where onlyOne [name] = Just name
        onlyOne _      = Nothing

-- Generated spellings either have a known target or are ambiguous. Neither needs
-- a new global link, even when the caller has no GTX corpus (eg. a fresh scrape).
authorLinkExcluded :: T.Text -> Bool
authorLinkExcluded name = name `elem` CA.authorLinkBlacklist || M.member name configuredAbbreviations

manualAuthorDB, configuredAuthorDB :: AuthorDB
manualAuthorDB = M.fromList CA.canonicals
configuredAuthorDB = authorDB []

-- A single-file edit only needs the sibling stores when a generated alias could
-- actually change a name, including at the end of a handwritten alias chain.
needsBylines :: T.Text -> Bool
needsBylines = any needs . T.splitOn ", "
  where needs input = let name = authorCanonicalize manualAuthorDB input
                      in maybe False (/= name) (M.lookup name configuredAuthorDB)

-- The two databases must be unique and non-overlapping. An explicit override
-- of an ambiguous (and therefore omitted) spelling is still allowed.
authorDB :: [T.Text] -> AuthorDB
authorDB bylines = M.unionWithKey e manualAuthorDB (uniqueAbbreviations (authorAbbreviations bylines))
  where e alias manual generated = errorT $ "Metadata.Author.authorDB: conflicting targets '" <> manual <> "' and '" <> generated <> "' for alias '" <> alias <> "'"

-- we allow empty strings for convenience in processing annotations.
-- (The URL is that of the annotation, for `authorProfile`; "" if there is none.)
authorsLinkify :: T.Text -> T.Text -> [Inline]
authorsLinkify _ "" = []
authorsLinkify url a = intersperse (Str ", ") $ map (linkify url (length authors == 1)) authors
  where authors = T.splitOn ", " a

-- | The profile page of a pseudonymous author, derived from the URL of what they wrote: an author of 'https://www.reddit.com/r/…' is a
-- Reddit account. So handles need no entries in `CL.authorLinkDB`, which would be a line per commenter & confuse namesakes, as one site's
-- 'badger' is not another's; but an entry there overrides this.
-- Similarly, an author with the same name as the site is linked to its homepage.
-- An Internet Archive copy counts as the site it is a copy of; as that is probably dead, its homepage is then linked in the archive too.
-- Where the URL itself names the account (X, GitHub repositories, Tumblr), the author can be a display name, if there is only 1 ("Xintao" of github.com/xinntao).
authorProfile :: T.Text -> Bool -> T.Text -> Maybe T.Text
authorProfile target sole aut
  | length (T.words aut) /= 1 || aut == "Anonymous" = Nothing -- (but not `authorLinkExcluded`: "George" is unlinkable in general, yet a Reddit account is that account)
  | site `elem` ["www.reddit.com", "old.reddit.com"] = named "https://www.reddit.com/user/"
  | site == "news.ycombinator.com" = named "https://news.ycombinator.com/user?id="
  | site `elem` ["www.lesswrong.com", "www.greaterwrong.com", "www.alignmentforum.org"] = ("https://www.lesswrong.com/users/" <>) <$> M.lookup aut CL.lessWrongSlugs <|> T.toLower <$> named "https://www.lesswrong.com/users/"
  | site == "x.com" = if sole then account "https://x.com/" else named "https://x.com/"
  | site `elem` ["github.com", "gist.github.com"] = if sole && not discussion then account "https://github.com/" else named "https://github.com/"
  | site == "www.tumblr.com" = if sole then account "https://www.tumblr.com/" else named "https://www.tumblr.com/"
  | ".tumblr.com" `T.isSuffixOf` site && sole = home
  | squash aut `elem` siteNames = home
  | otherwise = Nothing
  where home = Just (archive <> "https://" <> site <> "/")
        (archive, url) = case splitAt 5 (T.splitOn "/" target) of
                           (prefix@["https:", "", "web.archive.org", "web", _], original@(scheme:_)) | "http" `T.isPrefixOf` scheme -> (T.intercalate "/" prefix <> "/", T.intercalate "/" original)
                           (prefix@["https:", "", "web.archive.org", "web", _], original@(domain:_)) | T.any (== '.') domain -> (T.intercalate "/" prefix <> "/", "https://" <> T.intercalate "/" original) -- old copies may omit the protocol
                           _ -> ("", target)
        squash = T.toLower . T.filter isAlphaNum
        -- a site can be the author, or be named for them: "Waymo" of waymo.com, "ezyang" of blog.ezyang.com, "15.ai" of 15.ai (but not the "com"):
        siteNames = let labels = T.splitOn "." site in filter (not . T.null) $
                      map squash (drop 1 (reverse labels)) ++ [squash (T.intercalate "." (drop (length labels - 2) labels))]
        site = if "http" `T.isPrefixOf` url then host url else ""
        path = drop 3 (T.splitOn "/" url)
        -- opened by anyone, not the owner of the repository; & 'github.com/search?q=…' has no owner:
        discussion = any (`elem` ["issues", "pull", "discussions"]) path || any (T.any (== '?')) (take 1 path)
        isHandle x = not (T.null x) && T.all (\c -> isAscii c && (isAlphaNum c || c == '_' || c == '-')) x
        named prefix = if isHandle aut then Just (prefix <> aut) else Nothing
        account prefix = case path of
                           (x:_) | isHandle x -> Just (prefix <> x)
                           _ -> Nothing

-- process an author text field and just extract the generated URLs:
authorsLinkifyAndExtractURLs :: T.Text -> T.Text -> [T.Text]
authorsLinkifyAndExtractURLs _ "" = []
authorsLinkifyAndExtractURLs url aut = extractURLs $ Pandoc nullMeta [Para $ authorsLinkify url aut]

linkify :: T.Text -> Bool -> T.Text -> Inline
linkify _ _ ""  = Space
linkify _ _ " " = Space
linkify url sole aut -- skip anything which might be HTML:
  | T.elem '<' aut || T.elem '>' aut = RawInline (Format "html") aut'
  | otherwise = case link ["id-not"] <$> M.lookup aut CL.authorLinkDB <|> link ["id-not", "archive-not"] <$> authorProfile url sole aut of -- (profiles are ever-changing indexes)
                  Nothing -> Str aut'
                  Just l  -> l
  where link classes u = Link ("",classes,[]) [Str aut'] (u, "")
        aut' :: T.Text
        aut' = T.takeWhile (/= '#') aut -- author disambiguation is done by appending an anchor-style disambig like '#foo'; once we have done the lookup, we no longer need it and delete it for display

authorNeedsLink :: T.Text -> Bool
authorNeedsLink a = not (T.null a) && not (authorLinkExcluded a) && isNothing (M.lookup a CL.authorLinkDB)

-- Compile a list of all authors, and calculate a weighted frequency list for them.
-- We weight authors by: # of annotations × # of backlinks (of each annotation).
-- This avoids the problem where some industrious geneticist or physicist winds up
-- in dozens of papers which have 100+ authors and gets prioritized at the top,
-- while some highly-influential author writes 2 URLs I link everywhere but
-- would languish forever at the bottom (despite a bio being highly useful
-- so it exposes the full set of backlinks).
-- Then open a set of search queries in a web browser to help define
-- the bio link of the ones without bio links.
authorBrowseTopN :: Metadata -> Integer -> IO ()
authorBrowseTopN md n = case mkMachineCount n of
  Nothing -> error $ "Metadata.Author.authorBrowseTopN: expected a positive Int, got " ++ show n
  Just quota -> do
    backlinks <- BL.readBacklinksDB
    case authorsToBrowse quota md backlinks of
      [] -> logInfo "authorBrowseTopN" "no eligible authors to browse" []
      authors -> authorBrowseSearchEngines authors

-- Sum weights directly, preserving the old descending (frequency, name) order.
authorsToBrowse :: Count -> Metadata -> BL.Backlinks -> [T.Text]
authorsToBrowse quota md backlinks =
  take (queryLimit quota) $ map snd $ reverse $ sort
    [(weight, author) | (author, weight) <- M.toList totals, authorNeedsLink author]
 where
  totals :: M.Map T.Text Natural
  totals = M.fromListWith (+)
    [(author, weight) | (url, (_,names,_,_,_,_,_)) <- metadataRows md
                      , let weight = 1 + fromIntegral (length (BL.callersOf backlinks (toKey url)))
                      , author <- T.splitOn ", " names]

-- search for an author in various search engines to conveniently define a URL for an author:
-- generally, we want the WP article first, then a GS profile is often second-best, and if we can't find anything there, something in the wild west of the general Internet may be the only option.
authorBrowseSearchEngines :: [T.Text] -> IO ()
authorBrowseSearchEngines []   = error "Metadata.Author.authorBrowseSearchEngines: passed an empty list; this should never happen!"
authorBrowseSearchEngines [""] = error "Metadata.Author.authorBrowseSearchEngines: passed an empty string; this should never happen!"
authorBrowseSearchEngines authors =
  let urls = concatMap authorURLs authors in
    -- not `forkIO`: `site-lint` would exit, killing the thread, before Chromium starts. (`sync.sh` runs this in the background.)
    openInBrowser urls
 where authorURLs :: T.Text -> [T.Text]
       authorURLs "" = error "Metadata.Author.authorBrowseSearchEngines: passed an empty string for an author; this should never happen!"
       authorURLs author = let escapedAuthor = urlEncodeT author
                               wpSearchURL = toWikipediaEnURLSearch author
                               gsURL = "https://scholar.google.com/scholar?q=" `T.append` escapedAuthor
                               gURL  = "https://www.google.com/search?q="      `T.append` escapedAuthor
                            in [wpSearchURL, gsURL, gURL]
