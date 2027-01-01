{-# LANGUAGE OverloadedStrings #-}
module XOfTheDay (aotd, generateAnnotationOfTheDay, generateSnippetAndWriteTTDB, qotd, rankSites, readAnnotDayDB, readTTDB, selectSnippet, siteCounts,
                  sitePreview, sitePrioritize, sotd, CallerCount(CallerCount), Selection(NoEligible, Selected), SiteCounts(SiteCounts),
                  SiteMeasure(CitingPages, TargetGroups), TargetCount(TargetCount)) where

-- A simple 3-tuple database for storing text snippets which can be transcluded (with usage variable). The initial use of this was for 'quote of the day' snippet generation.
--
-- 'Quote of the day' is an old website feature where, for visitors' edification or amusement, a random quote from a list of quotes would be display, often in the website footer or homepage.
-- An example is <https://en.wikiquote.org/wiki/Wikiquote:Quote_of_the_day> which is transcluded in the middle of <https://en.wikiquote.org/wiki/Main_Page>, or <https://web.archive.org/web/20150410044208/http://bbs.stardestroyer.net/SiteBanner.php?display=history>.
-- A common source of quotes used to be <https://en.wikipedia.org/wiki/Fortune_(Unix)>; see also <https://www.lesswrong.com/tag/rationality-quotes>.
--
-- A QOTD database is a `[Quote]` Haskell file, read with read/show. A `Quote` is a 3-tuple `(String, String, Bool)`: HTML "quote", HTML "attribution [or other commentary/metadata]", and whether it has been "used yet" (not entirely necessary, since one could sample randomly, but tracked to minimize reuse of quotes).† When all quotes have been used and are `True`, they get reset to `False` and the cycle begins again (with, presumably, new quotes added since the last time).
-- Quotes & attributions do not contain double-quote delimiters or other HTML wrapping; that will be added when they are formatted as Gwern.net-style 'epigraphs' to be written.
--
-- The QOTD db is used by read in the QOTDB, selecting the first unused quote, marking it used & writing out the updated db, and then writing out the quote to a particular file in a HTML format; that file is used by downstream users such as Hakyll websites which template or transclude it.
-- With the use of `transclude.js`, this can be as simple as:
--
-- `<div class="qotd"><a class="include" href="/metadata/today-quote.html">Quote Of The Day</a></div>`
--
-- † The probability that a daily visitor would see a duplicate quote under simple random sampling grows rapidly with time; see <https://en.wikipedia.org/wiki/Birthday_problem>. If eg. there were 366 quotes, then after only 23 visits, the reader would have a 50-50 chance of seeing ≥1 duplicate!
-- Alternately, one could frame this as a <https://en.wikipedia.org/wiki/Coupon_collector%27s_problem> (which is relevant to various lints like checking each annotation/page for broken links): how long does it take to see all 𝑛 entries? Tracking it allows the most efficient possible length of exactly 𝑛 checks (guaranteed); but if one used simple random sampling-with-replacement, you only get E[𝒪(𝑛 × log 𝑛)]! So for 1,495 quotes, that'd be ~10,929 checks instead (wasting 9,433 checks); for 20,000+ annotations+essays, that'd be >178,069 wasted checks…
--
-- This module supports 2 more 'X of the day' features, with analogous functionality: 'annotation of the day', which goes through the annotated links by length; and 'site of the day', which is similar to a 'quote' but just is a single hyperlink to a website.

import Control.Monad (when)
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as M (fromListWith, map, toList, Map)
import qualified Data.Set as S (fromList, member, notMember, size, union)
import qualified Data.Text as T (isInfixOf, isPrefixOf, isSuffixOf, length, null, replace, Text)
import qualified Data.Text.IO as TIO (readFile, writeFile)
import Numeric.Natural (Natural)
import System.Directory (doesFileExist)

import Text.Pandoc (nullMeta, runPure, writeHtml5String, Block(Div, Para), Inline(Link, Str), Pandoc(Pandoc))

import Boundary (readT, tshowPretty)
import Count (naturalLimit)
import LinkArchive (localizeLink, readArchiveMetadata, ArchiveMetadata)
import LinkBacklink (callerPage, readBacklinksDB, Backlinks)
import LinkIcon (linkIcon)
import LinkMetadataTypes (itemAbstract, itemAuthor, metadataFields, metadataRows, Metadata)
import Metadata.LinkKey (pageText)
import Path (pathText)
import Typography (typesetHtmlField)
import Utils (anyInfixT, host, safeHtmlWriterOptions, visibleText)

import qualified Config.XOfTheDay as C (annotDayDB, annotPath, minAnnotationAbstractLength, quoteDBPath, quotePath, siteBlackList, siteDBPath, siteLinkMin,
                                        sitePath)

type TTDB = [Snippet]
type Snippet = (T.Text, T.Text, Bool)

quoted :: Snippet -> T.Text
quoted (quote,attribution,_) =
  let quote' = typesetHtmlField quote
      attribution' = typesetHtmlField attribution
  in
    "<div class=\"epigraph quote-of-the-day\">\n<blockquote>" <>
    -- allow the quote snippet to override the default <p>-wrapper, eg. to add in a `div.poem` wrapper:
      (if "<" `T.isPrefixOf` quote then quote' else "<p>" <> quote'          <> "</p>") <>
      (if T.null attribution   then ""     else "\n<p>—" <> attribution'  <> "</p>") <>
    "</blockquote>\n</div>"

sited :: Snippet -> T.Text
sited (site,name,_) = "<div class=\"site-of-the-day\">\n<blockquote><p><a href=\"" <> site <> "\">" <> typesetHtmlField name <> "</a></p></blockquote>\n</div>"

readTTDB :: FilePath -> IO TTDB
readTTDB path = do exists <- doesFileExist path
                   if not exists then return [] else readT <$> TIO.readFile path

writeTTDB :: FilePath -> TTDB -> IO ()
writeTTDB path = TIO.writeFile path . tshowPretty

writeSnippet :: FilePath -> (Snippet -> T.Text) -> Snippet -> IO ()
writeSnippet path formatter x = TIO.writeFile path (formatter x)

data Selection a history = NoEligible | Selected a history deriving (Eq, Show)

-- Candidates arrive in display order. Exhausting a nonempty pool starts
-- the next cycle on this invocation, even if the history contains stale keys.
selectNext :: Ord a => [a] -> [a] -> Selection a [a]
selectNext [] _ = NoEligible
selectNext candidates@(first:_) history =
  let seen = S.fromList history
  in case filter (`S.notMember` seen) candidates of
    [] -> Selected first [first]
    x:_ -> Selected x (history ++ [x])

-- A repeated (text, attribution) is a single snippet. An existing True
-- flag means it has already been shown, regardless of duplicate order.
selectSnippet :: TTDB -> Selection Snippet TTDB
selectSnippet rows =
  let flags = M.toList $ M.fromListWith (||) [((a,b),used) | (a,b,used) <- rows]
      ordered = sortOn (T.length . fst) (map fst flags)
  in case selectNext ordered [pair | (pair,True) <- flags] of
    NoEligible -> NoEligible
    Selected (a,b) history ->
      let used = S.fromList history
      in Selected (a,b,False) [(x,y,S.member (x,y) used) | ((x,y),_) <- flags]

generateSnippetAndWriteTTDB :: FilePath -> FilePath -> (Snippet -> T.Text) -> IO ()
generateSnippetAndWriteTTDB dbpath path formatter = do
  rows <- readTTDB dbpath
  when (any (\(q,_,_) -> T.null q) rows) $ fail ("Empty snippet in " ++ dbpath)
  case selectSnippet rows of
    NoEligible -> fail ("Empty snippet database " ++ dbpath)
    Selected snippet next -> do
      writeSnippet path formatter snippet
      writeTTDB dbpath next

qotd, sotd :: IO ()
qotd    = generateSnippetAndWriteTTDB   C.quoteDBPath C.quotePath quoted
sotd    = generateSnippetAndWriteTTDB   C.siteDBPath  C.sitePath  sited

-------

aotd :: Metadata -> IO ()
aotd md = do am <- readArchiveMetadata
             generateAnnotationOfTheDay md C.annotDayDB C.annotPath (annotated am)

-- same idea: each build, we pick an annotation which hasn't been shown before (uses are tracked in a simple Haskell DB), currently picking by what is the 'longest annotation' (as measured by raw string length) as a crude proxy for 'best', and—tag-directory style—write an `{.annotation-include-partial}` snippet for transcluding into the footer of each page after the quote-of-the-day.

type AotD = [T.Text] -- URLs

-- it is important to run the archive pass on the annotation link for cases like Arxiv. Although this is quite ugly...
annotated :: ArchiveMetadata -> T.Text -> IO T.Text
annotated a url = do
  lnk <- localizeLink a $ linkIcon $ Link ("", ["include-annotation-partial", "link-annotated", "backlink-not", "include-spinner-not"], [("include-template", "annotation-blockquote-outside")]) [Str "Annotation Of The Day"] (url,"")
  let htmlE = runPure $ writeHtml5String safeHtmlWriterOptions $
        Pandoc nullMeta [Div ("", ["annotation-of-the-day"], []) [Para [lnk]]]
  case htmlE of
    Left err   -> error ("XOfTheDay.annotated: failed to properly Pandoc-parse today's annotation-of-the-day? error:" ++ show err ++ " : " ++ show url)
    Right html -> return html

readAnnotDayDB :: FilePath -> IO AotD
readAnnotDayDB path = do exists <- doesFileExist path
                         if not exists then return [] else readT <$> TIO.readFile path
writeAnnotDayDB :: FilePath -> AotD -> IO ()
writeAnnotDayDB path = TIO.writeFile path . tshowPretty

selectAnnotation :: Metadata -> AotD -> Selection T.Text AotD
selectAnnotation md = selectNext (map snd $ reverse $ sort eligible)
  where
    eligible = [(n,pathText url) | (url,item) <- metadataRows md,
                let fields = metadataFields item,
                let n = T.length (visibleText (itemAbstract fields)),
                fromIntegral n > C.minAnnotationAbstractLength,
                itemAuthor fields `notElem` ["Gwern Branwen","gwern","Gwern"],
                not ("/blog/" `T.isPrefixOf` pathText url || "/index" `T.isSuffixOf` pathText url)]

generateAnnotationOfTheDay :: Metadata -> FilePath -> FilePath -> (T.Text -> IO T.Text) -> IO ()
generateAnnotationOfTheDay md dbpath annotpath formatter = do
  history <- readAnnotDayDB dbpath
  case selectAnnotation md history of
    -- Retain the last rendered snippet if the corpus becomes empty.
    NoEligible -> writeAnnotDayDB dbpath []
    Selected url next -> do
      formatter url >>= TIO.writeFile annotpath
      writeAnnotDayDB dbpath next

-----------
--- site-of-the-day prioritizing

-- Keep the historical target-group score as the default. Citing pages
-- must be deduplicated across *all* targets on a host before counting.
data SiteMeasure = TargetGroups | CitingPages deriving (Eq, Show)
newtype TargetCount = TargetCount Natural deriving (Eq, Show)
newtype CallerCount = CallerCount Natural deriving (Eq, Show)
data SiteCounts = SiteCounts TargetCount CallerCount deriving (Eq, Show)

siteCounts :: TTDB -> Backlinks -> M.Map T.Text SiteCounts
siteCounts history db = M.map counts $ M.fromListWith combine
  [(domain, (fromIntegral (length groups), S.fromList (map callerPage $ concatMap snd groups)))
  | (key,groups) <- M.toList db, let url = pageText key, "." `T.isInfixOf` url, let domain = host url
  , not (T.null domain), domain `notElem` C.siteBlackList, not (anyInfixT (https url) known)]
  where
    https = T.replace "http://" "https://"
    known = [https u | (u,_,_) <- history]
    combine (n,xs) (m,ys) = (n+m,S.union xs ys)
    counts (n,xs) = SiteCounts (TargetCount n) (CallerCount (fromIntegral $ S.size xs))

rankSites :: SiteMeasure -> M.Map T.Text SiteCounts -> [(Natural,T.Text)]
rankSites measure counts = reverse $ sort
  [(score,domain) | (domain,SiteCounts (TargetCount targets) (CallerCount callers)) <- M.toList counts
                  , let score = case measure of TargetGroups -> targets; CitingPages -> callers
                  , score >= C.siteLinkMin]

-- No Haskell caller: GHCi preview of both rankings on one snapshot, without changing the
-- recommendations in sync.sh or updating the site history.
sitePreview :: Natural -> IO ([(Natural,T.Text)], [(Natural,T.Text)])
sitePreview n = do
  counts <- siteCounts <$> readTTDB C.siteDBPath <*> readBacklinksDB
  pure (take (naturalLimit n) (rankSites TargetGroups counts), take (naturalLimit n) (rankSites CitingPages counts))

sitePrioritize :: IO [T.Text]
sitePrioritize = map snd . rankSites TargetGroups <$> (siteCounts <$> readTTDB C.siteDBPath <*> readBacklinksDB)
