 {- LinkLive.hs: Specify domains which can be popped-up "live" in a frame by adding a link class.
Author: Gwern Branwen
Date: 2022-02-26
When:  Time-stamp: "2026-01-25 17:05:44 gwern"
License: CC-0

Based on LinkIcon.hs. At compile-time, set the HTML class `link-live` on URLs from domains verified
to work (reasonably) well as cross-site popups inside a frame.
`extracts-contents.js` at runtime reads the class to decide which links will be live-popup-able.
To block it, set `.link-live-not`.
(This is for external links. The equivalent for *internal* popups, to block them popping up, use `.extract-not`. An example of this would be links to </lorem-dropcap>: that page exists to show off dropcaps... but dropcaps are disabled inside popups & popovers, for lack of space, and therefore popping up any part of that page is pointless. We want to disable popups, so the interested desktop reader is forced to load the page instead, at which point they can then see something.)

Live popups are an alternative to, or a further step from, annotations. They let the reader preview
a link instantly. This is useful when an annotation is not available, or when the reader has read
the annotation and wants to go further.

However, due to the March of Web Progress™, many websites set X headers <https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/X-Frame-Options>
or just plain don't work in a frame (often due to JS, and then often due to extremely reader-unfriendly design
like giant headers or stickies), or are 'mixed content' - that is, the HTTP (or HTTPS) version would work perfectly
*except browsers block it* in the name of security, so a reader who visits HTTPS Gwern.net can't load the HTTP version
and I have to test the HTTPS version instead, which even when it exists, will often be broken by things like
self-signed certificates etc.
Perhaps only a quarter of external links work as live popups.
So we can't just offer it as an option on all links, that will waste reader time & trust, and they will
learn to avoid the feature entirely and resent the visual clutter and trap of this 'feature'.

We instead whitelist domains based on manual testing using the list of links in /lorem#live-link-popups.
Since there are so many domains, we need a testsuite to keep track of what domains have been tested & found good,
tested & found bad, and testing is not done or ambiguous (due to practical issues like a test link having become
a local archive or 404 or changed domain entirely).

Finally, to keep up to date with new domains, each sync we rank domains by # of uses, and above a threshold,
automatically generate a live-link test-case appended to /lorem for manual review.

For an independent JS NPM library implementation, see <https://github.com/Stvad/link-summoner>.
-}

{-# LANGUAGE LambdaCase, OverloadedStrings #-}
module LinkLive (alreadyLive, linkLive, linkLiveHeadersTest, linkLiveP, linkLivePrioritize, linkLiveString, linkLiveTest, linkLiveTestHeaders,
                 linkLiveTestHeadersBad, wikipediaLiveP) where

import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Exception (bracket_)
import Control.Monad (unless)
import Data.Char (isDigit)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Map.Strict as M (fromListWith, toDescList, toList)
import Data.Maybe (isNothing)
import qualified Data.Text as T (all, breakOn, breakOnEnd, drop, dropWhile, intercalate, isInfixOf, isPrefixOf, isSuffixOf, length, lines, replace, splitOn,
                                 strip, take, takeWhile, toLower, words, Text)
import Data.Text.IO as TIO (appendFile, readFile)
import Numeric.Natural (Natural)
import System.Exit (ExitCode(ExitFailure, ExitSuccess))

import Control.Concurrent.Async (mapConcurrently)

import Text.Pandoc (nullAttr, Inline(Link))

import Interwiki (wpPopupClasses)
import LinkBacklink (readBacklinksDB, Backlinks)
import Metadata.LinkKey (pageText)
import URLParts (dropSuffix)
import Utils (addClass, anyInfixT, anySuffixT, ensure, hasClass, host, intersectOrd, isURL, logError, logInfo, outputText, runShell, showT, tshow, Topic(Url))

import qualified Config.LinkLive as C (badDomainsSimple, badDomainsSub, goodDomainsSimple, goodDomainsSub, linkLivePrioritizeBlacklist,
                                       linkLivePrioritizeMinimum, miscUrlRules, overrideLinkLive, overrideLinkLiveNot, testPage, wikipediaURLs)
import qualified Config.LinkLiveTestcases as CT (badLinks, goodLinks)
import qualified Config.Misc as CM (userAgent)

linkLiveP :: T.Text -> Bool
linkLiveP u
  | u `elem` C.overrideLinkLive  = True
  | u `elem` C.overrideLinkLiveNot  = False
  | "http://" `T.isPrefixOf` u = False -- WARNING: no HTTP page can be live-link loaded by a browser visiting the HTTP*S*-only Gwern.net due to 'mixed security context'
  | "/"    `T.isPrefixOf` u    = False -- local links shouldn't match anything, but to be safe, we'll check anyway.
  | otherwise = case urlLive u of
                  Just True -> True
                  _         -> False

linkLive :: Inline -> Inline
linkLive x@(Link (_, cl, kvs) _ (u, _))
  | "link-live-not" `elem` cl             =    x -- note: '.link-live-not' just stops us from marking a link at compile-time; to forcibly disable any such popup, you need to use '.extract-not'
  | "data-url-archive" `elem` map fst kvs = aL x -- if a link has a local-archive, we can always pop up the local mirror instead
  -- NOTE: special API-using links like Wikipedia or Github (or formerly Twitter) are handled by the frontend JS
  | linkLiveP u                           = aL x
  | otherwise                             =    x
  where
    aL :: Inline -> Inline
    aL = addClass "link-live"
linkLive x = x

alreadyLive :: Inline -> Bool
alreadyLive = hasClass "link-live"

linkLiveString :: T.Text -> Inline
linkLiveString u = linkLive (Link nullAttr [] (u,""))

-- Nothing = unknown/untested; Just True = known good; Just False = known bad
-- precedence for overrides: bad {simple, sub} > good {simple, sub} > WP > misc
urlLive :: T.Text -> Maybe Bool
urlLive u | u'     `elem`   C.badDomainsSimple  = Just False
          | anySuffixT u'   C.badDomainsSub     = Just False
          | u'      `elem`  C.goodDomainsSimple = Just True
          | anySuffixT u'   C.goodDomainsSub    = Just True
          | anyInfixT  u    C.wikipediaURLs     = Just $ wikipediaLiveP u
          | otherwise                           = C.miscUrlRules u
   where u' = host u

-- The count and the examples come from the same eligible pages. Keep
-- ascending URL order within each host and count fragment groups as before.
data Candidates = Candidates !Natural T.Text (NonEmpty T.Text)

priority :: Candidates -> (Natural, T.Text)
priority (Candidates n domain _) = (n,domain)

liveCandidates :: Backlinks -> [Candidates]
liveCandidates backlinks = reverse $ sortOn priority
  [Candidates n domain urls | (domain,(n,urls)) <- M.toList grouped,
                              n >= C.linkLivePrioritizeMinimum]
  where
    grouped = M.fromListWith combine
      [(domain, (fromIntegral (length groups), url' :| []))
      | (key, groups) <- M.toDescList backlinks, let url' = pageText key
      , "." `T.isInfixOf` url', not (isDownload url')
      , not (any (`T.isInfixOf` url') ["pdf","PDF",".ps"])
      , let domain = host url'
      , domain /= "", domain `notElem` C.linkLivePrioritizeBlacklist
      , isNothing (urlLive url')]
    combine (n,xs) (m,ys) = (n + m, xs <> ys)
    isDownload :: T.Text -> Bool
    isDownload u = let u' = T.toLower $ dropSuffix u
                   in any (`T.isSuffixOf` u') [".pdf", ".ps", ".tar.gz", ".tgz", ".tar.xz", ".tar.bz2", ".tar", ".gz", ".xz", ".bz2", ".zip", ".7z", ".rar", ".exe", ".dmg", ".iso", ".deb", ".jar", ".whl", ".epub", ".djvu", ".csv", ".json"]

linkLivePrioritize :: IO [(Natural, T.Text)]
linkLivePrioritize = do
  hits <- liveCandidates <$> readBacklinksDB
  mapM_ writeLinkLiveTestcase hits
  pure (map priority hits)
  where
    -- Propose just the first eligible example. Repeated runs should
    -- never append a second example for a still-unclassified domain.
    writeLinkLiveTestcase (Candidates _ _ (link :| _)) = do
      existing <- TIO.readFile C.testPage
      unless (link `T.isInfixOf` existing) $
        TIO.appendFile C.testPage $ "\n- <" <> link <> ">{.archive-not .link-annotated-not .link-live}"

-- Wikipedia link-live capabilities are page-dependent: anything in the Special namespace is blocked by headers (which makes sense given how many queries/capabilities are inside it). But it looks like pretty much all other namespaces (see Interwiki.hs's nonArticleNamespace for a list) should be live?
wikipediaLiveP :: T.Text -> Bool
wikipediaLiveP u = "link-live" `elem` wpPopupClasses u

url :: T.Text -> Inline
url u = linkLive (Link nullAttr [] (u,""))

-- URLs which fail their rule test:
linkLiveTest :: [(T.Text,Bool)]
linkLiveTest = filter (\(u, bool) -> bool /=
                                       (url u == Link ("",["link-live"], []) [] (u,""))
                      )
               linkLiveTestUnits

  ++ overlapping
  where overlap xs ys = zip (xs `intersectOrd` ys) (repeat False)
        overlapping = concat [
          overlap C.goodDomainsSub C.badDomainsSub,
          overlap C.goodDomainsSimple C.badDomainsSimple,
          overlap CT.goodLinks CT.badLinks
          ]

-- What fetching a 'good' link says about whether it still works as a live popup:
data LiveStatus = Live
                | Blocked T.Text -- the page loaded, and its headers forbid framing by Gwern.net: the domain should be moved to the bad lists
                | Broken T.Text  -- the URL is gone (no such domain, 404, redirected to a homepage…): says nothing about the rest of the domain, but the test-case must be replaced (or the domain dropped, if it is dead)
                | Unknown T.Text -- we were not served the page (bot-blocking, timeouts, server errors, TLS problems), so its headers tell us nothing: needs a manual check in a browser
                deriving (Eq, Show)

-- Download all the live test-cases to check that they still exist & can still be framed, and print a report by category.
linkLiveTestHeaders :: IO ()
linkLiveTestHeaders = do
  results <- linkLiveFetchAll CT.goodLinks
  let report describe select = do
        let hits = [ (u, reason) | (u, status) <- results, Just reason <- [select status] ]
        unless (null hits) $ do
          logError Url "linkLiveTestHeaders" (tshow (length hits) <> " " <> describe) [ showT u <> ": " <> reason | (u, reason) <- hits ]
  report "link(s) could not be checked automatically; check by hand in a browser" (\case { Unknown r -> Just r; _ -> Nothing })
  report "link(s) are broken; replace the test-case, or blacklist the domain if it is dead" (\case { Broken r -> Just r; _ -> Nothing })
  report "link(s) now forbid framing; move the domain to `badDomainsSimple` & the link to `badLinks`" (\case { Blocked r -> Just r; _ -> Nothing })
  logInfo "linkLiveTestHeaders" (tshow (length (filter ((== Live) . snd) results)) <> " of " <> tshow (length results) <> " live links verified") []

-- The reverse check: which blacklisted links have since become frameable (over HTTPS, even if blacklisted as HTTP)?
-- WARNING: these are only candidates, to be looked at in a popup before moving any to the good lists: headers cannot show that a page is blank without JS, is covered by a cookie dialog, or that a dead domain has come back as a casino.
linkLiveTestHeadersBad :: IO ()
linkLiveTestHeadersBad = do
  results <- linkLiveFetchAll (map (T.replace "http://" "https://") CT.badLinks)
  logInfo "linkLiveTestHeadersBad" "blacklisted links whose headers now allow framing; review by hand" [ showT u | (u, Live) <- results ]

linkLiveFetchAll :: [T.Text] -> IO [(T.Text, LiveStatus)]
linkLiveFetchAll urls = do
  slots <- newQSem 20 -- most of the time is spent waiting on a few slow or dead servers
  mapConcurrently (\u -> bracket_ (waitQSem slots) (signalQSem slots) $ (,) u <$> linkLiveFetch u) urls

-- NOTE: a GET rather than a HEAD, because some servers reject HEAD or answer it with different headers; and no `--insecure`, because a browser will not load a bad certificate in a frame either.
linkLiveFetch :: T.Text -> IO LiveStatus
linkLiveFetch u = do
  (status,err,out) <- runShell "curl" ["--max-filesize", "100000000", "--max-time", "60", "--compressed", "--user-agent", CM.userAgent, "--location", "--silent", "--show-error"
                                      , "--output", "/dev/null", "--dump-header", "-", "--write-out", "\n\n%{url_effective}", u]
  return $ case status of
    ExitFailure 6 -> Broken "domain does not resolve"
    ExitFailure n -> Unknown ("curl error " <> tshow n <> ": " <> T.takeWhile (/= '\n') (outputText err))
    ExitSuccess   -> let (headers, final) = T.breakOnEnd "\n\n" (T.replace "\r" "" (outputText out))
                     in liveStatus u final headers

-- Classify a fetched URL, given the final URL after redirects, and the headers of every response on the way there.
liveStatus :: T.Text -> T.Text -> T.Text -> LiveStatus
liveStatus u final dump = case finalResponse dump of
  Nothing -> Unknown "Malformed HTTP status"
  Just (HTTPStatus code, headers)
    | any ((== "cf-mitigated") . fst) headers            -> Unknown ("HTTP " <> code <> ", Cloudflare challenge")
    | code `elem` ["404", "410"]                         -> Broken ("HTTP " <> code <> redirected)
    | not ("2" `T.isPrefixOf` code)                      -> Unknown ("HTTP " <> code <> redirected)
    | isRoot final && not (isRoot u)                     -> Broken ("redirects to homepage " <> final)
    | otherwise                                          -> maybe Live (\reason -> Blocked (reason <> redirected)) (frameBlocked headers)
  where
        redirected = if host final == host u then "" else " (redirects to " <> final <> ")"
        isRoot x = T.dropWhile (/= '/') (T.drop 3 (snd (T.breakOn "://" x))) `elem` ["", "/"]

-- The status code & headers (lower-cased names) of the last response in a `curl --location --dump-header`: the browser only applies the framing rules of the page it ends up on, not of the redirects before it.
newtype HTTPStatus = HTTPStatus T.Text

finalResponse :: T.Text -> Maybe (HTTPStatus, [(T.Text, T.Text)])
finalResponse dump = do
  response:_ <- pure $ reverse $ filter ("HTTP/" `T.isPrefixOf`)
                  (map T.strip (T.splitOn "\n\n" (T.replace "\r" "" dump)))
  status:headers <- pure (T.lines response)
  _:code:_ <- pure (T.words status)
  if T.length code == 3 && T.all isDigit code
    then Just (HTTPStatus code, map header headers)
    else Nothing
  where
    header line = let (k,v) = T.breakOn ":" line in (T.toLower (T.strip k), T.strip (T.drop 1 v))

-- Why a browser would refuse to show a page with these headers in a frame on <https://gwern.net>, if it would. This follows the standards, because merely looking for the header names gives many false positives:
-- - an enforced CSP `frame-ancestors` overrides any `X-Frame-Options`, and may well allow us (eg. `frame-ancestors *`); if there are several policies, all must allow us <https://www.w3.org/TR/CSP3/#directive-frame-ancestors>
-- - `Content-Security-Policy-Report-Only` blocks nothing (eg. Wikipedia)
-- - an invalid `X-Frame-Options` (eg. `ALLOWALL`) is ignored, unless it is mixed with other values <https://html.spec.whatwg.org/multipage/document-lifecycle.html#the-x-frame-options-header>
-- - other headers which merely contain the name do not count (eg. the Internet Archive's `X-Archive-Orig-X-Frame-Options`)
frameBlocked :: [(T.Text, T.Text)] -> Maybe T.Text
frameBlocked headers
  | not (null ancestors) = if all (any allowsUs) ancestors then Nothing
                           else Just ("CSP frame-ancestors " <> T.intercalate " | " (map (T.take 100 . T.intercalate " ") ancestors))
  | any (`elem` ["deny", "sameorigin"]) xframe || ("allowall" `elem` xframe && any (/= "allowall") xframe)
                         = Just ("X-Frame-Options " <> T.intercalate ", " xframe)
  | otherwise            = Nothing
  where values name = [ T.toLower (T.strip v) | (k, vs) <- headers, k == name, v <- T.splitOn "," vs ]
        xframe      = values "x-frame-options"
        ancestors   = [ sources | policy <- values "content-security-policy"
                                , sources <- take 1 [ rest | ("frame-ancestors":rest) <- map T.words (T.splitOn ";" policy) ] ] -- duplicates within a policy are ignored
        allowsUs    = (`elem` ["*", "http:", "https:", "http://*", "https://*", "gwern.net", "http://gwern.net", "https://gwern.net"])

-- Unit-tests of the header rules: (description, intended, actual) of each failure.
linkLiveHeadersTest :: [(T.Text, LiveStatus, LiveStatus)]
linkLiveHeadersTest = [ (name, want, got) | (name, final, dump, want) <- cases, let got = liveStatus page final dump, got /= want ]
  where
    page = "https://example.com/page"
    ok hs = T.intercalate "\r\n" ("HTTP/2 200 " : hs) <> "\r\n\r\n"
    cases =
      [ ("short status",             page, "HTTP/2 2\r\n", Unknown "Malformed HTTP status")
      , ("nondigit status",          page, "HTTP/2 2xx\r\n", Unknown "Malformed HTTP status")
      , ("long status",              page, "HTTP/2 2000\r\n", Unknown "Malformed HTTP status")
      , ("malformed final response", page, ok [] <> "HTTP/2 200bad\r\n", Unknown "Malformed HTTP status")
      , ("no headers",               page, ok [], Live)
      , ("XFO",                      page, ok ["X-Frame-Options: SAMEORIGIN"], Blocked "X-Frame-Options sameorigin")
      , ("XFO invalid",              page, ok ["x-frame-options: ALLOWALL"], Live)
      , ("XFO conflicting",          page, ok ["x-frame-options: ALLOWALL", "x-frame-options: DENY"], Blocked "X-Frame-Options allowall, deny")
      , ("archived XFO",             page, ok ["x-archive-orig-x-frame-options: DENY"], Live)
      , ("CSP without ancestors",    page, ok ["content-security-policy: default-src 'self'; frame-src 'none'"], Live)
      , ("CSP self",                 page, ok ["content-security-policy: default-src *; frame-ancestors 'self' https://a.com;"], Blocked "CSP frame-ancestors 'self' https://a.com")
      , ("CSP overrides XFO",        page, ok ["content-security-policy: frame-ancestors *;", "x-frame-options: DENY"], Live)
      , ("CSP report-only",          page, ok ["content-security-policy-report-only: frame-ancestors 'self'"], Live)
      , ("CSP: all must allow",      page, ok ["content-security-policy: frame-ancestors *", "content-security-policy: frame-ancestors 'none'"], Blocked "CSP frame-ancestors * | 'none'")
      , ("only final response",      page, "HTTP/2 301 \r\nx-frame-options: DENY\r\n\r\n" <> ok [], Live)
      , ("early hints",              page, "HTTP/2 103 \r\nlink: <https://a.com>\r\n\r\n" <> ok ["x-frame-options: DENY"], Blocked "X-Frame-Options deny")
      , ("blocked after redirect",   "https://b.com/page", ok ["x-frame-options: DENY"], Blocked "X-Frame-Options deny (redirects to https://b.com/page)")
      , ("challenge",                page, "HTTP/2 403 \r\ncf-mitigated: challenge\r\nx-frame-options: SAMEORIGIN\r\n\r\n", Unknown "HTTP 403, Cloudflare challenge")
      , ("server error",             page, "HTTP/1.1 502 Bad Gateway\r\nx-frame-options: SAMEORIGIN\r\n\r\n", Unknown "HTTP 502")
      , ("404",                      page, "HTTP/2 404 \r\n\r\n", Broken "HTTP 404")
      , ("redirected to homepage",   "https://example.com/", ok [], Broken "redirects to homepage https://example.com/")
      ]

linkLiveTestUnits :: [(T.Text,Bool)]
linkLiveTestUnits = map (\u -> (u,True)) good ++
                    map (\u -> (u,False)) bad
  where good = map (\u -> if "https://" `T.isPrefixOf` u then u else error "LinkLive.linkLiveTestUnits.good.goodLinks: 'http'-only link detected; due to cross-site browser requirements, it is impossible to pop up a HTTP-only web page from the HTTPS Gwern.net pages; therefore this cannot be a 'good link'.")
          $ ensure "goodLinks" "isURL" isURL CT.goodLinks
        bad  = ensure "badLinks"  "isURL" isURL CT.badLinks
