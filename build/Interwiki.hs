{-# LANGUAGE OverloadedStrings #-}
module Interwiki (convertInterwikiLinks, interwikiCycleTestSuite, interwikiTestSuite, isWPAPI, isWPArticle, isWPDisambig, toWikipediaEnURL,
                  toWikipediaEnURLSearch, wpPopupClasses) where

import Control.Exception (catch, SomeException)
import Control.Monad (when)
import Data.Containers.ListUtils (nubOrd)
import Data.List (isInfixOf)
import qualified Data.Map as M (fromList, fromListWith, lookup, Map)
import qualified Data.Text as T (append, concat, head, init, intercalate, isInfixOf, isPrefixOf, isSuffixOf, null, replace, tail, take, takeWhile, toUpper,
                                 uncons, unpack, Text)
import qualified Data.Text.IO as TIO (putStrLn)

import qualified Data.ByteString.Lazy.UTF8 as U (toString, ByteString)

import Network.HTTP.Simple (addRequestHeader, getResponseBody, getResponseStatusCode, httpLBS, parseRequest, Response) -- http-conduit
import Network.HTTP.Types.Header (hAccept, hUserAgent)

import Text.Pandoc (Inline(Cite, Emph, LineBreak, Link, Quoted, SmallCaps, SoftBreak, Space, Str, Strikeout, Strong, Underline), Pandoc)
import Text.Pandoc.Walk (walk)

import Cycle (findCycles, isCycleLess)
import Inflation (isInflationURL)
import Metadata.URLCruft (deduplicateURL, stripTracking, videoFirst)
import Metadata.URLEscape (canonicalEscapes, invisibleCharacters)
import URLParts (dropFragment, splitFragment)
import Utils (anyPrefixT, anySuffixT, delete, fixedPoint, inlinesToText, intersectOrd, parseURIReferenceT, printGreenIO, tshow, uriHostT, uriPathT)
import WikipediaURL (canonicalWikipediaURL, escapeWikiArticleTitle)

import qualified Config.Interwiki as C (quoteOverrides, redirectDB, testCases)

-- Fixing links to nonexistent articles, in batches:
--
-- 1. Find them: `redirect-checker.py` lists every Wikipedia link whose article does not exist (`--wikipedia`, run by every full sync).
-- 2. If the link itself is wrong, fix it. A possessive or quoted name in a pasted URL ('/wiki/Ryu_Murakami's') should be `!W`, which strips them.
-- 3. Otherwise, add 'Title<TAB>Target#Section' to `Config/Interwiki.tsv`, preferring the most specific section which discusses the topic; if
--    Wikipedia has nothing suitable, the target can be any URL. That fixes our links immediately, whatever Wikipedia does.
-- 4. If other people would plausibly look up that title too, add the redirect to Wikipedia as well. `wikipedia_redirects.py --open` checks each
--    proposed redirect (title still unused; target & section exist) & opens its edit page in Firefox, prefilled with the redirect & its category
--    templates. An LLM can do everything up to there; a human reviews & saves each tab. Do not save a redirect which it warns is 'not mentioned
--    in the target' unless the reader would still understand why they were sent there: editors delete those.

-- if there is an English WP article, is it a disambiguation page? (we generally want to avoid linking to those)
-- use curl to call the WP API and (to avoid complicated JSON processing overhead) simply look for the fixed string '"type":"disambiguation"', and return Just True/False.
-- While if there is apparently no article at all, return `Nothing` (as callers may need to treat non-existent WP articles differently from disambig WP articles).
-- Bash shell equivalent: `API_RESPONSE=$(curl --silent "https://en.wikipedia.org/api/rest_v1/page/summary/$(basename "$URL")"); if [[ $API_RESPONSE == *'"type":"disambiguation"'* ]]; then echo "Warning: $URL is a disambiguation page."`
isWPDisambig :: T.Text -> IO (Maybe Bool)
isWPDisambig ""          = error "Interwiki.isWPDisambig: called with an empty string! This should never happen."
isWPDisambig articleName = do
  let encodedArticleName = escapeWikiArticleTitle articleName
  let url = "https://en.wikipedia.org/api/rest_v1/page/summary/" `T.append` encodedArticleName `T.append` "?redirect=true"
  request0 <- parseRequest (T.unpack url) -- OK: http-client parses a `String`
  let request = addRequestHeader hUserAgent "gwern.net interwiki checker (+https://gwern.net/; mailto:gwern@gwern.net)"
              $ addRequestHeader hAccept     "application/json"
                request0
  result <- catch (Right <$> httpLBS request) handleException :: IO (Either String (Response U.ByteString))
  case result of
    Left _ -> return Nothing  -- On any exception, ignore error message & return Nothing
    Right response -> return $
      let code = getResponseStatusCode response
          responseBody = U.toString $ getResponseBody response
      in if code == 404
           then Nothing
           else Just ("\"type\":\"disambiguation\"" `isInfixOf` responseBody)

-- verify that a WP article exists at the argument URL (not name/title), by checking for a 404 error.
-- If the first argument is `True`, a missing article (404) prints a warning: for links, which ought to exist. Use `False` when merely
-- guessing at an article (eg. from an author's name), where a 404 is the usual answer & not an error.
-- Any other failure (network error, rate-limiting) is always printed, as it does not mean that there is no article.
-- (To convert a string to a Wikipedia URL, use `toWikipediaEnURL`.)
--
-- WP uses standard 404 errors:
-- $ curl --head 'https://en.wikipedia.org/wiki/George_Washington_XYZ'
-- HTTP/2 404 / date: Sat, 26 Oct 2024 16:54:11 GMT / ...
--
-- For reference, the WP API JSON response for an article which doesn't exist looks like this:
-- $ curl 'https://en.wikipedia.org/api/rest_v1/page/summary/George_Washington_XYZ'
-- {"type":"https://mediawiki.org/wiki/HyperSwitch/errors/not_found","title":"Not found.","method":"get","detail":"Page or revision not found.","uri":"/en.wikipedia.org/v1/page/summary/George_Washington_XYZ"}
-- As opposed to:
-- $ curl 'https://en.wikipedia.org/api/rest_v1/page/summary/George_Washington'
-- {"type":"standard","title":"George Washington", ... }
isWPArticle :: Bool -> T.Text -> IO Bool
isWPArticle _ ""  = error "Interwiki.isWPArticle: called with an empty string! This should never happen."
isWPArticle verbosep url = do
    request0 <- parseRequest (T.unpack ("HEAD " <> url)) -- OK: http-client parses a `String`
    let request = addRequestHeader hUserAgent "gwern.net interwiki checker (+https://gwern.net/; mailto:gwern@gwern.net)" request0
    result  <- catch (Right <$> httpLBS request) handleExceptionIO :: IO (Either String (Response U.ByteString))
    case result of
        Left err       -> putStrLn ("Warning (Interwiki.isWPArticle): HTTP error when checking Wikipedia article URL: " ++ err) >> return False
        Right response -> case getResponseStatusCode response of
              code | code >= 200 && code < 300 -> return True
              404 -> when verbosep (TIO.putStrLn ("Warning (Interwiki.isWPArticle): Wikipedia article does not exist (404 error): " <> url)) >> return False
              code -> TIO.putStrLn ("Warning (Interwiki.isWPArticle): unexpected HTTP status " <> tshow code <> " for " <> url) >> return False
  where
    handleExceptionIO :: SomeException -> IO (Either String a)
    handleExceptionIO e = return $ Left $ show e

-- Exception handler for all exceptions
handleException :: SomeException -> IO (Either String (Response U.ByteString))
handleException _ = return $ Left "An exception occurred"

toWikipediaEnURL :: T.Text -> T.Text
toWikipediaEnURL title = "https://en.wikipedia.org/wiki/" `T.append` escapeWikiArticleTitle title
toWikipediaEnURLSearch :: T.Text -> T.Text
toWikipediaEnURLSearch ""    = error "Interwiki.toWikipediaEnURLSearch: called with an empty string! This should never happen."
toWikipediaEnURLSearch title = "https://en.wikipedia.org/w/index.php?fulltext=1&search=" `T.append` escapeWikiArticleTitle title

-- (`escapeWikiArticleTitle` lives in `WikipediaURL`, with `canonicalWikipediaURL` which puts every Wikipedia URL into its spelling.)

-- INTERWIKI PLUGIN
-- This is a simplification of the original interwiki plugin I wrote for Gitit: <https://github.com/jgm/gitit/blob/master/plugins/Interwiki.hs>
-- It's more or less the same thing, but the interwiki mapping is cut down to only the ones I use, and it avoids a dependency on Gitit.

-- wrap `convertInterwikiLinksInline` with its document-level context for error-reporting purposes. It is too difficult to debug errors like empty links (eg. a `<a href="!W"></a>`) when you have no idea where they are located, and the empty link, almost by definition, has no information about itself & can be quite hard to search for (especially if it's generated or in an intermediate).
convertInterwikiLinks :: Pandoc -> Pandoc
convertInterwikiLinks doc = walk (convertInterwikiLinksInline doc) doc

convertInterwikiLinksInline :: Pandoc -> Inline -> Inline
convertInterwikiLinksInline doc x@(Link _ []           _) = error $ "Link error (Interwiki.convertInterwikiLinksInline): no anchor text‽ " ++ show x ++ " :\n" ++ show doc
convertInterwikiLinksInline _ x@(Link _ _ ("", _))        = x
convertInterwikiLinksInline _ x@(Link (ident, classes, kvs) ref (pasted, article))
  | not (T.null article) && T.head article == ' ' = error $ "Link error (convertInterwikiLinksInline): tooltip malformed with excess whitespace? " ++ show x
  | T.head interwiki == '!' = if article/="" && isInflationURL article then error $ "Interwiki.convertInterwikiLinksInline called with accidental inflation-adjustment amount instead? " ++ show x else
        case M.lookup (T.tail interwiki) interwikiMap of
                Just url  ->
                  let targetArticle = if article=="" then wpURLRewrites (inlinesToText ref) else article
                      targetURLRaw = url `interwikiurlRaw` targetArticle
                      targetURL = url `interwikiurl` targetArticle
                      attr' = (ident,
                                nubOrd (wpPopupClasses targetURL ++ classes),
                                kvs)
                      converted = Link attr' ref (targetURL, "") -- tooltip is now handled by LinkMetadata.hs
                      -- Redundancy is checked before redirect rewrites. `redirectDB` deliberately
                      -- canonicalizes shortcuts, plurals, disambiguators, and historical revisions
                      -- for backlinks/search, so a shared final URL does not imply redundant source.
                      redundantTitle = case simpleInterwikiAnchorText ref of
                          Just refText ->
                            let inferredArticle = wpURLRewrites refText
                                inferredURLRaw = url `interwikiurlRaw` inferredArticle
                            in article /= "" && not (T.null refText) &&
                               (article == refText || targetURLRaw == inferredURLRaw)
                          Nothing -> False
                      warnings =
                        [ "Warning (Interwiki.convertInterwikiLinksInline): mismatched parentheses in interwiki article title? " <> tshow x
                        | not (balancedParentheses targetArticle)
                        ] ++ -- (a list of messages)
                        [ "Warning (Interwiki.convertInterwikiLinksInline): redundant interwiki title duplicates simple link text or pre-redirect inferred target; delete the explicit title? " <> tshow x
                        | redundantTitle                        ]
                        -- TODO (2026-05-30): someday, when the entire Gwern.net corpus is clean, we can convert this to a fatal error
                  in if null warnings then converted else printGreenIO (T.intercalate "\n" warnings) converted
                Nothing -> error $ "Attempted to use an interwiki link with no defined interwiki: " ++ show x
  | otherwise = let classes' = nubOrd (wpPopupClasses interwiki ++ classes) in
         if ".wikipedia.org/wiki/" `T.isInfixOf` interwiki || ".wikipedia.org/w/index.php" `T.isInfixOf` interwiki then
           Link (ident, classes', kvs) ref (wpURLRedirectRewrites (canonicalWikipediaURL interwiki), article) -- a pasted URL: into the `!W` spelling
              else if not (null (invisibleCharacters interwiki)) then error $ "Link error (Interwiki.convertInterwikiLinksInline): invisible characters " ++ show (invisibleCharacters interwiki) ++ " in the URL (a zero-width space, word joiner, soft hyphen… which leaked in from the text?): " ++ show x
              else Link (ident, classes, kvs) ref (videoFirst (stripTracking (canonicalEscapes interwiki)), article) -- unchanged, but for the spelling of its escapes, any tracking parameters, & the order of a YouTube URL's (so that it matches its GTX key)
  where
    interwiki = deduplicateURL pasted
    interwikiurlRaw, interwikiurl :: T.Text -> T.Text -> T.Text
    -- normalize links; MediaWiki requires first letter to be capitalized, and prefers '_' to ' '/'%20' for whitespace
    interwikiurlRaw "" _ = error $ "Interwiki.interwikiurlRaw called with an empty URL; original argument to parent function was: " ++ show x
    interwikiurlRaw _ "" = error $ "Interwiki.interwikiurlRaw called with an empty argument; original argument to parent function was: " ++ show x
    interwikiurlRaw u a = let a' = if ".wikipedia.org/wiki/" `T.isInfixOf` u then T.toUpper (T.take 1 a) `T.append` T.tail a else a
                          in u `T.append` escapeWikiArticleTitle a'
    interwikiurl u a = fixedPoint wpURLRedirectRewrites $ interwikiurlRaw u a
convertInterwikiLinksInline _ x = x

simpleInterwikiAnchorText :: [Inline] -> Maybe T.Text
simpleInterwikiAnchorText xs = T.concat <$> mapM go xs
  where
    go (Str s)       = Just s
    go Space         = Just " "
    go SoftBreak     = Just " "
    go LineBreak     = Just " "
    go (Emph xs')    = simpleInterwikiAnchorText xs'
    go (Strong xs')  = simpleInterwikiAnchorText xs'
    go (Underline xs') = simpleInterwikiAnchorText xs'
    go (Strikeout xs') = simpleInterwikiAnchorText xs'
    go (SmallCaps xs') = simpleInterwikiAnchorText xs'
    go (Quoted _ xs')  = simpleInterwikiAnchorText xs'
    go (Cite _ xs')    = simpleInterwikiAnchorText xs'
    go _             = Nothing

balancedParentheses :: T.Text -> Bool
balancedParentheses = go (0 :: Int)
  where
    go depth t = case T.uncons t of
      Nothing      -> depth == 0
      Just (c, cs)
        | c == '('  -> go (depth + 1) cs
        | c == ')'  -> depth > 0 && go (depth - 1) cs
        | otherwise -> go depth cs


-- special case rewrites: for example, automatically rewrite anchor texts ending in "'s" to delete it (eg. "George Washington's" to "George Washington") if it is not a special-case where that is part of the official name (eg. "Antoine's"). This makes writing much easier because you can simply write '[George Washington's](!W) first act as president was' instead of ''[George Washington's](!W "George Washington") first act...'. This sort of possessive rewriting gets especially annoying in long runs of "$CREATOR's $MEDIA" like in reviews.
wpURLRewrites :: T.Text -> T.Text
wpURLRewrites ref
  | ref == ""                                          = error "Interwiki.wpURLRewrites called with empty string; this should never happen."
  | "**" `T.isPrefixOf` ref                            = error "Interwiki.wpURLRewrites called with what looks like mistaken bolding/<strong> (a prefixed '**'); this should never happen and needs to be fixed in-place (it cannot be repaired by ignoring the '**' because the original formatting will still be broken)."
  | ref `elem` overrides'                              = ref
  | "'s" `T.isSuffixOf` ref || "’s" `T.isSuffixOf` ref = T.init $ T.init ref
  -- WP seems to not permit double or single quotation marks at the beginning of article titles, so we don't have to worry about whitelisting; any leading quotation mark means to strip the surrounding pair
  | anyPrefixT ref ["\"", "'", "‘", "’", "“", "”"]     = T.tail $ T.init ref
  | anySuffixT ref ["\"", "'", "‘", "’", "“", "”"]     = T.init ref
  | otherwise                                          = ref
    where overrides' = C.quoteOverrides ++ map (T.replace "'" "‘") C.quoteOverrides ++ map (T.replace "'" "’") C.quoteOverrides

-- Redirect rules match the source page, ignoring its fragment. Preserve the
-- list's first-match precedence if rules share a page, and build the index once.
wpRedirectsByPage :: M.Map T.Text T.Text
wpRedirectsByPage = M.fromListWith (\_ earlier -> earlier)
  [(dropFragment source, target) | (source, target) <- redirectDBCanonical]

-- `C.redirectDB` in the spelling which links are canonicalized to (`WikipediaURL`), & so looked up in: keys which differ
-- only in spelling are 1 key here, & a cycle may only show up here.
redirectDBCanonical :: [(T.Text, T.Text)]
redirectDBCanonical = [(canonicalWikipediaURL source, canonicalWikipediaURL target) | (source, target) <- C.redirectDB]

wpURLRedirectRewrites :: T.Text -> T.Text
wpURLRedirectRewrites "" = error "Interwiki.wpURLRedirectRewrites: called with an empty string! This should never happen."
wpURLRedirectRewrites url =
  let (page, fragment) = splitFragment url
  in case M.lookup page wpRedirectsByPage of
       Nothing -> url
       Just target
         | T.null fragment -> target
         | otherwise       -> dropFragment target <> fragment

interwikiTestSuite :: [(Inline, Inline, Inline)]
interwikiTestSuite = let redirectsCircular = map fst C.redirectDB `intersectOrd` map snd C.redirectDB
                         redirectsDuplicate = nubOrd (map fst C.redirectDB) /= map fst C.redirectDB
  in if not (null redirectsCircular) then error ("Interwiki.hs: circular redirects detected: " ++ show redirectsCircular)
     else if redirectsDuplicate then error "Interwiki.hs: duplicate redirects detected (in either original or destination)"
  else
            map (\(a,b) -> (a, convertInterwikiLinksInline undefined a, b)) (filter (\(link1, link2) -> convertInterwikiLinksInline undefined link1 /= link2) C.testCases)

interwikiCycleTestSuite :: [(T.Text, T.Text)]
interwikiCycleTestSuite = if null (isCycleLess redirectDBCanonical) then [] else findCycles redirectDBCanonical

-- Set link-live/link-live-not classes on a WP link depending on its namespace. As the quality of WP API annotations, and the possibility of iframe popups, varies across WP namespaces, we can't simply set them universally.
--
-- A WP link may be to non-article sets of pages, or namespaces (https://en.wikipedia.org/wiki/Wikipedia:Namespace): `Talk`, `User`, `File`, `Wikipedia` etc. eg. 'https://en.wikipedia.org/wiki/File:Energy_density.svg' . Note that we need to match on the colon separator, we can't just match the namespace prefix, because the prefixes are not unique without it, eg. 'https://en.wikipedia.org/wiki/Image_segmentation' is *not* in the `Image` namespace—because images have a colon, and so they would be `Image:...`. It may also be to another language's Wikipedia, eg. <https://it.wikipedia.org/wiki/Liber_Figurarum>.
-- So just checking for 'en.wikipedia.org/wiki/' prefix is not enough.
--
-- This is important because we can request Articles through the API and display them as a WP popup, but for other namespaces it would be meaningless (what is the contents of [[Special:Random]]? Or [[Special:BookSources/0-123-456-7]]?). These can only be done as live link popups (if at all, we can't for Special:).
wpPopupClasses :: T.Text -> [T.Text]
wpPopupClasses "" = error "Interwiki.wpPopupClasses: called with an empty string! This should never happen."
wpPopupClasses u = case parseURIReferenceT u of
                        Nothing -> []
                        Just uri -> case uriHostT uri of
                          Nothing -> []
                          Just domain    -> let article = uriPathT uri
                                            in
                                             if not ("wikipedia.org" `T.isSuffixOf` domain) && "http" `T.isPrefixOf` u then [] else
                                                        let u' = T.takeWhile (/= ':') $ delete "/wiki/" article in
                                                          (if u' `elem` apiNamespacesNo || "Signpost" `T.isInfixOf` article -- specialcase: Signpost articles apparently break popups with very strange HTML
                                                            then ["content-transform-not"] else []) ++
                                                           (if u' `elem` linkliveNamespacesNo then ["link-live-not"] else ["link-live"])

isWPAPI :: T.Text -> Bool
isWPAPI url = "content-transform-not" `notElem` wpPopupClasses url

-- WP namespaces which are known to not return a useful annotation from the API; Special: does not (eg. Special:Random, or, common in article popups, Special:BookSources for ISBNs) and returns nothing while Category: returns something which is useless (just the category title!), but surprisingly, most others return something useful (eg. even Talk pages like <https://en.wikipedia.org/api/rest_v1/page/mobile-sections/Talk:Small_caps> do).
-- WARNING: I have not checked the full list of namespaces carefully so some of the odder namespaces are probably also bad.
apiNamespacesNo :: [T.Text]
apiNamespacesNo = ["Category", "File", "Special", "/w/index.php"]

-- A separate question from API annotations is whether a namespace permits live popups, or if it sets X-FRAME headers. Thus far, only Special: appears to block embeddings (probably for security reasons, as there is a lot of MediaWiki functionality gatewayed behind Special: URLs, while the other namespaces should be harder to abuse).
linkliveNamespacesNo :: [T.Text]
linkliveNamespacesNo = ["Special", "/w/index.php"]

-- nonArticleNamespace :: [T.Text]
-- nonArticleNamespace = ["Talk", "User", "User_talk", "Wikipedia", "Wikipedia_talk", "File", "File_talk", "MediaWiki", "MediaWiki_talk", "Template", "Template_talk", "Help", "Help_talk", "Category", "Category_talk", "Portal", "Portal_talk", "Draft", "Draft_talk", "TimedText", "TimedText_talk", "Module", "Module_talk", "Gadget", "Gadget_talk", "Gadget definition", "Gadget definition_talk", "Special", "Media"]

-- | Large table of constants; this is a mapping from shortcuts to a URL. The URL can be used by
--   appending to it the article name (suitably URL-escaped, of course).
-- If updated: add the link ID hash of the raw untranslated shortcut to the link ID blacklist; check for a link-icon for the new domain; and check live-links.
interwikiMap :: M.Map T.Text T.Text
interwikiMap = M.fromList $ wpInterwikiMap ++ customInterwikiMap
wpInterwikiMap, customInterwikiMap :: [(T.Text, T.Text)]
customInterwikiMap = [("Hackage", "https://hackage.haskell.org/package/"),
                      ("Hawiki", "https://wiki.haskell.org/"),
                      ("Hoogle", "https://hoogle.haskell.org/?hoogle="),
                      -- shortcuts
                      ("W", "https://en.wikipedia.org/wiki/"),
                      ("WP", "https://en.wikipedia.org/wiki/")]
wpInterwikiMap = [("Wikipedia", "https://en.wikipedia.org/wiki/"),
                  ("Wikiquote", "https://en.wikiquote.org/wiki/"),
                  ("Wiktionary", "https://en.wiktionary.org/wiki/")]
