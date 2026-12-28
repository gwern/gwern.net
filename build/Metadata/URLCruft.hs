{-# LANGUAGE OverloadedStrings #-}
{- Metadata.URLCruft: delete tracking parameters ('?utm_source=…', '&gclid=…') from URLs, & put a YouTube video's ID first.

Their values are unique to each click or visitor, so `sync.sh`'s literal cruft rules ('?usp=sharing') cannot match them, & each
variant would be another key for the same page. Like `WikipediaURL`, this is applied (as `canonicalURL`) wherever a key gets its
spelling: `Metadata.LinkKey`, by which the databases are looked up, compiled links (`Interwiki`), the GTX writers (`GTX`) & the exact editor (`Metadata.Edit`); `checkMetadata` reports
leftovers in the hand-edited databases, & </static/build/strip-tracking.hs> cleans the sources.

Only parameters which never select content are listed: 's', 't', 'source', 'ref' etc. are real arguments on many sites, so they
are deleted only on a specific host or with a specific value, or not at all. (Not cruft, despite
appearances: 'context=' selects the PDF on Digital Commons sites, & '*_access_token=' is a gift link.) -}
module Metadata.URLCruft (canonicalURL, canonicalURLTestCases, deduplicateURL, stripTracking, stripTrackingTestCases, videoFirst) where

import Data.Char (isAsciiLower, isDigit, isHexDigit)
import qualified Data.Text as T (all, breakOn, concat, drop, dropWhile, elem, isPrefixOf, isSuffixOf, length, null, splitAt, stripPrefix, takeWhile, toLower,
                                 Text)

import Metadata.URLEscape (canonicalEscapes)
import URLParts (splitURL, URLParts(URLParts))
import WikipediaURL (canonicalWikipediaURL)

-- | The one spelling of any URL used as a key.
canonicalURL :: T.Text -> T.Text
-- Check the origin after spelling the host canonically, before stripping remote tracking fields.
canonicalURL = canonicalWikipediaURL . videoFirst . stripTracking . siteLocal . canonicalEscapes . deduplicateURL

-- | A link to this site is keyed by its site path, however it was spelled: the newsletters (mailed off-site) link
-- absolutely, & 'https://gwern.net/foo' would otherwise be a second, empty record shadowing '/foo' (#26).
siteLocal :: T.Text -> T.Text
siteLocal url = case [rest | prefix <- ["https://gwern.net", "http://gwern.net"], Just rest <- [T.stripPrefix prefix url]] of
  rest:_ | T.null rest             -> "/"
         | "/" `T.isPrefixOf` rest -> rest
         | "#" `T.isPrefixOf` rest || "?" `T.isPrefixOf` rest -> "/" <> rest
  _ -> url -- (another host which merely begins the same way: 'https://gwern.net.example.com/')

-- | An accidental double paste. Compare the complete input before splitting
-- off tracking parameters, fragments, or a local prefix. A nested URL alone
-- (such as an archive snapshot) is no evidence of duplication.
deduplicateURL :: T.Text -> T.Text
deduplicateURL url
  | even n, first == second
  , T.toLower scheme `elem` ["http", "https"]
  , not (T.null (T.drop 1 rest)) = deduplicateURL first
  | otherwise = url
  where n = T.length url
        (first, second) = T.splitAt (n `div` 2) url
        (scheme, rest) = T.breakOn ":" first

trackingPrefixes, trackingNames :: [T.Text]
trackingPrefixes = ["utm_", "mtm_", "hsa_", "guce_", "__cf_chl_"]
trackingNames    = [ "pk_campaign", "pk_kwd", "pk_source", "pk_medium", "pk_content", "oly_anon_id", "oly_enc_id"
                   , "fbclid", "gclid", "gclsrc", "gbraid", "wbraid", "gad_source", "dclid", "msclkid", "yclid", "twclid", "ttclid"
                   , "igshid", "igsh", "srsltid", "mc_cid", "mc_eid", "mkt_tok", "_hsenc", "_hsmi", "hss_channel", "vero_id"
                   , "ref_src", "ref_url", "guccounter", "wt_mc", "__twitter_impression", "triedRedirect"
                   , "_ga", "_gl", "int_campaign", "WT.mc_id", "WT.ec_id", "CMP", "cmpid", "hpid", "postshare", "nlid", "spref", "mabReward"
                   , "fb_comment_id", "fb_action_ids", "redirectedFrom", "rfr_dat", "_returnURL", "cookieSet", "papetoc" ]

isTracking :: T.Text -> T.Text -> T.Text -> T.Text -> Bool
isTracking host path name value =
  any (`T.isPrefixOf` name) trackingPrefixes || name `elem` trackingNames ||
  (name == "nk" && T.length (T.takeWhile isHexDigit value) == 32) || -- News Corp Australia
  (name == "sid" && T.length value == 32 && T.all isHexDigit value) || -- phpBB session (but Slashdot's 'sid=2950461' is a story)
  (name == "gi" && T.length value == 12 && T.all isHexDigit value) || -- Medium, & its custom domains
  (name == "ref" && value `elem` ["rss", "readnext", "search_posts"]) ||
  (name == "mbid" && on ["newyorker.com", "wired.com", "vanityfair.com"]) ||
  (name == "usp" && value /= "pp_url" && on ["docs.google.com", "drive.google.com"]) || -- 'pp_url': a pre-filled form
  (name == "pp" && on ["youtube.com", "youtu.be"]) ||
  (name `elem` ["hl", "oi", "alert_preview_top_rm"] && "scholar.google." `T.isPrefixOf` host) || -- every country: 'scholar.google.co.uk'
  (name == "m" && value == "1" && on ["blogspot.com"]) || -- mobile version
  (name == "src" && ((value == "typd" && on ["x.com", "twitter.com"]) || (value == "usn_tw" && on ["usnews.com"]))) ||
  (name == "si" && on ["youtube.com", "youtu.be", "spotify.com"]) ||
  (name `elem` ["smid", "smtyp", "_r", "campaign_id"] && on ["nytimes.com"]) || -- not 'unlocked_article_code': gift links need it
  -- Substack: the referrer's ID ('r=17hw9h'), newsletter-email IDs, & a JWT which logs in as the email's recipient. Blogs on custom
  -- domains cannot be known by their host, but posts are always at '/p/$SLUG'. ('r' is a real argument elsewhere: 'dmitry.gr/?r=…'.)
  ((on ["substack.com"] || "/p/" `T.isPrefixOf` path) &&
    ((name == "r" && T.length value <= 8 && T.all (\c -> isDigit c || isAsciiLower c) value) || (name == "token" && "eyJ" `T.isPrefixOf` value) ||
     name `elem` ["publication_id", "post_id", "isFreemail", "showWelcomeOnShare", "hide_intro_popup"])) ||
  (on ["x.com", "twitter.com"] && ((name == "s" && T.all isDigit value) || (name == "t" && T.length value == 22)))
  where on = any (\domain -> host == domain || ("." <> domain) `T.isSuffixOf` host)

-- a rewritten archive URL is a different snapshot, or none:
archiveHosts :: [T.Text]
archiveHosts = ["web.archive.org", "archive.today", "archive.is", "archive.ph", "archive.md", "archive.li", "archive.fo", "archive.vn", "www.webcitation.org"]

-- | Delete the tracking parameters of a HTTP(S) URL, with either '&' or (in raw HTML) '&amp;' separators. Everything else,
-- including the order of the other parameters, is unchanged. Idempotent.
stripTracking :: T.Text -> T.Text
stripTracking url
  | T.null query || host `elem` archiveHosts || length kept == length parameters = url
  | otherwise = base <> joinQuery kept <> fragment
  where URLParts base query fragment = splitURL url
        (host, path)      = case (T.stripPrefix "https://" base, T.stripPrefix "http://" base) of
                              (Just rest, _) -> hostPath rest
                              (_, Just rest) -> hostPath rest
                              _              -> ("web.archive.org", "") -- not an external URL: leave it alone
        hostPath rest     = (T.takeWhile (not . (`T.elem` "/:")) rest, T.dropWhile (/= '/') rest)
        parameters        = splitQuery (T.drop 1 query)
        kept              = filter (not . tracking . snd) parameters
        tracking p        = let (name, value) = T.breakOn "=" p in not (T.null value) && isTracking host path name (T.drop 1 value)

-- | 'watch?t=60&v=ID' is the page 'watch?v=ID&t=60': as 2 keys, it would be 2 records with 1 link ID. Idempotent.
videoFirst :: T.Text -> T.Text
videoFirst url
  | base `elem` [scheme <> host <> "youtube.com/watch" | scheme <- ["https://", "http://"], host <- ["www.", "m.", ""]]
  , (before@(_:_), video : after) <- break ("v=" `T.isPrefixOf`) parameters
  = base <> joinQuery (zip separators (video : before ++ after)) <> fragment
  | otherwise = url
  where URLParts base query fragment = splitURL url
        (separators, parameters) = unzip (splitQuery (T.drop 1 query))

-- | Each parameter of a query, with the separator before it ('&' or '&amp;'; the first has none).
splitQuery :: T.Text -> [(T.Text, T.Text)]
splitQuery = split ""
  where split separator s = let (p, rest) = T.breakOn "&" s in (separator, p) :
                              case (T.null rest, T.stripPrefix "&amp;" rest) of
                                (True, _)       -> []
                                (_, Just rest') -> split "&amp;" rest'
                                _               -> split "&" (T.drop 1 rest)

joinQuery :: [(T.Text, T.Text)] -> T.Text
joinQuery []            = ""
joinQuery ((_, p) : ps) = T.concat ("?" : p : concatMap (\(separator, p') -> [separator, p']) ps)

-- | `(input, expected)`: run by `Test.testAll`.
stripTrackingTestCases :: [(T.Text, T.Text)]
stripTrackingTestCases =
  [ ("https://www.example.com.au/story/1?nk=0123456789abcdef0123456789abcdef-1668737201", "https://www.example.com.au/story/1")
  , ("https://a.com/b?utm_source=x&id=3&utm_medium=y#c", "https://a.com/b?id=3#c")
  , ("https://a.com/b?id=3&amp;gclid=Cj0&amp;p=2",       "https://a.com/b?id=3&amp;p=2")
  , ("https://a.com/b?fbclid=Iw#frag",                   "https://a.com/b#frag")
  , ("https://www.youtube.com/watch?si=vO4haWJFLULFIN1Q&amp;t=3510&amp;v=s_X", "https://www.youtube.com/watch?t=3510&amp;v=s_X")
  , ("https://youtu.be/s_X?si=vO4h",                     "https://youtu.be/s_X")
  , ("https://scholar.google.com/citations?user=GNlSCo0AAAAJ&hl=en&oi=ao", "https://scholar.google.com/citations?user=GNlSCo0AAAAJ")
  , ("https://scholar.google.co.uk/citations?hl=en&user=dg7wnfAAAAAJ&view_op=list_works&sortby=pubdate", "https://scholar.google.co.uk/citations?user=dg7wnfAAAAAJ&view_op=list_works&sortby=pubdate")
  , ("https://x.com/a/status/1?s=20&t=abcdefghijklmnopqrstuv", "https://x.com/a/status/1")
  , ("https://x.com/search?q=foo&src=typd",              "https://x.com/search?q=foo")
  , ("https://www.nytimes.com/2012/a.html?_r=1&pagewanted=all", "https://www.nytimes.com/2012/a.html?pagewanted=all")
  , ("https://forum.com/viewtopic.php?t=5&sid=901932e26762e96a3047c2cb3e69ef7e", "https://forum.com/viewtopic.php?t=5")
  , ("https://a.blogspot.com/2010/01/b.html?m=1",        "https://a.blogspot.com/2010/01/b.html")
  , ("https://a.substack.com/p/b?r=17hw9h",              "https://a.substack.com/p/b")
  , ("https://www.a.com/p/b?publication_id=1&post_id=2&isFreemail=true&r=17hw9h&token=eyJ1c2VyX2lkIjo#c", "https://www.a.com/p/b#c") -- Substack on a custom domain
  , ("https://substack.com/@a/note/c-1?r=17hw9h",        "https://substack.com/@a/note/c-1")
  ] ++ map (\u -> (u, u))
  [ "https://web.archive.org/web/2020/https://a.com/b?utm_source=x"
  , "https://a.com/search?q=utm_source&nk=5&si=3&s=20"
  , "https://forum.com/showthread.php?t=23715"
  , "https://netflix.com/a?s=20" -- not a subdomain of 'x.com'
  , "https://digitalcommons.mtu.edu/cgi/viewcontent.cgi?article=1&context=etds"
  , "https://science.slashdot.org/comments.pl?sid=2950461&cid=40516087"
  , "https://docs.google.com/forms/d/e/x/viewform?usp=pp_url&entry.1=a"
  , "https://apenwarr.ca/log/?m=1"
  , "https://dmitry.gr/?r=05.Projects&proj=35.%20Linux4004"
  , "https://c.tieba.baidu.com/p/6042175968?pid=124199740844"
  , "https://www.nytimes.com/a.html?unlocked_article_code=1.x"
  , "https://a.com/b?"
  , "https://a.com/b?c&&d"
  , "/doc/a.pdf?utm_source=x"
  ]

-- The full key normalizer must handle a second paste before any lossy rewrite.
canonicalURLTestCases :: [(T.Text, T.Text)]
canonicalURLTestCases =
  [ ("http:foohttp:foo", "http:foo")
  , ("https://a.org/ahttps://a.org/a", "https://a.org/a")
  , ("HTTP://a/xHTTP://a/x", "http://a/x")
  , ("https://x/文#phttps://x/文#p", "https://x/文#p")
  , ("https://x/a?utm_source=t&n=1#phttps://x/a?utm_source=t&n=1#p", "https://x/a?n=1#p")
  , ("https://x/https://x/https://x/https://x/", "https://x/")
  , ("https://en.wikipedia.org/wiki/foohttps://en.wikipedia.org/wiki/foo", "https://en.wikipedia.org/wiki/Foo")
  , ("https://gwern.net/doc/foo.pdf#page=2", "/doc/foo.pdf#page=2")
  , ("https://www.cs.cmu.edu/%7Eafyshe/a.pdf?utm%5Fsource=x&n=caf%C3%A9", "https://www.cs.cmu.edu/~afyshe/a.pdf?n=café") -- one spelling of the escapes (`Metadata.URLEscape`), before the cruft is matched
  , ("http://gwern.net/gpt-3", "/gpt-3")
  , ("https://gwern.net", "/")
  , ("https://gwern.net#top", "/#top")
  , ("HTTPS://GWERN.NET/Foo", "/Foo")
  , ("https://gwern%2Enet/Foo?utm_source=local#x", "/Foo?utm_source=local#x")
  , ("https://gwern.net.example.com/x", "https://gwern.net.example.com/x")
  , ("https://www.youtube.com/watch?t=60&v=_QC48pBlA98", "https://www.youtube.com/watch?v=_QC48pBlA98&t=60")
  , ("https://youtube.com/watch?list=PL1&amp;v=s_X&index=2#c", "https://youtube.com/watch?v=s_X&amp;list=PL1&index=2#c")
  , ("https://www.youtube.com/watch?si=vO4h&t=3510&v=s_X", "https://www.youtube.com/watch?v=s_X&t=3510")
  ] ++ map (\u -> (u,u))
  [ "https://web.archive.org/web/20210101/https://a.org/"
  , "https://x/?next=https://x/"
  , "https://www.youtube.com/watch?v=s_X&t=60"
  , "https://www.youtube.com/watch?list=PL1"
  , "https://www.youtube.com/results?t=60&v=s_X"
  , "https://web.archive.org/web/2020/https://www.youtube.com/watch?t=60&v=s_X"
  , "https://a.com/watch?t=60&v=s_X"
  , "https://x/ahttps://x/b"
  , "https://x/ahttps://x/a#keep"
  , "https://x/ahttps://x/a?keep=1"
  , "https://x/ahttps://x/a/"
  , "mailto:amailto:a", "/doc/a/doc/a", "https:https:", ""
  ]
