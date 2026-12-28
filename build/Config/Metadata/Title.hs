{-# OPTIONS_GHC -O0 #-}
{-# LANGUAGE OverloadedStrings #-}
module Config.Metadata.Title (badStringPatterns, badStrings, stringDelete, stringReplace, titleRewrites, titleRewriteTestCases, titleSkipExtensions,
                              titleSkipHosts, titleSkipTestCases) where

import qualified Data.Text as T (Text)

import Unique (isUniqueKeys)
import Utils (setLike)

badStringPatterns, badStrings :: [T.Text]
badStringPatterns = setLike ["Redirecting to ", "404 ", "Page Unavailable", "Page not found", "Page Not Found", "CAPTCHA Challenge", "s shortform feed", "Item not found", "Access forbidden", "nicht gefunden", "Pagina non trovata", "User not found", "- Not Found", "Page unavailable"]

-- Testing: unique keys
stringReplace :: [(T.Text,T.Text)]
stringReplace = setLike [("  ", " ")
                , (" � ", " - ")
                , ("Â°", "°")
                , ("Â ", " ")
                , (" â\200\224 ", "—")
                , ("\128\200\231", "’")]

-- House-style spacing & punctuation of *titles*, applied (in list order) by `Metadata.Title.normalizeTitle` to every newly
-- scraped title, and again to every title cached in auto.gtx by `GTX.rewriteLinkMetadata`.
-- These are for titles only: in an *abstract*, a spaced hyphen or en-dash is often a minus sign or a range.
-- Testing: unique keys; `titleRewriteTestCases`
titleRewrites :: [(T.Text,T.Text)]
titleRewrites = isUniqueKeys [
                  ("([0-9]|[0-9] BC|[0-9] AD) +[–-] +([0-9])", "\\1–\\2") -- ranges: "(1923 – 2012)"; must precede the next rule
                , ("([ \160]+[–-][ \160]+|[ \160]*—[ \160]*)Asterisk( Magazine)?$", "") -- site suffix (asteriskmag.com): here rather than in `stringDelete`, so that it is also removed from cached titles, where the dash is already '—'
                , ("</?(font|FONT)( [^>]*)?>", "") -- obsolete presentational markup (after `Metadata.Title.fontToSmallcaps` has converted fake smallcaps)
                -- ordinals: abstracts & newly-typeset titles get this from `Config.Metadata.Format`, but already-cached titles do not:
                , ("([0-9])(st|nd|rd|th)([^[:alnum:]]|$)", "\\1<sup>\\2</sup>\\3")
                , (" +\\(([A-Z][A-Za-z&.]* )*Working Paper( Series)?,?( No\\.?| #)? *[0-9][0-9.–-]*\\)$", "") -- series suffix: "The Economics of Scale-Up (NBER Working Paper 23925)"
                , ("[ \160]+[–—-][ \160]+", "—") -- "Title – Site", "Title - Subtitle"
                , ("[ \160]+: +", ": ")   -- "The Creative Process : A Symposium"
                , (" +([,;]) +", "\\1 ")
                , ("\\. \\. \\.", "…")
                -- a ' ? ' before a lowercase word is not a question, but a dash which the website itself has lost to a bad
                -- character encoding conversion: "the 21st century ? the individual versus society"
                , ("([[:alnum:]>]) \\? ([a-z])", "\\1—\\2")
                , ("([[:alnum:]>’”)]) \\?( |$)", "\\1?\\2") -- French-style spacing: "Not Much More Than g ?"
                , (" et al\\.( |$)", " et al\\1")
                -- a space before a hyphenated suffix: publisher XML (eg. Crossref JATS) pretty-prints inline tags onto their own
                -- lines ("A surge of\n <i>p</i>\n -values"), so collapsing whitespace leaves "<em>p</em> -values" or "p -values".
                -- Deliberately narrow (after an inline tag, or a statistic's letter), because " -x" is legitimate elsewhere:
                -- command-line flags ("ls -l"), stylized names ("乱 -Ran").
                , ("(</em>|</i>|</sub>|</sup>) +-([[:alpha:]])", "\\1-\\2")
                , ("(^| )([pPtFzZ]) +-(values?|tests?|scores?|statistics?|hacking|curves?)( |$|[,:;.?)])", "\\1\\2-\\3\\4")
                ]

titleRewriteTestCases :: [(T.Text,T.Text)]
titleRewriteTestCases = setLike [
    ("Ancient And Modern Imperialism : The Earl Of Cromer", "Ancient And Modern Imperialism: The Earl Of Cromer")
  , ("Europe: T<font size=\"-1\">ORCH</font> to POINTBLANK", "Europe: <span class=\"smallcaps\">Torch</span> to POINTBLANK")
  , ("<font size=-1>NATO</font> and <font color=\"red\">Red</font> <font size=\"-1\">text</font>", "<span class=\"smallcaps\">nato</span> and Red text")
  , ("EC2 High Memory Update – New 18 TB and 24 TB Instances", "EC2 High Memory Update—New 18 TB and 24 TB Instances")
  , ("Artificial Intelligence - Part II", "Artificial Intelligence—Part II")
  , ("Foo - Bar – Baz : Quux", "Foo—Bar—Baz: Quux")
  , ("memorial site (1923 – 2012)", "memorial site (1923–2012)")
  , ("How Interest Rates Were Set, 2500 BC – 1000 AD", "How Interest Rates Were Set, 2500 BC–1000 AD")
  , ("the 21<sup>st</sup> century ? the individual versus society", "the 21<sup>st</sup> century—the individual versus society")
  , ("Not Much More Than <em>g</em> ? An Examination", "Not Much More Than <em>g</em>? An Examination")
  , ("creating life. . . It is a dream", "creating life… It is a dream")
  , ("Kurzban et al. on opportunity cost", "Kurzban et al on opportunity cost")
  , ("Reinterpretation of Jaeggi et al.", "Reinterpretation of Jaeggi et al")
  , ("A surge of <em>p</em> -values between 0.041 and 0.049 in recent decades", "A surge of <em>p</em>-values between 0.041 and 0.049 in recent decades")
  , ("A surge of p -values between 0.041 and 0.049", "A surge of p-values between 0.041 and 0.049")
  , ("Estimating <i>R</i><sub>0</sub> -based thresholds", "Estimating <i>R</i><sub>0</sub>-based thresholds")
  , ("How Scientists Learned to Treat the 20th Century’s Biggest Killer of Children - Asterisk", "How Scientists Learned to Treat the 20<sup>th</sup> Century’s Biggest Killer of Children")
  , ("Biggest Killer of Children—Asterisk", "Biggest Killer of Children")
  , ("evidential decision theory in the 17th century", "evidential decision theory in the 17<sup>th</sup> century")
  , ("Russian Lubki (18th–19th Century), May 1st", "Russian Lubki (18<sup>th</sup>–19<sup>th</sup> Century), May 1<sup>st</sup>")
  , ("The Economics of Scale-Up (NBER Working Paper 23925)", "The Economics of Scale-Up")
  , ("School Starting Age and Mental Health (CEPA Working Paper No. 15–08)", "School Starting Age and Mental Health")
  -- misdecoded UTF-8:
  , ("schedules in childrenâ€™s categorization", "schedules in children’s categorization")
  , ("ä¹± -Ran", "乱 -Ran")
  , ("Double Dynamo \226\128\147 Official Trailer", "Double Dynamo—Official Trailer")
  -- must not change:
  , ("Café Müller: £5–10, 2×2, Ægypt", "Café Müller: £5–10, 2×2, Ægypt")
  , ("夏への扉", "夏への扉")
  , ("The Footnote Asterisk: the 5thwave", "The Footnote Asterisk: the 5thwave")
  , ("The Non-Asterisk", "The Non-Asterisk")
  , ("Inefficiencies in Economics Working Papers (2021)", "Inefficiencies in Economics Working Papers (2021)")
  , ("Why `ls -l` is slow: p -adic numbers", "Why `ls -l` is slow: p -adic numbers")
  , ("Chess annotation symbols § ?! (Dubious move)", "Chess annotation symbols § ?! (Dubious move)")
  , ("02003-??? (? years): DNA Emulation", "02003-??? (? years): DNA Emulation")
  , ("‘Do Robots Increase Wealth Dispersion?’, Gomes et\160al\160\&2023", "‘Do Robots Increase Wealth Dispersion?’, Gomes et\160al\160\&2023")
  , ("Laura J. Bierut, M.D.", "Laura J. Bierut, M.D.")
  , ("GPT-3: 1821–1880, 10:30", "GPT-3: 1821–1880, 10:30")
  , ("The <code>sort --key</code> Trick", "The <code>sort --key</code> Trick")
  ]

-- Testing: unique list; we do not bother unit-testing these because they are often used as few-shot examples
-- in `/static/build/title-cleaner.py` instead, and shouldn't matter much.
badStrings = setLike ["", " ", "Quanta Magazine", "OSF", "CAIDA Resource Catalog", "Blogger", "Log in", "Stuff", "common.redirect_permanent.title", "Search", "search"
     , "404 Not Found", "301 Moved Permanently", "Object moved", "302 Found", "WordPress \8250 Error"
     , "Login \187 Qstream", "Kaggle Blog - Medium", "403 Forbidden", "500 Internal Server Error", "BBC NEWS Science &amp; Environment", "Welcome!", "Flashback Forum", "Best search engine for True crime stories"
     , "Research", "niplav", "SL4: By Thread", "Moved Temporarily", "Redirecting\8230", "Torch"
     , "crazymeds.us", "Site Not Found - Carnegie Mellon University School of Computer Science", "Documented Moved", "Notion \8211 The all-in-one workspace for your notes, tasks, wikis and databases."
     , "TikTok - Make Your Day", "Just a moment...", "Amazon.com", "303 See Other", "Sorry! Something went wrong!"
     , "nytimes.com", "Error 404 (Not Found)!!1", "Quanta Magazine\nQuanta Homepage\nSaved articles\nLogin\nSearch\nComment\nSave Article\nFacebook\nTwitter\nCopy link\nEmail\nPocket\nReddit\nYcombinator\nFlipboard\nComment\nSave Article\nComment\nSave Article\nFacebook\nTwitter\nCopy link\nEmail\nPocket\nReddit\nYcombinator\nFlipboard\nFacebook\nTwitter\nCopy link\nEmail\nPocket\nReddit\nYcombinator\nFlipboard\nQuanta Homepage\nFacebook\nTwitter\nYoutube\nInstagram", "Page not found", "Dropbox - 404", "Table"
     , "Figure", "Page not found - Galois, Inc.\nLinkedIn icon\nYouTube icon", "Hacker News", "Dropbox - File Deleted - Simplify your life", "Moved Permanently"
     , "wsj.com", "Attention Required!", "Redirecting...", "Page Not Found", "WebCite query result"
     , "Opinion", "Google Colab", "Facebook", "The Evangelion Otaku Page :::", "Google Scholar", "Ponies at Dawn"
     , "Not Found", "301 Moved", "Frontiers", "404 Page not found", "404 Not Found\n \8211 MEM TEA", "reuters.com"
     , "Home", "\38626\28149\28149\21305: \25160", "fastcompany.com", "dnstats.net", "Wikipedia Statistics", "Wayback Machine\nInternet Archive logo\nDonate icon\nSearch icon\nSearch icon\nUpload icon\nUser icon\nWeb icon\nTexts icon\nVideo icon\nAudio icon\nSoftware icon\nImages icon\nDonate icon\nEllipses icon\nHamburger icon\nSearch icon\nDonate icon"
     , "Access to this page has been denied", "404 - Page not found", "Internet Archive: Digital Library of Free &amp; Borrowable Books, Movies, Music &amp; Wayback Machine", "Document Moved"
     , "404 Error", "Site not found", "Metropolitan Opera", "Imgur: The magic of the Internet", "Add-ons for Firefox (en-US)", "trees are harlequins, words are harlequins", "The page was not found!", "Page not found \183 GitHub", "Error", "Calvin &amp; Muad'Dib: Photo", "404 - File or directory not found."
     , "Slate Star Scratchpad", "Not found.", "Internet Archive: Error\nInternet Archive logo\nDonate icon\nSearch icon\nSearch icon\nUpload icon\nUser icon\nWeb icon\nTexts icon\nVideo icon\nAudio icon\nSoftware icon\nImages icon\nDonate icon\nEllipses icon\nHamburger icon\nSearch icon\nDonate icon", "File not found", "Central Intelligence Agency\nCentral Intelligence Agency\nInstagram\nFacebook\nTwitter\nLinkedIn\nYouTube\nFlickr\nTelegram", "Amazon Alexa"
     , "About", "404 Not Found - Harney &amp; Sons Fine Teas", "\227\131\139\227\130\179\227\131\139\227\130\179", "e-codices \8211\160Virtual Manuscript Library of Switzerland", "Weights &amp; Biases"
     , "Untitled Document", "Tor Project", "Redirect", "Private Site\nWordPress.com", "Google Code Archive - Long-term storage for Google Code Project Hosting."
     , "Error - LONGECITY", "Document Has Moved", "Amazon.co.jp", "307 Temporary Redirect", "308 Permanent Redirect", "\8206Connecting to App\160Store", "psmag.com"
     , "openSNP", "You\8217ve reached a 404 page.\nActivating this button will toggle the display of additional content\nSlate homepage\nSubmit search\nEnter query\nActivating this button will toggle the display of additional content\nOpen menu\nClose menu\nActivating this button will toggle the display of additional content\nSlate on Instagram\nSlate on Twitter\nSlate on Facebook\nSlate on YouTube\nSlate homepage\n*\nSlate on Instagram\nSlate on Twitter\nSlate on Facebook\nSlate on YouTube\nThe Slate Group logo", "The Pirate Bay - The galaxy's most resilient bittorrent site", "Page not found - Sex Games Online\nPage not found - Sex Games Online", "Page Not Found (404)", "Object not found!"
     , "LessWrong", "Hacker News Search powered by Algolia", "EvaGeeks.org Forum - an Evangelion Fan Community - Login", "EvaGeeks.org Forum - an Evangelion Fan Community - Information"
     , "A Lesson Is Learned But The Damage Is Irreversible", "404", "thestreet.com", "moved to tonkatsu-slice", "jackkinsella.ie"
     , "Untitled", "Unable to Serve This Request", "Table of Contents", "Sam Harris", "Redirecting to Google Groups", "Publications"
     , "Page Not Found - Straight Dope Message Board", "Page Not Found - Quantified Self Forum", "Page Not Found\nLock", "Music", "Marak.com", "Manifold"
     , "Library Genesis \8226 scientific articles", "JSTOR: Access Check", "Home - Nyaa.se Torrents Proxy", "Felsida 404", "FeepingCreature", "FAQ"
     , "Evalegend.com", "Error Page", "Edge.org", "DeviantArt: 404", "DSpace", "ClinicalTrials.gov"
     , "Browse :: Nyaa", "Blog not found", "Are.na", "Arbital", "Access to this page has been denied.", "APA PsycNet"
     , "4chan archive", "404: Page Not Found", "404 / Page Not Found", "404 - Category not found", "401 Authorization Required", "302 Moved", "502 Bad Gateway", "504 Gateway Time-out"
     , "www.milib.co.uk", "worlds of DAVID BRIN", "vanishing_\227\129\151\227\129\152\227\129\191", "study.com", "simon's darcsden", "siderea"
     , "seatsmart.com", "rs.io", "ribbonfarm", "reddragdiva"
     , "rachelbythebay", "prymd.com", "podcast.ai", "pied", "paizo.com - Community / Paizo Blog", "miller-mccune.com"
     , "megastep", "marketwatch.com", "is No Longer Here", "index", "gigamonkeys", "forre.st"
     , "flume.com.br", "agingfree.org", "articles", "Vercel Security Checkpoint", "CONTENTdm"
     , "Not Found - Albion - Webflow HTML website template", "Siberian Times", "Toshi Omagari"
     , "404 - Isomorphic Labs", "Page not found - PsyPost - Psychology News"
     , "Notion – The all-in-one workspace for your notes, tasks, wikis, and databases."
     , "Computer Vision and Learning LMU Munich", "Ryan Moulton's Articles"
     , "Page not found : Stanford University", "GoLocalPDX", "Bookslut"
     , "&#13;\n\tMedicine &amp; Science in Sports &amp; Exercise&#13;", "Patlabor Wiki", "Reddit"
     , "Reddit - Dive into anything", "why why why why why why why", "Exclusive", "Randomly updated"
     , "Redirecting", "x.com", "Welcome to the Orion's Arm Universe Project", "Web Page Under Construction"
     , "Organization not found", "Page not found - Rybka Forum", "APA Dictionary of Psychology"
     , "0xPARC", "graydon2", "Vimeo / CAPTCHA Challenge", "Bulletin of the Atomic Scientists"
     , "ORCID", "This page could not be found", "Are you a robot?", "Dario Amodei", "Nabeel S. Qureshi"
     , "ScienceDirect", "smoothbrains.net", "home", "Welcome", "welcome", "index.utf8"
     , "Getting Stronger", "University College London", "lamag.com", "nyuu dot page", "Perma"
     , "Justin Pombrio", "ōtoro.net", "Research Scientist", "Vanderbilt University School of Medicine"
     , "Olup Stories", "Human Verification", "Oceans Yet to Burn", "Wiremodal"
     , "OUH - OUH group members", "Sergey’s Blog", "Sensor Fusion: High Speed Robots"
     , "SAS Proceedings and more - 404", "Inception Labs", "Access Denied", "News details", "UK", "Heart of the internet"
     , "IMBEI", "naml.us", "Redirecting The Scholar's Stage", "Research units", "Reddit—The heart of the internet"
     , "Reddit - The heart of the internet", "Bloomberg - Are you a robot?", "Aizk’s Site", "Aizk's Site"
     , "Personal profile - UPJS Kosice", "Personal profile—UPJS Kosice", "Edward Tufte: New ET Writings, Artworks &amp; News"
     , "fi-le.net", "Personal Page", "Fantasy and Science Fiction", "Sam Patterson", "Subscribe to read"
     , "Internet Sacred Text Archive", "Ricki Heicklen", "Language Log", "Construction Physics", "Stan Winston School of Character Arts"
     , "No Moods, Ads or Cutesy Fucking Icons", "Bloomberg", "PROSPERO", "archive.is", "Notion", "Yahoo", "inc.com"
     , "Colin Woodbury", "Machine Learning", "Discovery", "Client Challenge", "X Cancelled", "Minusx", "Mariano Gappa’s Blog"
     , "HAMIDI USA", "Shtetl-Optimized", "Signals and Threads", "The Yale Review", "archive.ph", "Renato Athaydes", "Rate limit"
     , "The Anime Cafe", "life in a monospace typeface", "News Details", "GlyphDrawing.Club -blog"
     , "Informasi Resmi Game Online Terkini Cuan", "Zotero", "Sign in - Google Accounts", "Virgin and Child"
     , "Michael Wolf", "L.B.Stanza", "Blog Post - Alex Litzenberger", "The American Society of Cinematographers"
     , "archiveofourown.org", "Reddit - Please wait for verification", "Newsletter", "429 Too Many Requests", "Health", "ISRCTN", "Epic Research", "Internal Server Error", "Surya Narreddi", "Plain Form", "Security Verification", "Your access has been blocked - The Atlantic", "nyt.net", "Tibane Labs—Solana R&amp;D", "“”", "“", "”", "‘", "’", "‘’"]

-- Hosts whose pages never yield a usable title to `download-title.sh` (checked 2026-12-18, by re-fetching a sample of the
-- title-less auto.gtx entries): they refuse curl (orcid.org, nytimes.com, profiles.mountsinai.org: 403), serve a bot-check
-- page (dblp: "Making sure you're not a bot!"), or give only the site's name (reddit.com: "Reddit"; claude.ai: "Claude").
-- Skipping them saves a download & an 'Exit Failure' line per new link; the link is still cached as title-less, as before.
-- Matched exactly, after dropping a leading "www.": so eg. old.reddit.com, which can work, is not skipped.
-- (amazon.com gives a bot-check page titled just "Amazon.com" almost every time: 10 of 11 tries. openai.com has many title-less
-- entries in auto.gtx, but now downloads fine, so it is not here.)
-- Testing: unique list
titleSkipHosts :: [T.Text]
titleSkipHosts = setLike ["orcid.org", "amazon.com", "nytimes.com", "profiles.mountsinai.org", "dblp.org", "dblp.uni-trier.de"
                         , "reddit.com", "claude.ai"
                         -- Found 2026-12-18 by tallying title-less entries per host in all GTXes (≥5 title-less, ≥90% of the host's entries),
                         -- then re-fetching 3 of each with `download-title.sh`; hosts which gave any real title (eg. deepmind.com, urth.net,
                         -- astralcodexten.substack.com), or which only 404'd or timed out (possibly just dead pages or a bad day), are not here.
                         -- 403 to curl:
                         , "en.touhouwiki.net", "fragrantica.com", "memteaimports.com", "midjourney.com", "research.com", "researchgate.net"
                         , "worldcat.org"
                         -- bot-check page ("Client Challenge"):
                         , "addons.mozilla.org"
                         -- the same title for every page, or a wrong one:
                         , "hn.algolia.com"     -- "Hacker News Search powered by Algolia"
                         , "webcitation.org"    -- "WebCite query result"
                         , "calvinanddune.tumblr.com" -- "Calvin & Muad'Dib: Photo"
                         , "plus.google.com"    -- shut down; redirects to an unrelated Google Workspace blog post
                         -- no longer resolves:
                         , "homepage3.nifty.com", "kanzaki.sub.jp", "sparky.haskell.org", "stats.grok.se"
                         -- an image CDN whose URLs often lack a file extension:
                         , "miro.medium.com"]

-- URL file extensions (lowercase) which are never HTML pages & so have no `<title>`: eg. the image-CDN links (miro.medium.com,
-- cdn.dribbble.com avatars) which were all title-less in auto.gtx. Downloading them only to find no title could cost up to
-- `download-title.sh`'s 100MB limit each. (Remote PDFs never get here: `Annotation.linkDispatcherURL` handles them first.)
-- (".txt": plain text never has a `<title>`, eg. the scifiscripts.com screenplays.)
-- Testing: unique list
titleSkipExtensions :: [T.Text]
titleSkipExtensions = setLike [".txt", ".png", ".jpg", ".jpeg", ".gif", ".webp", ".avif", ".svg", ".ico", ".bmp", ".tif", ".tiff"
                              , ".mp4", ".webm", ".mkv", ".mov", ".avi", ".mp3", ".m4a", ".wav", ".flac", ".ogg", ".opus"
                              , ".zip", ".gz", ".tar", ".7z", ".xz", ".bz2", ".rar", ".epub", ".djvu"]

-- `Metadata.Title.titleUnfetchable` test-cases: (URL, whether to skip it). Each listed host & extension is also checked (in `Test`).
-- Testing: unique keys
titleSkipTestCases :: [(T.Text, Bool)]
titleSkipTestCases = setLike
  [ ("https://www.reddit.com/r/haskell/comments/abc/foo/", True)  -- a leading "www." is dropped
  , ("https://old.reddit.com/r/haskell/comments/abc/foo/", False) -- but other subdomains are not: old.reddit.com gives titles
  , ("https://WWW.ResearchGate.net/publication/123_Foo", True)     -- case-insensitive
  , ("http://sparky.haskell.org:8080/trac/ghc/ticket/1", True)     -- ports ignored
  , ("http://silkroadvb5piz3r.onion/index.php?topic=1", True)      -- any .onion
  , ("https://notanonion.com/foo.onion.html", False)               -- …host, not path
  , ("https://miro.medium.com/v2/resize:fit:700/1*abc", True)
  , ("https://example.com/foo.PNG?width=1#bar", True)               -- extension case & query/fragment ignored
  , ("https://example.com/png", False)
  , ("https://example.com/notes.txt", True)
  , ("https://example.com/txt.html", False)
  , ("https://deepmind.com/blog/article/alphafold", False)          -- checked: gives real titles
  , ("https://plus.google.com/+Foo/posts/abc", True)
  ]

-- A list of bad substrings to remove. Note this is used with `Utils.deleteMixedMany` to specialize down to either prefix or suffix deletion based on the trailing vs leading space (respectively). This should greatly reduce the risk of unintended deletions.
-- Testing: unique list
stringDelete :: [T.Text]
-- NOTE: unordered; applied longest-first (`Utils.rulesLongestFirst`), so a suffix may safely contain another suffix.
stringDelete = setLike [" - The Public Domain Review"
            , "â\200\224dConstruct Conference Talk"
            , " - Long Bets"
            , "Sequential Tart: Article - "
            , " - IEEE Spectrum"
            , " - The Willits News"
            , "spotify-podcast-badge-wht-blk-165x40"
            , "The Technium: "
            , " « 33 Bits of Entropy"
            , "\nInternet Archive logo\nDonate icon\nSearch icon\nSearch icon\nUpload icon\nUser icon\nWeb icon\nTexts icon\nVideo icon\nAudio icon\nSoftware icon\nImages icon\nDonate icon\nEllipses icon\nHamburger icon\nSearch icon\nDonate icon"
            , " – The Berkeley Artificial Intelligence Research Blog"
            , " \128\200\223 Jay Alammar \128\200\223 Visualizing machine learning one concept at a time."
            , "Abandoned Footnotes: "
            , " - ScienceDirect\nScienceDirect"
            , " Journal of Heredity"
            , "\nStripe logo\nOpen mobile navigation\nStripe logo\nClose mobile navigation\nPayments\nCheckout\nElements\nRadar\nConnect\nBilling\nInvoicing\nTerminal\nIdentity\nClimate\nBilling\nInvoicing\nTax\nRevenue Recognition\nSigma\nAtlas\nConnect\nCapital\nIssuing\nTreasury\nPayments\nCheckout\nElements\nRadar\nConnect\nBilling\nInvoicing\nTerminal\nIdentity\nClimate\nBilling\nInvoicing\nTax\nRevenue Recognition\nSigma\nAtlas\nConnect\nCapital\nIssuing\nTreasury\nStripe logo"
            , " - TODAY People - TODAY.com"
            , "Erowid Online Books : "
            , "The Splintered Mind: "
            , "Github - "
            , "GitHub - "
            , "*Reflective Disequilibrium*: "
            , " - The New York Times"
            , " |"
            , " - YouTube"
            , "—Bulletin of the Atomic Scientists"
            , " MIT News"
            , " \\\\ Anthropic"
            , " – Brendan Eich"
            , "—ACM Queue"
            , " American Political Science Review"
            , " @ Things Of Interest"
            , " - LessWrong", "A Neighborhood of Infinity: ", " by Jason Scott", " - <antirez>"
            , " - Nick's Blog", " - &lt;antirez&gt;", " - Dwarf Fortress Wiki", " \8211 Armed and Dangerous"
            , "Details Magazine: ", "(urth) ", " - Wishful Coding", "The Codeless Code:"
            , "The Virtuosi: ", "Tom Waits - ", " \9733 The Scintillating But Ultimately Untrue Thought", " (Aaron Swartz: The Weblog)"
            , " (Aaron Swartz's Raw Thought)", " - Inquiries Journal", "Locus Online: ", "Loper OS \187 "
            , "Mike On Ads  \187 Blog Archive   \187 ", " // Hayao Miyazaki Web", " - GhibliWiki", "\8212The Intercept"
            , "zlkj.in - ", " : zhanpei fang", "zenpundit.com  \187 Blog Archive   \187 "
            , "American Express\nApple Pay\nDiners Club\nDiscover\nMeta Pay\nGoogle Pay\nMastercard\nPayPal\nShop Pay\nVenmo\nVisa", " \8211 You Are Not So Smart", " - XTools", "xkcd: "
            , " \8211 xcorr: AI &amp; neuro", " \226\128\148 LessWrong", " : Free Download, Borrow, and Streaming : Internet Archive\nInternet Archive logo\nDonate icon\nSearch icon\nSearch icon\nUpload icon\nUser icon\nWeb icon\nTexts icon\nVideo icon\nAudio icon\nSoftware icon\nImages icon\nDonate icon\nEllipses icon\nHamburger icon\nSearch icon\nDonate icon", " - 80,000 Hours"
            , " - EvaGeeks.org Forum - an Evangelion Fan Community", " - MathOverflow", " - Cross Validated", " - Wikisource, the free online library"
            , " - PMC", " - EvaWiki - An Evangelion Wiki - EvaGeeks.org", " -- Debian Quality Assurance", " - Freakonomics"
            , " - Marginal REVOLUTION", " BMC Public Health", " - Mathematics Stack Exchange", " - Google Groups"
            , " - Stack Overflow", " - MyAnimeList.net", "    [abc wiki]", "UK Anime Network - "
            , " - Microsoft Research\nYour Privacy Choices Opt-Out Icon\nYour Privacy Choices Opt-Out Icon", " -- New York Magazine - Nymag\nSearch\nClose\nSearch\nClose", "The Project Gutenberg eBook of ", "The Project Gutenberg EBook of "
            , " - Dresden Codak", " - Google Drive", " \226\128\148 EA Forum", "Saturday Morning Breakfast Cereal - "
            , " - Bitcoin Wiki", "PredictionBook: ", " - Wikipedia", " - Google Books"
            , " - Goodreads News &amp; Interviews", " - Open The Magazine", " (Stanford Encyclopedia of Philosophy)", " - HaskellWiki"
            , "AnimeSuki Forum - View Single Post -  ", "&#13;\n      The Project Gutenberg eBook of", " - DEV Community\nNavigation menu\nSearch\nSearch\nSearch\nClose\nMore...\nCopy link\nEnter fullscreen mode\nExit fullscreen mode\nEnter fullscreen mode\nExit fullscreen mode\nEnter fullscreen mode\nExit fullscreen mode\nEnter fullscreen mode\nExit fullscreen mode\nEnter fullscreen mode\nExit fullscreen mode\nEnter fullscreen mode\nExit fullscreen mode\nEnter fullscreen mode\nExit fullscreen mode\nEnter fullscreen mode\nExit fullscreen mode\nEnter fullscreen mode\nExit fullscreen mode\nEnter fullscreen mode\nExit fullscreen mode\nEnter fullscreen mode\nExit fullscreen mode\nEnter fullscreen mode\nExit fullscreen mode\nEnter fullscreen mode\nExit fullscreen mode\nCollapse\nExpand\nDropdown menu\nLike comment: \nLike comment: \nComment button\nCollapse\nExpand\nDropdown menu\nLike comment: \nLike comment: \nComment button\nCollapse\nExpand\nDropdown menu\nLike comment: \nLike comment: \nComment button\nCollapse\nExpand\nDropdown menu\nLike comment: \nLike comment: \nComment button\nCollapse\nExpand\nDropdown menu\nLike comment: \nLike comment: \nComment button\nCollapse\nExpand\nDropdown menu\nLike comment: \nLike comment: \nComment button\nCollapse\nExpand\nDropdown menu\nLike comment: \nLike comment: \nComment button", " - \8234Google Scholar\8236"
            , "\8221 \8211 Sankaku Complex", " - PMC\nTwitter\nFacebook\nLinkedIn\nGitHub\nSM-Twitter\nSM-Facebook\nSM-Youtube", " \8211 Ex Urbe", " \8211 Ultan's Library"
            , " \8211 Retraction Watch", "\nVICE\nVICE", " - The Washington Post", "  Science"
            , " / Habr\nHabr\nSearch\nWrite a publication\nSettings\nPull to refresh\nReading time\nViews\nTotal votes 54: \226\134\145\&53 and \226\134\147\&1\nAdd to bookmarks\nComments\nSend message\nComments\nFacebook\nTwitter\nTelegram", " \8211 Sydsvenskan\nSydsvenskan\nSydsvenskan\nSt\228ng\nSt\228ng\nTill toppen av sidan\nSydsvenskan\nFacebook\nTwitter\nInstagram", " The Digital Antiquarian", " -\n\nsourcehut git"
            , " - Hoogle", " - User Experience Stack Exchange", " - Wiktionary, the free dictionary", " PNAS Nexus"
            , " on DeviantArt", "steve yegge - ", "statistics - ", " - Google Search"
            , " :: hub.darcs.net", " - Everything2.com", "apfelmus - "
            , "ag.algebraic geometry - ", " - Wolfram", " - dbSNP - NCBI\nTwitter\nFacebook\nLinkedIn\nGitHub\nTwitter\nSM-Facebook\nSM-Youtube", " - Theoretical Computer Science Stack Exchange"
            , " - Marketoonist", " - Vocaloid Database", " -- joshua schachter's blog", "nt.number theory - "
            , " - Super User", " International Journal of Epidemiology", "mscroggs.co.uk Blog: ", " - AniDB"
            , " - Linux Manuals (1)", " - by benedict - bene dictio", "    [hashcat wiki]", " - IndieWeb"
            , " - ArchWiki", "\nFork me on GitHub", "lcamtuf's old blog: ", " - Academia Stack Exchange"
            , "jwz: ", " @ GitHub", "ignore the code: ", " - The Verge\nThe Verge\nThe Verge\nExpand\nThe Verge\nExpand\nPrevious\nNext\nPrevious\nNext\nPrevious\nNext\nPrevious\nNext\nComments\nThe Verge"
            , " - TeX - LaTeX Stack Exchange", "floatingsheep: ", " - Code Golf Stack Exchange"
            , "Nadia Asparouhova ", "The Universe of Discourse :"
            , " - a Hugging Face Space by HuggingFaceFW", " – Embedded in Academia"
            , "Swiss National Museum - Swiss history blog", "Matt Blaze: ", " �|� OR-Tools �", " - Justin Skycak"
            , " – The Scholar's Stage", " JAMA Network Open", " - Astral Codex Ten", "Probably Overthinking It: "
            , "Abstract Heresies: ", " - ScienceDirect", " - Bulbapedia, the community-driven PokÃ©mon encyclopedia"
            , " - Bulbapedia, the community-driven Pokémon encyclopedia", " 2.0 viewer"
            , " – Stratechery by Ben Thompson", " – Thread Reader App", " - by RJ Andrews - Chartography"
            , "dys2p › ", " - by Adam Mastroianni", " Clinical Chemistry", " - Erik Schluntz"
            , " - The Data Point", "– Terence Edenâ\\200\\231s Blog", " – Variance Explained"
            , "Matvoz.com – ", "Mike Dellanoce's Blog: ", " – Clear Language, Clear Mind\8288:"
            , " - Google Fonts", " : Download For Free, View Sample Text, Rating And More On Fontsgeek.Com"
            , "Run Deep: ", " – Daniel Frank", " - by Dwarkesh Patel", " � Erik Bernhardsson"
            , " - Epoch AI", " - by Scott Alexander", " - by Rohit Krishnan", " - by Sasha Chapin"
            , " - Casey Handmer's blog", " - Casey Handmer’s blog", "Zarf Updates: ", " - Derpibooru"
            , " - HTML: HyperText Markup Language", " - Joel on Software", "Neal Stephenson - "
            , "- jreyesr’s blog", "Old Vintage Computing Research: ", "Flight From Perfection - "
            , "A Knight at the Opera: ", "Res Obscura: ", " • European Platform of Women Scientists"
            , " - HoloWiki - A Holography FAQ", " - by Brian Potter", "—Free Online Library", "Ebony: "
            , " - A Collection of Unmitigated Pedantry", " - Dominic Cummings substack", "Code rant: "
            , " - Economics from the Top Down", " - Link error", " - Jenneral HQ", " - Reactor"
            , "PStricks : applications ", "Moneyness: ", " - Thingiverse", "- Review - Anime News Network"
            , " by Unseen Histories - Unseen Histories", " | Blog", " - Wikimedia Commons"
            , " | by Merzmensch | Merzazine", " - The Law and Policy Blog", " - Daniel Wirtz"
            , "Machinamenta: ", "Radiator Blog: ", "  Journal of Heredity", " - media.ccc.de"
            , " - UEFConnect", " | Technology", " - Flashback Forum", " - Chiraag Gohel"
            , " - Ken Bertagnolli", " - Aresluna", " - Unexpected Values", "IQ's Corner: "
            , " - Deviant/Abstraction", " : Free Download, Borrow, and Streaming : Internet Archive", " - TalkChess.com", " - Works in Progress", "SL4: ", " - Engineering and Technology History Wiki"
            , " - Dominic Cummings's Blog", " - Ethan Zuckerman", "The Ants Of God Are Queer Fish: "
            , " - Science Fiction, Fantasy, Philosophy & History", "The Silver Elves: ", "Bloomberg - "
            , " - Are you a robot?", " - Matt Lakeman", " - by Jacob Falkovich", " - <em>Daily Nous</em>"
            , " - Daily Nous", " - Wask", " - Yuxi on the Wired", "model ships in the cinema: "
            , " - Big Sand Woodworking", "Emigre: ", "David T. Wilbanks: ", " - Asimov Press"
            , " :: SSRN", " - Adam LeBlanc", "Gesta Septentrionalis: ", " - Internal exile", " - Ben"
            , " | The Calvin and Hobbes Wiki", " at Interrobang Type Co", " - For Better", "<br />", "<br>", "<br/>"
            , " - by Benjamin Breen", " - You Are a Story with Will Storr", " - Isegoria", " - TASVideos"
            , " - by Colin Gorrie", " - SimEdw’s Blog", "nfdn: ", " - by Erik Hoel", " - John Luttig"
            , " @ osmarks' website", " at MROB", " - Clear Language, Clear Mind"
            , " : Institute for Policy Research - Northwestern University", "Snarkmarket: ", " - Google Developers Blog"
            , " - Dmitry Brant", "Geoff Greer’s site: ", "Wes McKinney - ", " - an article by Chris Morgan", "First Known When Lost: "
            , " - by Bryan Caplan", "Tom Lehman - ", "small clever rooms: ", "research!rsc: ", " - Debbie Maddy"
            , " - Keith Woods", " - by Zachary Brown", " - Anime News Network", " -blog", " - by JP Aumasson - bfSwA"
            , "MindAndMuscle.net - ", " \\ Anthropic", " (Maurycy's blog)", " - Soliloquies", " - iA", " - Tinyhack.com", " | Archives"
            , " - Michael Chavinda - A collection of my thoughts on the various topics I find myself interested in."
            , " - by Roger’s Bacon - Secretorum", ".  - Present & Correct", ". —Present &amp; Correct", " - Kenneth Krabats 1000 stemmer"
            , " - Recursive Descent into Madness - A countable set of sanities and insanities, by Shea Leffler.", " — by Scott Alexander"
            , "—by Scott Alexander", "Brian B.'s Climate Blog: ", "Fortunate Son: ", " - Sam Patterson"
            , " - Famous poems, famous poets. - All Poetry", " - Instructables", " - steph :)", " - Kotaku", " - Clarissa's Blog"
            , " - Unsung", " - The Shamblog", " - Felix Krause", " - apenwarr", "—Clear Language, Clear Mind", " - Project Play"
            , "Haskell for all: ", " | Health &amp; wellbeing", " | Health & wellbeing", " - Project Zero", " - Armand D’Angour"
            , "God Plays Dice: ", " - by Benjamin Grayzel - Benjamin’s Substack", " - by Beau Watson", " - To Whom It May Concern"
            , " - Ars Technica", "XBOW - ", " :: Himanshu Anand :: Threat Notes", "Literary Hub - ", "Dinosaur Comics - ", " - awesome fun times!", " - David Oks", " - by Nathan Lambert", " - Biblioklept", "Paul Buchheit: ", " - by Andy Hall", " - by Daniel Frank", "SciFi Japan - ", " - The Linchpin", " - The Trail of Bits Blog"]
