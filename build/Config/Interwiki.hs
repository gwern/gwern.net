{-# OPTIONS_GHC -O0 #-}
{-# LANGUAGE OverloadedStrings #-}
module Config.Interwiki (quoteOverrides, redirectDB, testCases) where

import qualified Data.Text as T (append, isPrefixOf, Text)

import Text.Pandoc (nullAttr, Inline(Emph, Link, Str, Strong))

import DataFile (loadTSV)
import Utils (setLike)

-- Testing: `Test` checks key-uniqueness & validity of URL in the `Link` output.
testCases :: [(Inline, Inline)]
testCases = setLike [
  -- !Wikipedia
  (Link nullAttr [Str "Pondicherry"] ("!Wikipedia",""),
    Link ("", ["link-live"], []) [Str "Pondicherry"] ("https://en.wikipedia.org/wiki/Pondicherry", ""))
  , (Link nullAttr [Emph [Str "Monty Python's Life of Brian"]] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Emph [Str "Monty Python's Life of Brian"]] ("https://en.wikipedia.org/wiki/Monty_Python%27s_Life_of_Brian", ""))
  , (Link nullAttr [Strong [Str "Monty Python's Life of Brian"]] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Strong [Str "Monty Python's Life of Brian"]] ("https://en.wikipedia.org/wiki/Monty_Python%27s_Life_of_Brian", ""))
  , (Link nullAttr [Str "SHA-1#Attacks"] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Str "SHA-1#Attacks"] ("https://en.wikipedia.org/wiki/SHA-1#Attacks", ""))
  , (Link nullAttr [Str "Bayesian search theory"] ("!Wikipedia","USS Scorpion (SSN-589)#Search: 1968"),
      Link ("", ["link-live"], []) [Str "Bayesian search theory"] ("https://en.wikipedia.org/wiki/USS_Scorpion_(SSN-589)#Search:_1968", ""))
  , (Link nullAttr [Str "C++ templates"] ("!Wikipedia","Template (C++)"),
     Link ("", ["link-live"], []) [Str "C++ templates"] ("https://en.wikipedia.org/wiki/Template_(C%2B%2B)", ""))
  , (Link nullAttr [Str "Aaahh!!! Real Monsters"] ("!Wikipedia",""),
    Link ("", ["link-live"], []) [Str "Aaahh!!! Real Monsters"] ("https://en.wikipedia.org/wiki/Aaahh!!!_Real_Monsters", ""))
    -- test whether we remove crud from the URL, although we continue to pass it through in the displayed link text:
  , (Link nullAttr [Str "%3Cstrong%3Aaahh!!! Real Monsters%3C/strong%3E"] ("!Wikipedia",""),
     Link ("", ["link-live"], []) [Str "%3Cstrong%3Aaahh!!! Real Monsters%3C/strong%3E"] ("https://en.wikipedia.org/wiki/Aaahh!!!_Real_Monsters", ""))
  , (Link nullAttr [Str "%3Cem%3Aaahh!!! Real Monsters%3C/em%3E"] ("!Wikipedia",""),
     Link ("", ["link-live"], []) [Str "%3Cem%3Aaahh!!! Real Monsters%3C/em%3E"] ("https://en.wikipedia.org/wiki/Aaahh!!!_Real_Monsters", ""))
  , (Link nullAttr [Str "Senryū"] ("!Wikipedia",""),
    Link ("", ["link-live"], []) [Str "Senryū"] ("https://en.wikipedia.org/wiki/Senryū", ""))
  , (Link nullAttr [Str "D&D"] ("!Wikipedia","Dungeons & Dragons"),
    Link ("", ["link-live"], []) [Str "D&D"] ("https://en.wikipedia.org/wiki/Dungeons_%26_Dragons", ""))
  , (Link nullAttr [Str "Arm & Hammer"] ("!Wikipedia",""),
    Link ("", ["link-live"], []) [Str "Arm & Hammer"] ("https://en.wikipedia.org/wiki/Arm_%26_Hammer", ""))
  , (Link nullAttr [Str "Achaea"] ("!Wikipedia","Achaea, Dreams of Divine Lands"),
    Link ("", ["link-live"], []) [Str "Achaea"] ("https://en.wikipedia.org/wiki/Achaea,_Dreams_of_Divine_Lands", ""))
  , (Link nullAttr [Str "Armageddon"] ("!Wikipedia","Armageddon (MUD)"),
    Link ("", ["link-live"], []) [Str "Armageddon"] ("https://en.wikipedia.org/wiki/Armageddon_(MUD)", ""))
  , (Link nullAttr [Str "Special:Pondicherry"] ("!Wikipedia",""),
    Link ("", ["content-transform-not", "link-live-not"], []) [Str "Special:Pondicherry"] ("https://en.wikipedia.org/wiki/Special:Pondicherry", ""))
  , (Link nullAttr [Str "SpecialPondicherry"] ("!Wikipedia",""),
     Link ("", ["link-live"], []) [Str "SpecialPondicherry"] ("https://en.wikipedia.org/wiki/SpecialPondicherry", ""))
  , (Link nullAttr [Str "Category:Pondicherry"] ("!Wikipedia",""),
    Link ("", ["content-transform-not", "link-live"], []) [Str "Category:Pondicherry"] ("https://en.wikipedia.org/wiki/Category:Pondicherry", ""))

  -- !W
  , (Link nullAttr [Str "Jure Robič"] ("!W",""),
      Link ("", ["link-live"], []) [Str "Jure Robič"] ("https://en.wikipedia.org/wiki/Jure_Robič", ""))
  , (Link nullAttr [Str "Pondicherry"] ("!W",""),
    Link ("", ["link-live"], []) [Str "Pondicherry"] ("https://en.wikipedia.org/wiki/Pondicherry", ""))
  , (Link nullAttr [Str "Special:Pondicherry"] ("!W",""),
    Link ("", ["content-transform-not", "link-live-not"], []) [Str "Special:Pondicherry"] ("https://en.wikipedia.org/wiki/Special:Pondicherry", ""))
  , (Link nullAttr [Str "SpecialPondicherry"] ("!W",""),
     Link ("", ["link-live"], []) [Str "SpecialPondicherry"] ("https://en.wikipedia.org/wiki/SpecialPondicherry", ""))
  , (Link nullAttr [Str "Category:Pondicherry"] ("!W",""),
    Link ("", ["content-transform-not", "link-live"], []) [Str "Category:Pondicherry"] ("https://en.wikipedia.org/wiki/Category:Pondicherry", ""))

   -- !W + duplicate classes
  , (Link ("", ["link-live"], []) [Str "Jure Robič"] ("!W",""),
      Link ("", ["link-live"], []) [Str "Jure Robič"] ("https://en.wikipedia.org/wiki/Jure_Robič", ""))

  -- !W + title
  , (Link nullAttr [Str "foo"] ("!W","Pondicherry"),
    Link ("", ["link-live"], []) [Str "foo"] ("https://en.wikipedia.org/wiki/Pondicherry", ""))
  , (Link nullAttr [Str "foo"] ("!W","Special:Pondicherry"),
    Link ("", ["content-transform-not", "link-live-not"], []) [Str "foo"] ("https://en.wikipedia.org/wiki/Special:Pondicherry", ""))
  , (Link nullAttr [Str "foo"] ("!W","SpecialPondicherry"),
     Link ("", ["link-live"], []) [Str "foo"] ("https://en.wikipedia.org/wiki/SpecialPondicherry", ""))
  , (Link nullAttr [Str "foo"] ("!W","Category:Pondicherry"),
    Link ("", ["content-transform-not", "link-live"], []) [Str "foo"] ("https://en.wikipedia.org/wiki/Category:Pondicherry", ""))

  -- A redirect can supply a section, but the author's own section takes priority.
  , (Link nullAttr [Str "Electron micrographs"] ("!W",""),
      Link ("", ["link-live"], []) [Str "Electron micrographs"] ("https://en.wikipedia.org/wiki/Micrograph#Electron_micrograph", ""))
  , (Link nullAttr [Str "scale bars"] ("!W","Electron micrographs#Magnification and micron bars"),
      Link ("", ["link-live"], []) [Str "scale bars"] ("https://en.wikipedia.org/wiki/Micrograph#Magnification_and_micron_bars", ""))

  -- !W + possessive special-case rewrite:
  , (Link nullAttr [Emph [Str "George Washington"]] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Emph [Str "George Washington"]] ("https://en.wikipedia.org/wiki/George_Washington", ""))
  , (Link nullAttr [Emph [Str "George Washington's"]] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Emph [Str "George Washington's"]] ("https://en.wikipedia.org/wiki/George_Washington", ""))
  , (Link nullAttr [Emph [Str "George Washington’s"]] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Emph [Str "George Washington’s"]] ("https://en.wikipedia.org/wiki/George_Washington", ""))
  , (Link nullAttr [Emph [Str "George Washington"]] ("!Wikipedia","George Washington's"),
      Link ("", ["link-live"], []) [Emph [Str "George Washington"]] ("https://en.wikipedia.org/wiki/George_Washington%27s", ""))
  , (Link nullAttr [Emph [Str "Antoine's"]] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Emph [Str "Antoine's"]] ("https://en.wikipedia.org/wiki/Antoine%27s", ""))
  , (Link nullAttr [Emph [Str "famous restaurant"]] ("!Wikipedia","Antoine's"),
      Link ("", ["link-live"], []) [Emph [Str "famous restaurant"]] ("https://en.wikipedia.org/wiki/Antoine%27s", ""))

    -- !W + quotation marks special-case rewrite:
    , (Link nullAttr [Emph [Str "“The Two Cultures”"]] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Emph [Str "“The Two Cultures”"]] ("https://en.wikipedia.org/wiki/The_Two_Cultures", ""))
    , (Link nullAttr [Emph [Str "”The Two Cultures“"]] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Emph [Str "”The Two Cultures“"]] ("https://en.wikipedia.org/wiki/The_Two_Cultures", "")) -- must be able to handle cases of smart-quotes going awry
    , (Link nullAttr [Emph [Str "\"The Two Cultures\""]] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Emph [Str "\"The Two Cultures\""]] ("https://en.wikipedia.org/wiki/The_Two_Cultures", ""))
    , (Link nullAttr [Emph [Str "'The Two Cultures'"]] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Emph [Str "'The Two Cultures'"]] ("https://en.wikipedia.org/wiki/The_Two_Cultures", ""))
    , (Link nullAttr [Emph [Str "‘The Two Cultures’"]] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Emph [Str "‘The Two Cultures’"]] ("https://en.wikipedia.org/wiki/The_Two_Cultures", ""))
    , (Link nullAttr [Str "’Tis Pity She’s a Whore"] ("!Wikipedia",""), -- an apostrophe, not a pair of quotes: the last letter was cut off
      Link ("", ["link-live"], []) [Str "’Tis Pity She’s a Whore"] ("https://en.wikipedia.org/wiki/Tis_Pity_She%27s_a_Whore", ""))
    , (Link nullAttr [Emph [Str "’The Two Cultures‘"]] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Emph [Str "’The Two Cultures‘"]] ("https://en.wikipedia.org/wiki/The_Two_Cultures", ""))
    , (Link nullAttr [Emph [Str "Rhadamanthys'"]] ("!Wikipedia",""),
      Link ("", ["link-live"], []) [Emph [Str "Rhadamanthys'"]] ("https://en.wikipedia.org/wiki/Rhadamanthus", ""))

   -- <https://en.wikipedia.org/wiki/$ARTICLE>
  , (Link nullAttr [Str "Pondicherry"] ("https://en.wikipedia.org/wiki/Pondicherry",""),
    Link ("", ["link-live"], []) [Str "Pondicherry"] ("https://en.wikipedia.org/wiki/Pondicherry", ""))
  , (Link nullAttr [Str "Special:Pondicherry"] ("https://en.wikipedia.org/wiki/Special:Pondicherry",""),
    Link ("", ["content-transform-not", "link-live-not"], []) [Str "Special:Pondicherry"] ("https://en.wikipedia.org/wiki/Special:Pondicherry", ""))
  , (Link nullAttr [Str "SpecialPondicherry"] ("https://en.wikipedia.org/wiki/SpecialPondicherry",""),
     Link ("", ["link-live"], []) [Str "SpecialPondicherry"] ("https://en.wikipedia.org/wiki/SpecialPondicherry", ""))
  , (Link nullAttr [Str "Category:Pondicherry"] ("https://en.wikipedia.org/wiki/Category:Pondicherry",""),
    Link ("", ["content-transform-not", "link-live"], []) [Str "Category:Pondicherry"] ("https://en.wikipedia.org/wiki/Category:Pondicherry", ""))

  -- bypass redirects:
  , (Link nullAttr [Str "WP:RS"] ("!W",""),
     Link ("", ["link-live"], []) [Str "WP:RS"] ("https://en.wikipedia.org/wiki/Wikipedia:Reliable_sources", ""))
  , (Link nullAttr [Str "WP:RS#foobar"] ("!W",""),
     Link ("", ["link-live"], []) [Str "WP:RS#foobar"] ("https://en.wikipedia.org/wiki/Wikipedia:Reliable_sources#foobar", ""))
  , (Link nullAttr [Str "Robots exclusion standard"] ("https://en.wikipedia.org/wiki/Robots_exclusion_standard",""),
    Link ("", ["link-live"], []) [Str "Robots exclusion standard"] ("https://en.wikipedia.org/wiki/Robots.txt", ""))

  -- The link's explicit fragment overrides the default section of a redirect.
  , (Link nullAttr [Str "San Francisco fire"] ("!W","1906 San Francisco Fire#Casualties"),
     Link ("", ["link-live"], []) [Str "San Francisco fire"] ("https://en.wikipedia.org/wiki/1906_San_Francisco_earthquake#Casualties", ""))
  , fireRedirect "" "#Fires"
  , fireRedirect "#Casualties" "#Casualties"
  , fireRedirect "#" "#"
  , fireRedirect "#https://en.wikipedia.org/wiki/1906_San_Francisco_Fire"
                 "#https://en.wikipedia.org/wiki/1906_San_Francisco_Fire"

  -- /lorem testcases: Should popup (as an **annotation**):
  , (Link nullAttr [Emph [Str "Liber Figurarum"]] ("https://it.wikipedia.org/wiki/Liber_Figurarum",""),
     Link ("", ["link-live"], []) [Emph [Str "Liber Figurarum"]] ("https://it.wikipedia.org/wiki/Liber_Figurarum", ""))
  , (Link nullAttr [Str "Small caps"] ("!W",""),
    Link ("", ["link-live"], []) [Str "Small caps"] ("https://en.wikipedia.org/wiki/Small_caps", ""))
  , (Link nullAttr [Str "Talk:Small caps"] ("!W",""),
    Link ("", ["link-live"], []) [Str "Talk:Small caps"] ("https://en.wikipedia.org/wiki/Talk:Small_caps", ""))
  , (Link nullAttr [Str "User:Gwern"] ("!W",""),
    Link ("", ["link-live"], []) [Str "User:Gwern"] ("https://en.wikipedia.org/wiki/User:Gwern", ""))
  , (Link nullAttr [Str "User talk:Gwern"] ("!W",""),
    Link ("", ["link-live"], []) [Str "User talk:Gwern"] ("https://en.wikipedia.org/wiki/User_talk:Gwern", ""))
  , (Link nullAttr [Str "Help:Authority control"] ("!W",""),
    Link ("", ["link-live"], []) [Str "Help:Authority control"] ("https://en.wikipedia.org/wiki/Help:Authority_control", ""))
  , (Link nullAttr [Str "Help talk:Authority control"] ("!W",""),
    Link ("", ["link-live"], []) [Str "Help talk:Authority control"] ("https://en.wikipedia.org/wiki/Template_talk:Authority_control", ""))
  , (Link nullAttr [Str "MediaWiki:Citethispage-content"] ("!W",""),
      Link ("", ["link-live"], []) [Str "MediaWiki:Citethispage-content"] ("https://en.wikipedia.org/wiki/MediaWiki:Citethispage-content", ""))

   -- NOTE: we ban all 'Wikipedia:.*Signpost.*' popups due to very strange newsletter HTML structure breaking parsing & popups too weirdly for Achmiz to fix; they can only be live-links:
  , (Link nullAttr [Str "Wikipedia:Wikipedia Signpost"] ("!W",""),
    Link ("", ["content-transform-not", "link-live"], []) [Str "Wikipedia:Wikipedia Signpost"] ("https://en.wikipedia.org/wiki/Wikipedia:Wikipedia_Signpost", ""))
  , (Link nullAttr [Str "Wikipedia talk:Wikipedia Signpost"] ("!W",""),
    Link ("", ["content-transform-not", "link-live"], []) [Str "Wikipedia talk:Wikipedia Signpost"] ("https://en.wikipedia.org/wiki/Wikipedia_talk:Wikipedia_Signpost", ""))

   -- /lorem testcases: should all be annotations, but check that the presence of the slash (these slashes are genuine, and in the true article name, they aren't redirects which can be skipped, so we do need to verify we handle them correctly) doesn't screw up and trigger false negatives on annotation/live status:
  , (Link nullAttr  [Str "Bouba/kiki effect"] ("!W",""),
     Link ("", ["link-live"], []) [Str "Bouba/kiki effect"] ("https://en.wikipedia.org/wiki/Bouba/kiki_effect", ""))
  , (Link nullAttr [Emph [Str "Fate/stay night"]] ("!W",""),
     Link ("", ["link-live"], []) [Emph [Str "Fate/stay night"]] ("https://en.wikipedia.org/wiki/Fate/Stay_Night", ""))
  , (Link nullAttr [Emph [Str "Fate/stay_night: Unlimited_Blade_Works (film)"]] ("!W",""),
     Link ("", ["link-live"], []) [Emph [Str "Fate/stay_night: Unlimited_Blade_Works (film)"]] ("https://en.wikipedia.org/wiki/Fate/Stay_Night:_Unlimited_Blade_Works_(film)", ""))

    -- Should popup (as a **live link** but not annotation): [Category:Buddhism and sports](!W)
  , (Link nullAttr [Str "Category:Buddhism and sports"] ("https://en.wikipedia.org/wiki/Category:Buddhism_and_sports",""),
     Link ("", ["content-transform-not", "link-live"], []) [Str "Category:Buddhism and sports"] ("https://en.wikipedia.org/wiki/Category:Buddhism_and_sports", ""))

    -- Should **not** popup at all: [Special:Random](!W)
  , (Link nullAttr [Str "Special:Random"] ("!W",""),
      Link ("", ["content-transform-not", "link-live-not"], []) [Str "Special:Random"] ("https://en.wikipedia.org/wiki/Special:Random", ""))
  , (Link nullAttr [Str "Special:BookSources/0-8054-2836-4"] ("!W",""),
     Link ("", ["content-transform-not", "link-live-not"], []) [Str "Special:BookSources/0-8054-2836-4"] ("https://en.wikipedia.org/wiki/Special:BookSources/0-8054-2836-4", ""))
  , (Link nullAttr [Str "Special:Log/Marudubshinki"] ("!W",""),
     Link ("", ["content-transform-not", "link-live-not"], []) [Str "Special:Log/Marudubshinki"] ("https://en.wikipedia.org/wiki/Special:Log/Marudubshinki", ""))
  , (Link nullAttr [Str "Deletion log"] ("https://en.wikipedia.org/w/index.php?title=Special:Log&type=delete&user=&page=Gernot+Pfl%C3%BCger&year=&month=-1&tagfilter=",""),
      Link ("", ["content-transform-not", "link-live-not"], []) [Str "Deletion log"] ("https://en.wikipedia.org/w/index.php?title=Special:Log&type=delete&user=&page=Gernot+Pflüger&year=&month=-1&tagfilter=", ""))

    -- TODO (2023-03-22): historical page versions should be queryable, but the WP popups code doesn't support that yet, so for now we must mark them non-popuable
  , (Link nullAttr [Str "GCTA"] ("https://en.wikipedia.org/w/index.php?title=Genome-wide_complex_trait_analysis&oldid=871165308", ""),
     Link ("", ["content-transform-not", "link-live-not"], []) [Str "GCTA"] ("https://en.wikipedia.org/w/index.php?title=Genome-wide_complex_trait_analysis&oldid=871165308", ""))

  -- Unicode/escaping
  , (Link nullAttr [Str "2019 nicotine vaping moral panic"] ("!W","2019–2020 vaping lung illness outbreak"),
     Link ("", ["link-live"], []) [Str "2019 nicotine vaping moral panic"]
      ("https://en.wikipedia.org/wiki/2019–2020_vaping_lung_illness_outbreak", ""))
  , (Link nullAttr [Str "foo"] ("!W","Pokémon Red and Blue"),
     Link ("", ["link-live"], []) [Str "foo"]
      ("https://en.wikipedia.org/wiki/Pokémon_Red_and_Blue", ""))
  , (Link nullAttr [Str "foo"] ("!W","Senryū"),
     Link ("", ["link-live"], []) [Str "foo"]
      ("https://en.wikipedia.org/wiki/Senryū", ""))
  , (Link nullAttr [Str "foo"] ("!W","Blood–brain barrier"),
     Link ("", ["link-live"], []) [Str "foo"]
      ("https://en.wikipedia.org/wiki/Blood–brain_barrier", ""))
  ]
  where
    fireRedirect sourceFragment expectedFragment =
      (Link nullAttr [Str "fire"] ("https://en.wikipedia.org/wiki/1906_San_Francisco_Fire" <> sourceFragment, ""),
       Link ("", ["link-live"], []) [Str "fire"] ("https://en.wikipedia.org/wiki/1906_San_Francisco_earthquake" <> expectedFragment, ""))

quoteOverrides :: [T.Text]
quoteOverrides =  setLike ["Antoine's", "Bloomingdale's", "Collier's", "Kinko's", "Mzoli's", "Denny's", "Denny’s",
                    "Security_hacker#Birth_of_subculture_and_entering_mainstream:_1960's-1980's",
                    "Security hacker#Birth of subculture and entering mainstream: 1960's-1980's"]

-- manual override of a particular WP link A with another target B.
-- This is useful for skipping redirects & ensuring all variants globally produce the same WP link (which is helpful for LinkSuggester to avoid false negatives).
-- This can also be used to override links to disambiguation pages: for example, 'Dialysis' is a disambiguation page, even though the other uses are so obscure, so one can force that to point to the always-intended `Kidney_dialysis` instead.
--
-- Testing: this is tested in `Test` for: key-uniqueness, graph cycles, and value valid-as-URL. (We cannot require 'key valid as URI or URL', since sometimes we're correcting Unicode-in-URL.)
-- The entries are in `Interwiki.tsv`.
redirectDB :: [(T.Text, T.Text)]
redirectDB = map pair $ setLike $ loadTSV 2 "Config/Interwiki.tsv"
  where pair [a, b] = (wp a, wp b)
        pair row    = error $ "Config.Interwiki.redirectDB: impossible row: " ++ show row -- `loadTSV` checks the arity
        wp u = if "http" `T.isPrefixOf` u then u -- allow overrides of arbitrary URLs (eg. other WMF projects, or for deleted articles, IA)
               else T.append "https://en.wikipedia.org/wiki/" u
{-# NOINLINE redirectDB #-}
