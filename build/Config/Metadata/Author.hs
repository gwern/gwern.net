{-# LANGUAGE OverloadedStrings #-}

module Config.Metadata.Author where

import Data.Map.Strict as M (fromList, Map)

import Text.Pandoc (Inline(Link, Span, Space, Str))
import qualified Data.Text as T (Text)

import Interwiki (toWikipediaEnURL)
import Utils (setLike)

-- tests: unique keys, URL keys
extractTwitterUsernameTestSuite :: [(T.Text,T.Text)]
extractTwitterUsernameTestSuite = setLike [("https://x.com/grantslatton/status/1703913578036904431", "grantslatton")
                                  , ("https://x.com/grantslatton", "grantslatton")
                                  , ("https://x.com/AndyAyrey/status/1792342948887290106", "AndyAyrey")
                                  , ("https://x.com/_AndyAyrey/status/1792342948887290106", "_AndyAyrey")
                                  , ("https://x.com/sakun135/status/1285408650052333568", "sakun135")
                                  , ("https://x.com/dseetharaman", "dseetharaman")
                                  , ("https://x.com/TylerAlterman/status/1900285728635969841", "TylerAlterman")
                                  ]

-- config testing: unique keys, unique key-values
authorCollapseTestCases :: [(T.Text, [Inline])]
authorCollapseTestCases = setLike
  [ ("a", [Space,Span ("",["author","cite-author"],[]) [Str "a"]])
  , ("a, b", [Space,Span ("",["author"],[]) [Str "a",Str ", ",Str "b"]])
  , ("a, b, c", [Space,Span ("",["author"],[]) [Str "a",Str ", ",Str "b",Str ", ",Str "c"]])
  , ("a, b, c, d", [Space,Span ("",["author"],[]) [Str "a",Str ", ",Str "b",Str ", ",Str "c",Str ", ",Str "d"]])
  , ("a, b, c, d, e", [Space,Span ("",["author"],[]) [Str "a",Str ", ",Str "b",Str ", ",Str "c",Span ("",["collapse"],[]) [Str ", ",Str "d",Str ", ",Str "e"]]])
  , ("a, b, c, d, e, f", [Space,Span ("",["author"],[]) [Str "a",Str ", ",Str "b",Str ", ",Str "c",Span ("",["collapse"],[]) [Str ", ",Str "d",Str ", ",Str "e",Str ", ",Str "f"]]])
  , ("a, b, c, d, e, f, g", [Space,Span ("",["author"],[]) [Str "a",Str ", ",Str "b",Str ", ",Str "c",Span ("",["collapse"],[]) [Str ", ",Str "d",Str ", ",Str "e",Str ", ",Str "f",Str ", ",Str "g"]]])

  -- hash disambiguation rendering:
  , ("b#disambiguation", [Space,Span ("",["author","cite-author"],[]) [Str "b"]])

  -- empty/sentinel rendering:
  , ("", [])
  , ("N/A", [])
  , ("N/\8203A", [])

  -- linkify: single linked author gets both the author/cite-author span
  -- and the author-link `id-not` class:
  , ("George Washington",
     citeAuthorSpan [gw])

  -- hash disambiguation: lookup uses the full key, display strips the suffix:
  , ("George Washington#SS",
     citeAuthorSpan [gwSS])

  -- same displayed label, two different lookup keys/URLs:
  , ("George Washington, George Washington#SS",
     authorSpan [gw, comma, gwSS])

  -- linked author in a non-collapsed multi-author list:
  , ("a, b, c, George Washington",
     authorSpan [Str "a", comma, Str "b", comma, Str "c", comma, gw])

  -- collapse boundary: linked author visible before the collapsed tail:
  , ("George Washington, b, c, d, e",
     authorSpan [gw, comma, Str "b", comma, Str "c",
                 collapseSpan [comma, Str "d", comma, Str "e"]])

  -- collapse boundary: linked author hidden inside the collapsed tail:
  , ("a, b, c, George Washington, e",
     authorSpan [Str "a", comma, Str "b", comma, Str "c",
                 collapseSpan [comma, gw, comma, Str "e"]])
     ]
  where comma :: Inline
        comma = Str ", "
        authorSpan :: [Inline] -> [Inline]
        authorSpan xs = [Space, Span ("", ["author"], []) xs]
        citeAuthorSpan :: [Inline] -> [Inline]
        citeAuthorSpan xs = [Space, Span ("", ["author", "cite-author"], []) xs]
        collapseSpan :: [Inline] -> Inline
        collapseSpan = Span ("", ["collapse"], [])
        authorHyperLink :: T.Text -> T.Text -> Inline
        authorHyperLink label url = Link ("", ["id-not"], []) [Str label] (url, "")
        gw, gwSS :: Inline
        gw   = authorHyperLink "George Washington" "https://en.wikipedia.org/wiki/George_Washington"
        gwSS = authorHyperLink "George Washington" "https://en.wikipedia.org/wiki/SS_George_Washington"

-- infix rewrites
-- NOTE: these rewrites run on every read of an author field, so a name they mangle cannot be fixed in the metadata, as it is re-mangled on the next read:
-- "U.S. Graphics Company" → "U. S. Graphics Company" (the "A.B. Smith" rule), "Revive & Restore" → "Revive, Restore" (the " & " rule).
-- To exempt one name, break the match with a ZERO WIDTH SPACE (U+200B; `\8203` in Haskell source) rather than adding a parser exception:
-- "U.<ZWSP>S. Graphics Company", "Revive &<ZWSP> Restore". It is invisible to readers & does not match any rule (cf. "N/<ZWSP>A" in `authorCollapseTestCases`);
-- an author-link key for such a name must contain the ZWSP as well.
-- Testing: unique keys, test keys for regexp validity; `cleanAuthorsTestCases`.
-- Neither list is ordered: they are applied until nothing changes, the fixed strings longest-first (`Metadata.Author.cleanAuthorsWith`),
-- and `Test.rewriteListsUnordered` checks that reordering them does not change the test-cases' results.
-- So anchor a fixed string with its leading space (" MS," not "MS,", which also ends the name 'SHL0MS,').
cleanAuthorsTestCases :: [(T.Text,T.Text)]
cleanAuthorsTestCases =
  [ ("Joel Hawksley MSc", "Joel Hawksley")
  , ("Ann Lee, Et al.", "Ann Lee"), ("Ann Lee, et. al.", "Ann Lee"), ("Ann Lee, Et Al.", "Ann Lee"), ("Ann Lee et alii", "Ann Lee"), ("et al.", ""), ("Ann Lee, Al Smith", "Ann Lee, Al Smith"), ("Ann Lee, Al Etal", "Ann Lee, Al Etal"), ("Ann Lee, IN, Bob Roe", "Ann Lee, Bob Roe"), ("Ann Lee, IN", "Ann Lee"), ("IN", ""), ("INGRID Lee, Bob INMAN", "INGRID Lee, Bob INMAN"), ("Dio K. Turner, II, Jason Kelsey", "Dio K. Turner II, Jason Kelsey"), ("Dio K. Turner, III", "Dio K. Turner III"), ("John Smith, JR, Ann Lee", "John Smith Junior, Ann Lee"), ("John Smith, Jr", "John Smith Junior"), ("John Smith, Jr.", "John Smith Junior"), ("JR Lee, Ann Roe", "JR Lee, Ann Roe"), ("Acme, Inc., Ann Lee", "Acme Inc., Ann Lee"), ("Acme, Inc", "Acme Inc"), ("Ann Lee, Inception Labs", "Ann Lee, Inception Labs"), ("Darrel C. Ince, Ann Lee", "Darrel C. Ince, Ann Lee")
  , ("Paolo Ghirri *, Sara Lunardi, Antonio Boldrini", "Paolo Ghirri, Sara Lunardi, Antonio Boldrini"), ("Ann Lee*†, Bob Roe§", "Ann Lee, Bob Roe")
  , ("Bochan_bird (translator)", "Bochan_bird")
  , ("Jane Doe (editor), John Smith (illustrator)", "Jane Doe, John Smith")
  , ("Bryan Denson | The Oregonian/OregonLive", "Bryan Denson")
  , ("Jane Doe | Reuters, John Smith", "Jane Doe, John Smith")
  , ("By J.K. Rowling and A.Smith", "J. K. Rowling, A. Smith")
  , ("Smith, J.; Doe, A.", "J. Smith, A. Doe")
  , ("John Smith PhD, Jane Doe MD, and LK Barnes", "John Smith, Jane Doe, L. K. Barnes")
  , ("John H Smith; C.A.B. Jones, Jr.", "John H. Smith, C. A. B. Jones Junior")
  , ("Dr Ann Lee,  Bob Roe & Carl Poe et al.", "Ann Lee, Bob Roe, Carl Poe")
  , ("John Smith, SHL0MS, Jane Doe", "John Smith, SHL0MS, Jane Doe")
  , ("UK Biobank", "UK Biobank")
  , ("By UK Biobank", "UK Biobank")
  , ("Revive &\8203 Restore", "Revive &\8203 Restore") -- ZERO WIDTH SPACE protects a name from a rule
  , ("Meghan O'Rourke", "Meghan O’Rourke")
  -- all-caps names are not initials, whatever follows them:
  , ("John Smith, RAY LC, Jane Doe", "John Smith, RAY LC, Jane Doe")
  , ("RAY LC and Jane Doe", "RAY LC, Jane Doe")
  , ("John HAB Smith and LK Barnes", "John H. A. B. Smith, L. K. Barnes")
  ]

cleanAuthorsRegexps, cleanAuthorsFixedRewrites :: [(T.Text,T.Text)]
cleanAuthorsRegexps = [
  ("([a-zA-Z]+),([A-Z][a-z]+)", "\\1, \\2") -- "Foo Bar,Quuz Baz" → "Foo Bar, Quuz Baz"
  , (",$", "")
  , ("(^|,? +)[Ee]t(\\. ?| )[Aa]l(ii|ia|\\.)?\\.?$", "") -- a trailing "et al" in any spelling ("Et al.", "et. al.", "Et Al.", "et alii"), or a lone one: it is no author (& WP's "Et al." redirect made it look like a linkable one)
  , ("(^|, )IN(, |$)", "\\1") -- a US state from an affiliation ("Indianapolis, IN"), split off as an author
  , (" *[*†‡§¶]+(,|$)", "\\1") -- a footnote mark for the corresponding author etc.: "Paolo Ghirri *, Sara Lunardi" → "Paolo Ghirri, Sara Lunardi" (as a surname, "*" made an invalid ID, "*-et-al-2014", which is a fatal error in `annotation-dump`)
  , ("^, ", "")
  , (", (II|III|IV)(,|$)", " \\1\\2") -- a generational suffix split off by the comma: "Dio K. Turner, II" → "Dio K. Turner II"
  , (", (JR|Jr)\\.?(,|$)", " Junior\\2") -- likewise "SMITH JOHN, JR" (the fixed rules handle ", Jr." but not the capitalized or unpunctuated)
  , (", (Inc\\.?)(,|$)", " \\1\\2") -- a company suffix split off by the comma: "Acme, Inc." → "Acme Inc."
  , (" \\| [^,]*", "") -- "Bryan Denson | The Oregonian/OregonLive" → "Bryan Denson": a CMS byline which appends the publication
  , (",  +", ", ") -- collapse runs of spaces after a comma (2+: with `, +`, every ordinary ", " matched, & was rewritten to itself)
  -- (a leading "By " is removed separately, before these rules: `Metadata.Author.cleanAuthorsWith`)
  , ("^([A-Z][a-z]+), ([A-Z]\\.)$", "\\2 \\1") -- "Smith, J." → "J. Smith"; for single words followed by a single letter, we can assume that it is a 'surname, initial' rather than 2 authors, 'surname1, surname2'
  , ("^([A-Z][a-z]+), ([A-Z]\\.); ([A-Z][a-z]+), ([A-Z]\\.)$", "\\2 \\1, \\4 \\3") -- likewise, but for the 2-author case: 'Smith, J.; Doe, J.'
  , ("^([A-Z][a-z]+), ([A-Z]\\.); ([A-Z][a-z]+), ([A-Z]\\.); ([A-Z][a-z]+), ([A-Z]\\.)$", "\\2 \\1, \\4 \\3, \\6 \\5") -- 3-author
  , ("^([A-Z][a-z]+), ([A-Z]\\.); ([A-Z][a-z]+), ([A-Z]\\.); ([A-Z][a-z]+), ([A-Z]\\.); ([A-Z][a-z]+), ([A-Z]\\.)$", "\\2 \\1, \\4 \\3, \\6 \\5, \\8 \\7") -- 4-author, and I won't try for more
  , ("([A-Z]\\.)([A-Za-z]+)", "\\1 \\2")                              -- "A.Smith"      → "A. Smith"
  , (" ([A-Z])([A-Z]) ([A-Z]?[^A-Z ,])", " \\1. \\2. \\3")       -- " LK Barnes"   → " L. K. Barnes"; the next word must not be all-caps, or it is an acronym in an organization name & not initials: "AI OR DIE", "THE NEW YORK TIMES"
  , ("([A-Z]\\.)([A-Z]\\.) ([A-Za-z]+)", "\\1 \\2 \\3")               -- "A.B. Smith"   → "A. B. Smith"
  , ("([A-Z]\\.)([A-Z]\\.)([A-Z]\\.) ([A-Za-z]+)", "\\1 \\2 \\3 \\4") -- "C.A.B. Smith" → "C. A. B. Smith"
  , (" ([A-Z])([A-Z])([A-Z]) ([A-Z]?[^A-Z ,.])", " \\1. \\2. \\3. \\4") -- "John HAB Smith" → "John H. A. B. Smith" (likewise, not before an all-caps word; nor before an initial: 3 capitals followed by initials are a name or acronym, "RAY L. C.", not 3 more initials)
  , (" ([A-Z]\\.) ([A-Z]) ", " \\1 \\2. ")                            -- "John H. A Smith"  → "John H. A. Smith"
  , (" ([A-Z]) ([A-Z]\\.) ", " \\1. \\2 ")                            -- "John H A. Smith"  → "John H. A. Smith"
  , (" ([A-Z]) ", " \\1. ")                                             -- "John H Smith"   → "John H. Smith"
  ]
cleanAuthorsFixedRewrites = [(". . ", ". "), ("?",""), (",,", ","), (", ,", ", "), (" MA,", ","), (", MA,", ","), (" MS,", ",")
                            , (" (translator)", ""), (" (editor)", ""), (" (illustrator)", "") -- roles are not part of a name (style guide § Authors)
                            , ("Dr ", ""), (" Eh.D.", ""), (" PhD", ""), (" Ph.D.", ""), (" MRCGP", ""), (" OTR/L", ""), (" OTS", "")
                            , (" FMedSci", ""), ("Prof ", ""), (" FRCPE", ""), (" FRCP", ""), (" FRS", ""), (" MD", "")
                            , (",, ,", ", "), ("; ", ", "), (" ; ", ", "), (" , ", ", "), (" and ", ", "), (", & ", ", ")
                            , (", and ", ", "), (" MD,", " ,"), (" M. D.,", " ,"), (" MSc,", " ,"), (" M. Sc.", ""), (" B. Sc.", "")
                            , (" PhD,", " ,"), (" Ph.D.,", " ,"), (" BSc,", ","), (" BSc(Hons)", ""), (" MHSc,", ",")
                            , (" BScMSc,", ","), (" ,,", ","), (" PhD1", ""), (" BA(Hons),1", ""), (" , BSc(Hons),1", ",")
                            , (" , MHSc,", ","), ("PhD,1,2 ", ""), ("PhD,1", ""), (" , BSc", ", "), (",1 ", ","), (" & ", ", ")
                            , ("BA(Hons),", ","), (", (Hons),", ","), (", ,2 ", ","), (",2", ","), (" MSc", ","), (" , PhD,", ",")
                            , (" JD,", ","), (" BS,", ","), (" MB,", ","), (" ChB", ""), (", PhD1", ",")
                            , ("  DMSc", ""), (",, ", ", "), (", ,,", ", "), ("\"", ""), ("'", "’"), ("OpenAI, :, ", ""), (" et al", "")
                            , (" et al.", ""), (", et al.", ""), ("Jr.", "Junior"), (", Jr.", " Junior"), (", Junior", " Junior")
                            , (" DO,", ","), ("M. D. MPH", ""), (" ", " "), (" M. D. MBA", ""), (" Esq.", ""), (" Esq,", ",")
                            , (" CAAB,", ","), (" DVM,", ","), (" D.V.M.", ","), (" M. D. M. P. H.", "")
                            , (" M. D. MMM", ""), (" M. D. MHS", "")]


-- Config tests: unique list
authorLinkBlacklist :: [T.Text]
authorLinkBlacklist = setLike ["a","b","c","d","e","f","g","h","i","j","k","l","m","n","o","p","q","r","s","t","u","v","w","x","y","z"] ++
                    ["1890\8211\&1974", "1902","1906","1916","1922","1928",":", "English Wikipedia", "Word", "Rau", "Qi"
                    , "Pontifex", "Postma", "Poinar", "Pier", "Pika", "van Buuren","van Os","van den Hurk", "van der Ploeg"
                    , "Anonymous", "Et al", "et al", "Et alii"
                    , "United States District Court" -- which district is the author: WP's match is the generic article on the court system
                    , "United States Attorney" -- which district's office is the author (split off '…, Southern District of New York'): WP's match is the generic article on the office
                    , "Yutaka Saito" -- the e-learning researcher (Tsukuba); WP redirects to the game designer Yoot Saito, & the ORCID mixes in an endoscopist's papers
                    , "Matthew Thomas" -- Verisign (Tor/DNS leakage); WP is a disambiguation page & no ORCID/homepage
                    , "William Clarkson" -- a 2013 Tufts student paper; WP is a navy commander
                    , "Daniel Freeman" -- Ambiguous between the Oxford psychologist and C. Daniel Freeman (AI). The plain Wikipedia title is a US homesteader.
                    -- Namesakes with no byline precise enough to identify a single author.
                    , "Amy Mitchell", "Max Yates", "Michelle Chan", "S. Kumar"
                    -- Shared by authors in different fields. Use the full name or a qualified key in each byline.
                    , "Christopher Clark", "Fang Fang", "Feng Li", "Feng Yu", "Hao Li", "Hao Wang", "Hao Wu"
                    , "Jian Zhou", "Jiawei Han", "Jie Lu", "Jie Yang", "Jue Wang", "Kevin Xu", "Lei Chen"
                    , "Lei Sun", "Lei Xu", "Li Shen", "Lu Qi", "Lu Yu", "Michael Frank", "Ming Li", "Qian Liu"
                    , "Rahul Gupta", "Richard Li", "Steven Lin", "Thomas Hills", "Wei Zhao", "William Harvey"
                    , "William Wang", "Xi Chen", "Xiao Wang", "Xiaodong Liu", "Yang Wu", "Yang You", "Yi Wang"
                    , "Zhigang He"
                    -- Namesakes also found while checking generated initials. Keep the more specific credits.
                    , "Juan Frias", "Phil Lee", "Raymond Walters", "S. E. Harris", "Stephen E. Harris"
                    , "Andrew Freeman" -- an Australian ecologist (feral-cat lures); WP is an electrical engineer (inventor), & the ORCID is empty
                    , "Inc.", "Inc" -- a company suffix split off (WP 'Inc.' is the generic article)
                    , "Jr.", "Jr", "JR", "Junior" -- a name suffix split off (WP 'JR' is a disambiguation page)
                    , "Harry Smith" -- WP is a disambiguation page (filmmaker, microbiologist, Egyptologist, journalist…), & no corpus use to pick one
                    , "Robert Goodloe" -- Vanderbilt/Indiana genetic epidemiologist (PAGE); WP is an opera baritone, & no ORCID/homepage
                    , "R. Sankar" -- 1990s Indian iodine-deficiency researcher; WP is a Chief Minister of Kerala
                    , "David Myers" -- Mathematica Policy Research evaluator; WP is a disambiguation page, & no stable page
                    , "James Elwell" -- US-government labor economist; WP is a disambiguation page, & no ORCID/homepage
                    , "Martin Schneider" -- Bern epidemiologist (Egger et al meta-analysis bias papers), not WP's Stanford economist
                    , "Michael Scholz" -- Munich complementary-medicine researcher (Linde et al 2002), not WP's historian 'Michael F. Scholz'
                    , "NVIDIA ADLR"
                    , "Hayden Bogar", "Gloria Wang", "Aditya Gupta", "Akshat Agarwal", "Andrew Dai", "Andrew Wong"
                    , "Ashish Kumar", "Bing Xu", "Chunyu Liu", "Fan Yang", "Gang Wang", "Han Wang"
                    , "Han Zhang", "Hang Zhou", "Hao Cheng", "Hao Zhang", "Hui Li", "Jian Zhang"
                    , "Jie Zhou", "Jin Yu", "Jing Xu", "Jing Zhang", "Kevin Lin", "Lei Zhang"
                    , "Liang Zhang", "Michael Lynch", "Peng Lin", "Qiang Fu", "Rui Wang", "Tao Li"
                    , "Tao Wang", "Tao Xu", "Tao Yu", "Ting Chen", "Wei Liu", "Wei Wei"
                    , "Wei Xu", "Wei Zhang", "Wei Zhou", "Wen Li", "Xiang Li", "Xin Cheng"
                    , "Xin Li", "Xin Liu", "Xin Wang", "Xintao Wang", "Yan Wang", "Yang Liu"
                    , "Yi Zhang", "Yi Zhu", "Ying Wang", "Young Jin Kim", "Yu Du", "Yu Wang"
                    , "Yue Cao"
                    , "Jörg Frohberg", "Xinyi Wu"
                    , "Ameet Rahane", "Andrew La", "Andrey Gromov", "Angela Jiang", "Anh Vuong", "B. Ryan Roberts"
                    , "Cameron Dour", "Christina Willenborg", "Christine Fraser", "Christine Søholm Hansen", "Cindy Ramirez", "Courtney Ashcraft"
                    , "Elaine K. Green", "Emma Lam", "Eunice Engefu Manyasi", "Fanyue Xia", "Hana Galijasevic", "Hannah Young"
                    , "Helena Medeiros", "Ian Ng", "Jarema Radom", "Jelle Bosscher", "Jeroen Taal", "K. Semir Tatlidil"
                    , "Ksenia Shkaruta", "Lucas Lam", "Lucy Noble", "Maheen Farooqi", "Maija Hassinen", "Mats Nagel"
                    , "Melody Arnaud", "Melvin McElrath", "Michael A. Yee", "Mike Cain", "Nicholas Cameron", "Pinyu Hwang"
                    , "Qinlang Chen", "Robbe Raymaekers", "Roman Wennauer", "Rylan Yang", "Sandra Schläfke", "Sanjeev Kwatra"
                    , "Sebastian Bischoff", "Shubh Pachchigar", "Stephen Prasad", "Theodore Rothschild", "Tian Liu", "Tiberius Nkinyili"
                    , "Tyler Shultz", "Yifu Chen", "Yoon Shin Cho"
                    , "Amanda J. Bennett", "Angelika Dienel", "Asif Rasheed", "B. H. Yoo", "Dominique Arveiler", "Elodie Eury"
                    , "Janina S. Ried", "Katja E. Petrovic", "Richard E. Straub", "Sayan Ghosh", "Stéphane Lobbens", "Tuan Anh Nguyen-Viet"
                    , "William C. George"
                    , "Division Two" -- court subdivision (eg. "California Court of Appeal, First Appellate District, Division Two"): no page of its own, & ambiguous across districts
                    ]

-- Odd author names which look like a typo or error, but are real or the best that can be done. Used in `LinkMetadata.readLinkMetadataAndCheck`.
-- Config tests: unique list
authorWhitelist :: [T.Text]
authorWhitelist = setLike ["the Genetics Workstream of the Schizophrenia Treatment Resistance & Therapeutic Advances (STRATA) Consortium", "K. U.", "6510#HN", "N. K.", "0xType", "3D_DLW", "___mlm___", "belcher_", "megamaz_"
                         , "1owroller", "4xCaliban", "6ixxtar", "_JohnnyJones", "cocoloba_", "hugo_edwards_", "1317"]

-- list of rewrites for 'alternative name' → 'canonical name'. This is a simple mapping which doesn't attempt to handle variants like initializations. For that, see `canonicalsWithInitials`.
-- Config tests: unique keys, no loops; none are URLs
canonicals :: [(T.Text, T.Text)]
canonicals = setLike
  [ ("ESYudkowsky", "Eliezer Yudkowsky")
  -- computer account names embedded as the 'Author' of PDFs, each checked against the PDF's byline. (An alias takes effect only if the
  -- account is not also blacklisted in `Config.Metadata.Format.filterMetaBad*`, as the blacklist runs first. Coauthors must still be added by hand.)
  , ("arsalan", "Arsalan Mosenia"), ("gottfredson", "Linda S. Gottfredson"), ("jason.richwine", "Jason Richwine"), ("mkc43", "M. Keith Chen")
  , ("kstange", "Kevin M. Stange"), ("moustakisp", "Philip Moustakis"), ("MoustakisP", "Philip Moustakis"), ("STurner", "Serrin Turner")
  , ("FJSeibert", "Franklin Jason Seibert"), ("ReutA", "Reut Avinun")
  , ("Susan Olson", "Susan B. Olson") -- the only one in the corpus (OHSU, Ma et al 2017); not the actress Susan Olsen
  , ("BRR", "Blue Rose Research")
  , ("Paul J. Werbos", "Paul Werbos")
  , ("Paul John Werbos", "Paul Werbos")
  , ("Paul Joseph Werbos", "Paul Werbos")
  , ("Earl B. Hunt", "Earl Hunt")
  , ("Frank C. Duckworth", "Frank Duckworth")
  , ("Angela Lee Duckworth", "Angela L. Duckworth")
  , ("_jackdk_", "Jack Kelly")
  , ("Department of Justice", "U.\8203S. Department of Justice")
  , ("m4r1k_", "Federico Iezzi")
  , ("AaronKoelker", "Aaron Koelker")
  , ("alexalbert__", "Alex Albert")
  , ("alicemazzy", "Alice Maz")
  , ("Mr_AllenT", "Allen Tsui")
  , ("alyssamvance", "Alyssa M. Vance")
  , ("amandaaskell", "Amanda Askell")
  , ("amasad", "Amjad Masad")
  , ("karpathy", "Andrej Karpathy")
  , ("AndrewCurran_", "Andrew Curran")
  , ("andrewwhite01", "Andrew White")
  , ("AnitaJott", "Anita Jott")
  , ("AnthonyLeeZhang", "Anthony Zhang")
  , ("anton_bakhtin", "Anton Bakhtin")
  , ("miolini", "Artem Andreenko")
  , ("bindureddy", "Bindu Reddy")
  , ("tunguz", "Bojan Tunguz")
  , ("brenankeller", "Brenan Keller")
  , ("BrendanBycroft", "Brendan Bycroft")
  , ("BrianRoemmele", "Brian Roemmele")
  , ("bryanhpchiang", "Bryan Chiang")
  , ("charliebholtz", "Charlie B. Holtz")
  , ("sea_snell", "Charlie Snell")
  , ("chaseleantj", "Chase Lean")
  , ("ChengleiSi", "Chenglei Si")
  , ("ChrisJBakke", "Chris Bakke")
  , ("ClaireSilver12", "Claire Silver")
  , ("DanielColson6", "Daniel Colson")
  , ("David_Kasten", "David Kasten")
  , ("DavidSHolz", "David S. Holz")
  , ("davisblalock", "Davis Blalock")
  , ("literallydenis", "Denis Shiryaev")
  , ("depthsofwiki", "Depths of Wikipedia")
  , ("DorsaAmir", "Dorsa Amir")
  , ("DouglasLFarrar", "Douglas L. Farrar")
  , ("edleonklinger", "Ed Leon Klinger")
  , ("kmett", "Edward Kmett")
  , ("E. Yudkowsky", "Eliezer Yudkowsky")
  , ("Yudkowsky", "Eliezer Yudkowsky")
  , ("elonmusk", "Elon Musk")
  , ("EMostaque", "Emad Mostaque")
  , ("emad", "Emad Mostaque")
  , ("eshear", "Emmett Shear")
  , ("EricSchmidt", "Eric Schmidt")
  , ("emollick", "Ethan Mollick")
  , ("fabianstelzer", "Fabian Stelzer")
  , ("fchollet", "Francois Chollet")
  , ("francoisfleuret", "Francois Fleuret")
  , ("GjMcGowan", "G. J. McGowan")
  , ("garrynewman", "Garry Newman")
  , ("geoffreyirving", "Geoffrey Irving")
  , ("kindgracekind", "Grace Kind")
  , ("GrantSlatton", "Grant Slatton")
  , ("gdb", "Greg Brockman")
  , ("GregKamradt", "Greg Kamradt")
  , ("hannu", "Hannu Rajaniemi")
  , ("ilyasut", "Ilya Sutskever")
  , ("JacobJanerka", "Jacob Janerka")
  , ("jakezward", "Jake Ward")
  , ("mezaoptimizer", "James Campbell")
  , ("repligate", "Janus")
  , ("javilopen", "Javi Lopez")
  , ("mathemagic1an", "Jay Hack")
  , ("JeffDean", "Jeff Dean")
  , ("jeremyphoward", "Jeremy P. Howard")
  , ("Jill_hubley", "Jill Hubley")
  , ("DrJimFan", "Jim Fan")
  , ("_joelsimon", "Joel Simon")
  , ("john__allard", "John Allard")
  , ("ID_AA_Carmack", "John Carmack")
  , ("JSEllenberg", "Jordan Ellenberg")
  , ("joshwhiton", "Josh Whiton")
  , ("thebasepoint", "Joshua Batson")
  , ("joshua_xu_", "Joshua Xu")
  , ("voooooogel", "Theia")
  , ("Jukka Luoma", "Theia")
  , ("Theia Vogel", "Theia")
  , ("mealreplacer", "Julian Hazell")
  , ("juliewdesign_", "Julie W. Design")
  , ("venturetwins", "Justine Moore")
  , ("kanishkamisra", "Kanishka Misra")
  , ("kartographien", "Kart ographien")
  , ("kendrictonn", "Kendric Tonn")
  , ("kenneth0stanley", "Kenneth O. Stanley")
  , ("lmsysorg", "LMSYS Org")
  , ("LeelaChessZero", "Leela Chess Zero")
  , ("Letter_Library", "Letter Library")
  , ("LouisKnightWebb", "Louis Knight-Webb")
  , ("Malcolm_Ocean", "Malcolm Ocean")
  , ("realhashbreaker", "Marc Stevens")
  , ("MarginaliaNu", "Marginalia")
  , ("marvinvonhagen", "Marvin von Hagen")
  , ("mbateman", "Matt Bateman")
  , ("MatthewJBar", "Matthew Bar")
  , ("mckaywrigley", "Mckay Wrigley")
  , ("michael_nielsen", "Michael Nielsen")
  , ("misha_saul", "Misha Saul")
  , ("mayfer", "Murat Ayfer")
  , ("natfriedman", "Nat Friedman")
  , ("NathalieRach", "Nathalie Rach")
  , ("nathan_culley", "Nathan Culley")
  , ("nealagarwal", "Neal Agarwal")
  , ("thecaptain_nemo", "Nemo")
  , ("nickcammarata", "Nick Cammarata")
  , ("nikitabier", "Nikita Bier")
  , ("novelaiofficial", "NovelAI")
  , ("parisba", "Paris Buttfield-Addison")
  , ("patriciogv", "Patricio Gonzalez Vivo")
  , ("patio11", "Patrick McKenzie")
  , ("paulg", "Paul Graham")
  , ("petergyang", "Peter G. Yang")
  , ("npew", "Peter Welinder")
  , ("peterxichen", "Peter Xi Chen")
  , ("philhawksworth", "Phil Hawksworth")
  , ("skirano", "Pietro Schirano")
  , ("pika_labs", "Pika")
  , ("qdrant_engine", "Qdrant")
  , ("rharang", "Rich Harang")
  , ("RichardSocher", "Richard Socher")
  , ("RickLeeJames", "Rick Lee James")
  , ("goodside", "Riley Goodside")
  , ("ritageleta", "Rita Geleta")
  , ("robmen", "Rob Mensching")
  , ("robinsaikia", "Robin Saikia")
  , ("rogerkmoore", "Roger K. Moore")
  , ("krishnanrohit", "Rohit Krishnan")
  , ("rowancheung", "Rowan Cheung")
  , ("ryancbriggs", "Ryan C. Briggs")
  , ("sama", "Sam Altman")
  , ("thesamparr", "Sam Parr")
  , ("sdtoyer", "Sam Toyer")
  , ("sarah_cone", "Sarah Cone")
  , ("shawwn", "Shawn Presser")
  , ("shawwnpresser", "Shawn Presser")
  , ("joshwimmer", "Josh Wimmer")
  , ("daviddebeer", "David Debeer")
  , ("nickgevers", "Nick Gevers")
  , ("shawwwn", "Shawn Presser")
  , ("shawwwwn", "Shawn Presser")
  , ("swyx", "Shawn Wang")
  , ("ShayneRedford", "Shayne Redford")
  , ("sherjilozair", "Sherjil Ozair")
  , ("Suhail", "Suhail Doshi")
  , ("SullyOmarr", "Sully Omarr")
  , ("suchenzang", "Susan Zhang")
  , ("nemocentric", "Thomas Moynihan")
  , ("fortelabs", "Tiago Forte")
  , ("timd_ca", "Tim Davison")
  , ("vykthur", "Victor Dibia")
  , ("VictorTaelin", "Victor Taelin")
  , ("willdepue", "Will Depue")
  , ("williamcusick", "William Cusick")
  , ("ylecun", "Yann LeCun")
  , ("yishan", "Yishan Wong")
  , ("zachweingarten", "Zach Weingarten")
  , ("wenquai", "Zachary Lee")
  , ("retvitr", "Zlatý Retvítr")
  , ("vi", "pinkddle")
  , ("Student", "William Sealy Gosset")
  , ("William Gosset", "William Sealy Gosset")
  , ("William Sealey Gosset", "William Sealy Gosset")
  , ("R.A. Fisher", "R. A. Fisher")
  , ("Fisher", "R. A. Fisher")
  , ("Sutskever", "Ilya Sutskever")
  , ("Engelbart", "Douglas Engelbart")
  , ("Anno", "Hideaki Anno")
  , ("gwern", "Gwern")
  , ("gwernbranwen", "Gwern")
  , ("gwern.branwen", "Gwern")
  , ("Gwern Branwen", "Gwern")
  , ("Branwen", "Gwern")
  , ("Donald E. Knuth", "Donald Knuth")
  , ("Knuth", "Donald Knuth")
  , ("Don Knuth", "Donald Knuth")
  , ("Hans J. Eysenck", "Hans Eysenck")
  , ("Hans Jürgen Eysenck", "Hans Eysenck")
  , ("Eysenck", "Hans Eysenck")
  , ("Frank P. Ramsey", "Frank Ramsey")
  , ("F. P. Ramsey", "Frank Ramsey")
  , ("Polu", "Stanislas Polu")
  , ("spolu", "Stanislas Polu")
  , ("Okada", "Toshio Okada")
  , ("Herbert Simon", "Herbert A. Simon")
  , ("Stephen D. H. Hsu", "Steve Hsu")
  , ("Social Science Genetic Association Consortium", "SSGAC")
  , ("Arm", "Arm Holdings")
  , ("anonymous", "Anonymous")
  , ("anon", "Anonymous")
  , ("anon.", "Anonymous")
  , ("23andMe Research Team", "23andMe")
  , ("R. Impagliazzo", "Russell Impagliazzo")
  , ("Gary L. Drescher", "Gary Drescher")
  , ("Doug Hofstadter", "Douglas Hofstadter")
  , ("Douglas R. Hofstadter", "Douglas Hofstadter")
  , ("Emily Willoughby", "Emily A. Willoughby")
  , ("James Lee", "James J. Lee")
  , ("Timothy P. Lillicrap", "Timothy Lillicrap")
  , ("Samuel Ritter", "Sam Ritter")
  , ("A. Narayanan", "Arvind Narayanan")
  -- The Stanford pediatric cardiologist Daniel Bernstein shares the mathematician’s first and last names.
  , ("djb", "Daniel J. Bernstein")
  , ("John Barrington [Ian Stewart]", "Ian Stewart")
  , ("Daniel C. Dennett", "Daniel Dennett")
  , ("K. Eric Drexler", "Eric Drexler")
  , ("DanHendrycks", "Dan Hendrycks")
  , ("Daniel Hendrycks", "Dan Hendrycks")
  , ("0xDesigner", "Timothy Drisdelle")
  , ("_MG_", "MG")
  , ("_akhaliq", "AK")
  , ("_vztu", "Zhengzhong Tu")
  , ("arankomatsuzaki", "Aran Komatsuzaki")
  , ("mattshumer_", "Matt Shumer")
  , ("R. H. Coase", "Ronald Coase")
  , ("L. A. Belady", "László Bélády")
  , ("Alice R. Spooner", "Alice Spooner")
  , ("hsu_steve", "Steve Hsu")
  , ("Darold Treffert", "Darold A. Treffert")
  , ("ryanqnorth", "Ryan North")
  , ("ryannorth", "Ryan North")
  , ("Robert Ladd Thorndike", "Robert L. Thorndike")
  , ("Robert Thorndike", "Robert L. Thorndike")
  , ("R. Thorndike", "Robert L. Thorndike")
  , ("R. L. Thorndike", "Robert L. Thorndike")
  , ("R.L. Thorndike", "Robert L. Thorndike")
  , ("chrlaf", "Christian Laforte")
  , ("F. Jelinek", "Frederick Jelinek")
  , ("Christopher Fettweis", "Christopher J. Fettweis")
  , ("J. P. Gordon", "James P. Gordon")
  , ("cademetz", "Cade Metz")
  , ("qntm", "Sam Hughes")
  , ("Dorret Boomsma", "Dorret I. Boomsma")
  , ("Sarah Medland", "Sarah E. Medland")
  , ("Ole Andreassen", "Ole A. Andreassen")
  , ("Grant Montgomery", "Grant W. Montgomery")
  , ("Benjamin Neale", "Benjamin M. Neale")
  , ("Tonu Esko", "Tõnu Esko")
  , ("Anders Borglum", "Anders Børglum")
  , ("Anders D. Børglum", "Anders Børglum")
  , ("Yuan YAO", "Yuan Yao")
  , ("Zhi Zheng (郑值)", "Zhi Zheng")
  , ("Ruth J. F. Loos", "Ruth Loos")
  , ("David M. Hougaard", "David Hougaard")
  , ("Andy Jones", "Andy L. Jones")
  , ("Nicolas Hees", "Nicolas Heess")
  , ("Elliot Tucker-Drob", "Elliot M. Tucker-Drob")
  , ("Jon L. Bentley", "Jon Bentley")
  , ("William G. Iacono", "William Iacono")
  , ("Tim Frayling", "Timothy Frayling")
  , ("Timothy M. Frayling", "Timothy Frayling")
  , ("nickwalton00", "Nick Walton")
  , ("matthew_d_green", "Matthew D. Green")
  , ("Jouke- Jan Hottenga", "Jouke-Jan Hottenga")
  , ("vgr", "Venkatesh Rao")
  , ("André Uitterlinden", "André G. Uitterlinden")
  , ("Andre Uitterlinden", "André G. Uitterlinden")
  , ("Andre G. Uitterlinden", "André G. Uitterlinden")
  , ("DimitrisPapail", "Dimitris Papailiopoulos")
  , ("JonBaronforMD", "Jon Baron")
  , ("Andrew Wood", "Andrew R. Wood")
  , ("xkcd", "Randall Munroe")
  , ("Randall Monroe", "Randall Munroe")
  , ("Alexander Berg", "Alexander C. Berg")
  , ("Phúc H. Lê Khắc", "Phuc H. Le Khac")
  , ("Phuc H. Le-Khac", "Phuc H. Le Khac")
  , ("Alan Smeaton", "Alan F. Smeaton")
  , ("Sam Bowman", "Samuel R. Bowman")
  , ("Sam R. Bowman", "Samuel R. Bowman")
  , ("Johan Gunnar Eriksson", "Johan G. Eriksson")
  , ("Steven Piantadosi", "Steven T. Piantadosi")
  , ("Daniel Benjamin", "Daniel J. Benjamin")
  , ("aidangomez", "Aidan Gomez")
  , ("Terho Lehtimaki", "Terho Lehtimäki")
  , ("T. Lehtimaki", "Terho Lehtimäki")
  , ("T. Lehtimäki", "Terho Lehtimäki")
  , ("Philipp D. Koellinger", "Philipp Koellinger")
  , ("Philipp D Koellinger", "Philipp Koellinger")
  , ("P D Koellinger", "Philipp Koellinger")
  , ("P. D. Koellinger", "Philipp Koellinger")
  , ("NoaNabeshima", "Noa Nabeshima")
  , ("Tamara Harris", "Tamara B. Harris")
  , ("Reedik Magi", "Reedik Mägi")
  , ("R. Magi", "Reedik Mägi")
  , ("R. Mägi", "Reedik Mägi")
  , ("tszzl", "Roon")
  , ("Cornelia M. van Duijn", "Cornelia van Duijn")
  , ("arfafax", "Arfafax")
  , ("Aleksander Mądry", "Aleksander Madry")
  , ("wallacetim", "Tim Wallace")
  , ("Loic Yengo", "Loïc Yengo")
  , ("Kari North", "Kari E. North")
  , ("Markus Nöthen", "Markus M. Nöthen")
  , ("Dale Nyholt", "Dale R. Nyholt")
  , ("MParakhin", "Mikhail Parakhin")
  , ("Henry Greely", "Hank Greely")
  , ("Henry T. Greely", "Hank Greely")
  , ("Lude H. Franke", "Lude Franke")
  , ("L. H. Franke", "Lude Franke")
  , ("Leon Gatys", "Leon A. Gatys")
  , ("Jerome Rotter", "Jerome I. Rotter")
  , ("Peter Joshi", "Peter K. Joshi")
  , ("aidan_mclau", "Aidan McLau")
  , ("Zoltan Kutalik", "Zoltán Kutalik")
  , ("smerity", "Stephen Merity")
  , ("S merity", "Stephen Merity")
  , ("S Merity", "Stephen Merity")
  , ("jek", "James Bradbury")
  , ("jekbradbury", "James Bradbury")
  , ("David Porteous", "David J. Porteous")
  , ("MR Jabalameli", "M. Reza Jabalameli")
  , ("Howard Phillips Lovecraft", "H. P. Lovecraft")
  , ("ramsey nasser", "Ramsey Nasser")
  , ("Cornelius Rietveld", "Cornelius A. Rietveld")
  , ("hsfzxjy", "Xie Jingyi")
  , ("Altimor", "Flo Crivello")
  , ("Cecilia Lindgren", "Cecilia M. Lindgren")
  , ("Okada Toshio", "Toshio Okada")
  , ("Michael Owen", "Michael J. Owen")
  , ("Jonathan RI Coleman", "Jonathan R. I. Coleman")
  , ("Jonathan R.I. Coleman", "Jonathan R. I. Coleman")
  , ("srush_nlp", "Alexander M. Rush")
  , ("Sasha Rush", "Alexander M. Rush")
  , ("Alexander Rush", "Alexander M. Rush")
  , ("Anlatan", "NovelAI")
  , ("CFGeek", "Charles Foster")
  , ("RokoMijic", "Roko Mijic")
  , ("JohnLaTwC", "John Lambert")
  , ("Nicholas John Timpson", "Nicholas J. Timpson")
  , ("Nicholas Timpson", "Nicholas J. Timpson")
  , ("Lester Hiatt", "Les Hiatt")
  , ("Lester Richard Hiatt", "Les Hiatt")
  , ("Lester R. Hiatt", "Les Hiatt")
  , ("Jian'an G. Luan", "Jian’an Luan")
  , ("Jian'an Luan", "Jian’an Luan")
  , ("David Hinds", "David A. Hinds")
  , ("Zvi Moshowitz", "Zvi Mowshowitz")
  , ("Zvi", "Zvi Mowshowitz")
  , ("TheZvi", "Zvi Mowshowitz")
  , ("Astralite Heart", "AstraliteHeart")
  , ("astraliteheart", "AstraliteHeart")
  , ("Carrier Michael A.", "Michael A. Carrier")
  , ("Pearce Elizabeth N.", "Elizabeth N. Pearce")
  , ("Samuel Messick (edt)", "Samuel Messick")
  , ("23Skidoo", "Mikhail Glushenkov")
  , ("timothycbates", "Timothy C. Bates")
  , ("Elizabeth Loftus", "Elizabeth F. Loftus")
  , ("Philip Tetlock", "Philip E. Tetlock")
  , ("yvain", "Scott Alexander")
  , ("Abraham A. Palmer", "Abraham Palmer")
  , ("Adebowale A. Adeyemo", "Adebowale Adeyemo")
  , ("Alkes L. Price", "Alkes Price")
  , ("Bengt Holmstrom", "Bengt Holmstr\246m")
  , ("Goncalo Abecasis", "Gon\231alo Abecasis")
  , ("Goncalo R. Abecasis", "Gon\231alo Abecasis")
  , ("Irenaus Eibl-Eibesfeldt", "Iren\228us Eibl-Eibesfeldt")
  , ("M. Csikszentmihalyi", "Mihaly Csikszentmihalyi")
  , ("John P. A. Ioannidis", "John Ioannidis")
  , ("John P.A. Ioannidis", "John Ioannidis")
  , ("David Geary", "David C. Geary")
  , ("Geoffrey E. Hinton", "Geoffrey Hinton")
  , ("Yann Lecun", "Yann LeCun")
  , ("Yann LeCunn", "Yann LeCun")
  , ("Stuart Ritchie", "Stuart J. Ritchie")
  , ("Robert Sternberg", "Robert J. Sternberg")
  , ("Richard Nisbett", "Richard E. Nisbett")
  , ("David Buss", "David M. Buss")
  , ("Arthur Jensen", "Arthur R. Jensen")
  , ("Jurgen Schmidhuber", "J\252rgen Schmidhuber")
  , ("Juergen Schmidhuber", "J\252rgen Schmidhuber")
  , ("J. Schmidhuber", "J\252rgen Schmidhuber")
  , ("dlberes", "Damon Beres")
  , ("Michelle Meyer", "Michelle N. Meyer")
  , ("stefaesthesia", "Stefanie")
  , ("regehr", "John Regehr")
  , ("Bernard S. Greenberg", "Bernard Greenberg")
  , ("Sharon Kardia", "Sharon L. R. Kardia")
  , ("Mika Kähönen", "Kähönen Mika")
  , ("Kathryn Kemper", "Kathryn E. Kemper")
  , ("John Rice", "John P. Rice")
  , ("Jari Marko Lahti", "Jari Lahti")
  , ("James Tiptree Jr.", "Alice B. Sheldon")
  , ("James Tiptree, Jr.", "Alice B. Sheldon")
  , ("James Tiptree, Junior", "Alice B. Sheldon")
  , ("Alice Bradley Sheldon", "Alice B. Sheldon")
  , ("Larry A. Wasserman", "Larry Wasserman")
  , ("David Weir", "David R. Weir")
  , ("Jessica Faul", "Jessica D. Faul")
  , ("Jennifer Smith", "Jennifer A. Smith")
  , ("__anjor", "Anjor Kanekar")
  , ("Zygmunt Z.", "Zygmunt Zajc")
  , ("Nelson Repenning", "Nelson P. Repenning")
  , ("John Sterman", "John D. Sterman")
  , ("John David Sterman", "John D. Sterman")
  , ("mehran__jalali", "Mehran Jalali")
  , ("Outsideness", "Nick Land")
  , ("Henry Volzke", "Henry Völzke")
  , ("habryka", "Oliver Habryka")
  , ("MLP Wikia", "<em>My Little Pony</em> Wikia")
  , ("M L. P. Wikia", "<em>My Little Pony</em> Wikia")
  , ("Ben Domingue", "Benjamin W. Domingue")
  , ("Ben W. Domingue", "Benjamin W. Domingue")
  , ("ashleevance", "Ashlee Vance")
  , ("Richard P. Feynman", "Richard Feynman")
  , ("RobertMMetcalfe", "Robert Metcalfe")
  , ("Bob Metcalfe", "Robert Metcalfe")
  , ("miramurati", "Mira Murati")
  , ("Economist", "<em>The Economist</em>")
  , ("The Economist", "<em>The Economist</em>")
  , ("Economist Magazine", "<em>The Economist</em>")
  , ("DaveShapi", "David Shapiro")
  , ("Robert McGrew", "Bob McGrew")
  , ("bobmcgrewai", "Bob McGrew")
  , ("barret_zoph", "Barret Zoph")
  , ("Misha Laskin", "Michael Laskin")
  , ("Popular Science", "<em>Popular Science</em>")
  , ("Luke_Metz", "Luke Metz")
  , ("OriolVinyalsML", "Oriol Vinyals")
  , ("Colin N. A. Palmer", "Colin Palmer")
  , ("Lukasz Kaiser", "Łukasz Kaiser")
  , ("Benjamin K. Goodrich", "Ben Goodrich")
  , ("Benjamin Goodrich", "Ben Goodrich")
  , ("Joseph R. Biden Junior", "Joe Biden")
  , ("Joseph R. Biden",        "Joe Biden")
  , ("iamaheron_", "heron")
  , ("chillzaza_", "Zahid Khawaja")
  , ("colin_fraser", "Colin Fraser")
  , ("JAAKKO TUOMILEHTO", "Jaakko Tuomilehto")
  , ("Sauers_", "Sauers")
  , ("Tinca Polderman", "Tinca J. C. Polderman")
  , ("sharifshameem", "Sharif Shameem")
  , ("Themistocles (Tim) L. Assimes", "Themistocles L. Assimes")
  , ("Tim L. Assimes", "Themistocles L. Assimes")
  , ("Tim Assimes", "Themistocles L. Assimes")
  , ("Bret C. Devereaux", "Bret Devereaux")
  , ("QiaochuYuan", "Qiaochu Yuan")
  , ("Mohammad Arfan Ikram", "M. Arfan Ikram")
  , ("Arfan Ikram", "M. Arfan Ikram")
  , ("bmk", "Leo Gao")
  , ("bmk.sh", "Leo Gao")
  , ("leogao", "Leo Gao")
  , ("G. Davies", "Gail Davies")
  , ("sashachapin", "Sasha Chapin")
  , ("Daníel Fannar Guðbjartsson", "Daniel F. Gudbjartsson")
  , ("Johan Wouter Jukema", "J. Wouter Jukema")
  , ("Johan W. Jukema", "J. Wouter Jukema")
  , ("J. W. Jukema", "J. Wouter Jukema")
  , ("Anno Hideaki", "Hideaki Anno")
  , ("RichardMCNgo", "Richard Ngo")
  , ("giffmana", "Lucas Beyer")
  , ("Alexander Tabarrok", "Alex Tabarrok")
  , ("andrew_n_carr", "Andrew N. Carr")
  , ("patrickc", "Patrick Collison")
  , ("Elisabeth Widén", "Elisabeth Widen")
  , ("Eco de Geus", "Eco J. C. de Geus")
  , ("Eco J. de Geus", "Eco J. C. de Geus")
  , ("Eco C. de Geus", "Eco J. C. de Geus")
  , ("Eco J C de Geus", "Eco J. C. de Geus")
  , ("Carolina Medina Gomez", "Carolina Medina-Gomez")
  , ("Brenda Penninx", "Brenda W. J. H. Penninx")
  , ("Anne Justice", "Anne E. Justice")
  , ("Raymond M. Smullyan", "Raymond Smullyan")
  , ("Karén Simonyan", "Karen Simonyan")
  , ("Robin L. Carhart-Harris", "Robin Carhart-Harris")
  , ("austinc3301", "Agus")
  , ("M. Kumari", "Meena Kumari")
  , ("M Kumari", "Meena Kumari")
  , ("KE Markon", "Kristian E. Markon")
  , ("Erwin P. Bottinger", "Erwin Böttinger")
  , ("E. P. Bottinger", "Erwin Böttinger")
  , ("Erwin Bottinger", "Erwin Böttinger")
  , ("Erwin P. Böttinger", "Erwin Böttinger")
  , ("E. P. Böttinger", "Erwin Böttinger")
  , ("J.R.R. Tolkien", "J. R. R. Tolkien")
  , ("JRR Tolkien", "J. R. R. Tolkien")
  , ("J R R Tolkien", "J. R. R. Tolkien")
  , ("Edward N. Luttwak", "Edward Luttwak")
  , ("Yuhuai(Tony) Wu", "Yuhuai Wu")
  , ("Yuhuai (Tony) Wu", "Yuhuai Wu")
  , ("Tony Wu", "Yuhuai Wu")
  , ("N. A. Smith", "Noah A. Smith")
  , ("Noahpinion", "Noah Smith#economics")
  , ("Noah Smith", "Noah A. Smith") -- bare name is nearly always the NLP researcher; the economics blogger is "Noah Smith#economics"
  , ("M.E. Thomas", "M. E. Thomas")
  , ("Nicholas James Patterson", "Nick Patterson")
  , ("Nicholas J. Patterson", "Nick Patterson")
  , ("Nicholas Patterson", "Nick Patterson")
  , ("Satu Mannisto", "Satu Männistö")
  , ("Melissa García", "Melissa E. Garcia")
  , ("o1-pro", "ChatGPT-4 o1-pro")
  , ("__nmca__", "Nat McAleese")
  , ("Ines Barroso", "Inês Barroso")
  , ("Hinrich Schutze", "Hinrich Schütze")
  , ("Hinrich Schuetze", "Hinrich Schütze")
  , ("H. Schütze", "Hinrich Schütze")
  , ("United States Patent and Trademark Office", "USPTO")
  , ("hardmaru", "David Ha")
  , ("QuintinPope5", "Quintin Pope")
  , ("Beate St. Pourcain", "Beate St Pourcain")
  , ("Beate Pourcain", "Beate St Pourcain")
  , ("Beate S. Pourcain", "Beate St Pourcain")
  , ("B. S. Pourcain", "Beate St Pourcain")
  , ("Pourcain", "Beate St Pourcain")
  , ("St Pourcain", "Beate St Pourcain")
  , ("AmandaAskell", "Amanda Askell")
  , ("Peter Deutsch", "L. Peter Deutsch")
  , ("ChrisChipMonk", "Chris Lakin")
  , ("Henrik Gronberg", "Henrik Grönberg")
  , ("Henrik Groenberg", "Henrik Grönberg")
  , ("Douglas Summers Stay", "Douglas Summers-Stay")
  , ("_rockt", "Tim Rocktäschel")
  , ("Angela Duckworth", "Angela L. Duckworth")
  , ("M. Douglas McIlroy", "Douglas McIlroy")
  , ("420_gunna", "Sam")
  , ("Christiaan A. de Leeuw", "Christiaan de Leeuw")
  , ("DeepSeek-AI", "DeepSeek")
  , ("SpencrGreenberg", "Spencer Greenberg")
  , ("Aellagirl", "Aella")
  , ("aella_girl", "Aella")
  , ("_sinity", "Sinity")
  , ("nelhage", "Nelson Elhage")
  , ("Francis_YAO", "Francis Yao")
  , ("Francis_YAO_", "Francis Yao")
  , ("James T. Walters", "James T. R. Walters")
  , ("James R. Walters", "James T. R. Walters")
  , ("James Walters", "James T. R. Walters")
  , ("R.Wm. Gosper", "Bill Gosper")
  , ("R. W. Gosper", "Bill Gosper")
  , ("William Gosper", "Bill Gosper")
  , ("Per Hoffman", "Per Hoffmann")
  , ("chrisbarber", "Chris Barber")
  , ("Quoc Le", "Quoc V. Le")
  , ("Pamela Fine Mishkin", "Pamela Mishkin")
  , ("Marjo-Riitta Jarvelin", "Marjo-Riitta Järvelin")
  , ("tamaybes", "Tamay Besiroglu")
  , ("Will Highleyman", "Wilbur H. Highleyman")
  , ("Bill Highleyman", "Wilbur H. Highleyman")
  , ("William Highleyman", "Wilbur H. Highleyman")
  , ("William H. Highleyman", "Wilbur H. Highleyman")
  , ("DCM Liewald", "David C. M. Liewald")
  , ("D.C.M. Liewald", "David C. M. Liewald")
  , ("D Liewald", "David C. M. Liewald")
  , ("D C M Liewald", "David C. M. Liewald")
  , ("DCM. Liewald", "David C. M. Liewald")
  , ("David Cherry McLachlan Liewald", "David C. M. Liewald")
  , ("DeryaTR_", "Derya Unutmaz")
  , ("Sam Cohen", "Samuel T. Cohen")
  , ("Thomas J. Bouchard Junior", "Thomas J. Bouchard")
  , ("Thomas J. Bouchard, Junior", "Thomas J. Bouchard")
  , ("Thomas J. Bouchard Jr", "Thomas J. Bouchard")
  , ("Thomas J. Bouchard Jr.", "Thomas J. Bouchard")
  , ("0xtype", "0xType")
  , ("maxhodak_", "Max Hodak")
  , ("ArtIsLight_", "ArtIsLight")
  , ("_Borriss_", "Borriss")
  , ("ccanonne_", "Clément Canonne")
  , ("Clement Canonne", "Clément Canonne")
  , ("C. Canonne", "Clément Canonne")
  , ("JosephJacks_", "Joseph Jacks")
  , ("JoshuaBlake_", "Joshua Blake")
  , ("_markel___", "Mark Ermolov")
  , ("__meimiya__", "銘宮")
  , ("_Soilleir_", "Soilleir")
  , ("_via_getty_", "Getty")
  , ("VivaLaPanda_", "Panda")
  , ("_jasonwei", "Jason Wei")
  , ("_JeanLannes", "Jean Lannes")
  , ("michelangemoji", "MichelangEmoji Bot")
  , ("_dsevero", "Daniel Severo")
  , ("_Ryobot", "Ryobot")
  , ("Ryobot", "Ryo Nakamura")
  , ("0xfoobar", "foobar")
  , ("_aixile", "Aixile")
  , ("Roel Andre Ophoff", "Roel André Ophoff")
  , ("Paul Vitányi", "Paul M. B. Vitányi")
  , ("Pamela Madden", "Pamela A. F. Madden")
  , ("Ozren Polasek", "Ozren Polašek")
  , ("AaronBergman18", "Aaron Bergman")
  , ("lishali88", "Lisha Li")
  , ("Mikael Landen", "Mikael Landén")
  , ("Michael A. Woodley of Menie, Yr.", "Michael A. Woodley")
  , ("Michael A. Woodley of Menie, Younger", "Michael A. Woodley")
  , ("Michael A. Woodley of Menie", "Michael A. Woodley")
  , ("John W. S. Bradshaw", "John Bradshaw")
  , ("dylan522p", "Dylan Patel")
  , ("Edward Thompson Jaynes", "E. T. Jaynes")
  , ("E. Thompson Jaynes", "E. T. Jaynes")
  , ("Edward T. Jaynes", "E. T. Jaynes")
  , ("Hill Fung Ip", "Hill F. Ip")
  , ("TsviBT", "Tsvi Benson-Tilsen")
  , ("Anna Vinkhuyzen", "Anna A. E. Vinkhuyzen")
  , ("Steve_Yegge", "Steve Yegge")
  , ("Sara Hagg", "Sara Hägg")
  , ("Oleg", "Oleg Kiselyov")
  , ("linear", "nearcyan")
  , ("Linear", "nearcyan")
  , ("near", "nearcyan")
  , ("Near", "nearcyan")
  , ("Nearcyan", "nearcyan")
  , ("Robert A. Heinlein", "Robert Heinlein")
  , ("hippke", "Michael Hippke")
  , ("kundu", "Bornali Kundu")
  , ("gpt2", "GPT-2")
  , ("wrangham", "Richard W. Wrangham")
  , ("skylion", "Aaron Gokaslan")
  , ("Skylion", "Aaron Gokaslan")
  , ("SkyLi0n", "Aaron Gokaslan")
  , ("herbert", "Frank Herbert")
  , ("frankherbert", "Frank Herbert")
  , ("spinrad", "Norman Spinrad")
  , ("normanspinrad", "Norman Spinrad")
  , ("mcnelly", "Willis E. McNelly")
  , ("willismcnelly", "Willis E. McNelly")
  , ("willisemcnelly", "Willis E. McNelly")
  , ("Greg Park", "Gregory Park")
  , ("Bertram Muller-Myhsok", "Bertram Müller-Myhsok")
  , ("Bertram Mueller-Myhsok", "Bertram Müller-Myhsok")
  , ("Lyman Spitzer Junior", "Lyman Spitzer")
  , ("Alena Yaluri", "Alena Stančáková")
  , ("Alena Stančáková Yaluri", "Alena Stančáková")
  , ("Alena Yaluri Stančáková", "Alena Stančáková")
  , ("Alena Stancakova", "Alena Stančáková")
  , ("bryan_johnson", "Bryan Johnson")
  , ("Asa Johansson", "Åsa Johansson")
  , ("mark_riedl", "Mark Riedl")
  , ("Czeslaw Milosz", "Czesław Miłosz")
  , ("C.S. Lewis", "C. S. Lewis")
  , ("Locus Mag", "Locus")
  , ("Locus Magazine", "Locus")
  , ("Steven Levitt", "Steven D. Levitt")
  , ("U de Faire", "Ulf de Faire")
  , ("U. de Faire", "Ulf de Faire")
  , ("de Faire u", "Ulf de Faire")
  , ("Faire U", "Ulf de Faire")
  , ("defaire U", "Ulf de Faire")
  , ("elder_plinius", "Pliny the Liberator")
  , ("nptacek", "Nicholas Ptacek")
  , ("Karin Verweij", "Karin J. H. Verweij")
  , ("Shane Gu", "Shixiang Shane Gu")
  , ("shaneguML", "Shixiang Shane Gu")
  , ("michaeldirda", "Michael Dirda")
  , ("genewolfe", "Gene Wolfe")
  , ("_ceee_", "Cee")
  , ("layer07_yuxi", "Yuxi Liu")
  , ("elidourado", "Eli Dourado")
  , ("kajaykumarr_", "AKR")
  , ("nrehiew_", "wh")
  , ("Hastings", "Hastings Greer")
  , ("Richard J. Fateman", "Richard Fateman")
  , ("Remi Munos", "Rémi Munos")
  , ("Fred B. Cohen", "Fred Cohen")
  , ("Kathy Stirrups", "Kathleen Stirrups")
  , ("jachaseyoung", "Jordan Chase-Young")
  , ("johnclute", "John Clute")
  , ("Xander Balwit", "Alexandra Balwit")
  , ("AlexandraBalwit", "Alexandra Balwit")
  , ("___frye", "frye")
  , ("cube_flipper", "Cube Flipper")
  , ("Irving John Good", "I. J. Good")
  , ("avturchin", "Alexey Turchin")
  , ("KelseyTuoc", "Kelsey Piper")
  , ("ByrneHobart", "Byrne Hobart")
  , ("goodsniff", "Catriona Drummond")
  , ("slatestarcodex", "Scott Alexander")
  , ("tradegal_", "Ricki Heicklen")
  , ("AVMA", "American Veterinary Medical Association")
  , ("andreasschou", "Andreas Schou")
  , ("Sean (Xiang) Ren", "Xiang Ren")
  , ("Sean Xiang Ren", "Xiang Ren")
  , ("Sean Ren", "Xiang Ren")
  , ("g_leech_", "Gavin Leech")
  , ("scd31", "Stephen D.")
  , ("Time magazine", "Time Magazine")
  , ("Time (magazine)", "Time Magazine")
  , ("TIME", "Time Magazine")
  , ("Steve Buyske", "Steven Buyske")
  , ("Claude-4", "Claude-4-opus")
  , ("Claude-4 Opus", "Claude-4-opus")
  , ("Claude 4", "Claude-4-opus")
  , ("Claude-4.5", "Claude-Sonnet-4.5")
  , ("Claude Sonnet-4.5", "Claude-Sonnet-4.5")
  , ("Claude-Sonnet 4.5", "Claude-Sonnet-4.5")
  , ("Claude Sonnet 4.5", "Claude-Sonnet-4.5")
  , ("Claude 4.5", "Claude-Sonnet-4.5")
  , ("JeffLadish", "Jeffrey Ladish")
  , ("Winthrop Niles Kellogg", "Winthrop Kellogg")
  , ("Peter Kovacs", "Péter Kovács")
  , ("Pamela A. Madden", "Pamela A. F. Madden")
  , ("Tang Jie", "Jie Tang")
  , ("Zico Kolter", "J. Zico Kolter")
  , ("Nadia Eghbal", "Nadia Asparouhova")
  , ("GPT-o3-pro", "GPT-4-o3-pro")
  , ("o3-pro", "GPT-4-o3-pro")
  , ("Marie Baekvad-Hansen", "Marie Bækvad-Hansen")
  , ("Marcus R. Munafo", "Marcus R. Munafò")
  , ("_lyraaaa_", "lyra bubbles")
  , ("mitxela", "Tim Alex Jacobs")
  , ("lucalp__", "Luca Perić")
  , ("lucalp", "Luca Perić")
  , ("Wang Xiaodong", "Xiaodong Wang")
  , ("primalpoly", "Geoffrey Miller")
  , ("xai", "X.ai")
  , ("poetengineer__", "Kat Zhang")
  , ("Jeffrey R. O'Connell", "Jeffrey R. O’Connell")
  , ("JE Savage", "Jeanne E. Savage")
  , ("Jean Ferrieres", "Jean Ferrières")
  , ("abramdemski", "Abram Demski")
  , ("GPT-5 pro", "GPT-5 Pro")
  , ("GPT-5-pro", "GPT-5 Pro")
  , ("GPT-5-Pro", "GPT-5 Pro")
  , ("Bourdain", "Anthony Bourdain")
  , ("khoomeik", "Rohan Pandey")
  , ("jvoisin", "Julien Voisin")
  , ("JustineTunney", "Justine Tunney")
  , ("arithmoquine", "Henry")
  , ("Guillaume Letter", "Guillaume Lettre")
  , ("ibab", "Igor Babuschkin")
  , ("Paul Meehl", "Paul E. Meehl")
  , ("__ghostfail", "bool")
  , ("David C. Liewald", "David C. M. Liewald")
  , ("David CM Liewald", "David C. M. Liewald")
  , ("Chen Gang", "Gang Chen")
  , ("mjg59", "Matthew Garrett")
  , ("Wang Hao", "Hao Wang")
  , ("capstellium", "Kat Slota")
  , ("micahulrich", "Micah Ulrich")
  , ("eli_nathan", "Eli Nathan")
  , ("Eli_nathan", "Eli Nathan")
  , ("Anthony John Grenville Hey", "Tony Hey")
  , ("SebastienBubeck", "Sebastien Bubeck")
  , ("polynoamial", "Noam Brown")
  , ("Crémieux", "Cremieux")
  , ("cremieuxrecueil", "Cremieux")
  , ("cremieux", "Cremieux")
  , ("AHomelyHouse", "Joel Trumbo")
  , ("GPT-5.1-pro", "GPT-5.1 Pro")
  , ("GPT-5.1-Pro", "GPT-5.1 Pro")
  , ("GPT-5.1 pro", "GPT-5.1 Pro")
  , ("Dril", "dril")
  , ("Thomas H. Benton", "William Pannapacker")
  , ("Josh Tenenbaum", "Joshua B. Tenenbaum")
  , ("Terry Tao", "Terence Tao")
  , ("Rama Chellappa", "Ramalingam Chellappa")
  , ("cms", "Colin M. Strickland")
  , ("Alan Greene", "Alan Dague-Greene")
  , ("Xiaoping Ren", "Ren Xiaoping")
  , ("100th Coin", "100<sup>th</sup> Coin")
  , ("explain xkcd", "Explain XKCD")
  , ("Explain xkcd", "Explain XKCD")
  , ("Explain Xkcd", "Explain XKCD")
  , ("J. Strother Moore", "J Strother Moore") -- NOTE: yes, really: <https://en.wikipedia.org/wiki/J_Strother_Moore> "J Strother Moore (his first name is the alphabetic character 'J'—not an abbreviated 'J.') is an American computer scientist."
  , ("Kaj_Sotala", "Kaj Sotala")
  , ("aidigest_", "AI Digest")
  , ("User:Cmglee", "CMG Lee")
  , ("Cmglee", "CMG Lee")
  , ("Nano Banana", "Google Nano Banana")
  , ("Nano Banana Pro", "Google Nano Banana Pro")
  , ("Nano Banana Pro 2", "Google Nano Banana Pro 2")
  , ("CartoonsHateHer", "Cartoons Hate Her")
  , ("cartoonshateher", "Cartoons Hate Her")
  , ("Claude-3-sonnet-new", "Claude-3.5-Sonnet")
  , ("JP Aumasson", "J. P. Aumasson")
  , ("J. P. Aumasson", "Jean-Philippe Aumasson")
  , ("gemini-2.5-pro-0325", "Gemini-2.5-pro-0325")
  , ("Gemini-2.5-0325", "Gemini-2.5-pro-0325")
  , ("gemini-2.5-0325", "Gemini-2.5-pro-0325")
  , ("ChatGPT-4o", "GPT-4o")
  , ("ChatGPT 4o", "GPT-4o")
  , ("GPT 4o", "GPT-4o")
  , ("anthropic", "Anthropic")
  , ("openAI", "OpenAI")
  , ("SE Baumeister", "Sebastian-Edgar Baumeister")
  , ("Sebastian E. Baumeister", "Sebastian-Edgar Baumeister")
  , ("S. Sanchez-Roige", "Sandra Sanchez-Roige")
  , ("S Sanchez-Roige", "Sandra Sanchez-Roige")
  , ("Hans-J. Boehm", "Hans-Juergen Boehm")
  , ("Hans-J Boehm", "Hans-Juergen Boehm")
  , ("Dave Akin", "David L. Akin")
  , ("Komura Settai", "Settai Komura")
  , ("Text Encoding Initiative Consortium", "TEI")
  , ("S Abbas Raza", "S. Abbas Raza")
  , ("Ianthi Maria Tsimpli", "Ianthi-Maria Tsimpli")
  , ("dbohdan", "D. Bohdan")
  , ("dbotdan", "D. Bohdan")
  , ("Nancy J. C. Andreasen", "Nancy C. Andreasen")
  , ("Mor Geva", "Mor Geva Pipek")
  , ("chrislakin", "Chris Lakin")
  , ("RichardHanania", "Richard Hanania")
  , ("Kimi K2.5", "Kimi K2.5 Thinking")
  , ("DeepSeek-r1", "DeepSeek-R1")
  , ("Deepseek-r1", "DeepSeek-R1")
  , ("DeepSeek R1", "DeepSeek-R1")
  , ("Deepseek r1", "DeepSeek-R1")
  , ("DeepSeek r1", "DeepSeek-R1")
  , ("johnswentworth", "John Wentworth")
  , ("John S. Wentworth", "John Wentworth")
  , ("john s wentworth", "John Wentworth")
  , ("davidshor", "David Shor")
  , ("Roland G. Fryer Junior", "Roland G. Fryer")
  , ("Roland G. Fryer, Junior", "Roland G. Fryer")
  , ("Roland G. Fryer, Jr", "Roland G. Fryer")
  , ("Roland G. Fryer, Jr.", "Roland G. Fryer")
  , ("Roland G. Fryer Jr.", "Roland G. Fryer")
  , ("Roland G. Fryer Jr", "Roland G. Fryer")
  , ("brand", "Steward Brand")
  , ("42irrationalist", "Sasha Putilin")
  , ("Patrick McKenzie (patio11)", "Patrick McKenzie")
  , ("Ploum", "Lionel Dricot")
  , ("ploum", "Lionel Dricot")
  , ("Martin Golubitsky", "Marty Golubitsky")
  , ("Stanislaw Ulam", "Stanisław Ulam")
  , ("GPT-5.4", "GPT-5.4 Pro")
  , ("Bellard", "Fabrice Bellard")
  , ("Avery Pennarun", "apenwarr")
  , ("Brett Taylor", "Bret Taylor")
  , ("Benjamin Chess", "Ben Chess")
  , ("Benjamin Mann", "Ben Mann")
  , ("APA", "American Psychological Association")
  , ("billpeeb", "Bill Peebles")
  , ("4RH1T3CT0R7", "Artem Lytkin")
  , ("Tim_Hua_", "Tim Hua")
  , ("max_spero_", "Max Spero")
  , ("qwantz", "Ryan North")
  , ("Pmarca", "Marc Andreessen")
  , ("Jonathan T. Barron", "Jon Barron")
  , ("MikeIsaac", "Mike Isaac")
  , ("ChatGPT Image 2.0", "ChatGPT Images 2.0")
  , ("B. Mazur", "Barry Mazur")
  , ("Guy L. Steele Junior", "Guy L. Steele")
  , ("Tim Gowers", "Timothy Gowers")
  , ("LinchZhang", "Linch")
  , ("zeeshanp_", "Zeeshan Patel")
  , ("W. Daniel Hillis", "Danny Hillis")
  , ("William Daniel Hillis", "Danny Hillis")
  , ("William D. Hillis", "Danny Hillis")
  , ("Daniel Hillis", "Danny Hillis")
  , ("zetalyrae", "Fernando Borretti")
  , ("nottombrown", "Tom Brown")
  , ("Levant Alpoge", "Levent Alpöge")
  , ("__alpoge__", "Levent Alpöge")
  , ("industriaalist", "Samip Dahal")
  , ("jacob_drori", "Jacob Drori")
  , ("Wenfeng Liang", "Liang Wenfeng")
  , ("Dan S. Tawfik", "Dan Tawfik")
  , ("gleech", "Gavin Leech")
  , ("Fable", "Claude-5-Fable")
  , ("Mythos", "Claude-5-Mythos")
  , ("Eneasz", "Eneasz Brodski")
  , ("Ryan Moultano", "Ryan Moulton")
  , ("bcherny", "Boris Cherny")
  , ("nosilverv", "Guy")
  , ("Claude-5-Sonnet", "Claude-5-sonnet")
  , ("Claude-5.5-Opus", "Claude-5.5-opus")
  , ("Claude-Opus-5.5", "Claude-5.5-opus")
  , ("Claude-opus-5.5", "Claude-5.5-opus")
  , ("dwillis", "Derek Willis")
  , ("allTheYud", "Eliezer Yudkowsky")
  , ("ben_r_hoffman", "Ben R. Hoffman")
  , ("TMI", "Thinking Machines Inc")
  , ("Thinking Machines", "Thinking Machines Inc")
  , ("Thinking Machines Incorporated", "Thinking Machines Inc")
  , ("Thinking Machines Inc.", "Thinking Machines Inc")
  , ("Thinky", "Thinking Machines Inc")
  , ("Thinky Machines", "Thinking Machines Inc")
  , ("enricobottazzi", "Enrico Bottazzi")
  , ("E Schwitzgebel", "Eric Schwitzgebel")
  , ("fabiensanglard", "Fabien Sanglard")
  , ("anderssandberg", "Anders Sandberg")
  , ("JohnWittle", "John Wittle")
  , ("ClementDelangue", "Clement Delangue")
  , ("tenobrus", "Tenobrus")
  , ("RyanGreenblatt", "Ryan Greenblatt")
  , ("antonhowes", "Anton Howes")
  , ("rubenarslan", "Ruben Arslan")
  , ("JimDMiller", "Jim D. Miller")
  , ("JensenHuang", "Jensen Huang")
  , ("David Kristjanson Duvenaud", "David Duvenaud")
  , ("Eric Anthony Mitchell", "Eric Mitchell")
  , ("deanwball", "Dean W. Ball")
  , ("Nic Cammarata", "Nick Cammarata")
  , ("Richard Posner", "Richard A. Posner")
  , ("Situational Awareness LP", "Leopold Aschenbrenner")
  , ("0x0SojalSec", "Md Ismail Sojal")
  , ("0xZergs", "David Choi")
  , ("_Mira___Mira_", "Mira")
  , ("dylan_ebert_", "Dylan Ebert")
  , ("_aidan_clark_", "Aidan Clark")
  , ("Mario Lucic", "Mario Lučić")
  , ("A. Palotie", "Aarno Palotie")
  , ("John Bjorksten", "Johan Bjorksten")
  , ("dfedman", "David Fedman")
  , ("dginev", "Deyan Ginev")
  , ("doctorveera", "Veera M. Rajagopal")
  , ("eyaler", "Eyal Gruss")
  , ("jfatkey", "Jill Atkey")
  , ("scottleibrand", "Scott Leibrand")
  , ("chigozienri", "Chigozie Nri")
  , ("andrewbadr", "Andrew Badr")
  , ("mattgroh", "Matt Groh")
  , ("thisiswrenn", "David Wrenn")
  , ("mattkrisiloff", "Matt Krisiloff")
  , ("NicholasBardy", "Nicholas Bardy")
  , ("benjamin_hilton", "Benjamin Hilton")
  , ("rjerala", "Roman Jerala")
  , ("AndrewM_Webb", "Andrew M. Webb")
  , ("GuyP", "Guy Parsons")
  , ("d_feldman", "Daniel Feldman")
  , ("orgRem", "Rem Koning")
  , ("GabriellaG439", "Gabriella Gonzalez")
  , ("maccaw", "Alex MacCaw")
  , ("AlbertVilella", "Albert Vilella")
  , ("glenngabe", "Glenn Gabe")
  , ("natanielruizg", "Nataniel Ruiz")
  , ("negamuhia", "Brian Muhia")
  , ("jordanschnyc", "Jordan Schneider")
  , ("thecharlieblake", "Charlie Blake")
  , ("EugeneDyabin", "Eugene Dyabin")
  , ("zerfas33", "Stephen Zerfas")
  , ("shubroski", "Shubhro Saha")
  , ("BHolmesDev", "Ben Holmes")
  , ("YennieJun", "Yennie Jun")
  , ("DavidSHershey", "David Hershey")
  , ("peteromallet", "Peter O’Malley")
  , ("aribo", "Alejandro Ribó")
  , ("CynthiaSavard", "Cynthia Savard Saucier")
  , ("bentossell", "Ben Tossell")
  , ("mickeykats", "Mikhail Kats")
  , ("justinstorre", "Justin Torre")
  , ("krisgulati", "Kris Gulati")
  , ("joshua_saxe", "Joshua Saxe")
  , ("rexsalisbury", "Rex Salisbury")
  , ("aaronkemmer", "Aaron Kemmer")
  , ("VikramParalkar", "Vikram Paralkar")
  , ("jheitzeb", "Joe Heitzeberg")
  , ("vatsal_aggarwal", "Vatsal Aggarwal")
  , ("DaveMonlander", "Dave Monlander")
  , ("Mascobot", "Marco Mascorro")
  , ("ludwig_stumpp", "Ludwig Stumpp")
  , ("gmchariszhang", "Charis Zhang")
  , ("maltoesermalte", "Malte Elson")
  , ("StableDiffusion", "Stable Diffusion")
  , ("adiwyner", "Adi Wyner")
  , ("iamtrickyvik", "Vik Verma")
  , ("chriswolfvision", "Christian Wolf")
  , ("matthewjbar", "Matthew Barnett")
  , ("nomic_ai", "Nomic AI")
  , ("NickADobos", "Nick Dobos")
  , ("AndreTI", "Andre Infante")
  , ("adolfux", "Adolfo Arranz")
  , ("harryaskham", "Harry Askham")
  , ("axpuig", "Axel Puig")
  , ("Naman_Bhalla", "Naman Bhalla")
  , ("joeyliaw", "Joey Liaw")
  , ("ClarkBenham2", "Clark Benham")
  , ("amuseddaman", "Daman Arora")
  , ("jjvincent", "James Vincent")
  , ("frantzfries", "Chris Frantz")
  , ("md_rumpf", "Max Rumpf")
  , ("AaronCharlton", "Aaron Charlton")
  , ("dbcmckee", "Darren Mckee")
  , ("maxkriegers", "Max Krieger")
  , ("BjoernKarmann", "Bjørn Karmann")
  , ("kekecs_zoltan", "Kekecs Zoltán")
  , ("ptrschmdtnlsn", "Peter Schmidt-Nielsen")
  , ("jakekohlhepp", "Jacob Kohlhepp")
  , ("SteveMills", "Steve Mills")
  , ("A_J_Higgins", "Andrew Higgins")
  , ("tobiaschneider", "Tobias Schneider")
  , ("culturaltutor", "The Cultural Tutor")
  , ("davidalmog25", "David Almog")
  , ("hthieblot", "Hubert Thieblot")
  , ("enias", "Enias Cailliau")
  , ("jkronand", "Joel Kronander")
  , ("dandangond", "Dan Dangond")
  , ("richgel999", "Richard Geldreich")
  , ("anarkafkas", "Anar Kafkas")
  , ("SRajdev", "Swapan Rajdev")
  , ("ohlennart", "Lennart Heim")
  , ("zamaan_qureshi", "Zamaan Qureshi")
  , ("kirkouimet", "Kirk Ouimet")
  , ("poetclare", "Clare Pollard")
  , ("danielvf", "Daniel Von Fange")
  , ("DamienMorris", "Damien Morris")
  , ("DerritDeRouen", "Derrit DeRouen")
  , ("DingchangLin", "Dingchang Lin")
  , ("EvaMonkey", "Eva Monkey")
  , ("HunterFelt", "Hunter Felt")
  , ("JasonHazeley", "Jason Hazeley")
  , ("LeoLjubicic66", "Leonardo Ljubičić")
  , ("MagicRealismBot", "Magic Realism Bot")
  , ("MalenaOhl", "Malena Ohl")
  , ("SteveMoraco", "Steve Moraco")
  , ("YahooFinance", "Yahoo Finance")
  , ("amilajack", "Amila Welihinda")
  , ("balzarot", "Davide Balzarotti")
  , ("davidstap", "David Stap")
  , ("erikswahn", "Erik Swahn")
  , ("flantz", "Frank Lantz")
  , ("gdsotnikov", "Grigorii Sotnikov")
  , ("jeffjose", "Jeffrey Jose")
  , ("jeremy_gibbs", "Jeremy Gibbs")
  , ("julianharris", "Julian Harris")
  , ("pbaylies", "Peter Baylies")
  , ("rjhaier", "Richard Haier")
  , ("wc_ratcliff", "Will Ratcliff")
  , ("wowitsmrinal", "Mrinal Mohit")
  , ("rougeux", "Nicholas Rougeux")
  , ("stephenroller", "Stephen Roller")
  , ("Aaroth", "Aaron Roth")
  , ("pulkitology", "Pulkit Agrawal")
  , ("arvind_io", "Arvind Neelakantan")
  , ("AndrewMayne", "Andrew Mayne")
  , ("atrupar", "Aaron Rupar")
  , ("ARGleave", "Adam Gleave")
  , ("Aella_Girl", "Aella")
  , ("AISafetyMemes", "AI Safety Memes")
  , ("aidenybai", "Aiden Bai")
  , ("ak92501", "AK")
  , ("alaindebotton", "Alain de Botton")
  , ("Alan Gow", "Alan J. Gow")
  , ("Alan F. Schatzberg", "Alan Schatzberg")
  , ("Alena Stancáková", "Alena Stančáková")
  , ("AlexKontorovich", "Alex Kontorovich")
  , ("AlexTamkin", "Alex Tamkin")
  , ("Dorialexander", "Alexander Doria")
  , ("AlexTISYoung", "Alexander Strudwick Young")
  , ("Alexandre Bayen", "Alexandre M. Bayen")
  , ("alexeyguzey", "Alexey Guzey")
  , ("Alan Aspuru-Guzik", "Alán Aspuru-Guzik")
  , ("amanrsanger", "Aman Sanger")
  , ("Wattenberger", "Amelia Wattenberger")
  , ("ammaar", "Ammaar Reshi")
  , ("Anders D. Borglum", "Anders D. Børglum")
  , ("andonlabs", "Andon Labs")
  , ("André Barreto", "Andre Barreto")
  , ("BlackHC", "Andreas Kirsch")
  , ("stuhlmueller", "Andreas Stuhlmüller")
  , ("Andrew Heath", "Andrew C. Heath")
  , ("AndrewLampinen", "Andrew Lampinen")
  , ("Andrew Mcintosh", "Andrew M. McIntosh")
  , ("Andrew McIntosh", "Andrew M. McIntosh")
  , ("Andrew Y. Ng", "Andrew Ng")
  , ("Andrew B. Singleton", "Andrew Singleton")
  , ("AndyAyrey", "Andy Ayrey")
  , ("a_greenberg", "Andy Greenberg")
  , ("andy_matuschak", "Andy Matuschak")
  , ("Anil K. Seth", "Anil Seth")
  , ("ankesh_anand", "Ankesh Anand")
  , ("Anna R. Docherty", "Anna Docherty")
  , ("Anna F. Dominiczak", "Anna Dominiczak")
  , ("abacaj", "Anton Bacaj")
  , ("arcprize", "ARC Prize")
  , ("arjunrajlab", "Arjun Raj")
  , ("random_walker", "Arvind Narayanan")
  , ("Aurelio-Jose Figueredo", "Aurelio José Figueredo")
  , ("AxSauer", "Axel Sauer")
  , ("AydaoGMan", "Aydao")
  , ("bneyshabur", "Behnam Neyshabur")
  , ("ben_golub", "Ben Golub")
  , ("benedictevans", "Benedict Evans")
  , ("Benjamin Y. Hayden", "Benjamin Hayden")
  , ("ben_j_todd", "Benjamin Todd")
  , ("Bjorn Ommer", "Björn Ommer")
  , ("Blake A. Richards", "Blake Richards")
  , ("Boban Petrovic", "Boban Petrović")
  , ("borisdayma", "Boris Dayma")
  , ("bradlightcap", "Brad Lightcap")
  , ("moyix", "Brendan Dolan-Gavitt")
  , ("Brian A. Nosek", "Brian Nosek")
  , ("Byeong-Chun Lee", "Byeong Chun Lee")
  , ("calebwatney", "Caleb Watney")
  , ("Candice L. Odgers", "Candice Odgers")
  , ("IntuitMachine", "Carlos E. Perez")
  , ("cmuratori", "Casey Muratori")
  , ("Celia M. T. Greenwood", "Celia Greenwood")
  , ("CharlesCMann", "Charles C. Mann")
  , ("charles_irl", "Charles Frye")
  , ("Charles L. Kooperberg", "Charles Kooperberg")
  , ("Chirag J. Patel", "Chirag Patel")
  , ("ch402", "Chris Olah")
  , ("stucchio", "Chris Stucchio")
  , ("ChrSzegedy", "Christian Szegedy")
  , ("Christina Hultman", "Christina M. Hultman")
  , ("Christina hultman", "Christina M. Hultman")
  , ("chrisjpal", "Christopher Pal")
  , ("ChrisGPotts", "Christopher Potts")
  , ("crschmidt", "Christopher Schmidt")
  , ("Claire M. A. Haworth", "Claire Haworth")
  , ("Claude-3.5-sonnet", "Claude-3.5-Sonnet")
  , ("Claude-4.8-Opus", "Claude-4.8-opus")
  , ("Claude-5 fable", "Claude-5-Fable")
  , ("Claude-5.2-fable", "Claude-5.2-Fable")
  , ("cperciva", "Colin Percival")
  , ("colinraffel", "Colin Raffel")
  , ("jconorgrogan", "Conor Grogan")
  , ("lisperati", "Conrad Barski")
  , ("QuinnyPig", "Corey Quinn")
  , ("doctorow", "Cory Doctorow")
  , ("Dalton C. Conley", "Dalton Conley")
  , ("moreisdifferent", "Dan Elton")
  , ("DanGrover", "Dan Grover")
  , ("Dan Stein", "Dan J. Stein")
  , ("danluu", "Dan Luu")
  , ("DanNeidle", "Dan Neidle")
  , ("RealDanODowd", "Dan O’Dowd")
  , ("danshipper", "Dan Shipper")
  , ("danielbigham", "Daniel Bigham")
  , ("dggoldst", "Daniel G. Goldstein")
  , ("Daniel Chasman", "Daniel I. Chasman")
  , ("DanielJDrucker", "Daniel J. Drucker")
  , ("littmath", "Daniel Litt")
  , ("dpaleka", "Daniel Paleka")
  , ("Daniel E. L. Promislow", "Daniel Promislow")
  , ("danielrussruss", "Daniel Russell#artist")
  , ("Carnage4Life", "Dare Obasanjo")
  , ("David J. Balding", "David Balding")
  , ("Meaningness", "David Chapman")
  , ("David Décary-Hetu", "David Décary-Hétu")
  , ("dweekly", "David E. Weekly")
  , ("David Deming", "David J. Deming")
  , ("davidmanheim", "David Manheim")
  , ("David J. Nutt", "David Nutt")
  , ("DRMacIver", "David R. MacIver")
  , ("Debbie A. Lawlor", "Debbie Lawlor")
  , ("deedydas", "Deedy Das")
  , ("DeepSeek-v3", "DeepSeek-V3")
  , ("DemetriMartin", "Demetri Martin")
  , ("Dennis van der Meer", "Dennis Van der Meer")
  , ("denny_zhou", "Denny Zhou")
  , ("devonzuegel", "Devon Zuegel")
  , ("dpkingma", "Diederik P. Kingma")
  , ("Dilek Hakkani-Tur", "Dilek Hakkani-Tür")
  , ("Dimitris N. Metaxas", "Dimitris Metaxas")
  , ("Dimitris Papail", "Dimitris Papailiopoulos")
  , ("lepikhin", "Dmitry Lepikhin")
  , ("Donald Rubin", "Donald B. Rubin")
  , ("metzlerd", "Donald Metzler")
  , ("Norod78", "Doron Adler")
  , ("deevybee", "Dorothy Bishop")
  , ("D. I. Boomsma", "Dorret I. Boomsma")
  , ("Douglas H. R. Blackwood", "Douglas Blackwood")
  , ("Douglas Detterman", "Douglas K. Detterman")
  , ("Dražen Prelec", "Drazen Prelec")
  , ("dwarkesh_sp", "Dwarkesh Patel")
  , ("zoink", "Dylan Field")
  , ("Eco J. C. De Geus", "Eco J. C. de Geus")
  , ("EdgarDobriban", "Edgar Dobriban")
  , ("Edmund J. S. Sonuga-Barke", "Edmund Sonuga-Barke")
  , ("EileenOrmsby", "Eileen Ormsby")
  , ("Eimear E. Kenny", "Eimear Kenny")
  , ("Eivind Ystrom", "Eivind Ystrøm")
  , ("EladRichardson", "Elad Richardson")
  , ("ebruenig", "Elizabeth Bruenig")
  , ("Emil Kirkegaard", "Emil O. W. Kirkegaard")
  , ("KirkegaardEmil", "Emil O. W. Kirkegaard")
  , ("EmilWallner", "Emil Wallner")
  , ("EpochAIResearch", "Epoch AI")
  , ("ericneyman", "Eric Neyman")
  , ("Eric E. Schadt", "Eric Schadt")
  , ("Eric P. Xing", "Eric Xing")
  , ("erikphoel", "Erik Hoel")
  , ("headinthebox", "Erik Meijer")
  , ("Eshel Ben Jacob", "Eshel Ben-Jacob")
  , ("esthercrawford", "Esther Crawford")
  , ("Euan A. Ashley", "Euan Ashley")
  , ("evanthebouncy", "Evan Pu")
  , ("Explosions In The Sky", "Explosions in the Sky")
  , ("FelixHill84", "Felix Hill")
  , ("Francisco Guzmán", "Francisco Guzman")
  , ("François Lanusse", "Francois Lanusse")
  , ("Francois Chollet", "François Chollet")
  , ("Fruhling V. Rijsdijk", "Frühling Rijsdijk")
  , ("gabrielpeyre", "Gabriel Peyré")
  , ("GaryMarcus", "Gary Marcus")
  , ("genekogan", "Gene Kogan")
  , ("geoffreyhinton", "Geoffrey Hinton")
  , ("geoffreylitt", "Geoffrey Litt")
  , ("Georg B. Ehret", "Georg Ehret")
  , ("George Ehret", "Georg Ehret")
  , ("Hans C. Van Houwelingen", "Hans C. van Houwelingen")
  , ("George V. Dedoussis", "George Dedoussis")
  , ("GlennIsZen", "Glenn Marshall")
  , ("grantslatton", "Grant Slatton")
  , ("Greg S. Corrado", "Greg Corrado")
  , ("gfodor", "Greg Fodor")
  , ("GREGORY M. FAHY", "Gregory M. Fahy")
  , ("Gretchen B. Chapman", "Gretchen Chapman")
  , ("hxiao", "Han Xiao")
  , ("hwchase17", "Harrison Chase")
  , ("HPluckrose", "Helen Pluckrose")
  , ("HLipmaa", "Helger Lipmaa")
  , ("henryfarrell", "Henry Farrell")
  , ("Henry R. Kranzler", "Henry Kranzler")
  , ("Hermine H. Maes", "Hermine Maes")
  , ("hillelogram", "Hillel Wayne")
  , ("cHHillee", "Horace He")
  , ("Hreinn Stefánsson", "Hreinn Stefansson")
  , ("Ian J. Goodfellow", "Ian Goodfellow")
  , ("IrwanBello", "Irwan Bello")
  , ("IvanVendrov", "Ivan Vendrov")
  , ("jack", "Jack Dorsey")
  , ("Jack W. Rae", "Jack Rae")
  , ("Jsevillamol", "Jaime Sevilla")
  , ("Jan Buitelaar", "Jan K. Buitelaar")
  , ("janellecshane", "Janelle Shane")
  , ("Jascha Sohl-dickstein", "Jascha Sohl-Dickstein")
  , ("jasonbaldridge", "Jason Baldridge")
  , ("jasoncrawford", "Jason Crawford")
  , ("jeffrsebo", "Jeff Sebo")
  , ("axboe", "Jens Axboe")
  , ("jephjacques", "Jeph Jacques")
  , ("jayelmnop", "Jesse Mu")
  , ("Jim Van Os", "Jim van Os")
  , ("apples_jimmy", "Jimmy Apples")
  , ("Jing-Hua Zhao", "Jing Hua Zhao")
  , ("Joann E. Manson", "JoAnn E. Manson")
  , ("joeddav", "Joe Davison")
  , ("TheStalwart", "Joe Weisenthal")
  , ("Joel Hirschhorn", "Joel N. Hirschhorn")
  , ("Johan Eriksson", "Johan G. Eriksson")
  , ("Johannes H. Smit", "Johannes Smit")
  , ("jd_pressman", "John David Pressman")
  , ("lemonodor", "John Wiseman")
  , ("Jon Baronfor", "Jon Baron")
  , ("Jonathan Coleman", "Jonathan R. I. Coleman")
  , ("Jonathan W. Schooler", "Jonathan Schooler")
  , ("Plinz", "Joscha Bach")
  , ("jsuarez5341", "Joseph Suarez")
  , ("Josh H. McDermott", "Josh McDermott")
  , ("jbrowder1", "Joshua Browder")
  , ("joshgans", "Joshua S. Gans")
  , ("joshu", "Joshua Schachter")
  , ("ArtirKel", "José Luis Ricón")
  , ("Jouke Jan Hottenga", "Jouke-Jan Hottenga")
  , ("juan_cambeiro", "Juan Cambeiro")
  , ("Juan P. Frías", "Juan Pablo Frias")
  , ("juddrosenblatt", "Judd Rosenblatt")
  , ("juliangough", "Julian Gough")
  , ("Jurgen Del Favero", "Jurgen Del-Favero")
  , ("Buntworthy", "Justin Pinkney")
  , ("JustinWolfers", "Justin Wolfers")
  , ("Janos Kramar", "János Kramár")
  , ("jh_jacobsen", "Jörn-Henrik Jacobsen")
  , ("xuenay", "Kaj Sotala")
  , ("hausman_k", "Karol Hausman")
  , ("kashhill", "Kashmir Hill")
  , ("katrosenfield", "Kat Rosenfield")
  , ("Kathleen E. Stirrups", "Kathleen Stirrups")
  , ("Katri Raikkonen", "Katri Räikkönen")
  , ("Kenneth Kendler", "Kenneth S. Kendler")
  , ("Afinetheorem", "Kevin A. Bryan")
  , ("kesvelt", "Kevin Esvelt")
  , ("KevinAFischer", "Kevin Fischer")
  , ("lacker", "Kevin Lacker")
  , ("Kevin Esvelt", "Kevin M. Esvelt")
  , ("Konrad P. Kording", "Konrad Kording")
  , ("Kurt K. Lohman", "Kurt Lohman")
  , ("kcimc", "Kyle McDonald")
  , ("Laura Scott", "Laura J. Scott")
  , ("LechMazur", "Lech Mazur")
  , ("Lee Cronbach", "Lee J. Cronbach")
  , ("pid_eins", "Lennart Poettering")
  , ("Levant Alpöge", "Levent Alpöge")
  , ("Lindon J. Eaves", "Lindon Eaves")
  , ("thesephist", "Linus Lee")
  , ("lionellevine", "Lionel Levine")
  , ("lmarena_ai", "LMArena")
  , ("OfficialLoganK", "Logan Kilpatrick")
  , ("Loïc Le Marchand", "Loic Le Marchand")
  , ("Louis J. Ptáček", "Louis J. Ptacek")
  , ("Luke J. O’Connor", "Luke O’Connor")
  , ("lukestein", "Luke Stein")
  , ("Maciej Cegłowski", "Maciej Ceglowski")
  , ("Pinboard", "Maciej Ceglowski")
  , ("maksym_andr", "Maksym Andriushchenko")
  , ("Manuel A. Rivas", "Manuel Rivas")
  , ("pmarca", "Marc Andreessen")
  , ("Marian L. Neuhouser", "Marian Neuhouser")
  , ("quasimondo", "Mario Klingemann")
  , ("Mark O. Riedl", "Mark Riedl")
  , ("Martín Farach-Colton", "Martin Farach-Colton")
  , ("mat_kelcey", "Mat Kelcey")
  , ("mattblaze", "Matt Blaze")
  , ("mattsclancy", "Matt Clancy")
  , ("matthen2", "Matt Henderson")
  , ("mhmazur", "Matt Mazur")
  , ("Matthew M. Botvinick", "Matthew Botvinick")
  , ("Matthew E. Hurles", "Matthew Hurles")
  , ("Matthew Robinson", "Matthew R. Robinson")
  , ("Matthias Nießner", "Matthias Niessner")
  , ("mplappert", "Matthias Plappert")
  , ("maxjaderberg", "Max Jaderberg")
  , ("tegmark", "Max Tegmark")
  , ("maxwinga", "Max Winga")
  , ("minimaxir", "Max Woolf")
  , ("maximelabonne", "Maxime Labonne")
  , ("Meghan O’Rourke", "Meghan O'Rourke")
  , ("MelMitchell1", "Melanie Mitchell")
  , ("Melinda C. Mills", "Melinda Mills")
  , ("Michael Bishop", "Michael A. Bishop")
  , ("MichaelFriese10", "Michael Friesen")
  , ("Michael Hout", "Michael Hout")
  , ("Michael T. Lynskey", "Michael Lynskey")
  , ("Michaël Mathieu", "Michael Mathieu")
  , ("MikePFrank", "Michael P. Frank")
  , ("MichaelTrazzi", "Michaël Trazzi")
  , ("mikeyk", "Mike Krieger")
  , ("Mihonarium", "Mikhail Samin")
  , ("balesni", "Mikita Balesni")
  , ("Miles_Brundage", "Miles Brundage")
  , ("mitchellh", "Mitchell Hashimoto")
  , ("Montserrat Garcia-Closas", "Montserrat García-Closas")
  , ("nabeelqu", "Nabeel S. Qureshi")
  , ("So8res", "Nate Soares")
  , ("labenz", "Nathan Labenz")
  , ("nic__carter", "Nic Carter")
  , ("Nicholas Martin", "Nicholas G. Martin")
  , ("N. G. Martin", "Nicholas G. Martin")
  , ("sTeamTraen", "Nick Brown")
  , ("Nicholas Craddock", "Nick Craddock")
  , ("nickchk", "Nick Huntington-Klein")
  , ("nickfloats", "Nick St. Pierre")
  , ("Niplav", "niplav")
  , ("NoahHaber", "Noah Haber")
  , ("Nora Newcombe", "Nora S. Newcombe")
  , ("Norman Thomas Di Giovanni", "Norman Thomas di Giovanni")
  , ("nshepperd1", "nshepperd")
  , ("NunoSempere", "Nuño Sempere")
  , ("olivercameron", "Oliver Cameron")
  , ("OrinKerr", "Orin Kerr")
  , ("OwainEvans_UK", "Owain Evans")
  , ("packyM", "Packy McCormick")
  , ("Pak C. Sham", "Pak Sham")
  , ("paraschopra", "Paras Chopra")
  , ("pascalblanche", "Pascal Blanché")
  , ("Patrick Sullivan", "Patrick F. Sullivan")
  , ("patrickmineault", "Patrick Mineault")
  , ("Patrik K. Magnusson", "Patrik Magnusson")
  , ("Paul F. Christiano", "Paul Christiano")
  , ("Paul Heald", "Paul J. Heald")
  , ("pkedrosky", "Paul Kedrosky")
  , ("paulnovosad", "Paul Novosad")
  , ("PaulREhrlich", "Paul R. Ehrlich")
  , ("paultrillo", "Paul Trillo")
  , ("Paul Brand", "Paul W. Brand")
  , ("Pei Chun Shih", "Pei-Chun Shih")
  , ("peligrietzer", "Peli Grietzer")
  , ("Perminder S. Sachdev", "Perminder Sachdev")
  , ("perrymetzger", "Perry Metzger")
  , ("Peter J. Donnelly", "Peter Donnelly")
  , ("Jason Rentfrow", "Peter J. Rentfrow")
  , ("Peter Hatemi", "Peter K. Hatemi")
  , ("peterwildeford", "Peter Wildeford")
  , ("Philip L. de Jager", "Philip L. De Jager")
  , ("phillip_isola", "Phillip Isola")
  , ("Pim Van Der Harst", "Pim van der Harst")
  , ("Rachel L. Batterham", "Rachel Batterham")
  , ("Raphael Köster", "Raphael Koster")
  , ("raphaelmilliere", "Raphaël Millière")
  , ("raphamilliere", "Raphaël Millière")
  , ("razibkhan", "Razib Khan")
  , ("refikanadol", "Refik Anadol")
  , ("Rémi Gribonval", "Remi Gribonval")
  , ("Rene Kahn", "René S. Kahn")
  , ("Rene S. Kahn", "René S. Kahn")
  , ("Rex E. Jung", "Rex Jung")
  , ("Richard Rose", "Richard J. Rose")
  , ("Richard Sutton", "Richard S. Sutton")
  , ("robbensinger", "Rob Bensinger")
  , ("robertwiblin", "Robert Wiblin")
  , ("Ronald H. Coase", "Ronald Coase")
  , ("Ronald De Vlaming", "Ronald de Vlaming")
  , ("roon", "Roon")
  , ("rainisto", "Roope Rainisto")
  , ("RosieCampbell", "Rosie Campbell")
  , ("wightmanr", "Ross Wightman")
  , ("RubenLaukkonen", "Ruben Laukkonen")
  , ("Ruixiang ZHANG", "Ruixiang Zhang")
  , ("ryan_t_lowe", "Ryan Lowe")
  , ("Sam_McCandlish", "Sam McCandlish")
  , ("sam_paech", "Sam Paech")
  , ("sarahookr", "Sara Hooker")
  , ("SarahTheHaider", "Sarah Haider")
  , ("Satu Männisto", "Satu Männistö")
  , ("emmons_scott", "Scott Emmons")
  , ("scott_e_reed", "Scott Reed")
  , ("seanjwestwood", "Sean J. Westwood")
  , ("rasbt", "Sebastian Raschka")
  , ("sergeykarayev", "Sergey Karayev")
  , ("Sham M. Kakade", "Sham Kakade")
  , ("ShaneLegg", "Shane Legg")
  , ("Shaun M. Purcell", "Shaun Purcell")
  , ("theshawwn", "Shawn Presser")
  , ("sh_reya", "Shreya Shankar")
  , ("ShriramKMurthi", "Shriram Krishnamurthi")
  , ("SimonGColton", "Simon Colton")
  , ("simonw", "Simon Willison")
  , ("Simeon_Cps", "Siméon Campos")
  , ("soumithchintala", "Soumith Chintala")
  , ("StefanFSchubert", "Stefan Schubert")
  , ("supercomposite", "Steph Maj Swanson")
  , ("Stephen J. O’brien", "Stephen J. O’Brien")
  , ("Steve McCarroll", "Steven A. McCarroll")
  , ("Steven levy", "Steven Levy")
  , ("Stephane Jamain", "Stéphane Jamain")
  , ("sundarpichai", "Sundar Pichai")
  , ("Suzan Zhang", "Susan Zhang")
  , ("sebkrier", "Séb Krier")
  , ("TacoCohen", "Taco Cohen")
  , ("iScienceLuvr", "Tanishq Mathew Abraham")
  , ("Scholars_Stage", "Tanner Greer")
  , ("tkasasagi", "Tarin Clanuwat")
  , ("Tatiana M. Foroud", "Tatiana Foroud")
  , ("Tatsunori B. Hashimoto", "Tatsunori Hashimoto")
  , ("Ted_Underwood", "Ted Underwood")
  , ("Teknium1", "Teknium")
  , ("theojaffee", "Theo Jaffee")
  , ("Thomas A. Diprete", "Thomas A. DiPrete")
  , ("tdietterich", "Thomas G. Dietterich")
  , ("ThomasMiconi", "Thomas Miconi")
  , ("tqbf", "Thomas Ptacek")
  , ("Thomas M. Werge", "Thomas Werge")
  , ("Thomas_Woodside", "Thomas Woodside")
  , ("timhwang", "Tim Hwang")
  , ("Tim Rocktaschel", "Tim Rocktäschel")
  , ("Timothy D. Spector", "Tim Spector")
  , ("Todor Markov", "Todor M. Markov")
  , ("tomgoldsteincs", "Tom Goldstein")
  , ("TomerUllman", "Tomer Ullman")
  , ("tracewoodgrains", "TracingWoodgrains")
  , ("TrapitBansal", "Trapit Bansal")
  , ("thetreygoff", "Trey Goff")
  , ("TylerAlterman", "Tyler Alterman")
  , ("Tōnu Esko", "Tõnu Esko")
  , ("Tönu Esko", "Tõnu Esko")
  , ("Urho M. Kujala", "Urho Kujala")
  , ("UrsulaV", "Ursula Vernon")
  , ("vikhyatk", "Vikhyat Korrapati")
  , ("Vince D. Calhoun", "Vince Calhoun")
  , ("conitzer", "Vincent Conitzer")
  , ("haltakov", "Vladimir Haltakov")
  , ("volokuleshov", "Volodymyr Kuleshov")
  , ("Wellcome Trust Case-Control Consortium", "Wellcome Trust Case Control Consortium")
  , ("Wendy K. Chung", "Wendy Chung")
  , ("Wendy S. Slutske", "Wendy Slutske")
  , ("Will Depue", "Will DePue")
  , ("woj_zaremba", "Wojciech Zaremba")
  , ("alxndrdavies", "Xander Davies")
  , ("xsteenbrugge", "Xander Steenbrugge")
  , ("Xavier Márquez", "Xavier Marquez")
  , ("XingyouSong", "Xingyou Song")
  , ("XiranJayZhao", "Xiran Jay Zhao")
  , ("YafahEdelman", "Yafah Edelman")
  , ("yaroslavvb", "Yaroslav Bulatov")
  , ("Ying yang", "Ying Yang")
  , ("YirenLu", "Yiren Lu")
  , ("yoheinakajima", "Yohei Nakajima")
  , ("YongMei Liu", "Yongmei Liu")
  , ("ZachWeiner", "Zach Weinersmith")
  , ("zswitten", "Zack Witten")
  , ("zooko", "Zooko Wilcox-O’Hearn")
  , ("Adam Miklosi", "Ádám Miklósi")
  , ("RiversHaveWings", "Katherine Crowson")
  , ("unltd_dream_co", "Unlimited Dream Co.")
  , ("KaliYuga_ai", "KaliYuga")
  , ("teortaxesTex", "Teortaxes")
  , ("NerdyRodent", "Nerdy Rodent")
  , ("fofrAI", "fofr")
  , ("lefthanddraft", "Wyatt Walls")
  , ("adonis_singh", "Adi Singh")
  , ("scaling01", "Lisan al Gaib")
  , ("advadnoun", "Ryan Murdock")
  , ("gandamu_ml", "gandamu")
  , ("liminal_bardo", "Liminal Bardo")
  , ("HvnsLstAngel", "HeavensLastAngel")
  , ("metasemantic", "Travis Hoppe")
  , ("StoreyDexter", "Dexter Storey")
  , ("backus", "John Backus#Cognito")
  , ("shinboson", "Shin Megami Boson")
  , ("tessera_antra", "antra")
  , ("EErratica", "Encyclopedia Erratica")
  , ("Somnai_dreams", "Somnai")
  , ("dribnet", "Tom White#artist")
  , ("NeuralBricolage", "Helena Sarin")
  , ("KyrickYoung", "Stephen Young#KyrickYoung")
  , ("remi_durant", "Remi Durant")
  , ("dbonneville", "Douglas Bonneville")
  , ("jaguring1", "小猫遊りょう")
  , ("jmilldotdev", "Jonathan Miller#jmilldotdev")
  , ("yacineMTB", "kache")
  , ("oegerikus", "Oege de Moor")
  , ("bryancsk", "Bryan Cheong")
  , ("aibreakfast", "AI Breakfast")
  , ("D_Rod_Tweets", "Danny Rodriguez#D_Rod_Tweets")
  , ("LericDax", "leric")
  , ("dmvaldman", "David Valdman")
  , ("BlinkDL_AI", "Bo Peng")
  , ("elzr", "Eli Parra")
  , ("algekalipso", "Andrés Gómez Emilsson")
  , ("kliu128", "Kevin Liu#kliu128")
  , ("the_wilderless", "River Kenna")
  , ("thinkingshivers", "Shivers")
  , ("usgraphics", "U.S. Graphics Company")
  , ("viemccoy", "Vie McCoy")
  , ("deredleritt3r", "prinz")
  , ("qorprate", "snav")
  , ("jukan05", "Jukan")
  , ("jkeatn", "Jake Eaton")
  , ("aj_dev_smith", "A.J. Smith#dev")
  , ("foodofthegods3", "Lauri Paronen")
  , ("aquariusacquah", "Ken Acquah")
  , ("kikko_fr", "Cyril Diagne")
  , ("oe1cxw", "Claire Xenia Wolf")
  , ("ATNPassion", "All Technique No Passion")
  , ("BioBeef", "Alison Van Eenennaam")
  , ("CALVINGINEERING", "Mechanical Magnificus")
  , ("KKajderowicz", "Kat Kajderowicz")
  , ("SteveSilcox", "Steve Silcox")
  , ("ai_curio", "reachartwork")
  , ("altsoph", "Aleksey Tikhonov")
  , ("jamesjyu", "James Yu")
  , ("rvorias", "Raphael Vorias")
  , ("tectonic", "Andrew Cantino")
  , ("v3ga", "Julien Gachadoat")
  , ("logodaedalus", "Jacob Garbe")
  , ("Flomerboy", "Ryan Mather")
  , ("illustrata_ai", "illustrata")
  , ("Erblicken", "Manuela Kulpa")
  , ("huemin_art", "huemin")
  , ("proximasan", "proxima centauri b")
  , ("embot", "Emily Witt")
  , ("plutopete", "Pluto Pete")
  , ("Joeythemonste", "Joseph Manzella")
  , ("ganbrood", "Ganbrood")
  , ("rom1504", "Romain Beaumont")
  , ("lawderpaul", "Lawder Paul")
  , ("Jam2go", "James Dalzell Hodge")
  , ("bakztfuture", "Bakz T. Future")
  , ("gd3kr", "Aarya Gadekar")
  , ("SatsumaAudio", "Lawrence Steele")
  , ("PDillis", "Diego Porres")
  , ("OakOrobic", "Orobic Oak")
  , ("devdef", "Alex Spirin")
  , ("NilaierMusic", "Nilaier")
  , ("kuizinas", "Gajus Kuizinas")
  , ("Omorfiamorphism", "Magnus Petersen")
  , ("gstsdn", "Augustus Odena")
  , ("cccntu", "Jonathan Chang#cccntu")
  , ("NineOfNein", "Valentine Kozin")
  , ("JonAskonas", "Jon Askonas")
  , ("Timberati", "Norm Benson")
  , ("z_chiang", "Zack Chiang")
  , ("vponamariov", "Victor Ponamariov")
  , ("scottbelsky", "Scott Belsky")
  , ("dust4ai", "Dust")
  , ("AdeptAILabs", "Adept")
  , ("bemmu", "Bemmu Sepponen")
  , ("jasoncbenn", "Jason Benn")
  , ("michellehuang42", "Michelle Huang")
  , ("vladquant", "Vladimir Prelovac")
  , ("nicksaraev", "Nick Saraev")
  , ("gf_256", "cts")
  , ("spiantado", "Steven T. Piantadosi")
  , ("besttrousers", "Matt Darling")
  , ("pythonprimes", "Kenneth Goodman")
  , ("shesek", "Nadav Ivgi")
  , ("jdjkelly", "Joshua Kelly")
  , ("RazRazcle", "Raza Habib")
  , ("RamaswmySridhar", "Sridhar Ramaswamy")
  , ("DrNadolsky", "Spencer Nadolsky")
  , ("PerksPlus0001", "Jason Perkins#PerksPlus0001")
  , ("transitive_bs", "Travis Fischer")
  , ("NolanoOrg", "Nolano")
  , ("MasterTimBlais", "Tim Blais")
  , ("genmon", "Matt Webb#genmon")
  , ("Law_Rhetoric", "Lawrence Newport")
  , ("biz84", "Andrea Bizzotto")
  , ("vagabondjack", "Mike Conover")
  , ("rapha_gl", "Rapha Gontijo Lopes")
  , ("blader", "Siqi Chen")
  , ("jamesbrandecon", "James Brand#economist")
  , ("StudentInfosec", "Joaquin Castellano")
  , ("jessicard", "Jessica Card")
  , ("gillespi", "David Gillespie#gillespi")
  , ("cyrilzakka", "Cyril Zakka")
  , ("pixeljets", "Anthony Sidashin")
  , ("aimikummd", "AIミクMMD")
  , ("daniel_eth", "Daniel Eth")
  , ("y_h_j_e_t", "you-have-just-experienced-things")
  , ("luiz_zacarias", "Luiz Zacarias")
  , ("kenshinsamurai9", "kenshin9000")
  , ("DahnJahn", "Daniel Jahn")
  , ("XuanWan76336628", "Xuan Wang#economist")
  , ("Sirupsen", "Simon Eskildsen")
  , ("JProtzko", "John Protzko")
  , ("octal", "Ryan Lackey")
  , ("literalbanana", "Science Banana")
  , ("Jane_Li911", "Jane Li#journalist")
  , ("maediocre", "maedi")
  , ("alex_peys", "Alex Peysakhovich")
  , ("toyxyz3", "toyxyz")
  , ("matttomic", "Matt Tomic")
  , ("bubblez_jazzy", "Allar Haltsonen")
  , ("TheOtherTravGuy", "Trav Guy")
  , ("TakeChaotic", "chaotic Take")
  , ("Lakhanpatel001", "Lakhan Patel")
  , ("somefoundersalt", "Edward Ge")
  , ("generatorman_ai", "generatorman")
  , ("kane", "Kane Hsieh")
  , ("dissproportion", "Dissproportionately")
  , ("GeorgistSteve", "Stephen Hoskins")
  , ("MelancholyYuga", "Melancholy Yuga")
  , ("thiteanish", "Anish Thite")
  , ("smingleigh", "Custard Smingleigh")
  , ("pararths", "Pararth Shah")
  , ("michaeltefula", "Michael Tefula")
  , ("heyBarsee", "Barsee")
  , ("gametheory101", "William Spaniel")
  , ("ChatGPTapp", "ChatGPT")
  , ("BLMedieval", "British Library Medieval Manuscripts")
  , ("WeirdMedieval", "Weird Medieval Guys")
  , ("ItalyPaleAle", "Alessandro Segala")
  , ("hyuki", "Hiroshi Yuki")
  , ("geepytee", "Gonzalo Espinoza Graham")
  , ("Sheikheddy", "Sheikh Abdur Raheem Ali")
  , ("rmbalt", "Rafael Bulsing")
  , ("daniel_271828", "Daniel Eth")
  , ("Yampeleg", "Yam Peleg")
  , ("Laughing_Mantis", "Greg Linares")
  , ("OpenAIDevs", "OpenAI Developers")
  , ("abhistoria", "Ahab Bdaiwi")
  , ("davis_yoshida", "Davis Yoshida")
  , ("borgeaud_s", "Sebastian Borgeaud")
  , ("finereli", "Eli Finer")
  , ("MartinNebelong", "Martin Nebelong")
  , ("marktenenholtz", "Mark Tenenholtz")
  , ("mbusigin", "Matt Busigin")
  , ("tianle_cai", "Tianle Cai")
  , ("CupiaBart", "Bartłomiej Cupiał")
  , ("klarnaseb", "Sebastian Siemiatkowski")
  , ("justindsmith", "Justin Smith#justindsmith")
  , ("pirroh", "Michele Catasta")
  , ("mpopv", "Matt Popovich")
  , ("RubenHssd", "Ruben Hassid")
  , ("MWeintraubMD", "Michael Weintraub")
  , ("hamandcheese", "Samuel Hammond")
  , ("corbtt", "Kyle Corbitt")
  , ("airkatakana", "Air Katakana")
  , ("CrisGiardina", "Cristiano Giardina")
  , ("nedwards", "Nathan Edwards")
  , ("xf1280", "Fei Xia#robotics")
  , ("denlukia", "Denis Lukianenko")
  , ("mranti", "Michael Anti")
  , ("MuellerSheWrote", "Mueller, She Wrote")
  , ("alanlparker", "Alan Parker#virologist")
  , ("SafetyChanges", "The Midas Project Watchtower")
  , ("MarkoTervio", "Marko Terviö")
  , ("mnvrsngh", "Manvir Singh")
  , ("akella", "Yuri Artiukh")
  , ("wunderwuzzi23", "Johann Rehberger")
  , ("liminal_warmth", "Liminal Warmth")
  , ("maxsloef", "Max Loeffler")
  , ("moultano", "Ryan Moulton")
  , ("jarrodWattsDev", "Jarrod Watts")
  , ("meekaale", "Mikael Brockman")
  , ("PalisadeAI", "Palisade Research")
  , ("flowersslop", "Flowers")
  , ("forshaper", "Ray Doraisamy")
  , ("kohjingyu", "Jing Yu Koh")
  , ("rgilman33", "Rudy Gilman")
  , ("equine__dentist", "horse dentist")
  , ("max_paperclips", "Shannon Sands")
  , ("tom_doerr", "Tom Dörr")
  , ("LukasHozda", "Lukáš Hozda")
  , ("JJitsev", "Jenia Jitsev")
  , ("Shalev_lif", "Shalev Lifshitz")
  , ("wzihanw", "Zihan Wang#Northwestern")
  , ("jonathanroomer", "Jonathan Roomer")
  , ("glassbottommeg", "Megan Fox#gamedev")
  , ("willccbb", "Will Brown#willccbb")
  , ("nblqbl", "Nabil Iqbal")
  , ("raphaelschaad", "Raphael Schaad")
  , ("jonathanfly", "Jonathan Fly")
  , ("dioscuri", "Henry Shevlin")
  , ("jsngr", "Jordan Singer")
  , ("deliprao", "Delip Rao")
  , ("klingefjord", "Oliver Klingefjord")
  , ("MLStreetTalk", "Machine Learning Street Talk")
  , ("chehendriksen", "Christian Hendriksen")
  , ("clockworkwhale", "Clockwork Whale")
  , ("peakji", "Yichao Ji")
  , ("hturan", "Harley Turan")
  , ("poshenloh", "Po-Shen Loh")
  , ("aiordieshow", "AI OR DIE")
  , ("ojoshe", "Joshua Levy#ojoshe")
  , ("Gdgtify", "Gadgetify")
  , ("jie_liu1", "Jie Liu#CUHK")
  , ("mbalunovic", "Mislav Balunović")
  , ("shivamdwn", "Shivam Dewan")
  , ("gizakdag", "Gizem Akdag")
  , ("diffendale", "Dan Diffendale")
  , ("TheAnnaGat", "Anna Gát")
  , ("BosonJoe", "Joe Muller")
  , ("PinstripeBungle", "A-100 gecs")
  , ("xiao_ted", "Ted Xiao")
  , ("kirankling", "Kiran Kling")
  , ("corefpark", "Core Francisco Park")
  , ("jxmnop", "John X. Morris")
  , ("DissidentSoaps", "Dissident Soaps")
  , ("bremen79", "Francesco Orabona")
  , ("d_boeckner", "Dan Boeckner")
  , ("MakeSunsets", "Make Sunsets")
  , ("mrprudence", "Paul Prudence")
  , ("heathwblack", "Heath W. Black")
  , ("theAnujSaharan", "Anuj Saharan")
  , ("htihle", "Håvard Ihle")
  , ("RuiHuang_art", "Rui Huang#artist")
  , ("aaronistan", "Aaron Tan#aaronistan")
  , ("dankuntz", "Daniel Kuntz")
  , ("cameronmattis", "Cameron Mattis")
  , ("sytelus", "Shital Shah")
  , ("adamhfry", "Adam Fry")
  , ("joe_pickrell", "Joe Pickrell")
  , ("jesperengelen", "Jesper van Engelen")
  , ("richardclegg", "Richard G. Clegg")
  , ("eltokh7", "Khaled Eltokhy")
  , ("juanbuis", "Juan Buis")
  , ("gshowitt", "Grant Howitt")
  , ("METR_Evals", "METR")
  , ("bycloudai", "bycloud")
  , ("DopaminePlsMe", "DeeDee")
  , ("joseph_h_garvin", "Joseph Garvin")
  , ("AntounNabhan", "Antoun Nabhan")
  , ("cocktailpeanut", "cocktail peanut")
  , ("HackingLZ", "Justin Elze")
  , ("stalkermustang", "Igor Kotenkov")
  , ("summeryue0", "Summer Yue")
  , ("BeckyLTuch", "Becky Tuch")
  , ("JesusFerna7026", "Jesús Fernández-Villaverde")
  , ("soraofficialapp", "Sora")
  , ("HorribleSanity", "Undine")
  , ("srajagopalan", "Shruti Rajagopalan")
  , ("joshgholder", "Josh Holder")
  , ("bradrcarson", "Brad Carson")
  , ("KaterynaLis", "Kateryna Lisunova")
  , ("econcallum", "Callum Williams")
  , ("akoustov", "Alexander Kustov")
  , ("avt_im", "Alexander Terenin")
  , ("ZeffMax", "Max Zeff")
  , ("Markoslavnic", "Marko Slavnic")
  , ("giansegato", "Gian Segato")
  , ("matthewclifford", "Matt Clifford")
  , ("Mononofu", "Julian Schrittwieser")
  , ("aryaman2020", "Aryaman Arora")
  , ("gdere", "Gabe De Repentigny")
  , ("iroasmas", "Brian Graham#iroasmas")
  , ("TerribleMaps", "Terrible Maps")
  , ("bankof_amERICA", "Erica Levin")
  , ("bonk_inu", "Bonk")
  , ("ConradBastable", "Conrad Bastable")
  , ("FakePsyho", "Psyho")
  , ("Kaju_Nut", "Nirmalya Kajuri")
  , ("petergostev", "Peter Gostev")
  , ("stylewarning", "Robert Smith#Lisp")
  , ("alextoussss", "Alex Toussaint")
  , ("AmerikanLazarus", "American Lazarus")
  , ("mkratsios47", "Michael Kratsios")
  , ("dmitryrybin1", "Dmitry Rybin")
  , ("prof_kamilov", "Ulugbek S. Kamilov")
  , ("GoodfireAI", "Goodfire")
  , ("IsaacKing314", "Isaac King")
  , ("Bayesian0_0", "Bayesian")
  , ("BrettHarrison", "Brett Harrison")
  , ("TheAhmadOsman", "Ahmad Osman")
  , ("mrexodia", "Duncan Ogilvie")
  , ("JenMsft", "Jen Gentleman")
  , ("hilbertspaess", "Jacob Coxon")
  , ("status_effects", "Nick Levine")
  , ("shoucccc", "Chaofan Shou")
  , ("beyarkay", "Boyd Kane")
  , ("thlarsen", "Thomas Larsen")
  , ("sovietvisuals", "Soviet Visuals")
  , ("Lang__Leon", "Leon Lang")
  , ("MatternJustus", "Justus Mattern")
  , ("galenhall", "Galen Hall")
  , ("doodlestein", "Jeffrey Emanuel")
  , ("jquave", "Jameson Quave")
  , ("a_ramabadran", "Aditya Ramabadran")
  , ("jadenitripp", "Jaden Tripp")
  , ("owl_posting", "Abhishaike Mahajan")
  , ("dgant", "Dan Gant")
  , ("danbarker", "Dan Barker#danbarker")
  , ("FilippoTarpini", "Filippo Tarpini")
  , ("spicey_lemonade", "spicylemonade")
  , ("jhong", "James Hong#jhong")
  , ("OpenAINewsroom", "OpenAI")
  , ("int_mon_econ", "International and Monetary Economics Network")
  , ("jamesbrooksco", "James Brooks#jamesbrooksco")
  , ("spreekaway", "Spreek")
  , ("psychiel", "Mariven")
  , ("robocurve", "Robocurve")
  , ("nv_pavlichenko", "Nikita Pavlichenko")
  , ("hugo_edwards_", "Hugo Edwards")
  , ("cocoloba_", "Josh Madeiros")
  , ("RednasVGMtweets", "RednasVGM")
  , ("KarenLorre", "Karen Lorre")
  , ("TheMidasProj", "The Midas Project")
  , ("datingbyblaine", "Blaine Anderson")
  , ("junyu_r", "Junyu Ren")
  , ("jdegoes", "John A. De Goes")
  , ("LH", "Luke Hutchison")
  , ("AnthropicAI", "Anthropic")
  , ("danielsapkota", "Daniel Sapkota")
  , ("jakozloski", "Jake Kozloski")
  , ("ASBeckKnudsen", "Anne Sofie B. Knudsen")
  , ("ArthurB", "Arthur Breitman")
  , ("Austen", "Austen Allred")
  , ("DOTM_Megs_Cloak", "DOTM Megatron's Cloak")
  , ("DevoEvoMed", "Vincent J. Lynch")
  , ("DorothyPax", "The Dorothy Pax")
  , ("DrKowert", "Rachel Kowert")
  , ("EMicrostate", "Jeremy Salkeld")
  , ("GrumplessGrinch", "Sam Burnstein")
  , ("Kane_WMC_Lab", "Michael J. Kane")
  , ("LAGFF", "Los Angeles Greek Film Festival")
  , ("NCA_UK", "National Crime Agency")
  , ("PINguAR", "Pinar Yanardag")
  , ("SizigiStudios", "Sizigi Studios")
  , ("aanand", "Aanand Prasad")
  , ("admittedlyhuman", "Fakey Fakeson")
  , ("atiselsts_lv", "Atis Elsts")
  , ("carlking", "Carl King#carlking")
  , ("cbrew", "Chris Brew#cbrew")
  , ("cross_law_firms", "バーチャルYouTuberすこすこ弁護士")
  , ("edyong209", "Ed Yong")
  , ("greatdismal", "William Gibson")
  , ("guillefix", "Guillermo Valle")
  , ("halcy", "Lorenz Diener")
  , ("jurijfedorov", "Jurij Fedorov")
  , ("khara_inc", "Studio Khara")
  , ("kintopp", "Arno Bosse")
  , ("kirill_igum", "Kirill Igumenshchev")
  , ("knjcode", "Kenji Doi")
  , ("kph3k", "Kathryn Paige Harden")
  , ("layolu", "らよーる")
  , ("me_irl", "the government man")
  , ("methode", "Gary Illyes")
  , ("mietek", "Miëtek Bak")
  , ("modestproposal1", "modest proposal")
  , ("netflix", "Netflix")
  , ("nikillinit", "Nikhil Krishnan")
  , ("orweinberger", "Or Weinberger")
  , ("shockproofbeats", "Séamas O'Reilly")
  , ("sigfpe", "Dan Piponi")
  , ("sonyaellenmann", "Sonya Mann")
  , ("stevenkaas", "Steven Kaas")
  , ("syoyo", "Syoyo Fujita")
  , ("zaidalyafeai", "Zaid Alyafeai")
  , ("Olav Bjerkehagen Smeland", "Olav B. Smeland")
  , ("Jonathan P. Beauchamp", "Jonathan Beauchamp")
  , ("Jimmy Lei Ba", "Jimmy Ba")
  , ("J. M. Starr", "John M. Starr")
  , ("Ian R. Jones", "Ian Jones")
  , ("Takeda", "Yasuhiro Takeda")
  , ("A. M. McIntosh", "Andrew M. McIntosh")
  , ("dseetharaman", "Deepa Seetharaman")
  , ("T. Espeseth", "Thomas Espeseth")
  , ("H.-Erich Wichmann", "H-Erich Wichmann")
  , ("C. R. Gale", "Catharine R. Gale")
  , ("Theophane Weber", "Théophane Weber")
  , ("Tatsu Hashimoto", "Tatsunori Hashimoto")
  , ("Ruben E. Laukkonen", "Ruben Laukkonen")
  , ("Ronan LeBras", "Ronan Le Bras")
  , ("R. Plomin", "Robert Plomin")
  , ("Oddgeir Holmen", "Oddgeir L. Holmen")
  , ("K. Räikkönen", "Katri Räikkönen")
  , ("J. Lahti", "Jari Lahti")
  , ("J. G. Eriksson", "Johan G. Eriksson")
  , ("G. Breen", "Gerome Breen")
  , ("Jorma Vikaari", "Jorma Viikari")
  , ("Jonathan Chang", "Jonathan Chang#cccntu")
  , ("Andrew M. Dai", "Andrew Dai#Google")
  , ("ApocalypseCage", "Apocalypse Cage")
  , ("AstronautSwing", "SwingAstronaut")
  , ("BathysphereHat", "Rabbit Cohen")
  , ("Discobanker", "Disco Central Banker")
  , ("ElonAlertsX", "Elon Alerts")
  , ("Jer_Diamond", "Jeremy Diamond#Jer_Diamond")
  , ("Jukanlosreve", "Jukan")
  , ("KrehbielAuthor", "Jane-Alexandra Krehbiel")
  , ("SisePete", "Pete Sise")
  , ("SullyAugustine", "Sullivan Augustine")
  , ("TILTDHEADS", "Tilt’d Heads")
  , ("TrueTrollish", "TomBytedani")
  , ("WTMMP", "WelcomeToMyMemePage")
  , ("bertcmiller", "Robert Miller#bertcmiller")
  , ("darthtimothy", "Timothy Rice#darthtimothy")
  , ("doodlefrog", "SavannahFaerie")
  , ("drose101", "David Rose#drose101")
  , ("ellerhymes", "Elle Cordova")
  , ("j0wimo", "Jonas Wiedermann-Möller")
  , ("missgaley", "Jocelyn Galey")
  , ("owenbroadcast", "owen cyclops")
  , ("romcabrera", "Romeo Cabrera Arévalo")
  , ("sand7one", "sandrone")
  , ("stasyuha", "Stas Volkov")
  , ("vincentzed_cuda", "Vincent Zhong#vincentzed_cuda")
  , ("yanmeg_build", "yanme")
  , ("Emanuele Rodola", "Emanuele Rodolà")
  , ("Alexander I. Young", "Alexander Strudwick Young")
  , ("I. Reinvang", "Ivar Reinvang")
  , ("Frida Renstrom", "Frida Renström")
  , ("Thibault Fevry", "Thibault Févry")
  , ("Sirkka M. Keinanen-Kiukaanniemi", "Sirkka Keinänen-Kiukaanniemi")
  , ("Maria Jose Ramírez Quintana", "María José Ramírez-Quintana")
  , ("M. V. Simkin", "Mikhail Simkin")
  , ("K. Wesnes", "Keith Wesnes")
  , ("D. M. Warburton", "David M. Warburton")
  , ("M. Jouvet", "Michel Jouvet")
  , ("F. Gonzalez-Lima", "Francisco Gonzalez-Lima")
  , ("J. Bunge", "John Bunge")
  , ("A. Taji", "Acram Taji")
  , ("Sven van der Lee", "Sven J. van der Lee")
  , ("S. J. van der Lee", "Sven J. van der Lee")
  , ("R. L. Williams", "Robert L. Williams") -- deliberately not in `canonicalsWithInitials`: "R. Williams"/"Robert Williams" are too broad
  ]

-- Bylines without a profile which also fit an abbreviation below (one example suffices).
-- These only veto ambiguous spellings. Remove an entry when adding its author link.
otherAuthorsWithInitials :: [T.Text]
otherAuthorsWithInitials = setLike
  [ "Angel Gomez", "Ashley Locke", "Ayush D. Patel", "C. S. Winter", "David A. Scott", "Deborah Hart"
  , "Eric P. Byrne", "Erik C. Johnson", "Jacob Savage", "Jamie A. Cooper", "Jay S. Zou", "Jay Tenenbaum"
  , "Jennifer Vonk", "Jodie Leslie", "Jodilyn Peralta", "Johanna R. Foerster", "John J. Cowan", "KaiRen Ong"
  , "Kamesh Narasimhan", "Kira C. Taylor", "M. Kathleen Caulfield", "Marga Garcia", "Mark S. Stein", "Pan Li"
  , "Paul D. Thompson", "Paul Mitchell", "Pei-Ken Hsu", "Rebecca Strawbridge", "Richard M. Turner"
  , "Robert M. Kaplan", "Ruebena Dawes", "Sean Gordon", "Stephen Witt", "Taylor Brown", "Wei Jee Ong"
  ]

-- tests: unique; none are URLs
canonicalsWithInitials :: [T.Text]
canonicalsWithInitials = setLike
 ["Ingrid Sigfrid Melle", "John T. Riedl", "Ross L. Prentice", "Ralph B. D’Agostino", "Ken K. Ong", "Lenore J. Launer", "Olli T. Raitakari"
  , "Andrew D. Grotzinger", "Penelope A. Lind", "Saul Justin Newman", "Alice B. Sheldon"
  , "Michael N. Weedon", "Felix R. Day", "John A. Peralta", "W. David Hill"
  , "Scott D. Gordon", "Michel G. Nivard", "Howard J. Edenberg", "Cristen Jennifer Willer"
  , "Bruce M. Psaty", "Benjamin W. Domingue", "Tune H. Pers", "Travis T. Mallard", "Lars L. Lind"
  , "Kenneth O. Stanley", "Sarah E. Harris", "Preben Bo Mortensen", "Rodney J. Scott", "Riccardo E. Marioni"
  , "I. J. Good", "Robert J. Cava", "Ilja M. Nolte", "David W. Scott", "Ben A. Oostra"
  , "Edmund L. Gettier", "Aidan N. Gomez", "Rona J. Strawbridge", "Joyce Y. Tung"
  , "Joshua B. Tenenbaum", "Daniel W. Belsky", "Albert Vernon Smith", "Zachary C. Lipton"
  , "Themistocles L. Assimes", "Nilesh J. Samani", "Daniel F. Gudbjartsson", "Kilian Q. Weinberger"
  , "Eli Ayumi Stahl", "Anne Uriu Jackson", "Andrew Tym Hattersley", "Anders Martin Dale"
  , "Alan R. Shuldiner", "Aditya A. Ramesh", "Sonja I. Berndt", "Nicholas A. Furlotte"
  , "Melissa E. Garcia", "Mary F. Feitosa", "John C. Chambers", "John Joseph McGrath"
  , "Ingrid B. Borecki", "Alfred C. Raphelson", "Thomas G. Schulze", "Raymond K. Walters"
  , "Narelle K. Hansell", "Pablo V. Gejman", "Lawrence F. Bielak", "Judith M. Vonk"
  , "Juan Pablo Frias", "Hilary Kiyo Finucane", "Elizabeth G. Holliday", "Devin M. Absher"
  , "Albertine J. Oldehinkel", "Olav B. Smeland", "Timo A. Lakka", "Steven A. McCarroll"
  , "Stephanie H. Witt", "Paul M. Thompson", "Patricia A. Peyser", "Joshua S. Gans"
  , "Nathan E. Sanders", "Andrew C. Yao", "James L. Kennedy", "Sydney A. Asdell"
  , "Emma C. Johnson", "Paul D. MacLean", "Wilbur H. Highleyman", "Caroline M. Nievergelt"
  , "Adam Edward Locke", "Thomas J. Bouchard", "Robert Mitchell Lindner"
  , "Sarah E. Bergen", "Roel André Ophoff", "Peter A. Holmans", "Patricia B. Munroe"
  , "Michael A. Woodley", "Mark J. Caulfield", "E. T. Jaynes", "Iris M. Heid", "Hill F. Ip"
  , "Heather M. Stringham", "Christopher A. Haiman", "Catharina A. Hartman", "Bernhard T. Baune"
  , "Karl T. Compton", "Tom B. Brown", "Saskia P. Hagenaars", "Robert R. McCrae", "Nathan A. Gillespie"
  , "Marian L. Hamshere", "Richard W. Wrangham", "John R. Attia", "Joel Z. Leibo", "Jaspal S. Kooner"
  , "Larry V. Hedges", "Hugh Christian Watkins", "Stephen Cole Kleene", "David C. Glahn"
  , "Bernhard Otto Boehm", "John W. Tukey", "Behrooz Z. Alizadeh", "Aki S. Havulinna"
  , "Richard Sharpe Shaver", "Wouter J. Peyrot", "Wendy L. McArdle", "Peter T. Leeson"
  , "Brian O. Bernstein", "Thorgeir E. Thorgeirsson", "Susan M. Ring", "Stephen S. Rich"
  , "Philip S. Dale", "Lee N. Robbins", "Hyman G. Rickover", "Lucia A. Hindorff"
  , "Peter P. Pramstaller", "Kent M. Pitman", "Louise S. Bicknell", "Laura Jean Bierut"
  , "Grover S. Krantz", "Kent D. Taylor", "Robyn M. Dawes", "Donna Lee Hart", "John I. Nurnberger"
  , "John P. Beilby", "James L. Kirkland", "Jakob N. Foerster", "Harrison J. Kell", "Enda M. Byrne"
  , "Brendan P. Zietsch", "William Bennett Bean", "James E. Cutting", "Allan H. Young", "Tim B. Bigdeli"
  , "Tara C. Matise", "Stephen J. Chanock", "Martin M. Wattenberg", "Richard Karlsson Linnér"
  , "Edwin H. Land", "Patricia A. Boyle", "Marcus R. Munafò", "Lynne R. Wilkens", "Leif C. Groop"
  , "Neil K. Garg", "Abby F. Dernburg", "Emily B. Fox", "Patrick D. Hsu", "Shana O. Kelley"
  , "Stephen R. Quake", "Keri L. Monda", "Jennifer E. Huffman", "Charles M. Dollar"
  , "Aniruddh D. Patel", "James Y. Zou", "Ida L. Surakka", "Jeanne E. Savage", "James B. Potash"
  , "Ross J. Anderson", "Arnold B. Bakker", "Dwayne Richard Hipp", "David C. Liewald", "Elizabeth K. Speliotes"
  , "Douglas F. Levinson", "Blair H. Smith", "Michael J. Wreen", "Andreas J. Forstner", "Clair L. Stong"
  , "Charles Allen Moser", "John A. Leslie", "Robert D. Putnam", "Joel D. Cooper", "Duane A. Compton"
  , "Timo E. Saaristo", "Arthur L. Caplan", "Robert T. Croyle", "Barbara K. Rimer", "Walter J. Ong"
  , "Samuel S. Wilks", "Kenneth Lee Pike", "Richard E. Turner", "Phil Hyoun Lee", "Karthik Rajagopal Narasimhan"
  , "Hunter S. Thompson", "Robert C. Kaplan", "Richard N. Bergman", "Philip B. Mitchell", "Peter S. Chines"
  , "Patrick S. Li", "Noah D. Goodman", "Nitish Shirish Keskar", "Clint M. Sergi", "Mary K. Wojczynski"
  , "M. Saiful Bari", "Robert A. Freitas", "Roland G. Fryer", "Leslie Stephen Coles", "Mathew John Wedel"
  , "Ralph S. Baric", "Jack D. Cowan", "Paul C. Bressloff", "Claire N. Spottiswoode", "Clemens L. Winter"
  , "Hervey M. Cleckley", "Miriam A. Mosing", "Murray B. Stein", "David Samuel Margoliouth", "Guy L. Steele"
  , "Nabeel S. Qureshi", "Robert E. Forsythe", "Alexander Strudwick Young", "George H. Estabrooks", "David L. Waltz"
  , "Stephen A. Ross", "Adolf Leo Oppenheim", "Caroline S. Wagner", "Cassandra Cybele Raver", "A. Douglas Stone", "Paul L. McEuen"]

-- Config tests: unique all, no loops, all values are URLs, no overlap between the non-canonical rewrites & the canonicals, no '&' present in key (usually means a corrupted HTML entity which should be replaced by a Unicode literal)
authorLinkDB :: M.Map T.Text T.Text
authorLinkDB = M.fromList authorLink
authorLink :: [(T.Text, T.Text)]
authorLink = zip authorWpLinkDB (map toWikipediaEnURL authorWpLinkDB) ++ -- we put the WP link first for easier reading/editing, but all WP entries are overridden by by an entry below:
   setLike [ ("George Washington#SS", "https://en.wikipedia.org/wiki/SS_George_Washington")
    , ("Alexey Guzey","https://guzey.com/")
    , ("John Wentworth", "https://www.lesswrong.com/users/johnswentworth")
    , ("Susan B. Olson", "https://www.ohsu.edu/people/susan-b-olson-phd") -- OHSU cytogeneticist (Ma et al 2017); Wikipedia redirects "Susan Olson" to the actress Susan Olsen
    , ("Carl Shulman","https://timelines.issarice.com/wiki/Timeline_of_Carl_Shulman_publications#Full_timeline")
    , ("I. Richard Savage","https://projecteuclid.org/journals/statistical-science/volume-14/issue-1/A-conversation-with-I-Richard-Savage-with-the-assistance-of/10.1214/ss/1009211808.full")
    , ("James Yu","https://jamesyu.org/")
    , ("Kicks Condor","https://www.kickscondor.com/")
    , ("Michael Nielsen","https://michaelnielsen.org/")
    , ("Nick Bostrom","https://nickbostrom.com/")
    , ("Said Achmiz","https://wiki.obormot.net/")
    , ("Shawn Presser","https://x.com/theshawwn")
    , ("Gwern", "/index#abstract")
    , ("Scott Alexander", "https://www.astralcodexten.com/")
    , ("Lucas Beyer", "https://scholar.google.com/citations?user=p2gwhK4AAAAJ")
    , ("Tanner Greer", "https://scholars-stage.org/")
    , ("William Chan", "http://williamchan.ca/")
    , ("Roberto Trotta", "https://robertotrotta.com/")
    , ("Hyeonwoo Kim", "https://hyunw.kim/")
    , ("Scott Cunningham", "https://en.wikipedia.org/wiki/Scott_Cunningham_(economist)")
    , ("Charles A. Taylor", "https://ca-taylor.com/")
    , ("Shi Feng", "https://ihsgnef.github.io/")
    , ("Jonathan Gruber", "https://en.wikipedia.org/wiki/Jonathan_Gruber_(economist)")
    , ("Jacob Andreas", "https://www.mit.edu/~jda/")
    , ("Max Bain", "https://maxbain.com/")
    , ("David Lewis", "https://en.wikipedia.org/wiki/David_Lewis_(philosopher)")
    , ("Xiang Cheng", "https://sites.google.com/berkeley.edu/xiangcheng/home")
    , ("FDA", "https://en.wikipedia.org/wiki/Food_and_Drug_Administration")
    , ("Sergey Slyusarev", "https://github.com/jemmybutton")
    , ("James Richardson", "https://en.wikipedia.org/wiki/James_Richardson_(poet)")
    , ("Morgan McGuire", "https://casual-effects.com/")
    , ("Emily A. Willoughby", "https://emilywilloughby.com/research")
    , ("Dan Luu", "https://danluu.com/")
    , ("James J. Lee", "https://jamesjlee.altervista.org/")
    , ("Ning Ding", "https://scholar.google.com/citations?user=uZXQuYAAAAAJ")
    , ("Yuan Yao", "https://scholar.google.com/citations?user=OOlHr-wAAAAJ")
    , ("Zhi Zheng", "https://scholar.google.com/citations?user=uoYLG8UAAAAJ")
    , ("Xu Han", "https://arxiv.org/search/cs?searchtype=author&query=Han,+X")
    , ("Ye Li", "https://scholar.google.com/citations?user=_gPcuqIAAAAJ")
    , ("Sam Ritter", "https://scholar.google.co.uk/citations?user=dg7wnfAAAAAJ")
    , ("Blake Richards", "https://mila.quebec/en/person/blake-richards/")
    , ("Ian Stewart", "https://en.wikipedia.org/wiki/Ian_Stewart_(mathematician)")
    , ("Mark S. Miller", "https://en.wikipedia.org/wiki/Mark_S._Miller")
    , ("David Décary-Hétu", "https://www.cicc-iccc.org/en/people/regular_researchers/david_decary_hetu")
    , ("Mikel Olazaran", "https://scholar.google.com/citations?user=XoUNbRoAAAAJ")
    , ("Matt Shumer", "https://x.com/mattshumer_")
    , ("Richard Ngo", "https://www.richardcngo.com/")
    , ("M. M. Lehman", "https://en.wikipedia.org/wiki/Manny_Lehman_(computer_scientist)")
    , ("László Bélády", "https://en.wikipedia.org/wiki/L%C3%A1szl%C3%B3_B%C3%A9l%C3%A1dy")
    , ("Sanjiv Kumar", "https://scholar.google.com/citations?user=08CNqrYAAAAJ&view_op=list_works&sortby=pubdate")
    , ("Aapo Kyrola", "https://www.cs.cmu.edu/~akyrola/")
    , ("Abhishek Kumar", "https://scholar.google.com/citations?user=6vghMS0AAAAJ")
    , ("Abigail Fisher", "https://profiles.ucl.ac.uk/4836-abi-fisher")
    , ("Abigail Powers", "https://scholar.google.com/citations?user=f7gqpBIAAAAJ")
    , ("Adriana Munoz", "https://scholar.google.com/citations?user=jlfqfeEAAAAJ")
    , ("A. Jameson", "http://aero-comlab.stanford.edu/jameson/index.html")
    , ("Albert Wong", "https://scholar.google.com/citations?user=Z-JN7vIAAAAJ")
    , ("Alex Calderwood", "https://scholar.google.com/citations?user=TIUe46YAAAAJ")
    , ("Alice Spooner", "https://scholar.google.com/scholar?as_sdt=0%2C21&q=author%3A%22ALR+Spooner%22")
    , ("Jonathan S. Rosenfeld", "https://scholar.google.com/citations?user=8HYnMeYAAAAJ&view_op=list_works&sortby=pubdate")
    , ("Doug Rohrer", "https://scholar.google.com/citations?user=lK2WfTUAAAAJ")
    , ("Kevin Scott", "https://en.wikipedia.org/wiki/Kevin_Scott_(computer_scientist)")
    , ("Samuel J. Gershman", "https://gershmanlab.com/people/sam.html")
    , ("Blake Bordelon", "https://blakebordelon.github.io/")
    , ("Gretchen Krueger", "https://scholar.google.com/citations?user=astFxkwAAAAJ")
    , ("Luke Muehlhauser", "https://lukemuehlhauser.com/")
    , ("Rachel Metz", "https://x.com/rachelmetz")
    , ("Christian Laforte", "https://x.com/chrlaf")
    , ("Daniel Selsam", "https://scholar.google.com/citations?user=yaSqFaEAAAAJ")
    , ("Christopher J. Fettweis", "https://en.wikipedia.org/wiki/Christopher_Fettweis")
    , ("Cade Metz", "https://x.com/cademetz")
    , ("Craig Cannon", "https://craigc.org/")
    , ("Sam Hughes", "https://qntm.org/self")
    , ("Sergey Levine", "https://scholar.google.com/citations?user=8R35rCwAAAAJ")
    , ("Dorret I. Boomsma", "https://en.wikipedia.org/wiki/Dorret_Boomsma")
    , ("Sarah E. Medland", "https://en.wikipedia.org/wiki/Sarah_Medland")
    , ("Jian Yang", "https://en.wikipedia.org/wiki/Jian_Yang_(geneticist)")
    , ("Ole A. Andreassen", "https://scholar.google.com/citations?user=dilW0WsAAAAJ")
    , ("Thomas Werge", "https://scholar.google.com/citations?user=mRphVYYAAAAJ")
    , ("Grant W. Montgomery", "https://scholar.google.com/citations?user=4eOEw-IAAAAJ")
    , ("David Silver", "https://en.wikipedia.org/wiki/David_Silver_(computer_scientist)")
    , ("Luke Zettlemoyer", "https://scholar.google.com/citations?user=UjpbO6IAAAAJ")
    , ("Caroline Hayward", "https://www.ed.ac.uk/profile/caroline-hayward")
    , ("Paul Lichtenstein", "https://ki.se/en/people/paul-lichtenstein")
    , ("Alec Radford", "https://scholar.google.com/citations?user=dOad5HoAAAAJ")
    , ("Tõnu Esko", "https://scholar.google.com/citations?user=pzykPaMAAAAJ")
    , ("Anders Børglum", "https://pure.au.dk/portal/en/persons/anders%40biomed.au.dk")
    , ("Ruth Loos", "https://profiles.mountsinai.org/ruth-loos")
    , ("Unnur Thorsteinsdottir", "https://scholar.google.com/citations?user=Dh2gs1gAAAAJ")
    , ("Koray Kavukcuoglu", "https://scholar.google.com/citations?user=sGFyDIUAAAAJ")
    , ("Gonneke Willemsen", "https://scholar.google.com/citations?user=fjolqosAAAAJ")
    , ("Gail Davies", "https://scholar.google.com/citations?user=N5VMS4cAAAAJ")
    , ("David Hougaard", "https://scholar.google.com/citations?user=UJ7aJC4AAAAJ")
    , ("Aarno Palotie", "https://researchers.mgh.harvard.edu/profile/14173445/Aarno-Palotie")
    , ("Colin Jarvis", "https://x.com/colintjarvis")
    , ("Veikko Salomaa", "https://thl.fi/en/research-and-development/research-professors/veikko-salomaa")
    , ("Nicolas Heess", "https://scholar.google.com/citations?user=79k7bGEAAAAJ")
    , ("Daniel Levy", "https://ai.stanford.edu/~danilevy/")
    , ("Andy L. Jones", "https://andyljones.com/")
    , ("Mike Lewis", "https://scholar.google.com/citations?user=SnQnQicAAAAJ")
    , ("Jon Bentley", "https://en.wikipedia.org/wiki/Jon_Bentley_(computer_scientist)")
    , ("Timothy Frayling", "https://scholar.google.com/citations?user=XWqva80AAAAJ")
    , ("Margaret J. Wright", "https://scholar.google.com/scholar?q=Margaret%20J.%20Wright")
    , ("Lili Milani", "https://www.etis.ee/CV/Lili_Milani/eng/")
    , ("Daniel Rock", "https://www.danielianrock.com/")
    , ("Razvan Pascanu", "https://sites.google.com/view/razp/home")
    , ("Jouke-Jan Hottenga", "https://scholar.google.com/citations?user=lG4IKN8AAAAJ")
    , ("Yi Tay", "https://www.yitay.net/")
    , ("Jianfeng Gao", "https://www.microsoft.com/en-us/research/people/jfgao/")
    , ("Stefano Ermon", "https://scholar.google.com/citations?user=ogXTOZ4AAAAJ")
    , ("André G. Uitterlinden", "https://scholar.google.com/scholar?q=author%3A%22AG+Uitterlinden%22")
    , ("Jakob Grove", "https://scholar.google.com/citations?user=bM9AJ-EAAAAJ")
    , ("Jared Kaplan", "https://sites.krieger.jhu.edu/jared-kaplan/")
    , ("David Warde-Farley", "https://dwf.name/")
    , ("Sherjil Ozair", "https://sherjil.ozair.ai/")
    , ("Srdjan Djurovic", "https://scholar.google.com/citations?user=NcCt9VwAAAAJ")
    , ("Omer Levy", "https://scholar.google.com/citations?user=PZVd2h8AAAAJ")
    , ("Ole Mors", "https://research.com/u/ole-mors")
    , ("Manuel Mattheisen", "https://scholar.google.com/citations?user=uhlDFm4AAAAJ")
    , ("Claire Jordan", "http://members.madasafish.com/~cj_whitehound/")
    , ("Andrew R. Wood", "https://medicine.exeter.ac.uk/people/profile/index.php?web_id=Andrew_Wood")
    , ("Albert Hofman", "https://en.wikipedia.org/wiki/Albert_Hofman_(epidemiologist)")
    , ("Eric Boerwinkle", "https://www.hgsc.bcm.edu/people/boerwinkle-e")
    , ("Jascha Sohl-Dickstein", "https://scholar.google.com/citations?user=-3zYIjQAAAAJ")
    , ("Jia Deng", "https://scholar.google.com/citations?user=U3Eub-EAAAAJ")
    , ("Sanjeev Satheesh", "https://scholar.google.com/citations?user=VUi7eM8AAAAJ")
    , ("Jonathan Krause", "https://scholar.google.com/citations?user=7DwDYzkAAAAJ")
    , ("Michael J. Bernstein", "https://scholar.google.com/citations?user=9CDiC-gAAAAJ")
    , ("Michael S. Bernstein", "https://hci.stanford.edu/msb/")
    , ("Leopold Aschenbrenner", "https://en.wikipedia.org/wiki/Leopold_Aschenbrenner")
    , ("Hao Su", "https://cseweb.ucsd.edu/~haosu/")
    , ("Alexander C. Berg", "https://en.wikipedia.org/wiki/Alexander_Berg")
    , ("Zhiheng Huang", "https://scholar.google.com/citations?user=uW8JaBsAAAAJ")
    , ("Sean Ma", "https://scholar.google.com/citations?user=WLj6zycAAAAJ")
    , ("Aditya Khosla", "https://people.csail.mit.edu/khosla/")
    , ("Jong Wook Kim", "https://jongwook.kim/")
    , ("Sandhini Agarwal", "https://scholar.google.com/citations?user=8UZIqcoAAAAJ")
    , ("Phuc H. Le Khac", "https://lkhphuc.com/")
    , ("George Berzsenyi", "https://www.npr.org/2019/04/07/707326070/a-math-teachers-life-summed-up-by-the-gifted-students-he-mentored")
    , ("Alan F. Smeaton", "https://en.wikipedia.org/wiki/Alan_Smeaton")
    , ("Samuel R. Bowman", "https://cims.nyu.edu/~sbowman/")
    , ("Felix Hill", "https://fh295.github.io/")
    , ("Alex Wang", "https://w4ngatang.github.io/")
    , ("Julian Michael", "https://julianmichael.org/")
    , ("Amanpreet Singh", "https://apsdehal.in/")
    , ("Robert Geirhos", "https://scholar.google.com/citations?user=w3kGtMIAAAAJ")
    , ("Percy Liang", "https://cs.stanford.edu/~pliang/")
    , ("Johan G. Eriksson", "https://medicine.nus.edu.sg/researcher/johan-gunnar-eriksson/")
    , ("Matthias Bethge", "https://scholar.google.com/citations?user=0z0fNxUAAAAJ")
    , ("Jacob Steinhardt", "https://jsteinhardt.stat.berkeley.edu/")
    , ("Steven T. Piantadosi", "https://colala.berkeley.edu/people/piantadosi/")
    , ("Christian Gieger", "https://orcid.org/0000-0001-6986-9554")
    , ("Zhilin Yang", "https://scholar.google.com/citations?user=7qXxyJkAAAAJ")
    , ("Daniel J. Benjamin", "https://scholar.google.com/citations?user=wIEUEuYAAAAJ")
    , ("Harry Campbell", "https://scholar.google.com/citations?user=ihShJe0AAAAJ")
    , ("Steven Basart", "https://stevenbas.art/")
    , ("Najaf Amin", "https://scholar.google.com/citations?user=m1eR5vkAAAAJ")
    , ("Terho Lehtimäki", "https://www.tuni.fi/en/terho-lehtimaki")
    , ("Richard Socher", "https://www.socher.org/")
    , ("Jonathan Ho", "http://www.jonathanho.me/")
    , ("Colin Raffel", "https://colinraffel.com/")
    , ("Philipp Koellinger", "http://www.philipp-koellinger.com/")
    , ("Erik Ingelsson", "https://wavelifesciences.com/company/leadership/executives/erik-ingelsson-md-phd/")
    , ("Noa Nabeshima", "https://x.com/NoaNabeshima")
    , ("Ethan Mollick", "https://x.com/emollick")
    , ("Tamara B. Harris", "https://www.healthandagingpolicy.org/fellows/tamara-harris-md-ms/")
    , ("Reedik Mägi", "https://scholar.google.com/citations?user=mKbe4v0AAAAJ")
    , ("Caiming Xiong", "http://cmxiong.com/")
    , ("Andrew Snyder-Beattie", "https://www.openphilanthropy.org/about/team/andrew-snyder-beattie/")
    , ("Michael Page", "https://arxiv.org/search/cs?searchtype=author&query=Page,+M")
    , ("Ben Garfinkel", "https://www.benmgarfinkel.com/")
    , ("Miles Brundage", "https://www.milesbrundage.com/")
    , ("Jelena Luketina", "https://scholar.google.com/citations?user=zpil5xkAAAAJ")
    , ("Igor Mordatch", "https://scholar.google.com/citations?user=Vzr1RukAAAAJ")
    , ("Fernando Rivadeneira", "https://scholar.google.com/scholar?as_sdt=0%2C21&q=author%3A%22F+Rivadeneira%22")
    , ("Gudmar Thorleifsson", "https://research.com/u/gudmar-thorleifsson-1")
    , ("Arfafax", "https://x.com/arfafax")
    , ("Zihang Dai", "https://scholar.google.com/citations?user=uZqsVXkAAAAJ")
    , ("Hannaneh Hajishirzi", "https://homes.cs.washington.edu/~hannaneh/")
    , ("Alexander Teumer", "https://www2.medizin.uni-greifswald.de/psych/ueber-uns/leitungmitarbeiter/alexander-teumer/")
    , ("Aleksander Madry", "http://madry.mit.edu/")
    , ("Joaquin Quiñonero Candela", "https://quinonero.net/")
    , ("Lilian Weng", "https://lilianweng.github.io/")
    , ("Abdel Abdellaoui", "https://scholar.google.com/citations?user=hsyseKEAAAAJ")
    , ("Stella Biderman", "https://www.stellabiderman.com/")
    , ("Loïc Yengo", "https://researchers.uq.edu.au/researcher/14187")
    , ("Kari E. North", "https://scholar.google.com/citations?user=gelzK1EAAAAJ")
    , ("Emily Mullin", "https://www.emilymullin.com/")
    , ("Frank Hutter", "https://ml.informatik.uni-freiburg.de/profile/hutter/")
    , ("Yiming Yang", "https://www.cs.cmu.edu/~./yiming/")
    , ("Po-Ru Loh", "https://dms.hms.harvard.edu/people/po-ru-loh")
    , ("Daniel I. Chasman", "https://prevmed.bwh.harvard.edu/daniel-i-chasman-phd/")
    , ("Markus Perola", "https://scholar.google.com/citations?user=0m3tqBEAAAAJ")
    , ("Markus M. Nöthen", "https://scholar.google.com/citations?user=owiOkEkAAAAJ")
    , ("Henning Tiemeier", "https://www.hsph.harvard.edu/profile/henning-tiemeier/")
    , ("Dale R. Nyholt", "https://en.wikipedia.org/wiki/Dale_R._Nyholt")
    , ("Mikhail Parakhin", "https://x.com/MParakhin")
    , ("Adam Mastroianni", "https://www.adammastroianni.com/")
    , ("Vilmundur Gudnason", "https://scholar.google.com/citations?user=eDkARCwAAAAJ")
    , ("Lude Franke", "https://www.rug.nl/staff/l.h.franke/cv")
    , ("Leon A. Gatys", "https://scholar.google.com/citations?user=ADMVEmsAAAAJ")
    , ("Jerome I. Rotter", "https://lundquist.org/jerome-i-rotter-md")
    , ("Alexander S. Ecker", "https://openreview.net/profile?id=~Alexander_S_Ecker1")
    , ("Samuli Ripatti", "https://scholar.google.com/citations?user=BkWwC18AAAAJ")
    , ("Peter K. Joshi", "https://scholar.google.co.uk/citations?user=HRgG478AAAAJ")
    , ("Julio Rosenstock", "https://www.cardiometabolichealth.org/faculty/julio-rosenstock/")
    , ("John R. B. Perry", "https://www.johnomics.co.uk/about")
    , ("Aidan McLau", "https://x.com/aidan_mclau")
    , ("Zoltán Kutalik", "https://wp.unil.ch/sgg/zoltan/")
    , ("Stephen Merity", "https://state.smerity.com/")
    , ("Michel G. Nivard", "https://scholar.google.com/citations?user=omRGPjUAAAAJ")
    , ("Guy Lever", "https://scholar.google.com/citations?user=1XgR518AAAAJ")
    , ("Thomas Moynihan", "https://thomasmoynihan.xyz/")
    , ("James Bradbury", "https://x.com/jekbradbury")
    , ("David J. Porteous", "https://www.ed.ac.uk/profile/professor-david-porteous")
    , ("Andrew P. Morris", "https://www.liverpool.ac.uk/health-and-life-sciences/staff/andrew-morris/")
    , ("Stavroula Kanoni", "https://www.qmul.ac.uk/whri/people/academic-staff/items/kanonistavroula.html")
    , ("Luigi Ferrucci", "https://irp.nih.gov/pi/luigi-ferrucci")
    , ("John Schulman", "http://joschu.net/")
    , ("Jing Hua Zhao", "https://jinghuazhao.github.io/")
    , ("Jacob Hilton", "https://www.jacobh.co.uk/")
    , ("Hreinn Stefansson", "https://scholar.google.is/citations?user=BsBsqS0AAAAJ")
    , ("Deepa Seetharaman", "https://x.com/dseetharaman")
    , ("Yongmei Liu", "https://medicine.duke.edu/profile/yongmei-liu")
    , ("Cornelius A. Rietveld", "https://scholar.google.com/citations?user=EEqPJRYAAAAJ")
    , ("Sheng Shen", "https://sincerass.github.io/")
    , ("Steve Hsu", "https://stevehsu.substack.com/")
    , ("Spencer Greenberg", "https://www.spencergreenberg.com/")
    , ("Xie Jingyi", "https://github.com/hsfzxjy")
    , ("Flo Crivello", "https://flocrivello.com/")
    , ("Cecilia M. Lindgren", "https://en.wikipedia.org/wiki/Cecilia_Lindgren")
    , ("Toshio Okada", "https://en.wikipedia.org/wiki/Toshio_Okada")
    , ("Michael J. Owen", "https://en.wikipedia.org/wiki/Michael_Owen_(psychiatrist)")
    , ("Mantas Mazeika", "https://scholar.google.com/citations?user=fGeEmLQAAAAJ")
    , ("Jonathan R. I. Coleman", "https://www.kcl.ac.uk/people/jonathan-coleman")
    , ("Alexander M. Rush", "https://rush-nlp.com/")
    , ("W. David Hill", "https://scholar.google.com/citations?user=evn79GkAAAAJ")
    , ("Scott D. Gordon", "https://research.com/u/scott-d-gordon")
    , ("John Lambert", "https://x.com/JohnLaTwC")
    , ("Owain Evans", "https://owainevans.github.io/")
    , ("Ross Girshick", "https://scholar.google.com/citations?user=W8VIEZgAAAAJ")
    , ("Nicholas J. Timpson", "https://scholar.google.com/citations?user=jRYUWdUAAAAJ")
    , ("Kristian Hveem", "https://scholar.google.com/citations?user=epz0IZIAAAAJ")
    , ("Sasha Chapin", "https://www.sashachapin.com/")
    , ("Les Hiatt", "https://en.wikipedia.org/wiki/Lester_Hiatt")
    , ("Jian’an Luan", "https://www.mrc-epid.cam.ac.uk/people/jianan-luan/")
    , ("Jack Clark", "https://jack-clark.net/about/")
    , ("David A. Hinds", "https://scholar.google.com/citations?user=epTHxM0AAAAJ")
    , ("Aditya Grover", "https://scholar.google.com/citations?user=oOhnPUgAAAAJ")
    , ("Junxiong Wang", "https://www.cs.cornell.edu/~junxiong/")
    , ("Mikhail Glushenkov", "https://github.com/23Skidoo")
    , ("Tri Dao", "https://tridao.me/")
    , ("Antonio Torralba", "https://mitibmwatsonailab.mit.edu/people/antonio-torralba/")
    , ("Robin Sloan", "https://www.robinsloan.com/")
    , ("Yukinori Okada", "https://www.osaka-u.ac.jp/en/news/global_outlook/research_highlights/research_highlights201807_1")
    , ("Thomas Wolf", "https://thomwolf.io/")
    , ("Michelle N. Meyer", "https://www.michellenmeyer.com/")
    , ("Aaron Courville", "https://scholar.google.com/citations?user=km6CP8cAAAAJ")
    , ("Eric Jang", "https://evjang.com/about/")
    , ("Stefanie", "https://x.com/stefaesthesia")
    , ("John Regehr", "https://en.wikipedia.org/wiki/John_Regehr")
    , ("Sharon L. R. Kardia", "https://en.wikipedia.org/wiki/Sharon_Kardia")
    , ("Nikita Nangia", "https://scholar.google.com/citations?user=DoXtjzcAAAAJ")
    , ("Kähönen Mika", "https://scholar.google.com/citations?user=fZXV3C8AAAAJ")
    , ("Laurens van der Maaten", "https://lvdmaaten.github.io/")
    , ("H. Tracy Hall", "https://en.wikipedia.org/wiki/Tracy_Hall")
    , ("Kathryn E. Kemper", "https://imb.uq.edu.au/profile/1720/kathryn-kemper")
    , ("John P. Rice", "https://profiles.wustl.edu/en/persons/john-rice")
    , ("Jari Lahti", "https://scholar.google.com/citations?user=3qAsiw8AAAAJ")
    , ("F. Filce Leek", "/doc/history/1986-dixon.pdf")
    , ("Alice B. Sheldon", "https://en.wikipedia.org/wiki/James_Tiptree_Jr.")
    , ("Larry Wasserman", "https://en.wikipedia.org/wiki/Larry_A._Wasserman")
    , ("Michael L. Smith", "https://scholar.google.com/citations?user=lREVIHgAAAAJ")
    , ("David R. Weir", "https://hrs.isr.umich.edu/about/scientific-leadership/david-r-weir")
    , ("Andy Zou", "https://andyzoujm.github.io/")
    , ("Albert Gu", "https://scholar.google.com/citations?user=DVCHv1kAAAAJ")
    , ("Michael N. Weedon", "https://medicine.exeter.ac.uk/people/profile/index.php?web_id=Michael_Weedon")
    , ("Mordechai Guri", "https://www.wired.com/story/air-gap-researcher-mordechai-guri/")
    , ("Merete Nordentoft", "https://ikm.ku.dk/english/contact/specialties/psychiatry/?pure=en%2Fpersons%2Fmerete-nordentoft(6d0fe19c-7c81-463b-8bc8-822d71584b69).html")
    , ("John M. Starr", "https://research.com/u/john-m-starr")
    , ("Jessica D. Faul", "https://hrs.isr.umich.edu/about/scientific-leadership/jessica-faul")
    , ("Jennifer A. Smith", "https://sph.umich.edu/faculty-profiles/smith-jennifer.html")
    , ("Casey Handmer", "https://www.caseyhandmer.com/")
    , ("Kazutaka Kurihara", "https://sites.google.com/site/qurihara/top-english")
    , ("Koji Tsukada", "https://mobiquitous.com/index-e.html")
    , ("Anjor Kanekar", "https://anjor.xyz/")
    , ("Zygmunt Zajc", "https://fastml.com/about/")
    , ("Nelson P. Repenning", "https://mitsloan.mit.edu/faculty/directory/nelson-p-repenning")
    , ("John D. Sterman", "https://en.wikipedia.org/wiki/John_Sterman")
    , ("Mehran Jalali", "https://x.com/mehran__jalali")
    , ("Richard J. Sullivan", "https://en.wikipedia.org/wiki/Sir_Richard_Sullivan,_1st_Baronet")
    , ("Henry Völzke", "https://scholar.google.com/citations?user=k3hYjjYAAAAJ")
    , ("Felix R. Day", "https://scholar.google.com/citations?user=UtxHZp8AAAAJ")
    , ("Andrew D. Grotzinger", "https://www.colorado.edu/ibg/andrew-grotzinger")
    , ("Alan F. Wright", "https://research.com/u/alan-f-wright")
    , ("Oliver Habryka", "https://www.lesswrong.com/users/habryka4")
    , ("Ben Pace", "https://www.lesswrong.com/users/benito")
    , ("John A. Peralta", "http://www.johnperaltafineart.com/meet-the-artist")
    , ("<em>My Little Pony</em> Wikia", "https://mlp.fandom.com/wiki/My_Little_Pony_Friendship_is_Magic_Wiki")
    , ("Sven Cichon", "https://scholar.google.com/citations?user=oF24hDgAAAAJ")
    , ("Robin Rombach", "https://scholar.google.com/citations?user=ygdQhrIAAAAJ")
    , ("Peter Vollenweider", "https://orcid.org/0000-0002-0765-896X")
    , ("Penelope A. Lind", "https://www.qimrberghofer.edu.au/people/penelope-lind/")
    , ("Saul Justin Newman", "https://www.ageing.ox.ac.uk/people/view/552")
    , ("Olli T. Raitakari", "https://www.utu.fi/en/people/olli-raitakari")
    , ("Luke Metz", "https://scholar.google.com/citations?user=k_u5ULgAAAAJ")
    , ("Lenore J. Launer", "https://irp.nih.gov/pi/lenore-launer")
    , ("Ken K. Ong", "https://www.mrc-epid.cam.ac.uk/people/ken-ong/")
    , ("Ingrid Sigfrid Melle", "https://www.med.uio.no/klinmed/english/people/aca/imelle/")
    , ("Howard J. Edenberg", "https://medicine.iu.edu/faculty/6488/edenberg-howard")
    , ("George Dedoussis", "https://scholar.google.com/citations?user=5yBxRloAAAAJ")
    , ("Evelin Mihailov", "https://www.etis.ee/CV/Evelin_Mihailov/eng/")
    , ("Bruce M. Psaty", "https://gim.uw.edu/people/faculty/bruce-m-psaty")
    , ("Benjamin W. Domingue", "https://cepa.stanford.edu/ben-domingue/")
    , ("Tune H. Pers", "https://scholar.google.com/citations?user=S-ZRIq4AAAAJ")
    , ("Travis T. Mallard", "https://scholar.google.com/citations?user=lgaX5ooAAAAJ")
    , ("Thomas Illig", "https://www.mhh.de/en/institute-zentren-forschungseinrichtungen/hannover-unified-biobank-hub/about-us/prof-dr-thomas-illig")
    , ("Peter Kraft", "https://www.hsph.harvard.edu/profile/peter-kraft/")
    , ("Mark Chen", "https://event.technologyreview.com/emtech-mit-2023/speaker/901826/mark-chen")
    , ("Mohit Bansal", "https://www.cs.unc.edu/~mbansal/")
    , ("Lars L. Lind", "https://research.com/u/lars-lind")
    , ("Jonathan Frankle", "http://www.jfrankle.com/")
    , ("Wendell H. Oswalt", "https://obits.oregonlive.com/us/obituaries/oregon/name/wendell-oswalt-obituary?id=12843091")
    , ("Harm-Jan Westra", "https://scholar.google.com/citations?user=REHR8RQAAAAJ")
    , ("Barret Zoph", "https://barretzoph.github.io/")
    , ("Claes Ohlsson", "https://scholar.google.com/citations?user=RcHgovUAAAAJ")
    , ("Aysu Okbay", "https://scholar.google.com/citations?user=QK359x8AAAAJ")
    , ("Amanda Askell", "https://askell.io/")
    , ("Ajay Jain", "https://ajayj.com/")
    , ("Zhili Zheng", "https://scholar.google.com/citations?user=mLFZunUAAAAJ")
    , ("Veronique Vitart", "https://www.ed.ac.uk/mrc-human-genetics-unit/research/vitart-group")
    , ("Kannan Srinivasan", "https://www.analysisgroup.com/experts-and-consultants/affiliated-experts/kannan-srinivasan/")
    , ("Teresa Ferreira", "https://www.researchgate.net/profile/Teresa-Ferreira-7")
    , ("Stefania Bandinelli", "https://research.com/u/stefania-bandinelli")
    , ("Saurav Kadavath", "https://scholar.google.com/citations?user=Z2Uo_FcAAAAJ")
    , ("Sarah E. Harris", "https://www.ed.ac.uk/profile/sarah-harris")
    , ("<em>The Economist</em>", "https://en.wikipedia.org/wiki/The_Economist")
    , ("Preben Bo Mortensen", "https://www.emedevents.com/speaker-profile/preben-bo-mortensen")
    , ("Rodney J. Scott", "https://hmri.org.au/research/researchers/laureate-professor-rodney-scott/")
    , ("Riccardo E. Marioni", "https://www.research.ed.ac.uk/en/persons/riccardo-marioni")
    , ("David Shapiro", "https://www.youtube.com/@DaveShap")
    , ("Bob McGrew", "https://x.com/bobmcgrewai")
    , ("Niko McCarty", "https://blog.atomsonly.com/")
    , ("Gordon Stables", "https://en.wikipedia.org/wiki/William_Gordon_Stables")
    , ("Philippe Amouyel", "https://www.openaccessgovernment.org/contributor_profile/philippe-amouyel/")
    , ("Patrick Turley", "https://www.paturley.com/")
    , ("Michael Laskin", "https://scholar.google.com/citations?user=DOGDnwsAAAAJ")
    , ("Michael J. Gill", "https://scholar.google.com/citations?user=9R38cgIAAAAJ")
    , ("Michael Gill", "https://scholar.google.com/citations?user=kYY5xu8AAAAJ")
    , ("Polina Kuznetsova", "https://scholar.google.com/citations?user=JdEJEicAAAAJ")
    , ("David Pfau", "http://davidpfau.com/")
    , ("Jan Leike", "https://jan.leike.name/")
    , ("Massimo Mangino", "https://scholar.google.com/citations?user=i0m7948AAAAJ")
    , ("Jonas Bybjerg-Grauholm", "https://en.ssi.dk/about-us/contact/employees/j/jonas-bybjerg-grauholm-jogr")
    , ("Jeff Clune", "http://jeffclune.com/")
    , ("<em>Popular Science</em>", "https://en.wikipedia.org/wiki/Popular_Science")
    , ("Yu Cao", "https://scholar.google.com/citations?user=jkEWQIYAAAAJ")
    , ("Ilja M. Nolte", "https://www.rug.nl/umcg/research/departments/epidemiology/staff/ilja-nolte")
    , ("Geert Molenberghs", "/doc/statistics/survival-analysis/2017-hamasaki.pdf")
    , ("Furu Wei", "https://scholar.google.com/citations?user=G-V1VpwAAAAJ")
    , ("Eva Albrecht", "https://www.euengage.org/EvaA.html")
    , ("David W. Scott", "https://www.stat.rice.edu/~scottdw/")
    , ("Dan Rujescu", "https://scholar.google.com/citations?user=SsYIclwAAAAJ")
    , ("Colin Palmer", "https://discovery.dundee.ac.uk/en/persons/colin-palmer")
    , ("Colin A. Palmer", "https://en.wikipedia.org/wiki/Colin_Palmer")
    , ("Ben A. Oostra", "https://research.com/u/ben-a-oostra")
    , ("jreyesr", "https://blog.jreyesr.com/")
    , ("Avital Balwit", "https://www.avitalbalwit.com/")
    , ("Edmund L. Gettier", "https://en.wikipedia.org/wiki/Edmund_Gettier")
    , ("Behnam Neyshabur", "https://www.neyshabur.net/")
    , ("Aiden Corvin", "https://www.tcd.ie/research/profiles/?profile=acorvin")
    , ("Tian Ge", "https://researchers.mgh.harvard.edu/profile/13053035/Tian-Ge")
    , ("Thomas Wang", "https://scholar.google.com/citations?user=NncsJNQAAAAJ")
    , ("Paul Darwin Foote", "/doc/science/physics/1979-astin.pdf")
    , ("Jakob Uszkoreit", "https://scholar.google.com/citations?user=mOG0bwsAAAAJ")
    , ("Aidan N. Gomez", "https://en.wikipedia.org/wiki/Aidan_Gomez")
    , ("Łukasz Kaiser", "https://scholar.google.com/citations?user=JWmiQR0AAAAJ")
    , ("Ben Goodrich", "https://polisci.columbia.edu/content/benjamin-k-goodrich")
    , ("Llion Jones", "https://scholar.google.com/citations?user=_3_P5VwAAAAJ")
    , ("Illia Polosukhin", "https://scholar.google.com/citations?user=3SyxFIAAAAAJ")
    , ("Teven Le Scao", "https://scholar.google.com/citations?user=ik0_vxsAAAAJ")
    , ("Niki Parmar", "https://scholar.google.com/citations?user=q2YXPSgAAAAJ")
    , ("Richard Mott Gummere", "/doc/history/1969-allis.pdf#page=11")
    , ("Marcella Rietschel", "https://epws.org/individual-member/prof-marcella-rietschel/")
    , ("Sam McCandlish", "https://scholar.google.com/citations?user=gHp0pu4AAAAJ")
    , ("Rona J. Strawbridge", "https://www.gla.ac.uk/schools/healthwellbeing/staff/ronastrawbridge/")
    , ("Martina Müller-Nurasyid", "https://scholar.google.com/citations?user=-q3OQeUAAAAJ")
    , ("heron", "https://x.com/iamaheron_")
    , ("Zahid Khawaja", "https://github.com/zahidkhawaja")
    , ("Kimin Lee", "https://sites.google.com/view/kiminlee")
    , ("Juha Karjalainen", "https://scholar.google.com/citations?user=LEKc4vwAAAAJ")
    , ("Joyce Y. Tung", "https://typeset.io/authors/joyce-y-tung-2awr195zbq")
    , ("Joshua B. Tenenbaum", "https://en.wikipedia.org/wiki/Joshua_Tenenbaum")
    , ("Colin Fraser", "https://colin-fraser.net/")
    , ("Jaakko Tuomilehto", "https://www.scot-ship.ac.uk/professor-jaakko-tuomilehto.html")
    , ("Daniel W. Belsky", "https://scholar.google.com/citations?user=w3xyjf8AAAAJ")
    , ("Aravind Srinivas", "https://scholar.google.com/citations?user=GhrKC1gAAAAJ")
    , ("Anders Hamsten", "https://ki.se/en/people/anders-hamsten")
    , ("Sauers", "https://x.com/Sauers_")
    , ("Albert Vernon Smith", "https://scholar.google.com/citations?user=8b-433kAAAAJ")
    , ("Zachary C. Lipton", "https://en.wikipedia.org/wiki/Zachary_Lipton")
    , ("Victor Sanh", "https://scholar.google.com/citations?user=6STg_7IAAAAJ")
    , ("Tinca J. C. Polderman", "https://www.amsterdamumc.org/en/research/researchers/tinca-polderman-2.htm")
    , ("Sharif Shameem", "https://sharif.io/")
    , ("Cube Flipper", "https://smoothbrains.net/")
    , ("Thomas W. Mühleisen", "https://www.researchgate.net/profile/Thomas-Muehleisen")
    , ("Themistocles L. Assimes", "https://profiles.stanford.edu/tim_assimes")
    , ("Sailaja Vedantam", "https://scholar.google.com/citations?user=2lzF-1gAAAAJ")
    , ("Per O. J. Hall", "https://scholar.google.com/citations?user=NKaIzaAAAAAJ")
    , ("Per Hall", "https://ki.se/en/people/per-hall")
    , ("Bret Devereaux", "https://acoup.blog/about-the-pedant/")
    , ("Qiaochu Yuan", "https://x.com/QiaochuYuan")
    , ("Panos Roussos", "https://profiles.mountsinai.org/panagiotis-roussos")
    , ("Nilesh J. Samani", "https://en.wikipedia.org/wiki/Nilesh_Samani")
    , ("Michael Carbin", "https://people.csail.mit.edu/mcarbin/")
    , ("M. Arfan Ikram", "https://connects.catalyst.harvard.edu/Profiles/display/Person/79128")
    , ("Leo Gao", "https://scholar.google.com/citations?user=r6mBY50AAAAJ")
    , ("Johanna Kuusisto", "https://scholar.google.com/citations?user=gTixRW8AAAAJ")
    , ("Inga Prokopenko", "https://www.precidiab.org/en/interview/prof-inga-prokopenko/")
    , ("Danish Saleheen", "https://www.columbiacardiology.org/profile/danish-saleheen-mbbs")
    , ("Daniel F. Gudbjartsson", "https://scholar.google.com/citations?user=NzLGjWoAAAAJ")
    , ("Björn Ommer", "https://ommer-lab.com/people/ommer/")
    , ("Andrew D. Morris", "https://www.liverpool.ac.uk/people/andrew-morris")
    , ("Yoichiro Kamatani", "https://www.cbms.k.u-tokyo.ac.jp/en/labs/kamatani.yoichiro/")
    , ("Vedant Misra", "http://vedantmisra.com/")
    , ("Valgerdur Steinthorsdottir", "https://scholar.google.com/citations?user=6Y8_8f4AAAAJ")
    , ("Ulrike Peters", "https://www.fredhutch.org/en/faculty-lab-directory/peters-ulrike.html")
    , ("Yu Sun", "https://yueatsprograms.github.io/")
    , ("Toshiko Tanaka", "https://scholar.google.com/citations?user=_MV1F6kAAAAJ")
    , ("Tim Salimans", "https://research.google/people/106222/")
    , ("Stella Trompet", "https://scholar.google.com/citations?user=LQJFUR8AAAAJ")
    , ("Neil Houlsby", "https://neilhoulsby.github.io/")
    , ("Kilian Q. Weinberger", "https://www.cs.cornell.edu/~kilian/")
    , ("Katri Räikkönen", "https://researchportal.helsinki.fi/en/persons/katri-r%C3%A4ikk%C3%B6nen")
    , ("Kati Kristiansson", "https://finbb.fi/en/board-members")
    , ("Julia Sidorenko", "https://scholar.google.com/citations?user=NADqnegAAAAJ")
    , ("Mike Hadlow", "https://mikehadlow.com/top/about/")
    , ("Michael A. Bishop", "https://artsandsciences.fsu.edu/article/faculty-spotlight-michael-bishop")
    , ("Jianxin Shi", "https://dceg.cancer.gov/about/staff-directory/shi-jianxin")
    , ("J. Wouter Jukema", "https://www.universiteitleiden.nl/en/staffmembers/johan-jukema#tab-2")
    , ("Ilya Loshchilov", "http://www.loshchilov.com/")
    , ("Stuart Hall", "https://x.com/stuartkhall")
    , ("Ethan W. Roland", "https://www.ethan-w-roland.com/")
    , ("Andrew N. Carr", "https://x.com/andrew_n_carr")
    , ("Kyunghyun Cho", "https://www.kyunghyuncho.me/")
    , ("Dzmitry Bahdanau", "https://rizar.github.io/")
    , ("Janus", "https://cyborgism.wiki/hypha/janus")
    , ("Helena Schmidt", "https://forschung.medunigraz.at/fodok/suchen.person_uebersicht?sprache_in=de&menue_id_in=101&id_in=90775539")
    , ("Reinhold Schmidt", "https://orcid.org/0000-0002-6406-7584") -- the Graz neurologist (CHARGE/ASPS GWASes), not the WP sprinter
    , ("Ralph B. D’Agostino", "https://en.wikipedia.org/wiki/Ralph_B._D%27Agostino") -- (`cleanAuthors` curls the apostrophe)
    , ("Stefan Savage", "https://en.wikipedia.org/wiki/Stefan_Savage")
    , ("Aaron Halfaker", "https://en.wikipedia.org/wiki/Aaron_Halfaker")
    , ("Marc Pollefeys", "https://en.wikipedia.org/wiki/Marc_Pollefeys")
    , ("John T. Riedl", "https://en.wikipedia.org/wiki/John_T._Riedl") -- GroupLens ("John Riedl" via `canonicalsWithInitials`)
    , ("Craig S. Wright", "https://en.wikipedia.org/wiki/Craig_Steven_Wright")
    , ("Tyler Moore", "https://tylermoore.utulsa.edu/") -- security economist (Tulsa); WP 'Tyler Moore' is a disambiguation page
    , ("Nicholas Weaver", "https://icsi.berkeley.edu/people/nick-weaver/") -- ICSI security researcher; WP 'Nicholas Weaver' redirects to a footballer
    , ("James C. McRae", "https://orcid.org/0000-0002-6392-6025") -- MIT bioengineer; WP 'James C. McRae' redirects to a 19th-century judge
    , ("Eric Orwoll", "https://orcid.org/0000-0002-8520-7355") -- OHSU endocrinologist; WP 'Eric Orwoll' redirects to a section on a separatist group
    , ("Southern District of New York", "https://en.wikipedia.org/wiki/United_States_District_Court_for_the_Southern_District_of_New_York") -- the plain WP title is a disambiguation page
    , ("Western District of Pennsylvania", "https://en.wikipedia.org/wiki/United_States_District_Court_for_the_Western_District_of_Pennsylvania")
    , ("Judea Pearl", "https://en.wikipedia.org/wiki/Judea_Pearl")
    , ("Kenneth D. West", "https://en.wikipedia.org/wiki/Kenneth_D._West")
    , ("Klaus Linde", "https://en.wikipedia.org/wiki/Klaus_Linde")
    , ("Yoot Saito", "https://en.wikipedia.org/wiki/Yoot_Saito")
    , ("James Fadiman", "https://en.wikipedia.org/wiki/James_Fadiman")
    , ("James O. Berger", "https://en.wikipedia.org/wiki/James_O._Berger")
    , ("Alfred Menezes", "https://en.wikipedia.org/wiki/Alfred_Menezes")
    , ("Fernand Labrie", "https://en.wikipedia.org/wiki/Fernand_Labrie")
    , ("IARPA", "https://en.wikipedia.org/wiki/Intelligence_Advanced_Research_Projects_Activity")
    , ("Donald A. Berry", "https://en.wikipedia.org/wiki/Don_Berry_(statistician)")
    , ("Laura J. van’t Veer", "https://en.wikipedia.org/wiki/Laura_J._van_%27t_Veer")
    , ("Hans C. van Houwelingen", "https://en.wikipedia.org/wiki/Hans_van_Houwelingen")
    , ("Warren K. Bickel", "https://en.wikipedia.org/wiki/Warren_Bickel")
    , ("Willis W. Harman", "https://en.wikipedia.org/wiki/Willis_Harman")
    , ("Paul J. LeBlanc", "https://orcid.org/0000-0003-4587-7191") -- Brock University physiologist (lithium); WP 'Paul J. LeBlanc' redirects to the SNHU president
    , ("Georg Ehret", "https://orcid.org/0000-0002-5730-0675") -- Geneva blood-pressure geneticist; WP 'Georg Ehret' redirects to the 18th-century botanical artist
    , ("William S. Bush", "https://orcid.org/0000-0002-9729-6519") -- Case Western genetic epidemiologist; WP 'William Sharp Bush' is a War of 1812 Marine
    , ("Petra Buzkova", "https://orcid.org/0000-0001-8299-4974") -- UW biostatistician
    , ("Ran Tao", "https://orcid.org/0000-0002-1106-2923") -- Vanderbilt statistical geneticist (all corpus uses are PAGE-consortium genetics)
    , ("Maria Andersson", "https://orcid.org/0000-0003-4859-1383") -- iodine/thyroid nutrition researcher (Zimmermann group); WP is a disambiguation page
    , ("David Benton", "https://www.swansea.ac.uk/staff/d.benton/") -- Swansea psychologist (creatine and cognition). Wikipedia’s David Charles Benton works in nursing regulation.
    -- Disambiguated against the works in GTX. The plain Wikipedia titles belong to namesakes.
    , ("Aaron Klein", "https://aaronkl.github.io/")
    , ("Adam Platt", "https://orcid.org/0000-0002-3455-1789")
    , ("Adeel Malik", "https://www.lmh.ox.ac.uk/our-people/professor-adeel-malik")
    , ("Aditya Sinha", "https://adityaasinha28.github.io/")
    , ("Albert Ziegler", "https://github.blog/author/wunderalbert/")
    , ("Alexander Novikov", "https://dblp.org/pid/282/6085-1.html")
    , ("Alexander Rives", "https://www.broadinstitute.org/bios/alex-rives")
    , ("Alfred Moore", "https://www.york.ac.uk/politics/people/alfred-moore/")
    , ("Alon Cohen", "https://research.google/people/107385/")
    , ("Amit Agarwal", "https://dblp.org/pid/67/340-8.html")
    , ("Andrea Crisanti", "https://en.wikipedia.org/wiki/Andrea_Crisanti_(scientist)")
    , ("Andrea Levy", "https://orcid.org/0000-0003-1255-859X")
    , ("Andrew Abbott", "https://en.wikipedia.org/wiki/Andrew_Abbott_(sociologist)")
    , ("Andrew C. W. Tang", "https://openalex.org/authors/A5080151981")
    , ("Andrew Cockburn", "https://en.wikipedia.org/wiki/Andrew_Cockburn_(ornithologist)")
    , ("Andrew Critch", "https://chai.berkeley.edu/people/andrew-critch/")
    , ("Andrew D. White", "https://www.futurehouse.org/team/andrew-white")
    , ("Andrew Owens", "https://eecs.engin.umich.edu/people/owens-andrew/")
    , ("Angela Brady", "https://norththamesgenomics.nhs.uk/team-member/dr-angela-brady/")
    , ("Angela Rose", "https://openalex.org/authors/A5009229020")
    , ("Ann Lee", "https://ai.meta.com/people/436943822139907/ann-lee/")
    , ("Anna Sundström", "https://www.umu.se/en/staff/anna-sundstrom/")
    , ("Annette Peters", "https://www.helmholtz-munich.de/en/epi/annette-peters")
    , ("Asim K. Bera", "https://orcid.org/0000-0001-9473-2912")
    , ("Benjamin Graham", "https://ai.meta.com/people/benjamin-graham/")
    , ("Benjamin Hayden", "https://www.bcm.edu/research/faculty-labs/benjamin-hayden-lab")
    , ("Bernd Krämer", "https://www.klinikum.uni-heidelberg.de/department-fuer-psychosoziale-medizin-praevention-und-familiengesundheit/klinik-fuer-psychiatrie-und-psychotherapie/ueber-uns/sektionen/experimentelle-psychopathologie-und-bildgebung/mitarbeiter/bernd-kraemer/")
    , ("Brendan O’Donoghue", "https://bodono.github.io/")
    , ("Brian Levine", "https://ims.utoronto.ca/faculty/brian-levine")
    , ("Brian Wong", "https://aclanthology.org/people/brian-wong/unverified/")
    , ("Charles Nicholas", "https://cybersecurity.umbc.edu/faculty/charles-nicholas/")
    , ("Chirag Jain", "https://cds.iisc.ac.in/people/chirag-jain/")
    , ("Chris Freeland", "https://www.niso.org/people/chris-freeland")
    , ("Chris Lu", "https://chrislu.page/")
    , ("Chris Wallace", "https://www.medschl.cam.ac.uk/people/chris-wallace")
    , ("Christian Roselius", "https://openalex.org/authors/A5030837520")
    , ("Christian Voigt", "https://github.com/christianvoigt")
    , ("Christopher Clark#AI", "https://chrisc36.github.io/")
    , ("Christopher Clark#Zurich", "https://orcid.org/0000-0001-7210-7702")
    , ("Clemens Meyer", "https://orcid.org/0000-0003-1165-6104")
    , ("Colin Cherry", "https://research.google/people/colincherry/")
    , ("Colin Drummond", "https://www.kcl.ac.uk/people/professor-colin-drummond")
    , ("Cynthia Fisher", "https://labs.psychology.illinois.edu/lalab/people.html")
    , ("D. N. Jackson", "https://en.wikipedia.org/wiki/Douglas_N._Jackson")
    , ("Daisy Zamora", "https://orcid.org/0000-0003-2114-5156")
    , ("Dale Allison", "https://doctor.webmd.com/doctor/dale-allison-3536609a-61e1-41b6-bd26-670f79528ec9-overview")
    , ("Dale Webster", "https://research.google/people/dalewebster/")
    , ("Dan Brown", "https://uwaterloo.ca/computer-science/contacts/dan-brown")
    , ("Daniel Bernstein#Stanford", "https://med.stanford.edu/profiles/4174")
    , ("Daniel Fried", "https://dpfried.github.io/")
    , ("Daniel Hsu", "https://www.cs.columbia.edu/~djhsu/")
    , ("Daniel Lehmann", "https://www.cs.huji.ac.il/w~lehmann/")
    , ("David Becker", "https://www.tu-chemnitz.de/hsw/psychologie/professuren/entwpsy/team/becker/becker.php.en")
    , ("David Ebert", "https://www.professoren.tum.de/en/ebert-david-daniel")
    , ("David Talbot", "https://aclanthology.org/people/david-talbot/unverified/")
    , ("David Wisniewski", "https://biblio.ugent.be/person/59C0964C-0FE8-11E6-A633-B0D3B4D1D7B1")
    , ("David Xiao", "https://privacytools.seas.harvard.edu/people/david-xiao")
    , ("Deirdre O’Brien", "https://openalex.org/authors/A5076205854")
    , ("Dennis Coates", "https://economics.umbc.edu/dennis-coates/")
    , ("Dennis Schmitt", "https://publicaffairs.missouristate.edu/2020/presenter-bio.aspx?PresenterID=1820")
    , ("Desmond Elliott", "https://elliottd.github.io/about.html")
    , ("Douglas Blackwood", "https://rse.org.uk/fellowship/fellow/professor-douglas-blackwood-7961/")
    , ("Eli Lilly", "https://en.wikipedia.org/wiki/Eli_Lilly_and_Company")
    , ("Emilio Ferrer", "https://humandevelopment.ucdavis.edu/people/emilio-ferrer")
    , ("Emily Morton", "https://caldercenter.org/experts/emily-morton")
    , ("Eric Wallace", "https://www.ericswallace.com/")
    , ("Erik Lindqvist", "https://www.su.se/english/profiles/e/erli1112")
    , ("Evgenii Nikishin", "https://evgenii-nikishin.github.io/")
    , ("Fabio Petroni", "https://www.fabiopetroni.com/")
    , ("Fang Fang#epidemiology", "https://ki.se/en/people/fang-fang")
    , ("Fergus Shanahan", "https://www.ucc.ie/en/apc/people/retirees/fergusshanahan/")
    , ("Fernando Pereira", "https://sites.google.com/site/fernandopereira/Home")
    , ("Fernando Rosas", "https://profiles.sussex.ac.uk/p555273-fernando-rosas")
    , ("Gary Lynch", "https://en.wikipedia.org/wiki/Gary_Lynch_(neuroscientist)")
    , ("George Zimmerman", "https://www.llnl.gov/article/45651/GET")
    , ("Gerhard Neumann", "https://alr-kit.de/team/geri/")
    , ("Gerhard Roth", "https://de.wikipedia.org/wiki/Gerhard_Roth_(Biologe)")
    , ("Giovanni Sala", "https://orcid.org/0000-0002-1589-3759")
    , ("Grace Akello", "https://gu.ac.ug/university_staff/assoc-prof-akello-grace-ayebere/")
    , ("Graham Finlayson", "https://medicinehealth.leeds.ac.uk/psychology/staff/331/professor-graham-finlayson")
    , ("H. Andrew Schwartz", "https://ai.stonybrook.edu/people/faculty/H-AndrewSchwartz")
    , ("Hao Li#CUHK", "https://cpsxhao.github.io/")
    , ("Hao Li#Maryland", "https://ljk628.github.io/")
    , ("Hao Li#USC", "https://en.wikipedia.org/wiki/Hao_Li")
    , ("Hao Wu#Beijing", "https://yjsh.ccmu.edu.cn/dsdw/dsjj/bsyjsds/sdykdxfsbjyayy/nkxcrb6/66b4c373a1f54c31a1e59f0fad05bcfb.htm")
    , ("Hao Wu#Yale", "https://alexkwanlab.org/people/")
    , ("Hao Wu#microbiome", "https://fmc.fudan.edu.cn/info/1026/1032.htm")
    , ("Harry Harper", "https://sf-encyclopedia.com/entry/harper_harry")
    , ("Hazel Brown", "https://www.winchester.ac.uk/about-us/leadership-and-governance/staff-directory/staff-profiles/brown.php")
    , ("Holly Jackson", "https://holly-jackson.com/")
    , ("Hugh Calkins", "https://profiles.hopkinsmedicine.org/provider/hugh-calkins/2705728")
    , ("Hugh Sinclair", "https://en.wikipedia.org/wiki/Hugh_Macdonald_Sinclair")
    , ("Ivan Vulić", "https://www.chia.cam.ac.uk/team/ivan-vulic")
    , ("J. A. Allen", "https://www.southampton.ac.uk/biosci/news/2025/05/obituary-emeritus-professor-john-allen.page")
    , ("Jack C. Taylor", "https://orcid.org/0000-0002-6431-9956")
    , ("Jack Rae", "https://dblp.org/pid/188/5991.html")
    , ("Jackie Kay", "https://www.sml-group.cc/talk/2021-02-25-kay/")
    , ("Jacob Katz", "https://openalex.org/authors/A5048652812")
    , ("James A. Evans", "https://macss.uchicago.edu/directory/james-evans")
    , ("James P. Noonan", "https://medicine.yale.edu/profile/james-noonan/")
    , ("James Shelley", "https://cla.auburn.edu/directory/james-shelley")
    , ("Jan Havlíček", "https://web.natur.cuni.cz/zoologie/eko/en/lide/jan-havlicek-2/")
    , ("Jane Gibson", "https://www.southampton.ac.uk/people/5wycg9/doctor-jane-gibson")
    , ("Janet Coles", "https://openalex.org/authors/A5048178814")
    , ("Janet Seeley", "https://www.lshtm.ac.uk/aboutus/people/seeley.janet")
    , ("Janice Chen", "https://pbs.jhu.edu/directory/janice-chen/")
    , ("Jason Weston", "https://ai.meta.com/people/jason-weston")
    , ("Jean-Marc Moret", "https://graphsearch.epfl.ch/en/person/105910")
    , ("Jiawei Han#Illinois", "https://en.wikipedia.org/wiki/Jiawei_Han")
    , ("Jie Lu#Xuanwu", "https://orcid.org/0000-0003-0425-3921")
    , ("Jie Yang#genomics", "https://orcid.org/0000-0002-1731-5266")
    , ("John E. Anderson", "https://en.wikipedia.org/wiki/John_Edward_Anderson_(psychologist)")
    , ("John E. Murray", "https://www.rhodes.edu/sites/default/files/Murray.cv_.2017.pdf")
    , ("John J. Donovan", "https://openalex.org/authors/A5025502263")
    , ("John Roberts", "https://www.gsb.stanford.edu/faculty-research/faculty/john-roberts")
    , ("John Wieting", "https://jwieting.com/")
    , ("Johnny Ryan", "https://www.iccl.ie/staff/johnny-ryan-appointed-adjunct-full-professor/")
    , ("Jon F. Merz", "https://www.med.upenn.edu/apps/faculty/index.php/g356/p20494")
    , ("Jonathan Cook", "https://dblp.uni-trier.de/pid/36/4096-4.html")
    , ("Jonathan Ling", "https://sure.sunderland.ac.uk/profile/2721")
    , ("Joseph Firth", "https://research.manchester.ac.uk/en/persons/joseph.firth/")
    , ("Joseph Lau", "https://vivo.brown.edu/display/jl122")
    , ("Josh Abramson", "https://openalex.org/authors/A5033390440")
    , ("Justine Moore", "https://a16z.com/author/justine-moore/")
    , ("Jürgen Maier", "https://www.rlp-forschung.de/public/people/Juergen_Maier_2")
    , ("Karsten Müller", "https://discovery.nus.edu.sg/20638-karsten-mueller")
    , ("Keith Payne", "https://payne.socialpsychology.org/publications")
    , ("Kevin Xu#Interconnected", "https://interconnected.blog/about/")
    , ("Kevin Xu#Washington", "https://chenultrasoundlab.wustl.edu/people/kevin-xu/")
    , ("Kieran O’Neill", "https://orcid.org/0000-0001-7609-5905")
    , ("Lars Nyberg", "https://www.umu.se/en/staff/lars-nyberg/")
    , ("Laura Owen", "https://www.vetpd.com/speakers/laura-owen")
    , ("Lei Sun#Toronto", "https://en.wikipedia.org/wiki/Lei_Sun")
    , ("Li Shen#genetics", "https://ldi.upenn.edu/fellows/fellows-directory/li-shen-phd/")
    , ("Lionel Barnett", "https://users.sussex.ac.uk/~lionelb/")
    , ("Lisa Jones", "https://www.worcester.ac.uk/about/profiles/professor-lisa-jones")
    , ("Lisa Wang", "https://scale.stanford.edu/ai/repository/authors/lisa-wang")
    , ("Lucy Cooke", "https://theconversation.com/profiles/lucy-cooke-116551")
    , ("Ludwig Schmidt", "https://hai.stanford.edu/people/ludwig-schmidt")
    , ("Luke O’Connor", "https://dbmi.hms.harvard.edu/people/luke-oconnor-0")
    , ("Manasi Pradhan", "https://openalex.org/authors/A5075278293")
    , ("Manje Gowda", "https://orcid.org/0000-0003-4434-6364")
    , ("Manuel Moyano", "https://www.uco.es/investiga/grupos/conflictandhumansecurity/people.html")
    , ("Manuel Rivas", "https://dbds.stanford.edu/people/manuel-rivas/")
    , ("Marco Avellaneda", "https://en.wikipedia.org/wiki/Marco_Avellaneda_(mathematician)")
    , ("Margaret Keyes", "https://openalex.org/authors/A5111770245")
    , ("Margaret Mitchell", "https://en.wikipedia.org/wiki/Margaret_Mitchell_(scientist)")
    , ("Mark Braverman", "https://en.wikipedia.org/wiki/Mark_Braverman_(mathematician)")
    , ("Mark Weiser", "https://en-med.tau.ac.il/profile/mweiser")
    , ("Matteo Fischetti", "https://www.dei.unipd.it/~fisch/")
    , ("Matthew J. Hart", "https://orcid.org/0000-0002-2683-480X")
    , ("Melanie Walsh", "https://ischool.uw.edu/people/faculty/profile/melwalsh")
    , ("Melvin Johnson", "https://melvin.app/")
    , ("Michael Chang", "https://mbchang.github.io/index.html")
    , ("Michael J. Wilkins", "https://agsci.colostate.edu/directory/bio/?user=1637")
    , ("Michael Rubinstein", "https://research.google/people/michaelrubinstein/")
    , ("Miguel Delibes", "https://es.wikipedia.org/wiki/Miguel_Delibes_de_Castro")
    , ("Ming Li#Kunming", "https://english.kiz.ac.cn/Scientists/Scientists/202512/t20251205_1135077.html")
    , ("Ming Li#UCF", "https://liming-ai.github.io/")
    , ("Ming Li#Waterloo", "https://en.wikipedia.org/wiki/Ming_Li")
    , ("Mohammad Saleh", "https://research.google/people/105788/")
    , ("Nick Morgan", "https://youthendowmentfund.org.uk/events/hotspots-policing/")
    , ("Nicolas Perrin", "https://perrin-isir.github.io/")
    , ("Nigel Slater", "https://openalex.org/authors/A5108510177")
    , ("Nikolaos Pappas", "https://nik0spapp.github.io/")
    , ("Nir Baram", "https://dblp.org/pid/182/2273.html")
    , ("Nir Eyal", "https://sph.rutgers.edu/directory/nir-eyal")
    , ("Ola Hansson", "https://portal.research.lu.se/en/persons/ola-hansson/")
    , ("Olivier François", "https://membres.timc.fr/Olivier.Francois/index.html")
    , ("Olivier Klein", "https://cescup.ulb.be/member/olivier-klein/")
    , ("Oystein Sorensen", "https://www.sv.uio.no/psi/english/people/academic/oyss/index.html")
    , ("Pablo Villalobos", "https://forum.effectivealtruism.org/users/pvs")
    , ("Patrik Magnusson", "https://en.wikipedia.org/wiki/Patrik_Magnusson_(academic)")
    , ("Peter Beattie", "https://research.cuhk.edu.hk/en/persons/peter-beattie/")
    , ("Peter Xi Chen", "https://peterchen.us/")
    , ("Peter de Jonge", "https://www.rug.nl/staff/peter.de.jonge/?lang=en")
    , ("Pierre Desrochers", "https://www.utm.utoronto.ca/geography/people/pierre-desrochers")
    , ("Rahul Gupta#Amazon", "https://www.amazon.science/author/rahul-gupta")
    , ("Rahul Gupta#Broad", "https://gupta.bio/")
    , ("Rahul Gupta#cardiology", "https://orcid.org/0000-0002-2511-2119")
    , ("Raza Muhammad", "https://orcid.org/0009-0005-4618-2801")
    , ("Rebecca Diamond", "https://inequality.stanford.edu/about/people/rebecca-diamond")
    , ("Richard A. Jensen", "https://openalex.org/authors/A5110012283")
    , ("Richard Dobson", "https://www.kcl.ac.uk/people/richard-dobson")
    , ("Richard E. Carey", "https://openalex.org/authors/A5026027324")
    , ("Robert C. Edgar", "https://www.drive5.com/resume.html")
    , ("Robert C. Wilson", "https://psychology.gatech.edu/people/robert-wilson")
    , ("Robert Gallo", "https://profiles.ucsf.edu/robert.gallo")
    , ("Robert Seamans", "https://en.wikipedia.org/wiki/Robert_Seamans_(economist)")
    , ("Rudolf Fehrmann", "https://www.rug.nl/staff/r.s.n.fehrmann/?lang=en")
    , ("Ryan Gallagher", "https://www.neiu.edu/faculty/ryan-gallagher")
    , ("Samir Saba", "https://dam.upmc.com/media/experts/samir-saba")
    , ("Sandra Weintraub", "https://en.wikipedia.org/wiki/Sandra_Weintraub_(psychologist)")
    , ("Sanghamitra Mohanty", "https://tcainstitute.com/physicians/profile/Sanghamitra-Mohanty-MD-MS-FHRS")
    , ("Sara Moreira", "https://www.kellogg.northwestern.edu/academics-research/faculty/moreira_sara/")
    , ("Sarah Lindsay", "https://orcid.org/0000-0002-0965-3070")
    , ("Sarah Mathew", "https://search.asu.edu/profile/2208359")
    , ("Saran Kumar", "https://bioschool.iitd.ac.in/faculty-profile/27")
    , ("Satinder Singh", "https://midas.umich.edu/directory/satinder-singh-baveja/")
    , ("Sayantan Das", "https://orcid.org/0000-0001-6346-1590")
    , ("Scott Keeney", "https://www.mskcc.org/research/ski/labs/scott-keeney")
    , ("Scott McCoy", "https://mason.wm.edu/faculty/directory/mccoy-s.php")
    , ("Sean T. Stevens", "https://www.fire.org/about-us/our-team/sean-stevens")
    , ("Sergey Malitsky", "https://orcid.org/0000-0003-4619-7219")
    , ("Shane McCarthy", "https://openalex.org/authors/A5103862894")
    , ("Simone Bianco", "https://www.ivl.disco.unimib.it/people/simone-bianco/")
    , ("Simone Rossi", "https://en.unisi.it/ugov/person/21716")
    , ("Sonia Shah", "https://imb.uq.edu.au/research-groups/shah")
    , ("Stefano Ugolini", "https://orcid.org/0000-0002-0172-9237")
    , ("Stephen J. Wright", "https://pages.cs.wisc.edu/~swright/")
    , ("Stephen Ross#psychiatry", "https://nyulangone.org/doctors/1083825590/stephen-ross")
    , ("Stephen Schaffer", "https://www.southalabama.edu/colleges/com/departments/pharmacology/schaffer.html")
    , ("Tariq Ali", "https://tra38.github.io/")
    , ("Taylor Stevens", "https://openalex.org/authors/A5007484647")
    , ("Tetsuya Takahashi", "https://tetsuya-takahashi.github.io/")
    , ("Theodore Caplow", "https://sociology.as.virginia.edu/people/theodore-caplow")
    , ("Thomas Blanchet", "https://cepr.org/index.php/about/people/thomas-blanchet")
    , ("Thomas Buckley", "https://tabuckley.com/")
    , ("Thomas Hills#psychology", "https://warwick.ac.uk/fac/sci/psych/people/thills/")
    , ("Thomas Lancaster", "https://profiles.imperial.ac.uk/t.lancaster")
    , ("Timothy Baldwin", "https://mbzuai.ac.ae/academics/faculty-directory/timothy-baldwin")
    , ("Tom Downey", "https://www.smithsonianmag.com/author/tom-downey/")
    , ("Tom Eccles", "https://dblp.org/pid/122/5463.html")
    , ("Tom Goldstein", "https://www.cs.umd.edu/people/tomg")
    , ("Tom Mes", "https://orcid.org/0000-0001-6613-8406")
    , ("Tomas Olsson", "https://ki.se/personer/tomas-olsson")
    , ("Uri Alon#ML", "https://urialon.com/")
    , ("Venkatesh Rao", "https://venkateshrao.com/")
    , ("William A. Roberts", "https://www.psychology.uwo.ca/people/faculty/profiles/roberts.html")
    , ("William F. Lamb", "https://www.pik-potsdam.de/members/lamb")
    , ("William Fithian", "https://www.stat.berkeley.edu/~wfithian/")
    , ("William Harvey#ML", "https://www.cs.ubc.ca/~wsgh/")
    , ("William Isaac", "https://wsisaac.com/")
    , ("William J. Brady", "https://www.kellogg.northwestern.edu/academics-research/faculty/brady_william/")
    , ("William W. Cohen", "https://research.google/people/105985/")
    , ("Wolfgang Hoffmann", "https://www.dzne.de/en/research/research-areas/health-care-research/forschungsgruppen/hoffmann/curriculum-vitae/")
    , ("Xi Chen#Davis", "https://chemistry.ucdavis.edu/people/xi-chen")
    , ("Xi Chen#Google", "https://dblp.org/pid/16/3283-71.html")
    , ("Xi Chen#economics", "https://openalex.org/authors/A5100329861")
    , ("Xiao Wang#Fudan", "https://xiaowangnlp.github.io/")
    , ("Xiao Wang#Google", "https://research.google/people/xiaowang/")
    , ("Xiao Wang#MIT", "https://en.wikipedia.org/wiki/Xiao_Wang")
    , ("Xiao Wang#ORNL", "https://www.ornl.gov/staff/xiao-wang/")
    , ("Xiao Wang#Penn", "https://www.med.upenn.edu/apps/faculty/index.php/g342/p8914370")
    , ("Yang You#ML", "https://www.comp.nus.edu.sg/~youy/")
    , ("Yang You#economics", "https://www.hkubs.hku.hk/people/yang-you/")
    , ("Yi Wang#MGI", "https://orcid.org/0000-0003-3722-1176")
    , ("Yi Wang#Shanghai", "https://shepnerd.github.io/")
    , ("Zheng Zhu", "https://www.zhengzhu.net/About.aspx?ClassID=2")
    , ("Zhigang He#Harvard", "https://en.wikipedia.org/wiki/Zhigang_He")
    , ("Colin P. Clarke", "https://en.wikipedia.org/wiki/Colin_P._Clarke")
    , ("Christopher Paul", "https://en.wikipedia.org/wiki/Christopher_Paul")
    , ("Steven N. Durlauf", "https://en.wikipedia.org/wiki/Steven_Durlauf")
    , ("William A. Brock", "https://en.wikipedia.org/wiki/William_A._Brock")
    , ("Joshua Fogel", "https://en.wikipedia.org/wiki/Joshua_Fogel")
    , ("Sigal G. Barsade", "https://en.wikipedia.org/wiki/Sigal_G._Barsade")
    , ("Jonas H. Ellenberg", "https://en.wikipedia.org/wiki/Jonas_H._Ellenberg")
    , ("M. J. Bayarri", "https://en.wikipedia.org/wiki/M._J._Bayarri")
    , ("Samuel Messick", "https://en.wikipedia.org/wiki/Samuel_Messick")
    , ("Clark Glymour", "https://en.wikipedia.org/wiki/Clark_Glymour")
    , ("Amanda Johnstone", "https://en.wikipedia.org/wiki/Amanda_Johnstone")
    , ("Thomas C. Chalmers", "https://en.wikipedia.org/wiki/Thomas_C._Chalmers")
    , ("Christopher J. Ferguson", "https://en.wikipedia.org/wiki/Christopher_Ferguson_(psychologist)")
    , ("András Kornai", "https://en.wikipedia.org/wiki/Andr%C3%A1s_Kornai")
    , ("Scott L. Delp", "https://en.wikipedia.org/wiki/Scott_L._Delp")
    , ("Jens Ludwig", "https://en.wikipedia.org/wiki/Jens_Ludwig_(economist)")
    , ("Incorrect", "https://www.lesswrong.com/users/incorrect") -- a real 2011 LessWrong username, not an error
    , ("David M. Evans", "https://scholar.google.com/citations?user=N219V2EAAAAJ") -- statistical geneticist (UQ/Bristol); WP 'David M. Evans' is the film director
    , ("17th-angel", "https://17th-angel.tumblr.com/")
    , ("GPT-2", "/doc/ai/nn/transformer/gpt/2/2019-radford.pdf")
    , ("Carl Menger", "https://en.wikipedia.org/wiki/Carl_Menger")
    , ("California Court of Appeal", "https://en.wikipedia.org/wiki/California_Courts_of_Appeal")
    , ("First Appellate District", "https://en.wikipedia.org/wiki/California_Courts_of_Appeal#First_District")
    , ("Elisabeth Widen", "https://projects.au.dk/nordic-embl-partnership/show-news/artikel/elisabeth-widen-group-leader-fimm")
    , ("Eli Ayumi Stahl", "https://scholar.google.com/citations?user=EP728cwAAAAJ")
    , ("Eco J. C. de Geus", "https://loop.frontiersin.org/people/163383/bio")
    , ("Charles Kooperberg", "https://www.fredhutch.org/en/faculty-lab-directory/kooperberg-charles.html")
    , ("Carolina Medina-Gomez", "https://www.erasmusmc.nl/en/research/researchers/medina-gomez-carolina#9cd7e534-984d-4144-80cd-ff74cf8d7e98")
    , ("Brenda W. J. H. Penninx", "https://en.wikipedia.org/wiki/Brenda_Penninx")
    , ("Anne E. Justice", "https://www.geisinger.edu/gchs/research/about-gchs-research/find-an-investigator/2018/04/04/13/27/anne-justice")
    , ("Sven Oskarsson", "https://www.uu.se/en/contact-and-organisation/staff?query=N96-2049")
    , ("Sam Greydanus", "https://greydanus.github.io/about_me/")
    , ("Julian Schrittwieser", "https://www.furidamu.org/")
    , ("Stacy Steinberg", "https://scholar.google.com/citations?user=ocNCQbkAAAAJ")
    , ("Sameer Singh", "https://scholar.google.com/citations?user=-hGZC54AAAAJ")
    , ("Ronald de Vlaming", "https://www.devlaming.eu/")
    , ("Preetum Nakkiran", "https://preetum.nakkiran.org/")
    , ("Karen Simonyan", "https://scholar.google.com/citations?user=L7lMQkQAAAAJ")
    , ("Lucas Baker", "https://stanfordirl.com/lucas-baker-bs11")
    , ("Max Lam", "https://www.bicomh.com/max-lam/")
    , ("Maria Dimitriou", "https://scholar.google.com/citations?user=-8Rt-d0AAAAJ")
    , ("Niina Eklund", "https://fi.linkedin.com/in/niina-eklund-747934bb")
    , ("Michiaki Kubo", "https://researchmap.jp/kubom")
    , ("Agus", "https://x.com/austinc3301")
    , ("Meena Kumari", "https://scholar.google.com/citations?user=sl2zlcYAAAAJ")
    , ("Laura J. Scott", "https://sph.umich.edu/faculty-profiles/scott-laura.html")
    , ("Kristian E. Markon", "https://cla.umn.edu/psychology/news-events/story/kristian-markon-elevated-research-associate-professor")
    , ("Jean-Baptiste Pingault", "https://profiles.ucl.ac.uk/42083")
    , ("Jason Wei", "https://www.jasonwei.net/")
    , ("Esben Agerbo", "https://scholar.google.com/citations?user=tAJK3AQAAAAJ")
    , ("Erwin Böttinger", "https://hpims.org/team/erwin-bottinger/")
    , ("Robert Karlsson", "https://ki.se/en/people/robert-karlsson")
    , ("Eric Tang", "https://erictang000.github.io/")
    , ("Aravind Rajeswaran", "https://aravindr93.github.io/")
    , ("Anne Uriu Jackson", "https://research.com/u/anne-u-jackson")
    , ("Andrew Tym Hattersley", "https://en.wikipedia.org/wiki/Andrew_Hattersley")
    , ("Andrea Santilli", "https://www.santilli.xyz/")
    , ("Anders Martin Dale", "https://en.wikipedia.org/wiki/Anders_Dale")
    , ("Alan R. Shuldiner", "https://www.medschool.umaryland.edu/profiles/shuldiner-alan/")
    , ("Aditya A. Ramesh", "https://scholar.google.com/citations?user=60K82BkAAAAJ")
    , ("Matt Sheehan", "https://carnegieendowment.org/people/matt-sheehan")
    , ("Zhuang Liu", "https://liuzhuang13.github.io/")
    , ("Yuhuai Wu", "https://yuhuaiwu.github.io/")
    , ("Yizhong Wang", "https://homes.cs.washington.edu/~yizhongw/")
    , ("Noah A. Smith", "https://nasmith.github.io/")
    , ("Yamini Bansal", "https://scholar.google.com/citations?user=uj1OljkAAAAJ")
    , ("M. E. Thomas", "http://www.sociopathworld.com/")
    , ("Tripp Mickle", "https://www.nytimes.com/by/tripp-mickle")
    , ("Thomas W. Winkler", "https://www.uni-regensburg.de/medizin/epidemiologie-praeventivmedizin/genetische-epidemiologie")
    , ("Thomas Meitinger", "https://scholar.google.com/citations?user=3Nf1sXQAAAAJ")
    , ("Benjamin Todd", "https://benjamintodd.org/#about")
    , ("Samuel Marks", "https://scholar.google.com/citations?user=fW7yK10AAAAJ")
    , ("Nick Patterson", "https://en.wikipedia.org/wiki/Nick_Patterson_(scientist)")
    , ("Sonja I. Berndt", "https://en.wikipedia.org/wiki/Sonja_Berndt")
    , ("Satu Männistö", "https://scholar.google.com/citations?user=BaGYiQQAAAAJ")
    , ("Peter R. Schofield", "https://neura.edu.au/researchers/prof-peter-schofield")
    , ("Nicholas A. Furlotte", "https://scholar.google.com/citations?user=Q0EQvCEAAAAJ")
    , ("Melissa E. Garcia", "https://www.researchgate.net/profile/Melissa-Garcia-43")
    , ("Mary F. Feitosa", "https://scholar.google.com/citations?user=OpNQ188AAAAJ")
    , ("Maciej Trzaskowski", "https://scholar.google.com/citations?user=PcnCBM8AAAAJ")
    , ("Paul Graham", "https://en.wikipedia.org/wiki/Paul_Graham_(programmer)")
    , ("Tero Karras", "https://research.nvidia.com/person/tero-karras")
    , ("Timo Aila", "https://scholar.google.com/citations?user=e7abmgkAAAAJ")
    , ("Samuli Laine", "https://users.aalto.fi/~laines9/")
    , ("Li Dong", "https://scholar.google.com/citations?user=wEfQgPgAAAAJ")
    , ("GPT-4o", "https://openai.com/index/hello-gpt-4o/")
    , ("GPT-4-o1-preview", "https://openai.com/index/introducing-openai-o1-preview/")
    , ("ChatGPT-4 o1-pro", "https://openai.com/index/introducing-chatgpt-pro/")
    , ("GPT-4.5", "https://openai.com/index/introducing-gpt-4-5/")
    , ("GPT-4-o3", "https://openai.com/index/introducing-o3-and-o4-mini/#o3")
    , ("GPT-4-o4-mini", "https://openai.com/index/introducing-o3-and-o4-mini/#o4-mini")
    , ("GPT-4-o4-mini-high", "https://openai.com/index/introducing-o3-and-o4-mini/#o4-mini-high")
    , ("Claude-2", "https://www.anthropic.com/news/claude-2")
    , ("Claude-3.5-Sonnet", "https://www.anthropic.com/news/claude-3-5-sonnet")
    , ("Claude-3.7", "https://www.anthropic.com/news/claude-3-7-sonnet")
    , ("Claude-3-opus", "https://www.anthropic.com/news/claude-3-family")
    , ("Brian Hayes", "https://en.wikipedia.org/wiki/Brian_Hayes_(scientist)")
    , ("Nat McAleese", "https://scholar.google.com/citations?user=crw6TeIAAAAJ")
    , ("Kevin Lu", "https://kevinlu.ai/")
    , ("Jonathan Berant", "https://www.cs.tau.ac.il//~joberant/")
    , ("John McKinley Chambers", "https://en.wikipedia.org/wiki/John_Chambers_(statistician)")
    , ("John C. Chambers", "https://scholar.google.com/citations?user=FAt7WY0AAAAJ")
    , ("Joel Lehman", "https://scholar.google.com/citations?user=GcvxHWQAAAAJ")
    , ("John Joseph McGrath", "https://scholar.google.com/citations?user=KR7K-XEAAAAJ")
    , ("Inês Barroso", "https://www.mrc-epid.cam.ac.uk/cds2024/faculty/ines-barroso/")
    , ("Ingrid B. Borecki", "https://scholar.google.com/scholar?q=Ingrid%20B.%20Borecki")
    , ("Hinrich Schütze", "https://scholar.google.com/citations?user=qIL9dWUAAAAJ")
    , ("Harald Grallert", "https://research.com/u/harald-grallert")
    , ("USPTO", "https://en.wikipedia.org/wiki/United_States_Patent_and_Trademark_Office")
    , ("George McMahon", "https://scholar.google.com/scholar?q=George+McMahon+genetics")
    , ("George Kirov", "https://profiles.cardiff.ac.uk/staff/kirov")
    , ("Gabriel Goh", "https://scholar.google.com/citations?user=2O3IZlkAAAAJ")
    , ("David Ha", "https://otoro.net/ml/")
    , ("Zhengdong Wang", "https://zhengdongwang.com/")
    , ("Quintin Pope", "https://www.lesswrong.com/users/quintin-pope")
    , ("David A. Bennett", "https://en.wikipedia.org/wiki/David_Bennett_(neurologist)")
    , ("Christopher Potts", "https://scholar.google.com/citations?user=3j08YoAAAAAJ")
    , ("Caglar Gulcehre", "https://www.caglarg.com/")
    , ("Beate St Pourcain", "https://scholar.google.com/citations?user=anzvUNIAAAAJ")
    , ("Eva Krapohl", "https://scholar.google.com/citations?user=MmKl9xsAAAAJ")
    , ("Alfred C. Raphelson", "https://obits.mlive.com/us/obituaries/annarbor/name/alfred-raphelson-obituary?id=8005875")
    , ("Yingchang Lu", "https://wag.app.vanderbilt.edu/PublicPage/Faculty/Details/43993")
    , ("Thomas G. Schulze", "https://scholar.google.com/citations?user=cpKQ8MAAAAAJ")
    , ("Yada Pruksachatkun", "https://scholar.google.com/citations?user=j_cqbm4AAAAJ")
    , ("Xiuqing Guo", "https://lundquist.org/xiuqing-guo-phd")
    , ("Brad Smith", "https://en.wikipedia.org/wiki/Brad_Smith_(American_lawyer)")
    , ("Ryan Teehan", "https://scholar.google.com/citations?user=mXo4IYQAAAAJ")
    , ("Robbee Wedow", "https://www.robbeewedow.com/")
    , ("Rewon Child", "https://rewonc.github.io/")
    , ("Raymond K. Walters", "https://psychology.nd.edu/assets/45969/")
    , ("Xe Iaso", "https://xeiaso.net/")
    , ("David Crawshaw", "https://crawshaw.io/")
    , ("Kate Moran", "https://www.nngroup.com/people/kate-moran/")
    , ("Prafulla Dhariwal", "https://prafulladhariwal.com/")
    , ("Patrick Sulem", "https://scholar.google.com/citations?user=7SUBeRMAAAAJ")
    , ("Nicolas Christin", "https://www.andrew.cmu.edu/user/nicolasc/")
    , ("Pablo V. Gejman", "https://www.emedevents.com/speaker-profile/pablo-v-gejman")
    , ("Narelle K. Hansell", "https://scholar.google.com/citations?user=89Ok-JUAAAAJ")
    , ("Mike Isaac", "https://www.nytimes.com/by/mike-isaac")
    , ("Lawrence F. Bielak", "https://sph.umich.edu/faculty-profiles/bielak-lawrence.html")
    , ("Kaili Rimfeld", "https://pure.royalholloway.ac.uk/en/persons/kaili-rimfeld")
    , ("Will DePue", "https://depue.notion.site/Will-DePue-8b7af67a213e429b91134d0529b6dfa7")
    , ("Jun Wang", "https://scholar.google.com/citations?user=wIE1tY4AAAAJ")
    , ("Jun Wang#genetics", "https://en.wikipedia.org/wiki/Wang_Jun_(scientist)")
    , ("Judith M. Vonk", "https://www.rug.nl/umcg/research/departments/epidemiology/staff/judith-vonk")
    , ("Juan Pablo Frias", "https://scholar.google.com/citations?user=GPOxOFkAAAAJ")
    , ("Jason Yosinski", "https://yosinski.com/")
    , ("Joel Veness", "https://scholar.google.co.uk/citations?user=_iYrAxEAAAAJ")
    , ("Chris Lakin", "https://chrislakin.blog/about")
    , ("Rupesh Kumar Srivastava", "https://rupeshks.cc/")
    , ("Hilary Kiyo Finucane", "https://en.wikipedia.org/wiki/Hilary_Finucane")
    , ("Henrik Larsson", "https://scholar.google.com/citations?user=jlcdEbUAAAAJ")
    , ("Henrik Grönberg", "https://ki.se/en/people/henrik-gronberg")
    , ("Gibran Hemani", "https://www.explodecomputer.com/about/")
    , ("Nikkin", "https://nikkin.dev/about.html")
    , ("John Tromp", "https://tromp.github.io/")
    , ("Douglas Summers-Stay", "https://scholar.google.com/citations?user=Q2JCPAkAAAAJ&view_op=list_works&sortby=pubdate")
    , ("Robert Yang", "https://debacle.us/")
    , ("rife", "https://www.lesswrong.com/users/rife")
    , ("Elizabeth G. Holliday", "https://scholar.google.com/citations?user=DUIE0sQAAAAJ")
    , ("Devin M. Absher", "https://researchbank.kaiserpermanente.org/our_team/devin-absher-phd/")
    , ("Tim Rocktäschel", "https://rockt.ai/")
    , ("Li-Jia Li", "https://scholar.google.com/citations?user=feX1fWAAAAAJ")
    , ("Wei Dong", "https://scholar.google.com/citations?user=8T5VDv8AAAAJ")
    , ("Daniel Khashabi", "https://danielkhashabi.com/")
    , ("Sam", "https://x.com/420_gunna")
    , ("Danbooru Community", "https://danbooru.donmai.us/wiki_pages/help:home")
    , ("Christiaan de Leeuw", "https://www.amsterdamumc.org/en/research/researchers/christiaan-de-leeuw.htm")
    , ("Charles Blundell", "https://scholar.google.com/citations?user=f31mvPsAAAAJ")
    , ("Bjarke Feenstra", "https://en.ssi.dk/about-us/contact/employees/b/bjarke-feenstra-fee")
    , ("DeepSeek", "https://www.deepseek.com/")
    , ("DeepSeek-R1", "https://arxiv.org/abs/2501.12948#deepseek")
    , ("DeepSeek-v4", "https://api-docs.deepseek.com/news/news260424")
    , ("Nayuki", "https://www.nayuki.io/page/about")
    , ("Aella", "https://x.com/aella_girl")
    , ("Fernando Borretti", "https://borretti.me/about/")
    , ("Xavier Marquez", "http://abandonedfootnotes.blogspot.com/")
    , ("Nelson Elhage", "https://nelhage.com/")
    , ("Ege Erdil", "https://www.lesswrong.com/users/ege-erdil")
    , ("Anke Tönjes", "https://orcid.org/0009-0005-1944-1812")
    , ("Tineke Oldehinkel", "https://scholar.google.com/citations?user=58FENLIAAAAJ")
    , ("Albertine J. Oldehinkel", "https://orcid.org/0000-0003-3925-3913")
    , ("Trishala Neeraj", "https://trishalaneeraj.github.io/about/")
    , ("Timo Schick", "https://scholar.google.com/citations?user=k8CKy5UAAAAJ")
    , ("Per Hoffmann", "https://www.profiles-ngs-cn.uni-bonn.de/display/39922")
    , ("Olav B. Smeland", "https://www.med.uio.no/klinmed/english/people/aca/olavbsm/")
    , ("James T. R. Walters", "https://profiles.cardiff.ac.uk/staff/waltersjt")
    , ("Valentina Escott-Price", "https://www.ukdri.ac.uk/team/valentina-escott-price")
    , ("Timo A. Lakka", "https://uefconnect.uef.fi/en/timo.lakka/")
    , ("Thore Graepel", "https://thoregraepel.github.io/")
    , ("Steven A. McCarroll", "https://www.broadinstitute.org/bios/steve-mccarroll")
    , ("Stephanie H. Witt", "https://scholar.google.com/citations?user=n8HwFXQAAAAJ")
    , ("Renato Polimanti", "https://scholar.google.com/citations?user=bDHMgDYAAAAJ")
    , ("Rainer Rauramaa", "https://research.com/u/rainer-rauramaa")
    , ("Peter Welinder", "https://scholar.google.com/citations?user=B76dD7YAAAAJ")
    , ("Peter Lichtner", "https://scholar.google.com/citations?user=eir6jPcAAAAJ")
    , ("Paul M. Thompson", "https://en.wikipedia.org/wiki/Paul_Thompson_(neuroscientist)")
    , ("Patricia A. Peyser", "https://scholar.google.com/scholar?q=Patricia%20A.%20Peyser")
    , ("Joshua S. Gans", "https://en.wikipedia.org/wiki/Joshua_Gans")
    , ("Joshua Clymer", "https://x.com/joshua_clymer")
    , ("Tom Everitt", "https://www.tomeveritt.se/")
    , ("Nathan E. Sanders", "https://projects.iq.harvard.edu/climatefellowship/people/nathan-e-sanders")
    , ("Pamela Mishkin", "https://scholar.google.com/citations?user=fzLxuAIAAAAJ")
    , ("Noah Constant", "https://scholar.google.com/citations?user=PbgcS6AAAAAJ")
    , ("Michael Stumvoll", "https://www.helmholtz-munich.de/en/hi-mag/pi/michael-stumvoll")
    , ("Manan Dey", "https://scholar.google.com/citations?user=39CsfP8AAAAJ")
    , ("Lynda M. Rose", "https://research.com/u/lynda-m-rose")
    , ("Julien Bryois", "https://scholar.google.com/citations?user=6EAqNCQAAAAJ")
    , ("Armand Joulin", "https://scholar.google.com/citations?user=kRJkDakAAAAJ")
    , ("Jackson Kernion", "https://jacksonkernion.com/")
    , ("James L. Kennedy", "https://scholar.google.com/citations?user=L8B57mIAAAAJ")
    , ("Jeffrey Wu", "https://scholar.google.com/citations?user=x4JAvwMAAAAJ")
    , ("Jos Rozen", "https://scholar.google.com/citations?user=OxEDKogAAAAJ")
    , ("Dan Rhatigan", "https://ultrasparky.org/blog/")
    , ("Ina Giegling", "https://research.com/u/ina-giegling")
    , ("Ildiko Lingvay", "https://profiles.utsouthwestern.edu/profile/55880/ildiko-lingvay.html")
    , ("Gal Kaplun", "https://www.galkaplun.com/")
    , ("Frank Geller", "https://scholargps.com/scholars/75086406967602/frank-geller")
    , ("Sydney A. Asdell", "https://ecommons.cornell.edu/items/52ad998f-6ad3-485f-93ea-899a0a40fe64")
    , ("Ethan Perez", "https://ethanperez.net/")
    , ("Ethan Dyer", "https://scholar.google.com/citations?user=LWeVRdUAAAAJ")
    , ("Debajyoti Datta", "https://scholar.google.com/citations?user=L6lx408AAAAJ")
    , ("Emma C. Johnson", "https://www.emmacjohnson.com/")
    , ("Hunt Allcott", "https://scholar.google.com/citations?user=Y1f2unMAAAAJ")
    , ("Andrew Francl", "https://scholar.google.com/citations?user=u8APuDkAAAAJ")
    , ("Josh McDermott", "https://web.mit.edu/jhm/www/")
    , ("Tamay Besiroglu", "http://tamaybesiroglu.com/")
    , ("Ken Bertagnolli", "https://www.47g.org/people/ken-bertagnolli/")
    , ("Wilbur H. Highleyman", "https://www.argmin.net/p/revisiting-highleymans-data")
    , ("David C. M. Liewald", "https://scholar.google.com/citations?user=ahaYiFMAAAAJ")
    , ("Caroline M. Nievergelt", "https://profiles.ucsd.edu/caroline.nievergelt")
    , ("Akul Arora", "https://scholar.google.com/citations?user=zjFWUY0AAAAJ")
    , ("Adam Edward Locke", "https://scholar.google.com/citations?user=5ktn7rsAAAAJ")
    , ("Zhiyuan Liu", "https://nlp.csai.tsinghua.edu.cn/~lzy/")
    , ("Yuntao Bai", "https://scholar.google.com/citations?user=r7GUEVsAAAAJ")
    , ("William Fedus", "https://scholar.google.com/citations?user=-ZfwQOkAAAAJ")
    , ("Tristan Yang", "https://scholar.google.com/scholar?q=Tristan%20Yang")
    , ("Derya Unutmaz", "https://scholar.google.com/citations?user=aND7Gh0AAAAJ")
    , ("Daniel Cook", "https://lostgarden.com/worth-reading/")
    , ("Tengyu Ma", "https://ai.stanford.edu/~tengyuma/")
    , ("Swaroop Mishra", "https://swarooprm.github.io/")
    , ("Steven Gazal", "https://gazal-lab.org/lab-members")
    , ("0xType", "https://github.com/0xType")
    , ("Katherine Crowson", "https://github.com/crowsonkb")
    , ("Riley Goodside", "https://twitter.com/goodside")
    , ("Stefan Gustafsson", "https://research.com/u/stefan-gustafsson")
    , ("MichelangEmoji Bot", "https://x.com/somnai_dreams")
    , ("Daniel Severo", "https://github.com/dsevero")
    , ("Ryo Nakamura", "https://x.com/_Ryobot")
    , ("3D_DLW", "https://x.com/3D_DLW")
    , ("foobar", "https://0xfoobar.substack.com/")
    , ("Michael", "https://x.com/_JeanLannes")
    , ("Aixile", "https://x.com/_aixile")
    , ("Nikhil Gupta", "https://www.linkedin.com/in/gnikhil")
    , ("Gloria Chang", "https://www.linkedin.com/in/gloria-chang")
    , ("Sean Wharton", "https://scholar.google.com/citations?user=4C3Th6oAAAAJ")
    , ("Scott Gray", "https://scholar.google.com/citations?user=sRId4vsAAAAJ")
    , ("Sarah E. Bergen", "https://ki.se/en/people/sarah-bergen")
    , ("Mike Stay", "https://math.ucr.edu/~mike/")
    , ("Bent Petersen", "https://researchprofiles.ku.dk/en/persons/bent-petersen")
    , ("Peter A. Holmans", "https://scholar.google.com/citations?user=mOQF3UUAAAAJ")
    , ("Patricia B. Munroe", "https://www.qmul.ac.uk/whri/people/academic-staff/items/munroepatricia.html")
    , ("Pamela A. F. Madden", "https://psychiatry.wustl.edu/people/pamela-madden-phd/")
    , ("Ozren Polašek", "https://scholar.google.com/citations?user=d02gBZQAAAAJ")
    , ("Tim Taylor", "https://www.tim-taylor.com/about/")
    , ("Colm Massey", "https://scholar.google.com/scholar?q=Colm%20Massey")
    , ("Aaron Bergman", "https://x.com/AaronBergman18")
    , ("Lisha Li", "https://x.com/lishali88")
    , ("Yuandong Tian", "https://yuandong-tian.com/")
    , ("Niek Verweij", "https://scholar.google.com/citations?user=RZ0gMYoAAAAJ")
    , ("Mitchell Wortsman", "https://mitchellnw.github.io/")
    , ("Mikael Landén", "https://ki.se/en/people/mikael-landen")
    , ("Michael Tschannen", "https://mitscha.github.io/")
    , ("Michael A. Woodley", "https://scholar.google.com/citations?user=mmoY0-kAAAAJ")
    , ("Mark J. Caulfield", "https://www.qmul.ac.uk/whri/people/academic-staff/items/caulfieldmark.html")
    , ("Mark Daly", "https://en.wikipedia.org/wiki/Mark_Daly_(scientist)")
    , ("Maosong Sun", "https://www.cs.tsinghua.edu.cn/csen/info/1312/4394.htm")
    , ("Lili Chen", "https://www.lilichen.me/")
    , ("Laurent Sifre", "https://scholar.google.com/citations?user=0kVh58wAAAAJ")
    , ("John Bradshaw", "https://web.archive.org/web/20190623040230/http://www.bris.ac.uk/vetscience/people/john-w-bradshaw/index.html")
    , ("Joyce Ehrlinger", "https://scholar.google.com/citations?user=m3ORNxEAAAAJ")
    , ("Iris M. Heid", "https://www.uni-regensburg.de/medizin/epidemiologie-praeventivmedizin/genetische-epidemiologie/unser-team/profdririsheid/index.html")
    , ("Hill F. Ip", "https://scholar.google.com/scholar?q=Hill%20F.%20Ip")
    , ("Heather M. Stringham", "https://scholar.google.com/citations?user=wCvT4tMAAAAJ")
    , ("Georg Homuth", "https://research.com/u/georg-homuth")
    , ("Curiositry", "https://www.autodidacts.io/about/")
    , ("Frank J. A. van Rooij", "https://orcid.org/0000-0002-8600-9852")
    , ("Francesco Cucca", "https://irgb.cnr.it/people/francesco-cucca/")
    , ("Dhruv Batra", "https://dhruvbatra.com/")
    , ("Denny Zhou", "https://dennyzhou.github.io/")
    , ("Katelyn Brown", "https://scholar.google.com/citations?user=8vR9KJ8AAAAJ")
    , ("Deep Ganguli", "https://dganguli.github.io/pweb/")
    , ("Christopher A. Haiman", "https://keck.usc.edu/faculty-search/christopher-haiman/")
    , ("Catharina A. Hartman", "https://scholar.google.com/citations?user=tNp9BUsAAAAJ")
    , ("Bryan Catanzaro", "https://scholar.google.com/citations?user=UZ6kI2AAAAAJ")
    , ("Bernhard T. Baune", "https://www.uni-muenster.de/OCCMuenster/members/bernhard-baune.html")
    , ("Barbara Franke", "https://www.ru.nl/en/people/franke-b")
    , ("Anna A. E. Vinkhuyzen", "https://scholar.google.com/citations?user=CLXR124AAAAJ")
    , ("Adam Santoro", "https://scholar.google.com/citations?user=evIkDWoAAAAJ")
    , ("Mun Hou Won", "https://blog.munhou.com/")
    , ("Patrick McKenzie", "https://www.kalzumeus.com/start-here-if-youre-new/")
    , ("Nicolas Toper", "https://www.linkedin.com/in/nicolas/")
    , ("David Hugh-Jones", "https://wyclif.substack.com/about")
    , ("Amit Anand", "https://scholar.google.com/citations?user=tC0Q9doAAAAJ")
    , ("Adam Roberts", "https://scholar.google.com/citations?user=U5UpKq8AAAAJ")
    , ("Xiaohua Zhai", "https://sites.google.com/view/xzhai")
    , ("Xiaogang Wang", "https://scholar.google.com/citations?user=-B5JgjsAAAAJ")
    , ("Tom B. Brown", "https://scholar.google.com/citations?user=RLvsC94AAAAJ")
    , ("Thomas D. Als", "https://scholar.google.com/citations?user=X-SsyNoAAAAJ")
    , ("Susanne Lucae", "https://pure.mpg.de/cone/persons/resource/persons80426")
    , ("Seena Fazel", "https://www.psych.ox.ac.uk/team/seena-fazel")
    , ("Saskia P. Hagenaars", "https://scholar.google.com/citations?user=urYMTkYAAAAJ")
    , ("R. S. Richardson", "https://en.wikipedia.org/wiki/Robert_S._Richardson")
    , ("Sara Hägg", "https://ki.se/en/people/sara-hagg")
    , ("Rosanne Liu", "https://rosanneliu.com/")
    , ("Pim van der Harst", "https://research.umcutrecht.nl/researchers/pim-van-der-harst/")
    , ("Philip R. Jansen", "https://drphilipjansen.com/index.html")
    , ("Oleg Kiselyov", "https://okmij.org/ftp/")
    , ("Orhan Firat", "https://orhanfirat.com/")
    , ("Noam Brown", "https://scholar.google.com/citations?user=RLDbLcUAAAAJ")
    , ("Niklas Muennighoff", "https://muennighoff.github.io/")
    , ("nearcyan", "https://near.blog/")
    , ("Piotr Stanczyk", "https://scholar.google.com/citations?user=fKVK0dYAAAAJ")
    , ("Nathan A. Gillespie", "https://vipbg.vcu.edu/people/nathan-gillespie/")
    , ("Matt Lakeman", "https://mattlakeman.org/")
    , ("Marian L. Hamshere", "https://profiles.cardiff.ac.uk/staff/hamshereml")
    , ("Loic Le Marchand", "https://www.uhcancercenter.org/le-marchand-loic")
    , ("Michael Hippke", "https://www.lesswrong.com/users/hippke")
    , ("Aaron Gokaslan", "https://x.com/SkyLi0n")
    , ("Konstantin Strauch", "https://www.unimedizin-mainz.de/imbei/en/biometrie-genomische-statistik-und-bioinformatik/mitarbeiter/prof-dr-rer-nat-konstantin-strauch.html")
    , ("Klaus Berger", "https://research.com/u/klaus-berger")
    , ("Juha Sinisalo", "https://researchportal.helsinki.fi/en/persons/juha-sinisalo")
    , ("John R. Attia", "https://www.newcastle.edu.au/profile/john-attia")
    , ("Andrew Gordon Wilson", "https://cims.nyu.edu/~andrewgw/")
    , ("Joel Z. Leibo", "https://www.jzleibo.com/")
    , ("Jaspal S. Kooner", "https://scholar.google.com/scholar?q=Jaspal%20S.%20Kooner")
    , ("Ivana Kolcic", "https://scholar.google.com/citations?user=K3xvHdAAAAAJ")
    , ("Hado van Hasselt", "https://scholar.google.com/citations?user=W80oBMkAAAAJ")
    , ("Graham Neubig", "https://www.phontron.com/")
    , ("Geoffrey Irving", "https://naml.us/")
    , ("Gregory Park", "https://gregpark.io/")
    , ("William Aspray", "https://ethw.org/Oral-History:William_Aspray")
    , ("Frank Bellivier", "https://scholar.google.com/scholar?q=Frank%20Bellivier")
    , ("David C. Glahn" ,"https://research.childrenshospital.org/researchers/david-glahn")
    , ("Bertram Müller-Myhsok", "https://scholar.google.com/citations?user=tSFUTXwAAAAJ")
    , ("Bernhard Otto Boehm", "https://www.ntu.edu.sg/medicine/news-events/magazines-and-newsletters/the-lkcmedicine-february-2019/profile-meet-prof-bernhard-boehm-more-ammunition-to-fight-diabetes")
    , ("Behrooz Z. Alizadeh", "https://www.rug.nl/umcg/research/departments/epidemiology/staff/behrooz-alizadeh")
    , ("Barbara McKnight", "https://www.biostat.washington.edu/people/barbara-mcknight")
    , ("Augustus Odena", "https://www.augustusodena.com/")
    , ("Ashish Sabharwal", "https://www.cs.cornell.edu/~sabhar/")
    , ("Olin Shivers", "https://www.ccs.neu.edu/home/shivers/")
    , ("Stephen A. Ross", "https://en.wikipedia.org/wiki/Stephen_Ross_(economist)")
    , ("Alena Stančáková", "https://www.upjs.sk/en/LF/employee/alena.yaluri/")
    , ("Aki S. Havulinna", "https://scholar.google.com/citations?user=7_6uXDQAAAAJ")
    , ("Aitor Lewkowycz", "https://scholar.google.com/citations?user=Yum1ah0AAAAJ")
    , ("Adam Lerer", "https://adamlerer.github.io/")
    , ("Alejandro Cuevas", "https://alejandrocuevas.me/")
    , ("Jeff Duntemann", "http://www.duntemann.com/whoiam.htm")
    , ("Zaid Alyafeai","https://zaidalyafeai.github.io/")
    , ("Yonghui Wu", "https://scholar.google.com/citations?user=bMWMlk4AAAAJ")
    , ("Yoav Goldberg", "https://scholar.google.com/citations?user=0rskDKgAAAAJ")
    , ("Åsa Johansson", "https://www.uu.se/en/contact-and-organisation/staff?query=N1-979")
    , ("John Quan", "https://scholar.google.com/citations?user=rcojd6kAAAAJ")
    , ("Mark Riedl", "https://eilab.gatech.edu/mark-riedl.html")
    , ("Yarin Gal", "https://www.cs.ox.ac.uk/people/yarin.gal/website/")
    , ("Wouter J. Peyrot", "https://cncr.nl/people/wouter_peyrot/")
    , ("Wendy L. McArdle", "https://scholargps.com/scholars/35381776723079/wendy-l-mcardle")
    , ("Wei Li", "https://scholar.google.com/citations?user=7IUCbE4AAAAJ")
    , ("eigenrobot", "https://x.com/eigenrobot")
    , ("Sarah Meiklejohn", "https://smeiklej.com/")
    , ("Locus", "https://en.wikipedia.org/wiki/Locus_(magazine)")
    , ("Brian O. Bernstein", "https://scholar.google.com/citations?user=tI-kMoQAAAAJ")
    , ("Prolific", "https://www.prolific.com/")
    , ("Diederik P. Kingma", "https://dpkingma.com/")
    , ("Nicholas Rougeux", "https://www.c82.net/about/")
    , ("Ulf de Faire", "https://ki.se/en/people/ulf-defaire")
    , ("Ulf Gyllensten", "https://www.uu.se/en/contact-and-organisation/staff?query=N96-4216")
    , ("Thorgeir E. Thorgeirsson", "https://scholar.google.com/citations?user=xpNtpxcAAAAJ")
    , ("Takeshi Terao", "https://scholar.google.com/citations?user=JnudCy0AAAAJ")
    , ("Nicholas Ptacek", "https://nptacek.medium.com/content-archive-for-nptacek-ec39ba2d6465")
    , ("Karin J. H. Verweij", "https://www.geneticsnetworkamsterdam.org/personal-pages/personal-pages-karin-verweij/")
    , ("Susan M. Ring", "https://research-information.bris.ac.uk/en/persons/susan-m-ring")
    , ("Stephen S. Rich", "https://med.virginia.edu/faculty/faculty-listing/ssr4n/")
    , ("Shixiang Shane Gu", "https://sites.google.com/view/gugurus/home")
    , ("Thomas D. Clareson", "https://sf-encyclopedia.com/entry/clareson_thomas_d")
    , ("Cee", "https://x.com/_ceee_")
    , ("Pierre Fontanillas", "https://scholar.google.com/citations?user=J0PyHOkAAAAJ")
    , ("Phillip Isola", "https://web.mit.edu/phillipi/")
    , ("Philip S. Dale", "https://shs.unm.edu/people/faculty/docs/cv-dale-philip-2016-12.pdf")
    , ("Yuxi Liu", "https://yuxi.ml/")
    , ("Lee N. Robbins", "https://en.wikipedia.org/wiki/Lee_Robins")
    , ("Eli Dourado", "https://www.thecgo.org/people/eli-dourado/")
    , ("Tom Szilagyi", "https://tomscii.sig7.se/id/")
    , ("AKR", "https://x.com/kajaykumarr_")
    , ("wh", "https://x.com/nrehiew_")
    , ("Thomas Pornin", "https://dblp.org/pid/07/4667.html")
    , ("Hastings Greer", "https://www.lesswrong.com/users/hastings-greer")
    , ("Mark Horowitz#sociology", "https://www.shu.edu/profiles/markhorowitz.html")
    , ("Neil R. Robertson", "https://scholar.google.com/scholar?q=Neil%20R.%20Robertson")
    , ("Matthew R. Robinson", "https://scholar.google.com/citations?user=meuM090AAAAJ")
    , ("Lucia A. Hindorff", "https://loop.frontiersin.org/people/1008847/bio")
    , ("Peter P. Pramstaller", "https://www.eurac.edu/en/people/peter-p-pramstaller")
    , ("Joakim Dahlqvist", "https://piminski.com/")
    , ("Weider D. Yu", "https://www.sjsu.edu/engineering/docs/cv/cv_yu_weider_d.pdf")
    , ("Kent M. Pitman", "https://en.wikipedia.org/wiki/Kent_Pitman")
    , ("Jon Billing", "https://www.bigsandwoodworking.com/about/")
    , ("Stefano Marinelli", "https://my-notes.dragas.net/about/")
    , ("Elliot Richards", "https://www.maizegenetics.net/elliotrichards")
    , ("Louise S. Bicknell", "https://www.otago.ac.nz/dsm-pathology/people/profile?id=2236")
    , ("Krystal Hu", "https://www.reuters.com/authors/krystal-hu/")
    , ("Lu Qi#genetics", "https://scholar.google.com/citations?user=iWi5t54AAAAJ")
    , ("Lu Qi#Insta360", "http://luqi.info/")
    , ("Lavinia Paternoster", "https://research-information.bris.ac.uk/en/persons/lavinia-paternoster")
    , ("Laura Jean Bierut", "https://healthbehaviorcenter.wustl.edu/who-we-are/laura-j-bierut-m-d/")
    , ("Raymond F. Jones", "https://www.ebsco.com/research-starters/biography/raymond-f-jones")
    , ("Grover S. Krantz", "https://en.wikipedia.org/wiki/Grover_Krantz")
    , ("Gerald Goldstein", "https://scholar.google.com/scholar?q=Gerald%20Goldstein")
    , ("Lars Ingebrigtsen", "https://lars.ingebrigtsen.no/about/")
    , ("Todor M. Markov", "https://todor-markov.github.io/")
    , ("Arthur Guez", "https://scholar.google.com/citations?user=iyD9aw8AAAAJ")
    , ("Rémi Munos", "https://scholar.google.com/citations?user=OvKEnVwAAAAJ&view_op=list_works&sortby=pubdate")
    , ("Kyoko Watanabe", "https://scholar.google.com/citations?user=iKpof08AAAAJ")
    , ("Kent D. Taylor", "https://scholar.google.com/citations?user=lA7DyjkAAAAJ")
    , ("Kathleen Stirrups", "https://scholar.google.com/scholar?q=Kathleen%20Stirrups")
    , ("Jun-Yan Zhu", "https://www.cs.cmu.edu/~junyanz/")
    , ("Jordan Chase-Young", "https://x.com/jachaseyoung")
    , ("Jonathan Wai", "https://jonathanwai.net/research/")
    , ("Ben Recht", "https://people.eecs.berkeley.edu/~brecht/bio.html")
    , ("Robyn M. Dawes", "https://en.wikipedia.org/wiki/Robyn_Dawes")
    , ("David Baker", "https://en.wikipedia.org/wiki/David_Baker_(biochemist)")
    , ("Michael Levin", "https://en.wikipedia.org/wiki/Michael_Levin_(biologist)")
    , ("Donna Lee Hart", "https://www.baue.com/obituaries/donna-lee-hart")
    , ("Alexandra Balwit", "https://x.com/AlexandraBalwit")
    , ("Louise Howard", "https://en.wikipedia.org/wiki/Louise_Howard_(psychiatrist)")
    , ("John I. Nurnberger", "https://medicine.iu.edu/faculty/667/nurnberger-john")
    , ("Jennie Hui", "https://research-repository.uwa.edu.au/en/persons/00031033")
    , ("Jeff Donahue", "https://jeffdonahue.com/")
    , ("John P. Beilby", "https://research-repository.uwa.edu.au/en/persons/00045091")
    , ("Sam Patterson", "https://sampatt.com/about")
    , ("James L. Kirkland", "https://www.afar.org/james-l.-kirkland")
    , ("Jakob N. Foerster", "https://www.jakobfoerster.com/")
    , ("Iz Beltagy", "https://beltagy.net/")
    , ("Alexey Turchin", "https://scholar.google.com/citations?user=LyRLy0EAAAAJ")
    , ("Kelsey Piper", "https://en.wikipedia.org/wiki/Kelsey_Piper")
    , ("Byrne Hobart", "https://www.thediff.co/")
    , ("Tim Friede", "https://www.centivax.com/tim")
    , ("James Jacobs", "https://en.wikipedia.org/wiki/James_Jacobs_(game_designer)")
    , ("George Tucker", "https://sites.google.com/view/gjt")
    , ("Anirudh Goyal", "https://anirudh9119.github.io/")
    , ("John Bruno Hare", "https://www.sacred-texts.com/jbhobit.htm")
    , ("Catriona Drummond", "https://www.catrionadrummond.com/")
    , ("Albert Webson", "https://representation.ai/")
    , ("Yanping Huang", "https://scholar.google.com/citations?user=uEtBQScAAAAJ")
    , ("Mostafa Dehghani", "https://scholar.google.com/citations?user=MiHOX3QAAAAJ")
    , ("Ming Ding", "https://scholar.google.com/citations?user=Va50YzkAAAAJ")
    , ("Hongsheng Li", "https://www.ee.cuhk.edu.hk/~hsli/")
    , ("Harrison J. Kell", "https://scholar.google.com/citations?user=KaIwZ4kAAAAJ")
    , ("Gyda Bjornsdottir", "https://scholar.google.com/citations?user=2mKbABYAAAAJ")
    , ("Eva Reinmaa", "https://scholar.google.com/scholar?q=Eva%20Reinmaa")
    , ("Ideogram", "https://ideogram.ai/")
    , ("Weizhu Chen", "https://scholar.google.com/citations?user=LG_E-4EAAAAJ")
    , ("Enda M. Byrne", "https://about.uq.edu.au/experts/1834")
    , ("David Dohan", "https://scholar.google.com/citations?user=iZ5cY0AAAAAJ&view_op=list_works&sortby=pubdate")
    , ("Jonathan Imber", "https://www.wellesley.edu/people/jonathan-imber")
    , ("Ricki Heicklen", "https://trading.camp/")
    , ("Daphne Ippolito", "https://www.daphnei.com/")
    , ("Bruno Etain", "https://scholar.google.com/citations?user=xAxPE74AAAAJ")
    , ("Brendan P. Zietsch", "https://psychology.uq.edu.au/profile/2404/brendan-zietsch")
    , ("Aviral Kumar", "https://scholar.google.com/citations?user=zBUwaGkAAAAJ")
    , ("Guy Gur-Ari", "https://scholar.google.com/citations?user=mx8P4QUAAAAJ")
    , ("Atri Rudra", "https://cse.buffalo.edu/faculty/atri/")
    , ("Antonio Terracciano", "https://public.med.fsu.edu/com/directory/Details/Full/16780")
    , ("Anna Tong", "https://www.reuters.com/authors/anna-tong/")
    , ("Coltan Scrivner", "https://www.coltanscrivner.com/")
    , ("Andrea Ganna", "https://researchers.mgh.harvard.edu/profile/13438682/Andrea-Ganna")
    , ("Allan H. Young", "https://kclpure.kcl.ac.uk/portal/en/persons/allan.young")
    , ("Ziwei Liu", "https://liuziwei7.github.io/")
    , ("Zhifeng Chen", "https://scholar.google.com/citations?user=EemUE4gAAAAJ")
    , ("Adah Maurer", "https://nospank.net/adah1.htm")
    , ("Zhe Gan", "https://zhegan27.github.io/")
    , ("Yonatan Belinkov", "https://belinkov.com/")
    , ("Yasaman Bahri", "https://scholar.google.com/citations?user=p2_vHmAAAAAJ&view_op=list_works&sortby=pubdate")
    , ("Xiaodong Liu#microsoft", "https://scholar.google.com/citations?user=NIewcxMAAAAJ")
    , ("Xiaodong Liu#deepseek", "https://scholar.google.com/citations?user=4jnUJGIAAAAJ")
    , ("Xiang Ren", "https://www.seanre.com/")
    , ("Toni-Kim Clarke", "https://scholar.google.com/citations?user=noD7zAMAAAAJ")
    , ("Tim B. Bigdeli", "https://scholar.google.com/citations?user=rzEbP_cAAAAJ")
    , ("Thorkild I. A. Sørensen", "https://orcid.org/0000-0003-4821-430X")
    , ("Ben Shindel", "https://www.benshindel.com/about/")
    , ("Winston Rowntree", "https://en.wikipedia.org/wiki/Subnormality")
    , ("Tara C. Matise", "https://en.wikipedia.org/wiki/Tara_Matise")
    , ("Steven Buyske", "https://statweb.rutgers.edu/buyske/index.html")
    , ("Stephen J. Chanock", "https://en.wikipedia.org/wiki/Stephen_Chanock")
    , ("Stefan Herms", "https://scholar.google.com/citations?user=zL4Fj_8AAAAJ")
    , ("Martin M. Wattenberg", "https://en.wikipedia.org/wiki/Martin_M._Wattenberg")
    , ("Keach Hagey", "https://www.keachhagey.com/about/")
    , ("Stephen D.", "https://www.scd31.com/pages/about")
    , ("Gemini-2.5-pro", "https://blog.google/technology/google-deepmind/gemini-model-thinking-updates-march-2025/#gemini-2-5-thinking")
    , ("Gemini-2.5-pro-0325", "https://blog.google/technology/google-deepmind/gemini-model-thinking-updates-march-2025/")
    , ("Gemini-3-pro-preview", "https://blog.google/products/gemini/gemini-3/")
    , ("Gemini-3.1-pro-preview", "https://blog.google/innovation-and-ai/models-and-research/gemini-models/gemini-3-1-pro/")
    , ("Gemini-4 Argon", "https://deepmind.google/models/gemini/")
    , ("Gemini-4 Carbon", "https://blog.google/innovation-and-ai/models-and-research/gemini-models/introducing-gemini-4-carbon/")
    , ("Gemini-4 Neon", "https://blog.google/innovation-and-ai/models-and-research/gemini-models/introducing-gemini-4-neon/")
    , ("Time Magazine", "https://en.wikipedia.org/wiki/Time_(magazine)")
    , ("Martha Duffy", "https://www.nytimes.com/1997/06/17/arts/martha-duffy-61-arts-editor-and-writer-at-time-magazine.html")
    , ("Sander Dieleman", "https://sander.ai/about/")
    , ("Ronny Myhre", "https://scholar.google.com/citations?user=ARSOHjsAAAAJ")
    , ("Richard Karlsson Linnér", "https://www.universiteitleiden.nl/en/staffmembers/richard-karlsson-linner/publications#tab-2")
    , ("Grant Slatton", "https://grantslatton.com/")
    , ("Claude-4-opus", "https://www.anthropic.com/claude/opus")
    , ("Claude-4.5-opus", "https://www.anthropic.com/news/claude-opus-4-5")
    , ("Sergei Smagin", "https://smagin.fyi/posts/hello-world/")
    , ("Christopher Fleetwood", "https://fleetwood.dev/")
    , ("Ralf Kuja-Halkola", "https://ki.se/en/people/ralf-kuja-halkola")
    , ("Péter Kovács", "https://scholar.google.com/scholar?q=Peter%20Kovacs")
    , ("Patricia A. Boyle", "https://scholar.google.com/citations?user=BsHfjioAAAAJ")
    , ("Zheng Zhang", "https://web.ece.ucsb.edu/~zhengzhang/")
    , ("Olle Melander", "https://portal.research.lu.se/en/persons/olle-melander")
    , ("Nitasha Tiku", "https://www.washingtonpost.com/people/nitasha-tiku/")
    , ("Nils Reimers", "https://www.nils-reimers.de/")
    , ("Isaac Clayton", "https://slightknack.dev/about/")
    , ("J. Zico Kolter", "https://en.wikipedia.org/wiki/Zico_Kolter")
    , ("Nadia Asparouhova", "https://nadia.xyz/")
    , ("Neil Pendleton", "https://scholar.google.com/citations?user=sg_AibUAAAAJ")
    , ("Myriam Fornage", "https://med.uth.edu/imm/2023/07/07/myriam-fornage-phd/")
    , ("Michael B. Miller", "https://scholar.google.com/citations?user=EV_phq4AAAAJ")
    , ("Mark Alan Fontana", "https://scholar.google.com/citations?user=Pr9CTr8AAAAJ")
    , ("GPT-4-o3-pro", "https://platform.openai.com/docs/models/o3-pro")
    , ("Tongzhou Wang", "https://www.tongzhouwang.info/")
    , ("John Watrous", "https://en.wikipedia.org/wiki/John_Watrous_(computer_scientist)")
    , ("David Wallace", "https://en.wikipedia.org/wiki/David_Wallace_(physicist)")
    , ("Marie Bækvad-Hansen", "https://scholar.google.com/citations?user=0lqAgo0AAAAJ")
    , ("Marcus R. Munafò", "https://en.wikipedia.org/wiki/Marcus_Munafo")
    , ("Lynne R. Wilkens", "https://scholar.google.com/citations?user=s0qUBBMAAAAJ")
    , ("Lvmin Zhang", "https://github.com/lllyasviel")
    , ("lyra bubbles", "https://x.com/_lyraaaa_")
    , ("Tim Alex Jacobs", "https://mitxela.com/about")
    , ("Kevin Gimpel", "https://home.ttic.edu/~kgimpel/")
    , ("Leif C. Groop", "https://scholar.google.com/scholar?q=Leif%20C.%20Groop")
    , ("Lintang Sutawika", "https://sutawika.notion.site/")
    , ("Louis Lello", "https://scholar.google.com/citations?user=DAaw4YMAAAAJ")
    , ("Luca Perić", "https://lucalp.dev/bio/")
    , ("Mary Godolphin", "https://en.wikipedia.org/wiki/Lucy_Aikin")
    , ("Neil K. Garg", "https://en.wikipedia.org/wiki/Neil_Garg")
    , ("Emma Lundberg", "https://en.wikipedia.org/wiki/Emma_Lundberg_(scientist)")
    , ("Peng Zhang", "https://sites.google.com/site/pengzhang27182/")
    , ("Alice Gilman", "https://lifeboat.com/ex/bios.alice.gilman")
    , ("Keri L. Monda", "https://scholar.google.com/scholar?q=Keri%20L.%20Monda")
    , ("Jungo Kasai", "https://jungokasai.github.io/")
    , ("Jennifer E. Huffman", "https://scholar.google.co.uk/citations?user=CQQsl7YAAAAJ")
    , ("Merel Karhof", "https://www.merelkarhof.nl/about")
    , ("George Church", "https://en.wikipedia.org/wiki/George_Church_(geneticist)")
    , ("Xiaodong Wang", "https://en.wikipedia.org/wiki/Xiaodong_Wang_(electrical_engineer)")
    , ("C. Thi Nguyen", "https://objectionable.net/")
    , ("Robert L. Williams", "https://en.wikipedia.org/wiki/Robert_Williams_(psychologist)")
    , ("Geoffrey Miller", "https://en.wikipedia.org/wiki/Geoffrey_Miller_(psychologist)")
    , ("Grok 4", "https://x.ai/news/grok-4")
    , ("Max Bo", "https://maxbo.me/")
    , ("Kat Zhang", "https://x.com/poetengineer__")
    , ("InvisibleUp", "https://invisibleup.com/about/")
    , ("Rochelle Shen", "https://x.com/neuro_morphic")
    , ("Sam Learner", "https://www.samlearner.com/work")
    , ("James Y. Zou", "https://www.james-zou.com/")
    , ("Ida L. Surakka", "https://experts.umich.edu/8949-ida-surakka")
    , ("Neel Nanda", "https://www.neelnanda.io/about")
    , ("Jeffrey R. O’Connell", "https://www.medschool.umaryland.edu/profiles/oconnell-jeffrey/")
    , ("Jeanne E. Savage", "https://cncr.nl/people/jeanne_savage/")
    , ("Jean Ferrières", "https://cerpop.inserm.fr/jean-ferrieres-publications-1")
    , ("GPT-5", "https://openai.com/gpt-5/")
    , ("GPT-5 Pro", "https://openai.com/index/introducing-gpt-5/#gpt-5-pro")
    , ("GPT-5.1", "https://openai.com/index/gpt-5-1/")
    , ("GPT-5.1 Pro", "https://openai.com/index/gpt-5-1/#gpt-51-thinking")
    , ("GPT-5.2", "https://openai.com/index/introducing-gpt-5-2/")
    , ("GPT-5.2 Pro", "https://openai.com/index/introducing-gpt-5-2/#science-and-math")
    , ("GPT-5.4 Thinking", "https://openai.com/index/introducing-gpt-5-4/#thinking")
    , ("GPT-5.4 Pro", "https://openai.com/index/introducing-gpt-5-4/#pro")
    , ("Jerry Green", "https://en.wikipedia.org/wiki/Jerry_Green_(economist)")
    , ("Inger Njølstad", "https://no.wikipedia.org/wiki/Inger_Nj%C3%B8lstad")
    , ("Ingrid Agartz", "https://scholar.google.com/citations?user=NlZOhHMAAAAJ")
    , ("Ioannis Antonoglou", "https://scholar.google.com/citations?user=3ka3LZAAAAAJ")
    , ("Ishan Misra", "https://imisra.github.io/")
    , ("Rohan Pandey", "https://rpandey.tech/")
    , ("Julien Voisin", "https://dustri.org/")
    , ("Ray Zhu", "https://substack.com/@rayzhudev")
    , ("Synced", "https://syncedreview.com/")
    , ("Mike Hearn", "https://plan99.net/~mike/index.html")
    , ("Heribert Schunkert", "https://www.professoren.tum.de/en/schunkert-heribert")
    , ("Gunnar Morken", "https://scholar.google.com/citations?user=5QggreIAAAAJ")
    , ("Guillaume Lettre", "http://www.mhi-humangenetics.org/en/members/")
    , ("Gabriel Ilharco", "https://gabrielilharco.com/")
    , ("Nina Panickssery", "https://ninapanickssery.com/research")
    , ("Yonatan Cale", "https://www.lesswrong.com/users/yonatan-cale-1")
    , ("Christopher Priest", "https://en.wikipedia.org/wiki/Christopher_Priest_(novelist)")
    , ("bool", "https://ghost.fail/")
    , ("Robert L. King", "https://archive.seattletimes.com/archive/19961012/2353831/dr-robert-l-king-sr-92-lived-and-preached-a-healthy-lifestyle")
    , ("vivek", "https://x.com/nuwandavek")
    , ("Karin Brulliard", "https://www.washingtonpost.com/people/karin-brulliard/")
    , ("Mariano Gappa", "https://marianogappa.github.io/about/")
    , ("2swap", "https://www.youtube.com/@twoswap")
    , ("Dwayne Richard Hipp", "https://en.wikipedia.org/wiki/D._Richard_Hipp")
    , ("Étienne Fortier-Dubois", "https://etiennefd.com/")
    , ("Ozy Brennan", "https://x.com/ozyfrantz")
    , ("Donald Metzler", "https://www.don-metzler.net/")
    , ("Elizabeth K. Speliotes", "https://scholar.google.com/citations?user=g1cnODoAAAAJ")
    , ("Douglas F. Levinson", "https://med.stanford.edu/profiles/douglas-levinson")
    , ("Dani Yogatama", "https://dyogatama.github.io/")
    , ("Cristina Menni", "https://www.kcl.ac.uk/people/cristina-menni")
    , ("Christina M. Hultman", "https://ki.se/en/people/christina-hultman")
    , ("Matt Sarnoff", "https://www.msarnoff.org/")
    , ("Chris Morgan", "https://chrismorgan.info/")
    , ("Gang Chen", "https://en.wikipedia.org/wiki/Gang_Chen_(engineer)")
    , ("Chen Change Loy", "https://www.mmlab-ntu.com/person/ccloy/")
    , ("Blair H. Smith", "https://www.dundee.ac.uk/people/blair-smith")
    , ("Bettina Konte", "https://scholar.google.com/scholar?q=Bettina%20Konte")
    , ("Antti Latvala", "https://scholar.google.com/citations?user=YtNmQyoAAAAJ")
    , ("Nicholas Gurewitch", "https://en.wikipedia.org/wiki/The_Perry_Bible_Fellowship")
    , ("Mathew Duggan", "https://matduggan.com/author/mathew/")
    , ("Hao Wang#logic", "https://en.wikipedia.org/wiki/Hao_Wang_(academic)")
    , ("Colin Leroy-Mira", "https://www.colino.net/wordpress/en/system-devops-engineer/")
    , ("Claude-Sonnet-4.5", "https://www.anthropic.com/news/claude-sonnet-4-5")
    , ("Claude Code", "https://code.claude.com/docs/en/overview")
    , ("Kat Slota", "https://www.katslota.com/")
    , ("Micah Ulrich", "https://www.micahulrichart.com/")
    , ("Zane Fix", "https://www.zanefix.com/biography.html")
    , ("Marc Brooker", "https://brooker.co.za/blog/")
    , ("Eli Nathan", "https://forum.effectivealtruism.org/users/eli_nathan")
    , ("larry-dial", "https://www.lesswrong.com/users/larry-dial")
    , ("Kimi K2", "https://arxiv.org/abs/2507.20534#moonshot")
    , ("Kimi K2 Thinking", "https://moonshotai.github.io/Kimi-K2/thinking.html")
    , ("Kimi K2.6 Thinking", "https://www.kimi.com/blog/kimi-k2-6")
    , ("Kimi K2.5 Thinking", "https://www.kimi.com/blog/kimi-k2-5.html")
    , ("Peter Seibel", "https://gigamonkeys.com/resume/")
    , ("Zvi Mowshowitz", "https://en.wikipedia.org/wiki/Zvi_Mowshowitz")
    , ("Anthropic", "https://en.wikipedia.org/wiki/Anthropic")
    , ("Blue Rose Research", "https://blueroseresearch.org/")
    , ("Earl Hunt", "https://en.wikipedia.org/wiki/Earl_B._Hunt")
    , ("Antony Payton", "https://scholar.google.com/citations?user=f8wBfoUAAAAJ")
    , ("Andrew A. Hicks", "https://scholar.google.com/citations?user=2lcHjOsAAAAJ")
    , ("Fred Keijzer","https://research.rug.nl/en/persons/fred-keijzer")
    , ("Paul James Lloyd", "http://www.identifont.com/show?ORE")
    , ("Nathan Delisle", "https://www.lesswrong.com/users/nathan-delisle")
    , ("Jimmy Maher", "https://www.filfre.net/about-me/")
    , ("1a3orn", "https://1a3orn.com/sub/meta-about.html")
    , ("Michael J. Wreen", "https://www.marquette.edu/philosophy/directory/documents/michael-wreen-cv.pdf")
    , ("Andreas J. Forstner", "https://www.fz-juelich.de/profile/forstner_a")
    , ("Alex Warstadt", "https://alexwarstadt.github.io/")
    , ("Ziyu Wang", "https://ziyuw.github.io/")
    , ("Yu Zhang", "https://cse.sustech.edu.cn/faculty/~zhangy/")
    , ("Jeffrey Ding", "https://jeffreyjding.github.io/")
    , ("Daniel Mallery Ortberg", "https://en.wikipedia.org/wiki/Daniel_M._Lavery")
    , ("James Heathers", "https://sites.google.com/view/jamesheathers/home")
    , ("iamronen", "https://about.iamronen.com/")
    , ("Ian Henry", "https://ianthehenry.com/")
    , ("DeepSeek-V3", "https://arxiv.org/abs/2412.19437#deepseek")
    , ("DeepSeek-V3.1", "https://huggingface.co/deepseek-ai/DeepSeek-V3.1")
    , ("DeepSeek-V3.2", "https://arxiv.org/abs/2512.02556#deepseek")
    , ("Ravid Shwartz-Ziv", "https://www.ravid-shwartz-ziv.com/")
    , ("Nikita Prokopov", "https://tonsky.me/")
    , ("Suno", "https://en.wikipedia.org/wiki/Suno_(platform)")
    , ("Udio", "https://en.wikipedia.org/wiki/Udio")
    , ("Matthew Winkler", "https://en.wikipedia.org/wiki/Matthew_Winkler_(journalist)")
    , ("Kirill Кhrylchenko", "https://scholar.google.com/citations?user=y4AAsIIAAAAJ")
    , ("Cremieux", "https://x.com/cremieuxrecueil")
    , ("Joel Trumbo", "https://x.com/AHomelyHouse")
    , ("Clair L. Stong", "https://en.wikipedia.org/wiki/The_Amateur_Scientist")
    , ("Camille B.", "https://substack.com/@lampido")
    , ("m4rM2oFnYTW", "https://www.reddit.com/user/m4rM2oFnYTW/")
    , ("Robert Griffiths", "https://en.wikipedia.org/wiki/Robert_Griffiths_(mathematician)")
    , ("John A. Leslie", "https://en.wikipedia.org/wiki/John_A._Leslie")
    , ("Alexander Wales", "https://alexanderwales.com/")
    , ("DaystarEld", "https://www.lesswrong.com/users/daystareld")
    , ("Jack Houck", "https://journalofscientificexploration.org/index.php/jse/article/download/641/424#pdf")
    , ("Alan Newell", "https://en.wikipedia.org/wiki/Alan_Newell_(English_computer_scientist)")
    , ("Rauno Freiberg", "https://rauno.me/")
    , ("Steve Lawrence", "https://en.wikipedia.org/wiki/Steve_Lawrence_(computer_scientist)")
    , ("414design", "https://github.com/414design")
    , ("David L. G. Arnold", "https://www3.uwsp.edu/english/Documents/Arnold_CV.pdf")
    , ("David Gros", "https://dgros.io/")
    , ("Joel D. Cooper", "https://fabbs.org/about/in-honor-of/joel-cooper-phd/")
    , ("Colin M. Strickland", "https://www.beatworm.co.uk/")
    , ("Frederick Brennan", "https://copypaste.wtf/about-me.html")
    , ("Thomas Casey", "https://anomalouscognitions.substack.com/about")
    , ("John August", "https://johnaugust.com/about")
    , ("Alan Dague-Greene", "https://luc.devroye.org/fonts-36439.html")
    , ("Claudia Casser", "https://web.archive.org/web/20241005164720/https://www.ethicalantics.com/")
    , ("Joseph Bernstein#math", "https://en.wikipedia.org/wiki/Joseph_Bernstein")
    , ("Joseph Bernstein", "https://www.nytimes.com/by/joseph-bernstein")
    , ("Timo E. Saaristo", "https://scholargps.com/scholars/98205076456069/timo-saaristo")
    , ("Valeriya Lyssenko", "https://www.exodiab.se/valeriya-lyssenko/")
    , ("Wei Wang", "https://web.cs.ucla.edu/~weiwang/")
    , ("Xinlei Chen", "https://xinleic.xyz/")
    , ("Arthur L. Caplan", "https://en.wikipedia.org/wiki/Arthur_Caplan")
    , ("100<sup>th</sup> Coin", "https://www.youtube.com/@100thCoin")
    , ("Bruno Simon", "https://bruno-simon.com/")
    , ("Sam Kriss", "https://samkriss.substack.com/about")
    , ("Robert T. Croyle", "/doc/biology/2021-rimer.pdf")
    , ("Barbara K. Rimer", "https://en.wikipedia.org/wiki/Barbara_Rimer")
    , ("Cole Wyeth", "https://colewyeth.com/")
    , ("David Chapman", "https://meaningness.com/about-my-sites")
    , ("Kaj Sotala", "https://www.lesswrong.com/users/kaj_sotala")
    , ("Fergus Fettes", "https://www.lesswrong.com/users/fergus-fettes")
    , ("AI Digest", "https://theaidigest.org/about")
    , ("Uwe Friedrichsen", "https://www.ufried.com/about/")
    , ("Marcus Olang`", "https://substack.com/@marcusolang")
    , ("Sonali Pechlivanis", "https://de.linkedin.com/in/sonali-pechlivanis-a434407b")
    , ("Stéphane Jamain", "https://scholar.google.com/citations?user=r1WfirEAAAAJ")
    , ("Swapnil Awasthi", "https://scholar.google.com/citations?user=HRbPSQ8AAAAJ")
    , ("Tatsunori Hashimoto","https://thashim.github.io/")
    , ("nseavia71501", "https://www.reddit.com/user/nseavia71501")
    , ("CaptainTechno_", "https://www.reddit.com/user/CaptainTechno_")
    , ("Federico Iezzi", "https://www.reddit.com/user/m4r1k_")
    , ("Jack Kelly", "https://jackkelly.name/")
    , ("eva_", "https://www.lesswrong.com/users/eva_")
    , ("foodforthought", "https://www.lesswrong.com/users/foodforthought")
    , ("CMG Lee", "https://en.wikipedia.org/wiki/User:Cmglee")
    , ("Richard Polt", "https://site.xavier.edu/polt/typewriters/about.html")
    , ("Google Nano Banana Pro", "https://blog.google/innovation-and-ai/products/nano-banana-pro/")
    , ("Google Nano Banana 2", "https://blog.google/innovation-and-ai/technology/ai/nano-banana-2/")
    , ("Google Nano Banana 2.1", "https://ai.google.dev/gemini-api/docs/models/gemini-nano-banana-2.1")
    , ("Google Nano Banana 3", "https://blog.google/innovation-and-ai/models-and-research/gemini-models/nano-banana-3/")
    , ("Richard E. Turner", "https://rich-turner-group.github.io/")
    , ("Cartoons Hate Her", "https://www.cartoonshateher.com/about")
    , ("Cendyne", "https://cendyne.dev/")
    , ("Simon Osindero", "https://scholar.google.com/citations?user=Jq8ZS5kAAAAJ")
    , ("Simon R. Cox", "https://edwebprofiles.ed.ac.uk/profile/simon-cox")
    , ("Ditte Demontis", "https://scholar.google.com/citations?user=wJI6WS0AAAAJ")
    , ("Phil Hyoun Lee", "https://researchers.mgh.harvard.edu/profile/2797527/Phil-Hyoun-Lee")
    , ("Heikki Lotvonen", "https://blog.glyphdrawing.club/about/")
    , ("Jean-Philippe Aumasson", "https://www.aumasson.jp/")
    , ("Roon", "https://x.com/tszzl")
    , ("Drew Breunig", "https://www.dbreunig.com/")
    , ("Moonshot", "https://www.moonshot.ai/")
    , ("Sebastian Riedel", "http://www.riedelcastro.org/")
    , ("Serena Sanna", "https://scholar.google.com/citations?user=6hjWp7sAAAAJ")
    , ("Simon Kornblith", "https://www.zotero.org/simon/cv")
    , ("Karthik Rajagopal Narasimhan", "https://karthikncode.github.io/")
    , ("Sebastian-Edgar Baumeister", "https://scholar.google.com/citations?user=mymsjo8AAAAJ")
    , ("Sandra Sanchez-Roige", "https://www.sanchezroigelab.org/")
    , ("Robert C. Kaplan", "https://www.fredhutch.org/en/faculty-lab-directory/kaplan-robert.html")
    , ("Richard N. Bergman", "https://researchers.cedars-sinai.edu/Richard.Bergman")
    , ("Maurycy", "https://maurycyz.com/")
    , ("Ek Type", "https://ektype.in/")
    , ("Hans-Juergen Boehm", "https://www.hboehm.info/")
    , ("Daan Wierstra", "https://scholar.google.com/citations?user=aDbsf28AAAAJ")
    , ("Piotr Bojanowski", "https://scholar.google.com/citations?user=lJ_oh2EAAAAJ")
    , ("Qiang Liu", "https://www.cs.utexas.edu/~lqiang/")
    , ("Cliff Jones", "https://en.wikipedia.org/wiki/Cliff_Jones_(computer_scientist)")
    , ("TEI", "https://en.wikipedia.org/wiki/Text_Encoding_Initiative")
    , ("Will Boyd", "https://codersblock.com/about/")
    , ("iA", "https://ia.net/about-us")
    , ("Dave Bonta", "https://www.vianegativa.us/2010/06/how-to-format-poetry-on-the-web-an-incomplete-guide/")
    , ("Philip B. Mitchell", "https://scholar.google.com/citations?user=RO7OANoAAAAJ")
    , ("Peter S. Chines", "https://scholar.google.com/scholar?q=Peter%20S.%20Chines")
    , ("Oleksandr Frei", "https://www.med.uio.no/klinmed/english/people/aca/oleksanf/")
    , ("Steven Byrnes", "https://www.lesswrong.com/users/steve2152")
    , ("S. Abbas Raza", "https://3quarksdaily.com/about-the-editors")
    , ("Michael Wolf", "https://wol.fm/index.html")
    , ("Patrick S. Li", "http://patricksli.com/")
    , ("Noah D. Goodman", "https://scholar.google.com/citations?user=OUpIbcQAAAAJ")
    , ("Nitish Shirish Keskar", "https://keskarnitish.github.io/")
    , ("Nicholas Joseph", "https://scholar.google.com/citations?user=Z5NeEv4AAAAJ")
    , ("Naman Goyal", "https://namangoyal.com/")
    , ("Neil Smith", "https://en.wikipedia.org/wiki/Neil_Smith_(linguist)")
    , ("Clint M. Sergi", "https://scholar.google.com/scholar?q=author%3Aclint+m+sergi")
    , ("Robert R. Jackson", "https://www.jumping-spiders.com/nav_partner/partner.php?id=21")
    , ("Mor Geva Pipek", "https://mega002.github.io/")
    , ("Momoko Horikoshi", "https://www.riken.jp/en/careers/diversity/leader/momoko_horikoshi/")
    , ("Mohammad Shoeybi", "https://scholar.google.com/citations?user=62ElavIAAAAJ")
    , ("Mehdi Mirza", "https://scholar.google.com/citations?user=c646VbAAAAAJ")
    , ("D. Bohdan", "https://dbohdan.com/")
    , ("Mike Lacher", "https://www.mikelacher.com/")
    , ("flupe", "https://acatalepsie.fr/")
    , ("Matthew Botvinick", "https://scholar.google.com/citations?user=eM916YMAAAAJ")
    , ("Mary K. Wojczynski", "https://orcid.org/0000-0002-2420-162X")
    , ("Martin Farrall", "https://www.chg.ox.ac.uk/~mfarrall/research.html")
    , ("Jesse Ward-Bond", "https://secondthoughts.my/about/")
    , ("MDN", "https://en.wikipedia.org/wiki/MDN_Web_Docs")
    , ("Marc Lanctot", "https://mlanctot.info/")
    , ("Maarten Bosma", "https://ma2rten.github.io/")
    , ("M. Saiful Bari", "https://sbmaruf.github.io/")
    , ("Li Zhang", "https://scholar.google.com/citations?user=wFEJvJUAAAAJ")
    , ("Lars Bertram", "https://scholar.google.com/citations?user=oUujyRkAAAAJ")
    , ("Kurt Lohman", "https://scholar.google.com/scholar?q=Kurt%20Lohman")
    , ("Janice Wong", "https://sites.google.com/view/ccsfbiotech/alumni-profiles/janice-wong")
    , ("Robert A. Freitas", "https://en.wikipedia.org/wiki/Robert_Freitas")
    , ("Pangram", "https://www.pangram.com/")
    , ("LLaMA-3-70b", "https://ai.meta.com/blog/meta-llama-3/")
    , ("Claude-4.6-opus", "https://www.anthropic.com/news/claude-opus-4-6")
    , ("Claude-4.7-opus", "https://www.anthropic.com/news/claude-opus-4-7")
    , ("Claude-4.8-opus", "https://www.anthropic.com/news/claude-opus-4-8")
    , ("Claude-5-Mythos", "https://www-cdn.anthropic.com/3edfc1a7f947aa81841cf88305cb513f184c36ae.pdf")
    , ("Claude-5-Fable", "https://www.anthropic.com/news/claude-fable-5-mythos-5")
    , ("Claude-5.2-Fable", "https://www.anthropic.com/claude-fable-and-mythos-5-2#fable")
    , ("Claude-5.2-Mythos", "https://www.anthropic.com/claude-fable-and-mythos-5-2#mythos")
    , ("Claude-5-sonnet", "https://www.anthropic.com/news/claude-sonnet-5")
    , ("Claude-5.5-opus", "https://www.anthropic.com/claude-opus-5-5")
    , ("Claude-5.5-haiku", "https://www.anthropic.com/claude-haiku-5-5")
    , ("Vishal Prasad", "https://substack.com/@vishalprasad1")
    , ("GPT-5.3-Codex", "https://openai.com/index/introducing-gpt-5-3-codex/")
    , ("GPT-5.5 Pro", "https://openai.com/index/introducing-gpt-5-5/#pro")
    , ("GPT-5.5 Thinking", "https://openai.com/index/introducing-gpt-5-5/#thinking")
    , ("GPT-5.6 Sol", "https://openai.com/index/gpt-5-6/")
    , ("GPT-6 Astra", "https://openai.com/index/gpt-6-astra/")
    , ("GPT-6 Sol", "https://openai.com/index/introducing-gpt-6-sol-and-luna/#sol")
    , ("GPT-6 Luna", "https://openai.com/index/introducing-gpt-6-sol-and-luna/#luna")
    , ("GPT-6.2 Astra", "https://openai.com/index/introducing-gpt-6-2-astra-sol/#astra")
    , ("GPT-6.2 Sol", "https://openai.com/index/introducing-gpt-6-2-astra-sol/#sol")
    , ("Leslie Stephen Coles", "https://en.wikipedia.org/wiki/L._Stephen_Coles")
    , ("Coral Osborne", "https://substack.com/@coralosborne")
    , ("Jacob Bacharach", "https://jacobbacharach.com/")
    , ("Gregory Clark", "https://en.wikipedia.org/wiki/Gregory_Clark_(economist)")
    , ("Mathew John Wedel", "https://en.wikipedia.org/wiki/Matt_Wedel")
    , ("Elizabeth van Nostrand", "https://acesounderglass.com/about-me-2/")
    , ("Aaron Silverbook", "https://aaronsilverbook.com/")
    , ("Ralph S. Baric", "https://en.wikipedia.org/wiki/Ralph_S._Baric")
    , ("Daniel Litt", "https://www.daniellitt.com/")
    , ("niplav", "https://niplav.site/")
    , ("Lionel Dricot", "https://fr.wikipedia.org/wiki/Lionel_Dricot")
    , ("Jack D. Cowan", "https://en.wikipedia.org/wiki/Jack_D._Cowan")
    , ("Paul C. Bressloff", "https://en.wikipedia.org/wiki/Paul_Bressloff")
    , ("apenwarr", "https://apenwarr.ca/log/")
    , ("Chelsea Zou", "https://bosonphoton.github.io/")
    , ("Daniel M. Ziegler", "https://scholar.google.com/citations?user=YzfbfDgAAAAJ")
    , ("Girish Sastry", "https://girishsastry.com/")
    , ("Tom Henighan", "https://www.tomhenighan.com/")
    , ("Christopher Hesse", "https://scholar.google.com/citations?user=SgbbTp4AAAAJ")
    , ("K. A. Hays", "https://www.kahays.com/bio")
    , ("Pranav Shyam", "https://scholar.google.com/citations?user=TAomEzQAAAAJ")
    , ("Arvind Neelakantan", "https://scholar.google.com/citations?user=ygTCc6cAAAAJ")
    , ("Ariel Herbert-Voss", "https://adversariel.ai/about/")
    , ("Nick Ryder", "https://scholar.google.com/citations?user=rLp0oucAAAAJ")
    , ("Claire N. Spottiswoode", "https://en.wikipedia.org/wiki/Claire_Spottiswoode")
    , ("Zhu Min", "https://en.wikipedia.org/wiki/Min_Zhu_(paleontologist)")
    , ("Michael Newman", "https://www.uu.se/en/department/organismal-biology/research/devonian-world/the-team/michael-newman-bsc")
    , ("ChatGPT-3.5", "https://openai.com/blog/chatgpt/")
    , ("GPT-3.5", "https://platform.openai.com/docs/models/gpt-3")
    , ("ChatGPT Images-2.0", "https://openai.com/index/introducing-chatgpt-images-2-0/")
    , ("ChatGPT Images-2.5", "https://openai.com/index/introducing-chatgpt-images-2-5/")
    , ("Clemens L. Winter", "https://clemenswinter.com/")
    , ("Christopher Berner", "https://www.cberner.com/about/")
    , ("Mateusz Litwin", "https://scholar.google.com/citations?user=YTPyXHAAAAAJ")
    , ("Ben Chess", "https://www.linkedin.com/in/ben-chess-69bba21")
    , ("Jane Phillips", "https://scholar.google.com/citations?user=ogPewOkAAAAJ")
    , ("Ben Mann", "https://scholar.google.com/citations?user=McBoXK0AAAAJ")
    , ("Melanie Subbiah", "https://melaniesubbiah.github.io/")
    , ("Eric Sigler", "https://bigdatatechwarsaw.eu/prelegenci/eric-sigler/")
    , ("Miriam A. Mosing", "https://ki.se/en/people/miriam-mosing")
    , ("Song Han", "https://hanlab.mit.edu/songhan")
    , ("Fabian Streit", "https://scholar.google.com/citations?user=UsYAHmYAAAAJ")
    , ("Murray B. Stein", "https://profiles.ucsd.edu/murray.stein")
    , ("James Campbell", "https://jamescampbell.me/")
    , ("lsusr", "https://www.lesswrong.com/users/lsusr")
    , ("Kuang Lin", "https://scholar.google.com/citations?user=2JLxvMoAAAAJ")
    , ("Katherine Gordon-Smith", "https://www.worcester.ac.uk/about/profiles/dr-katherine-gordon-smith")
    , ("Karl Cobbe" ,"https://scholar.google.com/citations?user=stCljMYAAAAJ")
    , ("Jürgen Wellmann", "https://orcid.org/0000-0003-3635-8584")
    , ("Todd Rogers", "https://en.wikipedia.org/wiki/Todd_Rogers_(behavioral_scientist)")
    , ("Alexander Thompson", "https://alec.freumh.org/Homepage.html")
    , ("Benjamin Grayzel", "https://benjamingrayzel.substack.com/")
    , ("Artem Lytkin", "https://github.com/4RH1T3CT0R7")
    , ("Jon Barron", "https://jonbarron.info/")
    , ("Jorma Viikari", "https://www.utu.fi/en/people/jorma-viikari")
    , ("Joseph Redmon", "https://pjreddie.com/")
    , ("Jouko Saramies", "https://scholar.google.com/scholar?q=Jouko%20Saramies")
    , ("AISI", "https://www.aisi.gov.uk/")
    , ("Piet Hein", "https://en.wikipedia.org/wiki/Piet_Hein_(scientist)")
    , ("Nabeel S. Qureshi", "https://nabeelqu.co/")
    , ("Robert E. Forsythe", "https://en.wikipedia.org/wiki/Robert_E._Forsythe")
    , ("Derek Sivers", "https://sive.rs/")
    , ("Julia Evans", "https://jvns.ca/")
    , ("Zeeshan Patel", "https://www.zeeshanp.me/")
    , ("Alexander Strudwick Young", "https://alextisyoung.github.io/")
    , ("Jonathan Flint", "https://en.wikipedia.org/wiki/Jonathan_Flint_(scientist)")
    , ("Jasmine Sun", "https://jasmi.news/about")
    , ("Lukas Petersson", "https://lukaspetersson.com/")
    , ("Willis Barnstone", "https://en.wikipedia.org/wiki/Willis_Barnstone#With_Borges")
    , ("Daniel Abraham", "https://en.wikipedia.org/wiki/Daniel_Abraham_(author)")
    , ("Linch", "https://linch.substack.com/")
    , ("Jacob Drori", "https://www.lesswrong.com/users/jacob_drori")
    , ("Neoma", "https://substack.com/@phenoatypical")
    , ("Ed Zitron", "https://www.wired.com/story/ai-pr-ed-zitron-profile/")
    , ("Jack Galler", "https://jackgaller.com/")
    , ("Andy Tockman", "https://tck.mn/about/")
    , ("Arun Venkatesan", "https://arun.is/")
    , ("In The Weights", "https://www.intheweights.com/about")
    , ("Forest Gregg", "https://bunkum.us/2026/06/18/cocktail-ingredients-milp")
    , ("Boris Cherny", "https://borischerny.com/about/")
    , ("Casey Baseel", "https://soranews24.com/author/casey-baseel/")
    , ("Derek Willis", "https://thescoop.org/about/")
    , ("Theia", "https://vgel.me/")
    , ("Paul Elliott", "https://en.wikipedia.org/wiki/Paul_Elliott_(epidemiologist)")
    , ("Stuart Armstrong", "https://scholar.google.com/citations?user=bSJaYzgAAAAJ")
    , ("Surya Narreddi", "https://surya.website/")
    , ("David Duvenaud", "https://www.cs.toronto.edu/~duvenaud/")
    , ("Eric Mitchell", "https://ericmitchell.ai/")
    , ("Sharan Narang", "https://scholar.google.com/citations?user=CWOixywAAAAJ")
    , ("Dan Garrette", "https://www.dhgarrette.com/")
    , ("theahura", "https://substack.com/@theahura")
    , ("Tim Kostolansky", "https://kostolans.ky/")
    , ("Mohit Iyyer", "https://www.cs.umd.edu/~miyyer/")
    , ("Teemu Palviainen", "https://scholar.google.com/citations?user=8VCrflkAAAAJ")
    , ("Alex Ray", "https://scholar.google.com/scholar?as_sdt=0%2C5&q=author%3A%22A+Ray%22")
    , ("Jonas Geiping", "https://jonasgeiping.github.io/")
    , ("William Samuelson", "https://scholar.google.com/citations?user=KHB44KEAAAAJ")
    , ("William Tobin", "https://en.wikipedia.org/wiki/William_Tobin_(astronomer)")
    , ("Dan Roberts", "https://danintheory.com/")
    , ("Andreas Krause", "https://en.wikipedia.org/wiki/Andreas_Krause_(computer_scientist)")
    , ("Eneasz Brodski", "https://lifeboat.com/ex/bios.eneasz.brodski")
    , ("Noah Smith#economics", "https://www.noahpinion.blog/")
    , ("Michael Inzlicht", "https://web.archive.org/web/20260324115914/https://en.wikipedia.org/wiki/Michael_Inzlicht")
    , ("Morteza Dehghani", "https://web.archive.org/web/20251011232135/https://en.wikipedia.org/wiki/Morteza_Dehghani")
    , ("Gjergji Kasneci", "https://web.archive.org/web/20251219140731/https://en.wikipedia.org/wiki/Gjergji_Kasneci")
    , ("Gerald Friedland", "https://web.archive.org/web/20250219212344/https://en.wikipedia.org/wiki/Gerald_Friedland")
    , ("C. Wyatt Shields IV", "https://web.archive.org/web/20261102231545/https://en.wikipedia.org/wiki/C._Wyatt_Shields_IV")
    , ("Basem Al-Shayeb", "https://web.archive.org/web/20240924033207/https://en.wikipedia.org/wiki/Basem_Al-Shayeb")
    , ("Athula Sumathipala", "https://web.archive.org/web/20251103074346/https://en.wikipedia.org/wiki/Athula_Sumathipala")
    , ("Luke Hunter", "https://web.archive.org/web/20240611063708/https://en.wikipedia.org/wiki/Luke_Hunter")
    , ("Thomas A. Wadden", "https://en.wikipedia.org/wiki/Thomas_Wadden")
    , ("Angela L. Duckworth", "https://en.wikipedia.org/wiki/Angela_Duckworth")
    , ("Robert J. Cava", "https://en.wikipedia.org/wiki/Robert_Cava")
    , ("Hugo Larochelle", "https://scholar.google.com/citations?user=U89FHq4AAAAJ")
    , ("Nathan R. Kuncel", "https://cla.umn.edu/about/directory/profile/kunce001")
    , ("Hervé Jégou", "https://scholar.google.com/citations?user=1lcY2z4AAAAJ")
    , ("Sven Bergmann", "https://wp.unil.ch/cbg/")
    , ("Mario Lučić", "https://scholar.google.com/citations?user=SzZRlcMAAAAJ")
    , ("Alexey Dosovitskiy", "https://scholar.google.com/citations?user=FXNJRDoAAAAJ")
    , ("Heather J. Cordell", "https://www.ncl.ac.uk/medical-sciences/people/profile/heathercordell.html")
    , ("Ahmad R. Hariri", "https://scholars.duke.edu/person/ahmad.hariri")
    , ("Ji-Rong Wen", "https://scholar.google.com/citations?user=tbxCHJgAAAAJ")
    , ("Benjamin Recht", "https://people.eecs.berkeley.edu/~brecht/")
    , ("Eli J. Finkel", "https://www.kellogg.northwestern.edu/faculty/directory/finkel_eli/")
    , ("Mitinori Saitou", "https://ashbi.kyoto-u.ac.jp/groups/saitou/")
    , ("Ping Luo", "http://luoping.me/")
    , ("Jason D. Lee", "https://jasondlee88.github.io/")
    , ("Jasper Snoek", "https://research.google/people/105484/")
    , ("Brenden M. Lake", "https://lake-lab.github.io/")
    , ("Carlos Pato", "https://scholar.google.com/citations?user=0V06sCIAAAAJ")
    , ("Russell T. Warne", "https://scholar.google.com/citations?user=FcLTdd8AAAAJ")
    , ("Siegfried Kasper", "https://scholar.google.com/citations?user=SxTYK4UAAAAJ")
    , ("Mathilde Caron", "https://scholar.google.com/citations?user=eiB0s-kAAAAJ")
    , ("Esin Durmus", "https://scholar.google.com/citations?user=cq2R_uoAAAAJ")
    , ("Alexander Gusev", "https://en.wikipedia.org/wiki/Alexander_Gusev_(professor)")
    , ("Benjamin F. Voight", "https://scholar.google.com/citations?user=FexB61cAAAAJ")
    , ("Jaehoon Lee", "https://scholar.google.com/citations?user=d3YhiooAAAAJ")
    , ("Jost Tobias Springenberg", "https://scholar.google.com/citations?user=MGXJkIAAAAAJ")
    , ("Heidi L. Rehm", "https://scholar.google.com/citations?user=8OLcoRMAAAAJ")
    , ("David Luan", "https://scholar.google.com/citations?user=cItVg2MAAAAJ")
    , ("Thomas Scialom", "https://scholar.google.com/citations?user=qou4P-kAAAAJ")
    , ("Anna Dreber", "https://scholar.google.com/citations?user=uvZohTMAAAAJ")
    , ("Nick Haslam", "https://scholar.google.com/citations?user=GvmIg10AAAAJ")
    , ("François Fleuret", "https://scholar.google.com/citations?user=Bj1tRlsAAAAJ")
    , ("Minh-Thang Luong", "https://scholar.google.com/citations?user=Bmbkv6sAAAAJ")
    , ("Lisa Anne Hendricks", "https://scholar.google.com/citations?user=pvyI8GkAAAAJ")
    , ("Ming-Yu Liu", "https://scholar.google.com/citations?user=y-f-MZgAAAAJ")
    , ("Iain Murray", "https://scholar.google.com/citations?user=4BEvaw8AAAAJ")
    , ("Suchin Gururangan", "https://scholar.google.com/citations?user=CJIKhNIAAAAJ")
    , ("Alaaeldin El-Nouby", "https://scholar.google.com/citations?user=jxpBMwwAAAAJ")
    , ("David Reiss", "https://en.wikipedia.org/wiki/David_Reiss_(psychiatrist)")
    , ("Scott E. Carrell", "https://scholar.google.com/citations?user=2b-rlBcAAAAJ")
    , ("Franzis Preckel", "https://scholar.google.com/citations?user=ymCbZV4AAAAJ")
    , ("Nicolas Usunier", "https://scholar.google.com/citations?user=tYro5N8AAAAJ")
    , ("Holger Schwenk", "https://scholar.google.com/citations?user=Ysjk8kkAAAAJ")
    , ("Alexandros G. Dimakis", "https://scholar.google.com/citations?user=JSFmVQEAAAAJ")
    , ("Kate Saenko", "https://scholar.google.com/citations?user=9xDADY4AAAAJ")
    , ("Alex Beutel", "https://scholar.google.com/citations?user=zEYMVR0AAAAJ")
    , ("Matthieu Cord", "https://scholar.google.com/citations?user=SpAotDcAAAAJ")
    , ("Omar Khattab", "https://scholar.google.com/citations?user=Lwr5ozgAAAAJ")
    , ("David A. Mackey", "https://scholar.google.com/citations?user=MYhewaoAAAAJ")
    , ("Tim Green", "https://scholar.google.com/citations?user=deRDLTMAAAAJ")
    , ("Robert A. Stern", "https://en.wikipedia.org/wiki/Robert_A._Stern_(neuropsychologist)")
    , ("Thomas R. Coyle", "https://scholar.google.com/citations?user=wygIKfQAAAAJ")
    , ("Jessica B. Hamrick", "https://scholar.google.com/citations?user=2ylcZSsAAAAJ")
    , ("Aldo Pacchiano", "https://scholar.google.com/citations?user=no_BfYgAAAAJ")
    , ("Mikael Henaff", "https://scholar.google.com/citations?user=bX__wkYAAAAJ")
    , ("Ksenia Konyushkova", "https://scholar.google.com/citations?user=gTACuSgAAAAJ")
    , ("Mandar Joshi", "https://scholar.google.com/citations?user=uCJk8mIAAAAJ")
    , ("Jacob Eisenstein", "https://scholar.google.com/citations?user=Wb_lnjAAAAAJ")
    , ("Jan Betley", "https://scholar.google.com/citations?user=TT2YCN0AAAAJ")
    , ("David McKenzie", "https://en.wikipedia.org/wiki/David_McKenzie_(economist)")
    , ("Kevin Thom", "https://scholar.google.com/citations?user=o1KtQwwAAAAJ")
    , ("Dan Siskind", "https://scholar.google.com/citations?user=LoOKgDcAAAAJ")
    , ("Danilo Jimenez Rezende", "https://scholar.google.com/citations?user=UGlyhFMAAAAJ")
    , ("Anna Rumshisky", "https://scholar.google.com/citations?user=_Q1uzVYAAAAJ")
    , ("John D. E. Gabrieli", "https://en.wikipedia.org/wiki/John_Gabrieli")
    , ("David C. Whiteman", "https://scholar.google.com/citations?user=bCMOXT4AAAAJ")
    , ("Carole Ober", "https://scholar.google.com/citations?user=1vaQXRwAAAAJ")
    , ("Daniel E. Adkins", "https://scholar.google.com/citations?user=txEgjecAAAAJ")
    , ("Louis J. Aronne", "https://en.wikipedia.org/wiki/Louis_Aronne")
    , ("Ian Gemp", "https://scholar.google.com/citations?user=5vo3MeEAAAAJ")
    , ("Pietro Biroli", "https://scholar.google.com/citations?user=F12KWc8AAAAJ")
    , ("Pavel Izmailov", "https://scholar.google.com/citations?user=AXxTpGUAAAAJ")
    , ("Ellie Pavlick", "https://scholar.google.com/citations?user=sFyrSa8AAAAJ")
    , ("Jamie Callan", "https://scholar.google.com/citations?user=Un5KXJ4AAAAJ")
    , ("Jeffrey C. Murray", "https://scholar.google.com/citations?user=sRUB5b8AAAAJ")
    , ("Jimmy Lin", "https://scholar.google.com/citations?user=0EWw1z8AAAAJ")
    , ("Ludovic Denoyer", "https://scholar.google.com/citations?user=9PLqulwAAAAJ")
    , ("Yulia Tsvetkov", "https://scholar.google.com/citations?user=SEDPkrsAAAAJ")
    , ("Daniel J. Simons", "https://en.wikipedia.org/wiki/Daniel_Simons")
    , ("Paul B. Fitzgerald", "https://scholar.google.com/citations?user=ATqITHQAAAAJ")
    , ("Dongyoon Han", "https://scholar.google.com/citations?user=jcP7m1QAAAAJ")
    , ("Jason W. Chin", "https://scholar.google.com/citations?user=lcNi1RUAAAAJ")
    , ("Bo Winegard", "https://scholar.google.com/citations?user=Kr0O2nwAAAAJ")
    , ("C. Mary Schooling", "https://scholar.google.com/citations?user=kbMRKxwAAAAJ")
    , ("David C. Van Essen", "https://en.wikipedia.org/wiki/David_Van_Essen")
    , ("Neil Cummins", "https://scholar.google.com/citations?user=XoI1ynkAAAAJ")
    , ("Love Dalén", "https://scholar.google.com/citations?user=MrkagkoAAAAJ")
    , ("Steven A. Goldman", "https://en.wikipedia.org/wiki/Steven_Goldman_(scientist)")
    , ("Joseph P. Simmons", "https://scholar.google.com/citations?user=o6Du3KEAAAAJ")
    , ("Saran Tunyasuvunakool", "https://scholar.google.com/citations?user=9dAjSlYAAAAJ")
    , ("Stephen M. Smith", "https://scholar.google.com/citations?user=gRptb5UAAAAJ")
    , ("David B. Goldstein", "https://en.wikipedia.org/wiki/David_B._Goldstein_(geneticist)")
    , ("Elizabeth J. Marsh", "https://scholar.google.com/citations?user=6Lpzzh4AAAAJ")
    , ("Geoff Keeling", "https://scholar.google.com/citations?user=_k8b6mYAAAAJ")
    , ("Shinichi Nakagawa", "https://scholar.google.com/citations?user=9-pCZzcAAAAJ")
    , ("Kelly L. Klump", "https://en.wikipedia.org/wiki/Kelly_Klump")
    , ("Jaana Suvisaari", "https://scholar.google.com/citations?user=i1rj0fwAAAAJ")
    , ("Alexander Coppock", "https://scholar.google.com/citations?user=4LJmDWkAAAAJ")
    , ("Richard Mayeux", "https://scholar.google.com/citations?user=85TPZtwAAAAJ")
    , ("Michael Grätz", "https://scholar.google.com/citations?user=mHQvWYgAAAAJ")
    , ("Vivian Liu", "https://scholar.google.com/citations?user=Luod1JsAAAAJ")
    , ("Daniel A. Roberts", "https://scholar.google.com/citations?user=f6584f8AAAAJ")
    , ("John Langford", "https://en.wikipedia.org/wiki/John_Langford_(computer_scientist)")
    , ("Ryota Tomioka", "https://scholar.google.com/citations?user=TxdeO-UAAAAJ")
    , ("Ferenc Huszár", "https://scholar.google.com/citations?user=koQCVT4AAAAJ")
    , ("Martin Schmid", "https://scholar.google.com/citations?user=Hz93oQcAAAAJ")
    , ("Cinjon Resnick", "https://scholar.google.com/citations?user=TkTkctcAAAAJ")
    , ("David Lopez-Paz", "https://scholar.google.com/citations?user=SiCHxTkAAAAJ")
    , ("Tamar Rott Shaham", "https://scholar.google.com/citations?user=YRJ-ePMAAAAJ")
    , ("Alexia Jolicoeur-Martineau", "https://scholar.google.com/citations?user=0qytQ1oAAAAJ")
    , ("Aditya Rawal", "https://scholar.google.com/citations?user=yDNOmsMAAAAJ")
    , ("Rianne van den Berg", "https://scholar.google.com/citations?user=KARgiboAAAAJ")
    , ("Alistair Letcher", "https://scholar.google.com/citations?user=o28w0mwAAAAJ")
    , ("Neil D. Lawrence", "https://en.wikipedia.org/wiki/Neil_Lawrence")
    , ("Salman Khan", "https://scholar.google.com/citations?user=0kXugtIAAAAJ")
    , ("Lucas Dixon", "https://scholar.google.com/citations?user=nDs3-TMAAAAJ")
    , ("Namrata Gupta", "https://scholar.google.com/citations?user=9cUjIXsAAAAJ")
    , ("Ashwin Paranjape", "https://scholar.google.com/citations?user=-ru71hwAAAAJ")
    , ("Edward J. Hu", "https://scholar.google.com/citations?user=2eADy_8AAAAJ")
    , ("Vinodkumar Prabhakaran", "https://scholar.google.com/citations?user=HwryFLcAAAAJ")
    , ("Ben Lehner", "https://scholar.google.com/citations?user=xg8xgV4AAAAJ")
    , ("Sten Linnarsson", "https://scholar.google.com/citations?user=Bk1l6V0AAAAJ")
    , ("Richard Day", "https://scholar.google.com/citations?user=bSIzrRMAAAAJ")
    , ("Tali Dekel", "https://scholar.google.com/citations?user=T0-Wo0EAAAAJ")
    , ("Willie Neiswanger", "https://scholar.google.com/citations?user=QwKHApEAAAAJ")
    , ("Yannis Assael", "https://scholar.google.com/citations?user=DwHtHE8AAAAJ")
    , ("Minjoon Seo", "https://scholar.google.com/citations?user=zYze5fIAAAAJ")
    , ("Vincent Sitzmann", "https://scholar.google.com/citations?user=X44QVV4AAAAJ")
    , ("Yair Carmon", "https://scholar.google.com/citations?user=kTKmpT0AAAAJ")
    , ("Abhishek Gupta", "https://scholar.google.com/citations?user=1wLVDP4AAAAJ")
    , ("Hady Elsahar", "https://scholar.google.com/citations?user=SbcM6bsAAAAJ")
    , ("Mahdi Soltanolkotabi", "https://scholar.google.com/citations?user=narJyMAAAAAJ")
    , ("Emma Strubell", "https://scholar.google.com/citations?user=UCDMtM0AAAAJ")
    , ("Sangdoo Yun", "https://scholar.google.com/citations?user=o0qtjzYAAAAJ")
    , ("Peter Sanders", "https://en.wikipedia.org/wiki/Peter_Sanders_(computer_scientist)")
    , ("Masashi Sugiyama", "https://scholar.google.com/citations?user=GkYIrlIAAAAJ")
    , ("David Karasik", "https://scholar.google.com/citations?user=8R8UB8sAAAAJ")
    , ("Ameet Talwalkar", "https://scholar.google.com/citations?user=TW7U1W0AAAAJ")
    , ("Noah Snavely", "https://scholar.google.com/citations?user=Db4BCX8AAAAJ")
    , ("Leon Derczynski", "https://scholar.google.com/citations?user=d8iwqa8AAAAJ")
    , ("Emanuele Rodolà", "https://scholar.google.com/citations?user=-EH4wBYAAAAJ")
    , ("Marc-Alexandre Côté", "https://scholar.google.com/citations?user=L83CE5gAAAAJ")
    , ("David Chiang", "https://scholar.google.com/citations?user=dok0514AAAAJ")
    , ("Kihyuk Sohn", "https://scholar.google.com/citations?user=VxpypngAAAAJ")
    , ("Assaf Shocher", "https://scholar.google.com/citations?user=ndRmNK8AAAAJ")
    , ("Gregory P. Copenhaver", "https://scholar.google.com/citations?user=0tJWcp4AAAAJ")
    , ("Megan A. K. Peters", "https://scholar.google.com/citations?user=ErvkcKcAAAAJ")
    , ("Pasquale Minervini", "https://scholar.google.com/citations?user=9sk6CSgAAAAJ")
    , ("Elias Frantar", "https://scholar.google.com/citations?user=hjdlwz8AAAAJ")
    , ("Naoto Usuyama", "https://scholar.google.com/citations?user=uWV0zuYAAAAJ")
    , ("Alekh Agarwal", "https://scholar.google.com/citations?user=9nnDvooAAAAJ")
    , ("Jeffrey L. Cummings", "https://scholar.google.com/citations?user=FxCTO5wAAAAJ")
    , ("Francis Bach", "https://scholar.google.com/citations?user=6PJWcFEAAAAJ")
    , ("Ryan Murdock", "https://x.com/advadnoun")
    , ("David Fedman", "https://x.com/dfedman")
    , ("Deyan Ginev", "https://x.com/dginev")
    , ("Veera M. Rajagopal", "https://x.com/doctorveera")
    , ("Eyal Gruss", "https://x.com/eyaler")
    , ("Jill Atkey", "https://x.com/jfatkey")
    , ("Scott Leibrand", "https://x.com/scottleibrand")
    , ("Chigozie Nri", "https://x.com/chigozienri")
    , ("Andrew Badr", "https://x.com/andrewbadr")
    , ("Matt Groh", "https://x.com/mattgroh")
    , ("David Wrenn", "https://x.com/thisiswrenn")
    , ("Matt Krisiloff", "https://x.com/mattkrisiloff")
    , ("Nicholas Bardy", "https://x.com/NicholasBardy")
    , ("Benjamin Hilton", "https://x.com/benjamin_hilton")
    , ("Roman Jerala", "https://x.com/rjerala")
    , ("Andrew M. Webb", "https://x.com/AndrewM_Webb")
    , ("Guy Parsons", "https://x.com/GuyP")
    , ("Daniel Feldman", "https://x.com/d_feldman")
    , ("Rem Koning", "https://x.com/orgRem")
    , ("Gabriella Gonzalez", "https://x.com/GabriellaG439")
    , ("Alex MacCaw", "https://x.com/maccaw")
    , ("Albert Vilella", "https://x.com/AlbertVilella")
    , ("Glenn Gabe", "https://x.com/glenngabe")
    , ("Nataniel Ruiz", "https://x.com/natanielruizg")
    , ("Brian Muhia", "https://x.com/negamuhia")
    , ("Jordan Schneider", "https://x.com/jordanschnyc")
    , ("Charlie Blake", "https://x.com/thecharlieblake")
    , ("Eugene Dyabin", "https://x.com/EugeneDyabin")
    , ("Stephen Zerfas", "https://x.com/zerfas33")
    , ("Shubhro Saha", "https://x.com/shubroski")
    , ("Ben Holmes", "https://x.com/BHolmesDev")
    , ("Yennie Jun", "https://x.com/YennieJun")
    , ("David Hershey", "https://x.com/DavidSHershey")
    , ("Peter O’Malley", "https://x.com/peteromallet")
    , ("Alejandro Ribó", "https://x.com/aribo")
    , ("Cynthia Savard Saucier", "https://x.com/CynthiaSavard")
    , ("Ben Tossell", "https://x.com/bentossell")
    , ("Mikhail Kats", "https://x.com/mickeykats")
    , ("Justin Torre", "https://x.com/justinstorre")
    , ("Kris Gulati", "https://x.com/krisgulati")
    , ("Joshua Saxe", "https://x.com/joshua_saxe")
    , ("Rex Salisbury", "https://x.com/rexsalisbury")
    , ("Aaron Kemmer", "https://x.com/aaronkemmer")
    , ("Vikram Paralkar", "https://x.com/VikramParalkar")
    , ("Joe Heitzeberg", "https://x.com/jheitzeb")
    , ("Vatsal Aggarwal", "https://x.com/vatsal_aggarwal")
    , ("Dave Monlander", "https://x.com/DaveMonlander")
    , ("Marco Mascorro", "https://x.com/Mascobot")
    , ("Ludwig Stumpp", "https://x.com/ludwig_stumpp")
    , ("Charis Zhang", "https://x.com/gmchariszhang")
    , ("Malte Elson", "https://x.com/maltoesermalte")
    , ("Stable Diffusion", "https://x.com/StableDiffusion")
    , ("Adi Wyner", "https://x.com/adiwyner")
    , ("Vik Verma", "https://x.com/iamtrickyvik")
    , ("Christian Wolf", "https://x.com/chriswolfvision")
    , ("Matthew Barnett", "https://x.com/matthewjbar")
    , ("Nomic AI", "https://x.com/nomic_ai")
    , ("Nick Dobos", "https://x.com/NickADobos")
    , ("Andre Infante", "https://x.com/AndreTI")
    , ("Adolfo Arranz", "https://x.com/adolfux")
    , ("Harry Askham", "https://x.com/harryaskham")
    , ("Axel Puig", "https://x.com/axpuig")
    , ("Naman Bhalla", "https://x.com/Naman_Bhalla")
    , ("Joey Liaw", "https://x.com/joeyliaw")
    , ("Clark Benham", "https://x.com/ClarkBenham2")
    , ("Daman Arora", "https://x.com/amuseddaman")
    , ("James Vincent", "https://x.com/jjvincent")
    , ("Chris Frantz", "https://x.com/frantzfries")
    , ("Max Rumpf", "https://x.com/md_rumpf")
    , ("Aaron Charlton", "https://x.com/AaronCharlton")
    , ("Darren Mckee", "https://x.com/dbcmckee")
    , ("Max Krieger", "https://x.com/maxkriegers")
    , ("Bjørn Karmann", "https://x.com/BjoernKarmann")
    , ("Kekecs Zoltán", "https://x.com/kekecs_zoltan")
    , ("Peter Schmidt-Nielsen", "https://x.com/ptrschmdtnlsn")
    , ("Jacob Kohlhepp", "https://x.com/jakekohlhepp")
    , ("Steve Mills", "https://x.com/SteveMills")
    , ("Andrew Higgins", "https://x.com/A_J_Higgins")
    , ("Tobias Schneider", "https://x.com/tobiaschneider")
    , ("The Cultural Tutor", "https://x.com/culturaltutor")
    , ("David Almog", "https://x.com/davidalmog25")
    , ("Hubert Thieblot", "https://x.com/hthieblot")
    , ("Enias Cailliau", "https://x.com/enias")
    , ("Joel Kronander", "https://x.com/jkronand")
    , ("Dan Dangond", "https://x.com/dandangond")
    , ("Richard Geldreich", "https://x.com/richgel999")
    , ("Anar Kafkas", "https://x.com/anarkafkas")
    , ("Swapan Rajdev", "https://x.com/SRajdev")
    , ("Lennart Heim", "https://x.com/ohlennart")
    , ("Zamaan Qureshi", "https://x.com/zamaan_qureshi")
    , ("Kirk Ouimet", "https://x.com/kirkouimet")
    , ("Clare Pollard", "https://x.com/poetclare")
    , ("Daniel Von Fange", "https://x.com/danielvf")
    , ("Damien Morris", "https://x.com/DamienMorris")
    , ("Derrit DeRouen", "https://x.com/DerritDeRouen")
    , ("Dingchang Lin", "https://x.com/DingchangLin")
    , ("Eva Monkey", "https://x.com/EvaMonkey")
    , ("Hunter Felt", "https://x.com/HunterFelt")
    , ("Jason Hazeley", "https://x.com/JasonHazeley")
    , ("Leonardo Ljubičić", "https://x.com/LeoLjubicic66")
    , ("Magic Realism Bot", "https://x.com/MagicRealismBot")
    , ("Malena Ohl", "https://x.com/MalenaOhl")
    , ("Steve Moraco", "https://x.com/SteveMoraco")
    , ("Yahoo Finance", "https://x.com/YahooFinance")
    , ("Amila Welihinda", "https://x.com/amilajack")
    , ("Davide Balzarotti", "https://x.com/balzarot")
    , ("David Stap", "https://x.com/davidstap")
    , ("Erik Swahn", "https://x.com/erikswahn")
    , ("Frank Lantz", "https://x.com/flantz")
    , ("Grigorii Sotnikov", "https://x.com/gdsotnikov")
    , ("Jeffrey Jose", "https://x.com/jeffjose")
    , ("Jeremy Gibbs", "https://x.com/jeremy_gibbs")
    , ("Julian Harris", "https://x.com/julianharris")
    , ("Peter Baylies", "https://x.com/pbaylies")
    , ("Richard Haier", "https://x.com/rjhaier")
    , ("Will Ratcliff", "https://x.com/wc_ratcliff")
    , ("Mrinal Mohit", "https://x.com/wowitsmrinal")
    , ("Ankur Bapna", "https://web.archive.org/web/20240805032932/https://research.google/people/ankur-bapna/")
    , ("Douglas Eck", "https://web.archive.org/web/20240718173359/https://research.google/people/douglas-eck/")
    , ("Alan R. Sanders", "https://web.archive.org/web/20241219171117/https://www.northshore.org/research-institute/investigators/alan-r-sanders-md/")
    , ("James B. Meigs", "https://researchers.mgh.harvard.edu/profile/1279996/James-Meigs")
    , ("Aakanksha Chowdhery", "https://www.achowdhery.com/")
    , ("Aaron van den Oord", "https://scholar.google.com/citations?user=TqUN-LwAAAAJ")
    , ("Abbas Abdolmaleki", "https://dblp.org/pid/31/10265.html")
    , ("Abdelrahman Mohamed", "https://www.cs.toronto.edu/~asamir/")
    , ("Abraham Reichenberg", "https://profiles.mountsinai.org/avraham-reichenberg")
    , ("Adam Auton", "https://scholar.google.com/citations?user=lXnG_MwAAAAJ")
    , ("Adam Gleave", "https://x.com/ARGleave")
    , ("Adam S. Butterworth", "https://www.phpc.cam.ac.uk/staff/professor-adam-butterworth")
    , ("Adi Singh", "https://x.com/adonis_singh")
    , ("Adrian Weller", "https://mlg.eng.cam.ac.uk/adrian/")
    , ("AI Safety Memes", "https://x.com/AISafetyMemes")
    , ("aiamblichus", "https://x.com/aiamblichus")
    , ("AI Breakfast", "https://x.com/aibreakfast")
    , ("Aiden Bai", "https://x.com/aidenybai")
    , ("AITechnoPagan", "https://x.com/AITechnoPagan")
    , ("A.J. Smith#dev", "https://x.com/aj_dev_smith")
    , ("AK", "https://x.com/ak92501")
    , ("Alan S. Gerber", "https://en.wikipedia.org/wiki/Alan_Gerber_(political_scientist)")
    , ("Alessandro Sordoni", "https://www.microsoft.com/en-us/research/people/alsordon/")
    , ("Alex Albert", "https://x.com/alexalbert__")
    , ("Alex Irpan", "https://www.alexirpan.com/")
    , ("Alex Nichol", "https://aqnichol.com/")
    , ("Alex Ross", "https://en.wikipedia.org/wiki/Alex_Ross_(music_critic)")
    , ("Alex Tamkin", "https://x.com/AlexTamkin")
    , ("Alexander Doria", "https://x.com/Dorialexander")
    , ("Alexander Kolesnikov", "https://scholar.google.com/citations?user=H9I0CVwAAAAJ")
    , ("Alexander S. Hatoum", "https://scholar.google.com/citations?user=VkJlMN0AAAAJ")
    , ("Alexandra Sasha Luccioni", "https://en.wikipedia.org/wiki/Sasha_Luccioni")
    , ("Alexei Baevski", "https://scholar.google.com/citations?user=i7sxIX8AAAAJ")
    , ("Alexis Conneau", "https://scholar.google.com/citations?user=45KfCpgAAAAJ")
    , ("Andrés Gómez Emilsson", "https://x.com/algekalipso")
    , ("Alicia R. Martin", "https://armartinlab.com/")
    , ("allgebrah", "https://x.com/allgebrah")
    , ("Alyssa M. Vance", "https://x.com/alyssamvance")
    , ("Amelia Wattenberger", "https://x.com/Wattenberger")
    , ("Amir Globerson", "https://cs3801.wixsite.com/amirgloberson")
    , ("Ammaar Reshi", "https://x.com/ammaar")
    , ("Amy Zhang", "https://amyzhang.github.io/")
    , ("Anca Dragan", "https://people.eecs.berkeley.edu/~anca/")
    , ("Andon Labs", "https://andonlabs.com/")
    , ("Andreas Heinz", "https://en.wikipedia.org/wiki/Andreas_Heinz_(psychotherapist)")
    , ("Andreas Kirsch", "https://x.com/BlackHC")
    , ("Andreas Stuhlmüller", "https://x.com/stuhlmueller")
    , ("Andrew Curran", "https://x.com/AndrewCurran_")
    , ("Andrew K. Lampinen", "https://lampinen.github.io/")
    , ("Andrew Lampinen", "https://x.com/AndrewLampinen")
    , ("Andrew McQuillin", "https://www.ucl.ac.uk/brain-sciences/psychiatry/research/mental-health-neuroscience-department/molecular-psychiatry-laboratory")
    , ("Andy Ayrey", "https://x.com/AndyAyrey")
    , ("Andy Matuschak", "https://andymatuschak.org/")
    , ("Angela Fan", "https://scholar.google.com/citations?user=TLZR9zgAAAAJ")
    , ("Angeliki Lazaridou", "https://angelikilazaridou.github.io/")
    , ("Anh Nguyen", "https://anhnguyen.me/")
    , ("Ania M. Jastreboff", "https://medicine.yale.edu/profile/ania-jastreboff/")
    , ("Aniruddh P. Patel", "https://www.massgeneralbrigham.org/en/doctors/p/aniruddh-patel-3007373")
    , ("Aniruddha Kembhavi", "https://scholar.google.com/citations?user=JnUevM0AAAAJ")
    , ("Ankesh Anand", "https://x.com/ankesh_anand")
    , ("Anna Goldie", "https://scholar.google.com/citations?user=WB0S5BAAAAAJ")
    , ("anthrupad", "https://x.com/anthrupad")
    , ("Anton Bacaj", "https://x.com/abacaj")
    , ("Antonietta Robino", "https://www.burlo.trieste.it/personale/dottssa-antonietta-robino")
    , ("apeoffire", "https://x.com/apeoffire")
    , ("Ken Acquah", "https://x.com/aquariusacquah")
    , ("ARC Prize", "https://x.com/arcprize")
    , ("Ari S. Morcos", "https://www.arimorcos.com/")
    , ("Ariel Goldstein", "https://scholar.google.com/citations?user=p8hQgVuVOTgC")
    , ("Arjun Raj", "https://x.com/arjunrajlab")
    , ("Arman Cohan", "https://armancohan.com/")
    , ("Armen Aghajanyan", "https://scholar.google.com/citations?user=KxQfzRcAAAAJ")
    , ("ArtIsLight", "https://x.com/ArtIsLight_")
    , ("AstraliteHeart", "https://x.com/AstraliteHeart")
    , ("Avi Singh", "https://www.avisingh.org/")
    , ("Axel Sauer", "https://x.com/AxSauer")
    , ("Aydao", "https://x.com/AydaoGMan")
    , ("Azalia Mirhoseini", "https://www.azaliamirhoseini.com/")
    , ("John Backus#Cognito", "https://x.com/backus")
    , ("Been Kim", "https://scholar.google.com/citations?user=aGXkhcwAAAAJ")
    , ("Ben Golub", "https://en.wikipedia.org/wiki/Benjamin_Golub")
    , ("Benedict Evans", "https://x.com/benedictevans")
    , ("Benjamin Eysenbach", "https://ben-eysenbach.github.io/")
    , ("big_dream_io", "https://x.com/big_dream_io")
    , ("Bilal Piot", "https://dblp.org/pid/126/1718")
    , ("Bo Peng", "https://x.com/BlinkDL_AI")
    , ("Bogdan Pasaniuc", "https://scholar.google.com/citations?user=hNTsruIAAAAJ")
    , ("Bojan Tunguz", "https://x.com/tunguz")
    , ("Boris Dayma", "https://x.com/borisdayma")
    , ("Bowen Baker", "https://bowenbaker.github.io/")
    , ("Brad Lightcap", "https://x.com/bradlightcap")
    , ("Bradley E. Bernstein", "https://en.wikipedia.org/wiki/Bradley_Bernstein")
    , ("Brendan Dolan-Gavitt", "https://x.com/moyix")
    , ("Brian B. Boutwell", "https://en.wikipedia.org/wiki/Brian_Boutwell")
    , ("Brian P. Hanley", "https://en.wikipedia.org/wiki/Brian_Hanley_(microbiologist)")
    , ("Brian Potter", "https://www.construction-physics.com/about")
    , ("Brien P. Riley", "https://vipbg.vcu.edu/people/brien-riley/")
    , ("Brittany L. Mitchell", "https://scholar.google.com/citations?user=nv5-L2oAAAAJ")
    , ("browserdotsys", "https://x.com/browserdotsys")
    , ("Bryan Cheong", "https://x.com/bryancsk")
    , ("bucketofkets", "https://x.com/bucketofkets")
    , ("C. Daniel Freeman", "https://scholar.google.com/citations?user=t5Xsx0IAAAAJ")
    , ("C. Lawrence Zitnick", "https://scholar.google.com/citations?user=ZeJjFQMAAAAJ")
    , ("Caleb Watney", "https://x.com/calebwatney")
    , ("Carlos E. Perez", "https://x.com/IntuitMachine")
    , ("Carsten Bøcker Pedersen", "https://pure.au.dk/portal/en/persons/cbp%40econ.au.dk")
    , ("Ce Liu", "https://people.csail.mit.edu/celiu/")
    , ("Cem Anil", "https://www.cs.toronto.edu/~anilcem/")
    , ("Chandra A. Reynolds", "https://www.colorado.edu/ibg/chandra-reynolds")
    , ("Chandra Bhagavatula", "https://scholar.google.com/citations?user=AsgHp14AAAAJ")
    , ("Changhan Wang", "https://www.changhan.me/")
    , ("Chaowei Xiao", "https://xiaocw11.github.io/")
    , ("Charles Frye", "https://x.com/charles_irl")
    , ("Charles Sutton", "https://charlessutton.org/")
    , ("Charlotte Caucheteux", "https://charlottecaucheteux.github.io/")
    , ("Chase Lean", "https://x.com/chaseleantj")
    , ("Chen Liang", "https://crazydonkey200.github.io/")
    , ("Chenguang Zhu", "https://cs.stanford.edu/~cgzhu/")
    , ("Chitwan Saharia", "https://chitwansaharia.github.io/")
    , ("Chiyuan Zhang", "https://pluskid.org/")
    , ("Cho-Jui Hsieh", "https://web.cs.ucla.edu/~chohsieh/")
    , ("Chris Barber", "https://x.com/chrisbarber")
    , ("Chris Dyer", "https://scholar.google.com/citations?user=W2DsnAkAAAAJ")
    , ("Chris Stucchio", "https://x.com/stucchio")
    , ("Christian Szegedy", "https://scholar.google.com/citations?user=bnQMuzgAAAAJ")
    , ("Christoph Feichtenhofer", "https://feichtenhofer.github.io/")
    , ("Christopher Blattman", "https://en.wikipedia.org/wiki/Chris_Blattman")
    , ("Christopher Pal", "https://x.com/chrisjpal")
    , ("Christopher Schmidt", "https://x.com/crschmidt")
    , ("Chuang Gan", "https://people.csail.mit.edu/ganchuang/")
    , ("Chunting Zhou", "https://violet-zct.github.io/")
    , ("Chunyuan Li", "https://chunyuan.li/")
    , ("Cihang Xie", "https://cihangxie.github.io/")
    , ("Clad3815", "https://x.com/Clad3815")
    , ("Claire Silver", "https://x.com/ClaireSilver12")
    , ("Cliff Young", "https://research.google/people/105499/")
    , ("Conor Grogan", "https://x.com/jconorgrogan")
    , ("Conrad Barski", "https://x.com/lisperati")
    , ("Corey Quinn", "https://x.com/QuinnyPig")
    , ("Cristina M. Alberini", "https://en.wikipedia.org/wiki/Cristina_Alberini")
    , ("Cynthia Shannon Weickert", "https://en.wikipedia.org/wiki/Cyndi_Shannon_Weickert")
    , ("D. J. Porteous", "https://en.wikipedia.org/wiki/David_John_Porteous")
    , ("Danny Rodriguez#D_Rod_Tweets", "https://x.com/D_Rod_Tweets")
    , ("Dahua Lin", "https://scholar.google.com/citations?user=GMzzRRUAAAAJ")
    , ("Dale Schuurmans", "https://scholar.google.com/citations?user=xaQuPloAAAAJ")
    , ("Damai Dai", "https://scholar.google.com/citations?user=8b-ysf0NWVoC")
    , ("Dan Elton", "https://x.com/moreisdifferent")
    , ("Dan Grover", "https://x.com/DanGrover")
    , ("Dan Horgan", "https://scholar.google.com/citations?user=5__jLn4AAAAJ")
    , ("Dan O’Dowd", "https://x.com/RealDanODowd")
    , ("Dan Shipper", "https://x.com/danshipper")
    , ("Daniel Bigham", "https://x.com/danielbigham")
    , ("Daniel Cohen-Or", "https://scholar.google.com/citations?user=fAxws1sAAAAJ")
    , ("Daniel E. Gustavson", "https://www.colorado.edu/ibg/daniel-gustavson")
    , ("Daniel F. Levey", "https://scholar.google.com/citations?user=pAD2J4kAAAAJ")
    , ("Daniel Keysers", "https://research.google/people/danielkeysers")
    , ("Daniel M. Ingram", "https://en.wikipedia.org/wiki/Daniel_Ingram_(author)")
    , ("Daniel Paleka", "https://x.com/dpaleka")
    , ("Daniel Russell#artist", "https://x.com/danielrussruss")
    , ("Danijar Hafner", "https://danijar.com/")
    , ("Dara Bahri", "https://dara.run/")
    , ("Dare Obasanjo", "https://x.com/Carnage4Life")
    , ("David Balduzzi", "https://sites.google.com/site/dbalduzzi/")
    , ("David Bau", "https://baulab.info/")
    , ("David Budden", "https://davidbudden.com/")
    , ("David Curtis", "https://scholar.google.com/citations?user=Vrr4Ig0AAAAJ")
    , ("David E. Weekly", "https://x.com/dweekly")
    , ("David J. Hargreaves", "https://pure.roehampton.ac.uk/portal/en/persons/1a4b9a53-e4a5-4ed7-9935-62c6b43b8f49")
    , ("David J. Wu", "https://github.com/lightvector")
    , ("David Lindner", "https://www.davidlindner.me/")
    , ("David Manheim", "https://x.com/davidmanheim")
    , ("David Meger", "https://www.cim.mcgill.ca/~dmeger/")
    , ("David R. MacIver", "https://x.com/DRMacIver")
    , ("David Reich", "https://en.wikipedia.org/wiki/David_Reich_(geneticist)")
    , ("David S. Holz", "https://x.com/DavidSHolz")
    , ("David St Clair", "https://www.abdn.ac.uk/people/d.stclair")
    , ("David Z. Hambrick", "https://en.wikipedia.org/wiki/David_Hambrick")
    , ("davidad", "https://x.com/davidad")
    , ("Dawn Drain", "https://scholar.google.com/citations?user=NIrBaDIAAAAJ")
    , ("Daya Guo", "https://scholar.google.com/citations?user=gCG4cPYAAAAJ")
    , ("Douglas Bonneville", "https://x.com/dbonneville")
    , ("Deanna M. Barch", "https://en.wikipedia.org/wiki/Deanna_Barch")
    , ("Deedy Das", "https://x.com/deedydas")
    , ("Deepak Pathak", "https://deepakpathak.com/")
    , ("deepfates", "https://x.com/deepfates")
    , ("deKxi", "https://x.com/deKxi")
    , ("Deli Chen", "https://scholar.google.com/citations?user=8YpGRDcAAAAJ")
    , ("Deniz S. Ones", "https://cla.umn.edu/about/directory/profile/onesx001")
    , ("prinz", "https://x.com/deredleritt3r")
    , ("Derek W. Morris", "https://research.universityofgalway.ie/en/persons/derek-morris/")
    , ("Deva Ramanan", "https://www.cs.cmu.edu/~deva/")
    , ("Devon Zuegel", "https://devonzuegel.com/")
    , ("Dimitri van der Linden", "https://pure.eur.nl/en/persons/25a43467-68c4-4481-99bb-f53fb1a60b2e")
    , ("Dimitris Papailiopoulos", "https://x.com/DimitrisPapail")
    , ("Dimitris Tsipras", "https://dtsipras.com/")
    , ("distributionat", "https://x.com/distributionat")
    , ("Dmitry Lepikhin", "https://x.com/lepikhin")
    , ("Dmitry Vetrov", "https://www.hse.ru/en/staff/dvetrov/")
    , ("David Valdman", "https://x.com/dmvaldman")
    , ("Doron Adler", "https://x.com/Norod78")
    , ("Dorothy Bishop", "https://x.com/deevybee")
    , ("Douglas A. Irwin", "https://en.wikipedia.org/wiki/Douglas_Irwin")
    , ("Douglas J. Durian", "https://en.wikipedia.org/wiki/Douglas_Durian")
    , ("Douglas M. Ruderfer", "https://medicine.vumc.org/department-directory/Douglas-Ruderfer")
    , ("Tom White#artist", "https://x.com/dribnet")
    , ("Dustin Tran", "https://scholar.google.com/citations?user=wVazIm8AAAAJ")
    , ("Dylan Hadfield-Menell", "https://people.csail.mit.edu/dhm/")
    , ("E. Glen Weyl", "https://en.wikipedia.org/wiki/Glen_Weyl")
    , ("Edgar Dobriban", "https://x.com/EdgarDobriban")
    , ("Edouard Grave", "https://scholar.google.com/citations?user=7UV4ET4AAAAJ")
    , ("Edward Grefenstette", "https://scholar.google.com/citations?user=ezllEwMAAAAJ")
    , ("Edward Hughes", "https://edwardhughes.io/")
    , ("Edward Raff", "https://www.edwardraff.com/")
    , ("Edward Zitron", "https://en.wikipedia.org/wiki/Ed_Zitron")
    , ("Eero Vuoksimaa", "https://researchportal.helsinki.fi/en/persons/eero-vuoksimaa/")
    , ("Encyclopedia Erratica", "https://x.com/EErratica")
    , ("Eileen Ormsby", "https://x.com/EileenOrmsby")
    , ("Elad Richardson", "https://x.com/EladRichardson")
    , ("Elaine A. Ostrander", "https://en.wikipedia.org/wiki/Elaine_Ostrander")
    , ("eleventhsavi0r", "https://x.com/eleventhsavi0r")
    , ("Eli Shechtman", "https://scholar.google.com/citations?user=B_FTboQAAAAJ")
    , ("Elina Hyppönen", "https://scholar.google.com/citations?user=IL0UqIYAAAAJ")
    , ("Elise B. Robinson", "https://www.broadinstitute.org/bios/elise-robinson")
    , ("Eli Parra", "https://x.com/elzr")
    , ("Emanuele Di Angelantonio", "https://scholar.google.com/citations?user=zeK3OSYAAAAJ")
    , ("Emil Wallner", "https://x.com/EmilWallner")
    , ("Emily Dinan", "https://scholar.google.com/citations?user=pfqzHqUAAAAJ")
    , ("Engilbert Sigurdsson", "https://english.hi.is/staff/es")
    , ("Epoch AI", "https://x.com/EpochAIResearch")
    , ("Eric Neyman", "https://x.com/ericneyman")
    , ("Erich Elsen", "https://scholar.google.com/citations?user=5d2Ss9EAAAAJ")
    , ("Erik G. Jönsson", "https://ki.se/en/people/erik-jonsson")
    , ("Erik Meijer", "https://x.com/headinthebox")
    , ("erinbeess", "https://x.com/erinbeess")
    , ("Esther Crawford", "https://x.com/esthercrawford")
    , ("Eugene P. Wigner", "https://en.wikipedia.org/wiki/Eugene_Wigner")
    , ("Evan Hubinger", "https://www.alignmentforum.org/users/evhub")
    , ("Evan Pu", "https://x.com/evanthebouncy")
    , ("evangelion_co", "https://x.com/evangelion_co")
    , ("Fabian Stelzer", "https://x.com/fabianstelzer")
    , ("Fabien Roger", "https://scholar.google.com/citations?user=La75jqEAAAAJ")
    , ("Felix C. Tropf", "https://scholar.google.com/citations?user=dNMTdw0AAAAJ")
    , ("Fernando Racimo", "https://researchprofiles.ku.dk/en/persons/b37ead34-5c97-4dac-a8c1-2b99a3bda287")
    , ("FlaminArc", "https://x.com/FlaminArc")
    , ("Florian Tramèr", "https://floriantramer.com/")
    , ("fluffykittnmeow", "https://x.com/fluffykittnmeow")
    , ("fofr", "https://x.com/fofrAI")
    , ("Lauri Paronen", "https://x.com/foodofthegods3")
    , ("Frank C. Verhulst", "https://en.wikipedia.org/wiki/Frank_Verhulst")
    , ("Frank Kee", "https://pure.qub.ac.uk/en/persons/034593d6-1cac-4c48-9c71-97eadd3da5de")
    , ("François Charton", "https://f-charton.github.io/")
    , ("Frits R. Rosendaal", "https://scholar.google.com/citations?user=DpeXG4cAAAAJ")
    , ("Gabriel Synnaeve", "https://scholar.google.com/citations?user=wN9rBkcAAAAJ")
    , ("gandamu", "https://x.com/gandamu_ml")
    , ("Gary N. Marks", "https://scholar.google.com/citations?user=Lzncpr4AAAAJ")
    , ("Geoffrey Litt", "https://www.geoffreylitt.com/")
    , ("Gerardo Heiss", "https://scholar.google.com/citations?user=6nQISpIAAAAJ")
    , ("Gisli Masson", "https://scholar.google.com/citations?user=QVeIFngAAAAJ")
    , ("Gita A. Pathak", "https://scholar.google.com/citations?user=0Qw-alYAAAAJ")
    , ("Glenn Marshall", "https://x.com/GlennIsZen")
    , ("Greg Fodor", "https://x.com/gfodor")
    , ("Gregory S. Barsh", "https://scholar.google.com/citations?user=t2UerkcAAAAJ")
    , ("Guillaume Desjardins", "https://scholar.google.com/citations?user=Yxv1EwcAAAAJ")
    , ("Guillaume Lample", "https://scholar.google.com/citations?user=H7sVDmIAAAAJ")
    , ("Gunter Schumann", "https://scholar.google.com/citations?user=e8q7A28AAAAJ")
    , ("Guy", "https://x.com/nosilverv")
    , ("Guy A. Rouleau", "https://www.mcgill.ca/neuro/guy-rouleau-oc-oq-md-phd-frcpc-frsc-faan")
    , ("H. Sebastian Seung", "https://en.wikipedia.org/wiki/Sebastian_Seung")
    , ("Hailey Schoelkopf", "https://haileyschoelkopf.github.io/")
    , ("Hailiang Huang", "https://scholar.google.com/citations?user=lWu2u8kAAAAJ")
    , ("Hanieh Yaghootkar", "https://scholar.google.com/citations?user=FnI3r1IAAAAJ")
    , ("Hao Peng", "https://haopeng-nlp.github.io/")
    , ("Haoqi Fan", "https://haoqifan.github.io/")
    , ("Harriet de Wit", "https://psychiatry.uchicago.edu/faculty/harriet-de-wit-phd")
    , ("Harrison Chase", "https://x.com/hwchase17")
    , ("He He", "https://scholar.google.com/citations?user=K-isjagAAAAJ")
    , ("Helger Lipmaa", "https://x.com/HLipmaa")
    , ("Hengyuan Hu", "https://scholar.google.com/citations?user=oF46lMIAAAAJ")
    , ("Henry", "https://x.com/arithmoquine")
    , ("Henry Brodaty", "https://scholar.google.com/citations?user=ACJfqikAAAAJ")
    , ("Henry Farrell", "https://x.com/henryfarrell")
    , ("Henryk Michalewski", "https://scholar.google.com/citations?user=YdHW1ycAAAAJ")
    , ("Hieu Pham", "https://hyhieu.github.io/")
    , ("Hilary C. Martin", "https://www.sanger.ac.uk/person/martin-hilary/")
    , ("Hillel Wayne", "https://www.hillelwayne.com/")
    , ("Honglak Lee", "https://web.eecs.umich.edu/~honglak/hl_bio.html")
    , ("Hongxia Yang", "https://www4.comp.polyu.edu.hk/~hongxyang/")
    , ("Hongyu Zhao", "https://ysph.yale.edu/profile/hongyu-zhao/")
    , ("Horace He", "https://x.com/cHHillee")
    , ("Hu Xu", "https://howardhsu.github.io/")
    , ("Humphrey Shi", "https://www.humphreyshi.com/")
    , ("HeavensLastAngel", "https://x.com/HvnsLstAngel")
    , ("Hyung Won Chung", "https://scholar.google.com/citations?user=1CAlXvYAAAAJ")
    , ("Iain Dunning", "https://iaindunning.com/")
    , ("Iain Mathieson", "https://scholar.google.com/citations?user=uiLwrZ4AAAAJ")
    , ("Ian B. Hickie", "https://profiles.sydney.edu.au/ian.hickie")
    , ("Ian Jones", "https://scholar.google.com/citations?user=OF9hMv0AAAAJ")
    , ("Ian Osband", "https://ianosband.com/")
    , ("Ilaria Gandin", "https://scholar.google.com/citations?user=x-tj670AAAAJ")
    , ("images_ai", "https://x.com/images_ai")
    , ("Inbar Mosseri", "https://research.google/people/inbarmosseri/")
    , ("Irina Rish", "https://www.irina-rish.com/")
    , ("Irwan Bello", "https://x.com/IrwanBello")
    , ("itschloebubble", "https://x.com/itschloebubble")
    , ("Ivan Vendrov", "https://x.com/IvanVendrov")
    , ("Ivo Danihelka", "https://dblp.uni-trier.de/pers/hj49/d/Danihelka:Ivo")
    , ("J. F. C. Kingman", "https://en.wikipedia.org/wiki/John_Kingman")
    , ("Jaakko Lehtinen", "https://users.aalto.fi/~lehtinj7/")
    , ("Jack D. Barchas", "https://en.wikipedia.org/wiki/Jack_Barchas")
    , ("Jack Parker-Holder", "https://jparkerholder.github.io/")
    , ("Jacob Menick", "https://scholar.google.com/citations?user=te_gpaEAAAAJ")
    , ("Jacqueline M. Vink", "https://www.ru.nl/en/people/vink-j")
    , ("Jaegul Choo", "https://sites.google.com/site/jaegulchoo/")
    , ("小猫遊りょう", "https://x.com/jaguring1")
    , ("Jaime Sevilla", "https://x.com/Jsevillamol")
    , ("James A. Serpell", "https://en.wikipedia.org/wiki/James_Serpell")
    , ("James J. DiCarlo", "https://en.wikipedia.org/wiki/James_DiCarlo")
    , ("Jan Kautz", "https://jankautz.com/")
    , ("Jan Sundquist", "https://portal.research.lu.se/en/persons/jan-sundquist/")
    , ("Jane X. Wang", "https://scholar.google.com/citations?user=YizAq4gAAAAJ")
    , ("Janice M. Fullerton", "https://scholar.google.com/citations?user=uMQZm2QAAAAJ")
    , ("Janie Corley", "https://www.research.ed.ac.uk/en/persons/janie-corley")
    , ("Jasmin Wertz", "https://scholar.google.com/citations?user=t6CcRvYAAAAJ")
    , ("Jason Baldridge", "https://scholar.google.com/citations?user=TP_JZm8AAAAJ")
    , ("Jason Crawford", "https://jasoncrawford.org/")
    , ("Javi Lopez", "https://x.com/javilopen")
    , ("Jay Hack", "https://x.com/mathemagic1an")
    , ("Jean-Baptiste Alayrac", "https://scholar.google.com/citations?user=_VmflIEAAAAJ")
    , ("Jeffrey S. Mogil", "https://en.wikipedia.org/wiki/Jeffrey_Mogil")
    , ("Jeremy P. Howard", "https://x.com/jeremyphoward")
    , ("Jesse Engel", "https://jesseengel.github.io/")
    , ("Jesse Mu", "https://x.com/jayelmnop")
    , ("Ji Lin", "https://www.linji.me/")
    , ("Jiahui Yu", "https://jiahuiyu.com/")
    , ("Jie Tan", "https://www.jie-tan.net/")
    , ("Jim Fan", "https://x.com/DrJimFan")
    , ("Jimmy Apples", "https://x.com/apples_jimmy")
    , ("Jimmy Ba", "https://jimmylba.github.io/")
    , ("Jingren Zhou", "https://scholar.google.com/citations?user=64zxhRUAAAAJ")
    , ("Jake Eaton", "https://x.com/jkeatn")
    , ("Jonathan Miller#jmilldotdev", "https://x.com/jmilldotdev")
    , ("Joan Puigcerver", "https://www.jpuigcerver.net/")
    , ("Joanna M. Biernacka", "https://www.mayo.edu/research/faculty/biernacka-joanna-m/bio-00095918")
    , ("Joanna Martin", "https://scholar.google.com/citations?user=_PmIo3EAAAAJ")
    , ("Joe Davison", "https://x.com/joeddav")
    , ("John B. Vincent", "https://www.camh.ca/en/science-and-research/science-and-research-staff-directory/johnvincent")
    , ("John David Pressman", "https://x.com/jd_pressman")
    , ("John H. Reif", "https://en.wikipedia.org/wiki/John_Reif")
    , ("John L. Hopper", "https://en.wikipedia.org/wiki/John_Hopper_(epidemiologist)")
    , ("John Protzko", "https://scholar.google.com/citations?user=Z6gtCbkAAAAJ")
    , ("John Wiseman", "https://x.com/lemonodor")
    , ("John X. Morris", "https://jxmo.io/")
    , ("John-Olov Jansson", "https://www.gu.se/en/about/find-staff/john-olovjansson")
    , ("Jon Baron", "https://x.com/JonBaronforMD")
    , ("Jonathan S. Weissman", "https://en.wikipedia.org/wiki/Jonathan_Weissman")
    , ("Jonathan Uesato", "https://scholar.google.com/citations?user=MfAOIhYAAAAJ")
    , ("Jonathon Shlens", "https://shlens.github.io/")
    , ("Jose C. Florez", "https://www.broadinstitute.org/bios/jose-florez")
    , ("Josep Antoni Ramos-Quiroga", "https://scholar.google.com/citations?user=nX6dko4AAAAJ")
    , ("Joseph D. Buxbaum", "https://en.wikipedia.org/wiki/Joseph_Buxbaum")
    , ("Joseph E. Gonzalez", "https://people.eecs.berkeley.edu/~jegonzal/")
    , ("Joseph Suarez", "https://x.com/jsuarez5341")
    , ("Joshua Browder", "https://x.com/jbrowder1")
    , ("Joshua W. Shaevitz", "https://en.wikipedia.org/wiki/Joshua_Shaevitz")
    , ("José Luis Ricón", "https://nintil.com/")
    , ("Juan Cambeiro", "https://x.com/juan_cambeiro")
    , ("Judd Rosenblatt", "https://x.com/juddrosenblatt")
    , ("Jukan", "https://x.com/jukan05")
    , ("Jun Zhu", "https://ml.cs.tsinghua.edu.cn/~jun/index.shtml")
    , ("Junhyuk Oh", "https://junhyuk.com/")
    , ("Junjie Yan", "https://en.wikipedia.org/wiki/Yan_Junjie")
    , ("Justin Pinkney", "https://www.justinpinkney.com/")
    , ("Jörn-Henrik Jacobsen", "https://x.com/jh_jacobsen")
    , ("KaliYuga", "https://x.com/KaliYuga_ai")
    , ("kalomaze", "https://x.com/kalomaze")
    , ("Kamal Ndousse", "https://kandouss.github.io/about/")
    , ("Karl Tuyls", "https://scholar.google.com/citations?user=cxRqeVwAAAAJ")
    , ("Karri Silventoinen", "https://researchportal.helsinki.fi/en/persons/karri-silventoinen/")
    , ("Karsten Kreis", "https://karstenkreis.github.io/")
    , ("KaryoKleptid", "https://x.com/kleptid")
    , ("Katherine Lee", "https://katelee168.github.io/")
    , ("Kathryn L. Lunetta", "https://www.bu.edu/sph/profile/kathryn-lunetta/")
    , ("Katrina L. Grasby", "https://www.qimrb.edu.au/about/our-people/dr-katrina-grasby")
    , ("Kelvin Guu", "https://kelvinguu.com/")
    , ("Kendric Tonn", "https://x.com/kendrictonn")
    , ("Kenton Lee", "https://kentonl.com/")
    , ("Kevin A. Bryan", "https://x.com/Afinetheorem")
    , ("Kevin Fischer", "https://x.com/KevinAFischer")
    , ("Kevin Lacker", "https://x.com/lacker")
    , ("Kevin Murphy", "https://murphyk.github.io/")
    , ("Kevin Swersky", "https://scholar.google.com/citations?user=IrixA8MAAAAJ")
    , ("Klaus Greff", "https://scholar.google.com/citations?user=OcownLgAAAAJ")
    , ("Kristina Sundquist", "https://portal.research.lu.se/en/persons/kristina-sundquist/")
    , ("Kyle Lo", "https://kyleclo.github.io/")
    , ("Stephen Young#KyrickYoung", "https://x.com/KyrickYoung")
    , ("l4rz", "https://x.com/l4rz")
    , ("Lars Buesing", "https://scholar.google.com/citations?user=1h_mxPMAAAAJ")
    , ("Laura J. Niedernhofer", "https://en.wikipedia.org/wiki/Laura_Niedernhofer")
    , ("Laura W. Wesseldijk", "https://ki.se/en/people/laura-wesseldijk")
    , ("Lea K. Davis", "https://scholar.google.com/citations?user=LuYsoZwAAAAJ")
    , ("Leanne M. Redman", "https://en.wikipedia.org/wiki/Leanne_Redman")
    , ("Lech Mazur", "https://x.com/LechMazur")
    , ("Wyatt Walls", "https://x.com/lefthanddraft")
    , ("Lei Yu", "https://www.rushu.rush.edu/faculty/lei-yu-phd")
    , ("leric", "https://x.com/LericDax")
    , ("Lerrel Pinto", "https://www.lerrelpinto.com/")
    , ("Lijuan Wang", "https://scholar.google.com/citations?user=cDcWXuIAAAAJ")
    , ("Liminal Bardo", "https://x.com/liminal_bardo")
    , ("Lingpeng Kong", "https://scholar.google.com/citations?user=f1hBi5wAAAAJ")
    , ("Linus Lee", "https://thesephist.com/")
    , ("lion_tender", "https://x.com/lion_tender")
    , ("Lionel Levine", "https://x.com/lionellevine")
    , ("Lisa A. Jones", "https://scholar.google.com/citations?user=jX6zLpEAAAAJ")
    , ("LMArena", "https://x.com/lmarena_ai")
    , ("Loeske E. B. Kruuk", "https://en.wikipedia.org/wiki/Loeske_Kruuk")
    , ("Logan Engstrom", "https://loganengstrom.com/")
    , ("Lucía Colodro-Conde", "https://scholar.google.com/citations?user=K2WAp7MAAAAJ")
    , ("Luke Stein", "https://x.com/lukestein")
    , ("lumpenspace", "https://x.com/lumpenspace")
    , ("Luowei Zhou", "https://luoweizhou.github.io/")
    , ("M74108556", "https://x.com/M74108556")
    , ("Maksym Andriushchenko", "https://x.com/maksym_andr")
    , ("Malcolm Ocean", "https://x.com/Malcolm_Ocean")
    , ("Marc G. Bellemare", "https://marcgbellemare.info/en/")
    , ("Marc’Aurelio Ranzato", "https://ranzato.github.io/")
    , ("Margherita Malanchini", "https://scholar.google.com/citations?user=tmR-Qr8AAAAJ")
    , ("Marius Hobbhahn", "https://www.mariushobbhahn.com/")
    , ("Markus Jokela", "https://scholar.google.com/citations?user=7lmbRqAAAAAJ")
    , ("Martin Alda", "https://medicine.dal.ca/departments/department-sites/psychiatry/our-people/faculty/martin-alda.html")
    , ("Martin Riedmiller", "https://scholar.google.com/citations?user=1gVfqpcAAAAJ")
    , ("Marvin von Hagen", "https://x.com/marvinvonhagen")
    , ("Masahiro Kanai", "https://mkanai.github.io/")
    , ("Masato Akiyama", "https://scholar.google.com/citations?user=vMKoIN0AAAAJ")
    , ("Mat Kelcey", "https://x.com/mat_kelcey")
    , ("Matt Bateman", "https://x.com/mbateman")
    , ("Matt Clancy", "https://www.newthingsunderthesun.com/")
    , ("Matt Henderson", "https://x.com/matthen2")
    , ("Matt Mazur", "https://x.com/mhmazur")
    , ("Matteo Hessel", "https://scholar.google.com/citations?user=odVYodIAAAAJ")
    , ("Matthew D. Sacchet", "https://en.wikipedia.org/wiki/Matthew_Sacchet")
    , ("Matthew Jagielski", "https://jagielski.github.io/")
    , ("Matthew Rahtz", "http://amid.fish/")
    , ("Matthias Plappert", "https://x.com/mplappert")
    , ("Max Jaderberg", "https://scholar.google.com/citations?user=JeZoMicAAAAJ")
    , ("Max Winga", "https://x.com/maxwinga")
    , ("Max Woolf", "https://minimaxir.com/")
    , ("Maxime Labonne", "https://x.com/maximelabonne")
    , ("Mckay Wrigley", "https://x.com/mckaywrigley")
    , ("metachirality", "https://x.com/metachirality")
    , ("Travis Hoppe", "https://x.com/metasemantic")
    , ("Micah Goldblum", "https://scholar.google.com/citations?user=pGDKzuUAAAAJ")
    , ("Michael Auli", "https://michaelauli.github.io/")
    , ("Michael Bauer", "https://tu-dresden.de/bereichsuebergreifendes/mentalhealth/vision-and-people/People/prof-dr-med-dr-rer-nat-michael-bauer")
    , ("Michael C. Schatz", "https://scholar.google.com/citations?user=rcs6IKwAAAAJ")
    , ("Michael C. Stallings", "https://www.colorado.edu/ibg/michael-c-stallings")
    , ("Michael E. Talkowski", "https://talkowski.mgh.harvard.edu/")
    , ("Michael Friesen", "https://x.com/MichaelFriese10")
    , ("Michael Inouye", "https://www.inouyelab.org/")
    , ("Michael P. Frank", "https://x.com/MikePFrank")
    , ("Michael Rabbat", "https://scholar.google.com/citations?user=cMPKe9UAAAAJ")
    , ("Michael S. Ryoo", "http://michaelryoo.com/")
    , ("Michaël Trazzi", "https://x.com/MichaelTrazzi")
    , ("Michele T. Pato", "https://scholar.google.com/citations?user=WXbNiiwAAAAJ")
    , ("Mikhail Samin", "https://x.com/Mihonarium")
    , ("Mikita Balesni", "https://www.mikitabalesni.com/")
    , ("Min Lin", "https://linmin.me/")
    , ("Ming-Wei Chang", "http://mingweichang.org/")
    , ("Mingxing Tan", "https://research.google/people/105445/")
    , ("Minlie Huang", "https://coai.cs.tsinghua.edu.cn/hml")
    , ("Minqi Jiang", "https://minch.co/")
    , ("Misha Denil", "https://mdenil.com/")
    , ("Mitchell Hashimoto", "https://x.com/mitchellh")
    , ("Mohammad Rastegari", "https://mrastegari.github.io/")
    , ("Monica J. Barratt", "https://scholar.google.com/citations?user=YJ90UqsAAAAJ")
    , ("Morris A. Swertz", "https://www.rug.nl/staff/m.a.swertz/")
    , ("Murat Ayfer", "https://x.com/mayfer")
    , ("Myle Ott", "https://scholar.google.com/citations?user=5LtyqOQAAAAJ")
    , ("Nakao Iwata", "https://www.fujita-hu.ac.jp/en/research/story/neuro.html")
    , ("Nal Kalchbrenner", "https://scholar.google.com/citations?user=LFyg0tAAAAAJ")
    , ("Nan Duan", "https://scholar.google.com/citations?user=Qaa6OxIAAAAJ")
    , ("Naomi P. Friedman", "https://www.colorado.edu/ibg/naomi-friedman")
    , ("Natasha Jaques", "https://natashajaques.ai/")
    , ("Nathan Culley", "https://x.com/nathan_culley")
    , ("Nathan Labenz", "https://x.com/labenz")
    , ("Nelson B. Freimer", "https://scholar.google.com/citations?user=pLS6FzQAAAAJ")
    , ("Nerdy Rodent", "https://x.com/NerdyRodent")
    , ("Helena Sarin", "https://x.com/NeuralBricolage")
    , ("Niamh Mullins", "https://profiles.mountsinai.org/niamh-mullins")
    , ("Nic Carter", "https://x.com/nic__carter")
    , ("Nicholas Schiefer", "https://scholar.google.com/citations?user=xerhYrsAAAAJ")
    , ("Nick Brown", "https://x.com/sTeamTraen")
    , ("Nick Huntington-Klein", "https://x.com/nickchk")
    , ("Nick St. Pierre", "https://x.com/nickfloats")
    , ("Nicola Pirastu", "https://humantechnopole.it/en/people/nicola-pirastu/")
    , ("Niels Grarup", "https://scholar.google.com/citations?user=UgtijvgAAAAJ")
    , ("Niklas Långström", "https://ki.se/en/people/niklas-langstrom")
    , ("nin_artificial", "https://x.com/nin_artificial")
    , ("Niru Maheswaranathan", "https://niru.dev/")
    , ("Noah Fiedel", "https://research.google/people/noahfiedel/")
    , ("Noah Haber", "https://x.com/NoahHaber")
    , ("Noah Zaitlen", "https://scholar.google.com/citations?user=SPXgieEAAAAJ")
    , ("Noam Sobel", "https://www.weizmann.ac.il/brain-sciences/worg/")
    , ("noampomsky", "https://x.com/noampomsky")
    , ("Nora Franceschini", "https://www.med.unc.edu/genetics/directory/nora-franceschini-md-mph-faha/")
    , ("Nova DasSarma", "https://novalinium.com/")
    , ("nshepperd", "https://x.com/nshepperd1")
    , ("nutanc", "https://x.com/nutanc")
    , ("Nuño Sempere", "https://nunosempere.com/")
    , ("Claire Xenia Wolf", "https://x.com/oe1cxw")
    , ("Oege de Moor", "https://x.com/oegerikus")
    , ("Ofir Nachum", "https://scholar.google.com/citations?user=C-ZlBWMAAAAJ")
    , ("Ofir Press", "https://ofir.io/")
    , ("Oliver Cameron", "https://x.com/olivercameron")
    , ("Olivier Pietquin", "https://scholar.google.com/citations?user=8K8-LdwAAAAJ")
    , ("Oluf Pedersen", "https://en.wikipedia.org/wiki/Oluf_Borbye_Pedersen")
    , ("Packy McCormick", "https://x.com/packyM")
    , ("Pang Wei Koh", "https://koh.pw/")
    , ("papayathreesome", "https://x.com/papayathreesome")
    , ("Paras Chopra", "https://x.com/paraschopra")
    , ("Pascal Blanché", "https://x.com/pascalblanche")
    , ("Patrick Mineault", "https://x.com/patrickmineault")
    , ("Paul Kedrosky", "https://x.com/pkedrosky")
    , ("Paul Novosad", "https://x.com/paulnovosad")
    , ("Paul R. Sackett", "https://cla.umn.edu/about/directory/profile/psackett")
    , ("Paul Trillo", "https://x.com/paultrillo")
    , ("Pedro A. Ortega", "http://www.adaptiveagents.org/")
    , ("Pekka Jousilahti", "https://blogi.thl.fi/people/pekka-jousilahti/")
    , ("Peli Grietzer", "https://x.com/peligrietzer")
    , ("Pengchuan Zhang", "https://scholar.google.com/citations?user=3VZ_E64AAAAJ")
    , ("Perry Metzger", "https://x.com/perrymetzger")
    , ("Peter Battaglia", "https://dblp.org/pid/41/3400")
    , ("Peter Clark", "https://pclark425.github.io/")
    , ("Peter G. Yang", "https://x.com/petergyang")
    , ("Peter Henderson", "https://www.peterhenderson.co/")
    , ("Peter J. Klenow", "https://en.wikipedia.org/wiki/Pete_Klenow")
    , ("Peter J. van der Most", "https://scholar.google.com/citations?user=Vxu_APUAAAAJ")
    , ("Peter K. Sorger", "https://en.wikipedia.org/wiki/Peter_Karl_Sorger")
    , ("Peter Stone", "https://en.wikipedia.org/wiki/Peter_Stone_(professor)")
    , ("Peter Wildeford", "https://x.com/peterwildeford")
    , ("Phil Blunsom", "https://scholar.google.com/citations?user=eJwbbXEAAAAJ")
    , ("Pietro Schirano", "https://x.com/skirano")
    , ("Piotr Dollár", "https://pdollar.github.io/")
    , ("prerationalist", "https://x.com/prerationalist")
    , ("Psychonaut Wiki", "https://en.wikipedia.org/wiki/PsychonautWiki")
    , ("Pulkit Agrawal", "https://people.csail.mit.edu/pulkitag/")
    , ("Qihao Zhu", "https://pkuzqh.github.io/")
    , ("Qiongshi Lu", "https://qlu-lab.org/")
    , ("snav", "https://x.com/qorprate")
    , ("Qun Liu", "https://liuquncn.github.io/")
    , ("Radhika Kandaswamy", "https://www.kcl.ac.uk/people/radhika-kandaswamy")
    , ("Radu Soricut", "https://scholar.google.com/citations?user=NAzD9mgAAAAJ")
    , ("Rafael Rafailov", "https://rmrafailov.github.io/")
    , ("Raia Hadsell", "https://raiahadsell.com/")
    , ("Randall Balestriero", "https://randallbalestriero.github.io/")
    , ("Raphaël Millière", "https://x.com/raphaelmilliere")
    , ("Rasmus Nielsen", "https://en.wikipedia.org/wiki/Rasmus_Nielsen_(biologist)")
    , ("ratlimit", "https://x.com/ratlimit")
    , ("realmeatyhuman", "https://x.com/realmeatyhuman")
    , ("Remi Durant", "https://x.com/remi_durant")
    , ("revrart", "https://x.com/revrart")
    , ("Richard Border", "https://www.richardborder.com/")
    , ("Richard J. McNally", "https://en.wikipedia.org/wiki/Richard_McNally")
    , ("Rishabh Agarwal", "https://agarwl.github.io/")
    , ("roadrunning01", "https://x.com/roadrunning01")
    , ("Rob Bensinger", "https://x.com/robbensinger")
    , ("Robert Tjarko Lange", "https://roberttlange.com/")
    , ("Robert W. Sussman", "https://en.wikipedia.org/wiki/Robert_Sussman")
    , ("Roberta Raileanu", "https://rraileanu.github.io/")
    , ("Robin G. Walters", "https://www.ndph.ox.ac.uk/team/robin-walters")
    , ("Robin P. Corley", "https://en.wikipedia.org/wiki/Robin_Corley")
    , ("Rohin Shah", "https://rohinshah.com/")
    , ("Rolf Adolfsson", "https://www.umu.se/en/staff/rolf-adolfsson/")
    , ("Ron Mokady", "https://rmokady.github.io/")
    , ("Ronan Le Bras", "https://rlebras.github.io/")
    , ("Roope Rainisto", "https://x.com/rainisto")
    , ("Roozbeh Mottaghi", "https://scholar.google.com/citations?user=CCV58dgAAAAJ")
    , ("Roseann E. Peterson", "https://www.downstate.edu/faculty/research/institute-for-genomics-health/peterson.html")
    , ("Rosie Campbell", "https://www.rosiecampbell.xyz/")
    , ("Rowan Zellers", "https://rowanzellers.com/")
    , ("Roy Schwartz", "https://schwartz-lab-huji.github.io/")
    , ("Ruben Laukkonen", "https://x.com/RubenLaukkonen")
    , ("Ruifang Li-Gao", "https://scholar.google.com/citations?user=Tr3ObK4AAAAJ")
    , ("Runxin Xu", "https://runxinxu.github.io/")
    , ("Ryan C. Briggs", "https://x.com/ryancbriggs")
    , ("Ryan Lowe", "https://x.com/ryan_t_lowe")
    , ("Ryan P. Adams", "https://www.cs.princeton.edu/~rpa/")
    , ("S. M. Ali Eslami", "https://scholar.google.com/citations?user=skyUvycAAAAJ")
    , ("Sainbayar Sukhbaatar", "https://tesatory.github.io/")
    , ("Saining Xie", "https://www.sainingxie.com/")
    , ("Sam Paech", "https://x.com/sam_paech")
    , ("Samuel Albanie", "https://samuelalbanie.com/")
    , ("Sandosh Padmanabhan", "https://www.gla.ac.uk/schools/cardiovascularmetabolic/staff/sandoshpadmanabhan/")
    , ("Sanmi Koyejo", "https://cs.stanford.edu/~sanmi/")
    , ("Lisan al Gaib", "https://x.com/scaling01")
    , ("SCHIZO_FREQ", "https://x.com/SCHIZO_FREQ")
    , ("Scott Emmons", "https://x.com/emmons_scott")
    , ("Scott Reed", "https://scottreed.ai/")
    , ("Scott Vrieze", "https://cla.umn.edu/about/directory/profile/vrieze")
    , ("sdrinf", "https://x.com/sdrinf")
    , ("Sean J. Westwood", "https://x.com/seanjwestwood")
    , ("Sean Welleck", "https://wellecks.github.io/")
    , ("Sebastian Borgeaud", "https://scholar.google.com/citations?user=-KzSL30AAAAJ")
    , ("Sebastian Gehrmann", "https://sebastiangehrmann.github.io/")
    , ("Sebastian Raschka", "https://x.com/rasbt")
    , ("Sebastian Risi", "https://sebastianrisi.com/")
    , ("Sebastian Ruder", "https://ruder.io/")
    , ("Sergey Edunov", "https://scholar.google.com/citations?user=5w7uYrIAAAAJ")
    , ("Sergey Karayev", "https://x.com/sergeykarayev")
    , ("Sewon Min", "https://www.sewonmin.com/")
    , ("Shai Carmi", "https://scarmilab.org/")
    , ("Shakir Mohamed", "https://shakirm.com/")
    , ("Shaohan Huang", "https://www.microsoft.com/en-us/research/people/shaohanh/")
    , ("Shawn Wang", "https://x.com/swyx")
    , ("Shayne Redford", "https://x.com/ShayneRedford")
    , ("Sheena A. Josselyn", "https://en.wikipedia.org/wiki/Sheena_Josselyn")
    , ("Shimon Whiteson", "https://scholar.google.com/citations?user=9zeEI-cAAAAJ")
    , ("Shin Megami Boson", "https://x.com/shinboson")
    , ("Shreya Shankar", "https://x.com/sh_reya")
    , ("Shuicheng Yan", "https://yanshuicheng.info/")
    , ("Shuming Ma", "https://scholar.google.com/citations?user=J44tjDMAAAAJ")
    , ("Shun-ichi Amari", "https://en.wikipedia.org/wiki/Shun%27ichi_Amari")
    , ("Siméon Campos", "https://x.com/Simeon_Cps")
    , ("Sinity", "https://x.com/_sinity")
    , ("Sophie van der Sluis", "https://research.vu.nl/en/persons/c7b79283-2ad8-4e8e-87ba-25adfb3a734b")
    , ("Soumith Chintala", "https://x.com/soumithchintala")
    , ("Sriram Sankararaman", "https://web.cs.ucla.edu/~sriram/")
    , ("Stanley J. Watson", "https://en.wikipedia.org/wiki/Stanley_Watson_(neuroscientist)")
    , ("Stefan Schubert", "https://x.com/StefanFSchubert")
    , ("Steph Maj Swanson", "https://x.com/supercomposite")
    , ("Stephen Roller", "https://scholar.google.com/citations?user=22TE5qkAAAAJ")
    , ("Steven E. Kahn", "https://en.wikipedia.org/wiki/Steven_Kahn_(endocrinologist)")
    , ("Dexter Storey", "https://x.com/StoreyDexter")
    , ("Stuart Russell", "https://en.wikipedia.org/wiki/Stuart_J._Russell")
    , ("Sudha Seshadri", "https://directory.uthscsa.edu/academics/profile/seshadri")
    , ("Suhail Doshi", "https://x.com/Suhail")
    , ("Sully Omarr", "https://x.com/SullyOmarr")
    , ("Sundeep Khosla", "https://scholar.google.com/citations?user=CA1gYO8AAAAJ")
    , ("Susan L. McElroy", "https://en.wikipedia.org/wiki/Susan_McElroy")
    , ("Susan Zhang", "https://x.com/suchenzang")
    , ("Sven Sandin", "https://profiles.mountsinai.org/sven-sandin")
    , ("Séb Krier", "https://x.com/sebkrier")
    , ("Taco Cohen", "https://x.com/TacoCohen")
    , ("Tanishq Mathew Abraham", "https://x.com/iScienceLuvr")
    , ("Tarin Clanuwat", "https://x.com/tkasasagi")
    , ("Teknium", "https://x.com/Teknium1")
    , ("Tenobrus", "https://x.com/tenobrus")
    , ("Teortaxes", "https://x.com/teortaxesTex")
    , ("antra", "https://x.com/tessera_antra")
    , ("River Kenna", "https://x.com/the_wilderless")
    , ("Theo Jaffee", "https://x.com/theojaffee")
    , ("ThePrimeagen", "https://x.com/ThePrimeagen")
    , ("Shivers", "https://x.com/thinkingshivers")
    , ("Thinkwert", "https://x.com/Thinkwert")
    , ("Thomas Miconi", "https://x.com/ThomasMiconi")
    , ("Thomas Ptacek", "https://x.com/tqbf")
    , ("Thomas Woodside", "https://x.com/Thomas_Woodside")
    , ("Théophane Weber", "https://scholar.google.com/citations?user=LZxqcX4AAAAJ")
    , ("Tianhe Yu", "https://cs.stanford.edu/~tianheyu/")
    , ("Tim Dettmers", "https://timdettmers.com/")
    , ("Tim Genewein", "https://tim.inversetemperature.net/")
    , ("Tim Harley", "https://scholar.google.com/citations?user=yxwU5CMAAAAJ")
    , ("Tim Hwang", "https://x.com/timhwang")
    , ("Tom Erez", "https://scholar.google.com/citations?user=gVFnjOcAAAAJ")
    , ("Tom Le Paine", "https://scholar.google.com/citations?user=oFIvUSQAAAAJ")
    , ("Tom Schaul", "https://schaul.site44.com/")
    , ("Tomas Pfister", "https://tomas.pfister.fi/")
    , ("Tomasz Korbak", "https://tomekkorbak.com/")
    , ("Tomer Ullman", "https://x.com/TomerUllman")
    , ("TracingWoodgrains", "https://x.com/tracewoodgrains")
    , ("Trapit Bansal", "https://x.com/TrapitBansal")
    , ("Trey Goff", "https://x.com/thetreygoff")
    , ("Tristan Hume", "https://thume.ca/")
    , ("Tsung-Yi Lin", "https://scholar.google.com/citations?user=_BPdgV0AAAAJ")
    , ("Tyler Alterman", "https://x.com/TylerAlterman")
    , ("Udo Dannlowski", "https://scholar.google.com/citations?user=4ptAjfsAAAAJ")
    , ("Ulman Lindenberger", "https://scholar.google.com/citations?user=0MjiPhAAAAAJ")
    , ("umesh_ai", "https://x.com/umesh_ai")
    , ("Unlimited Dream Co.", "https://x.com/unltd_dream_co")
    , ("Uri Hasson", "https://scholar.google.com/citations?user=VRw8v4kAAAAJ")
    , ("U.S. Graphics Company", "https://x.com/usgraphics")
    , ("Uwe Völker", "https://scholar.google.com/citations?user=cUxC5k8AAAAJ")
    , ("Vaishaal Shankar", "http://vaishaal.com/")
    , ("Varun Warrier", "https://www.psychiatry.cam.ac.uk/staff/dr-varun-warrier")
    , ("Victor Taelin", "https://x.com/VictorTaelin")
    , ("Vie McCoy", "https://x.com/viemccoy")
    , ("Vijay Vasudevan", "https://vijay.vasu.org/")
    , ("Vikhyat Korrapati", "https://x.com/vikhyatk")
    , ("Vincent Vanhoucke", "https://vincent.vanhoucke.com/")
    , ("Vinh Q. Tran", "https://vqtran.github.io/")
    , ("Vishrav Chaudhary", "https://scholar.google.com/citations?user=CXlp-fcAAAAJ")
    , ("Vladimir Haltakov", "https://x.com/haltakov")
    , ("Vladimir Mikulik", "https://scholar.google.com/citations?user=xGF4YZcAAAAJ")
    , ("Volodymyr Kuleshov", "https://www.cs.cornell.edu/~kuleshov/")
    , ("Volodymyr Mnih", "https://scholar.google.com/citations?user=rLdfJ1gAAAAJ")
    , ("Walter S. Hunter", "https://en.wikipedia.org/wiki/Walter_Samuel_Hunter")
    , ("Wangding Zeng", "https://scholar.google.com/citations?user=RXE7hCoAAAAJ")
    , ("Wei Ping", "https://wpingnet.github.io/")
    , ("Weijia Shi", "https://scholar.google.com/citations?user=zt73PHcAAAAJ")
    , ("Weird Al Yankovic", "https://en.wikipedia.org/wiki/%22Weird_Al%22_Yankovic")
    , ("Wen-tau Yih", "https://scottyih.org/")
    , ("Wenhui Wang", "https://scholar.google.com/citations?user=45XvCHUAAAAJ")
    , ("Wesley K. Thompson", "https://scholar.google.com/citations?user=jsBDssUAAAAJ")
    , ("Wiepke Cahn", "https://research.umcutrecht.nl/researchers/cahn/")
    , ("Will Dabney", "https://scholar.google.com/citations?user=dR-7QW8AAAAJ")
    , ("William Byerley", "https://profiles.ucsf.edu/william.byerley")
    , ("William Merrill", "https://lambdaviking.com/")
    , ("William S. Kremen", "https://scholar.google.com/citations?user=cs0Rvm0AAAAJ")
    , ("Wojciech M. Czarnecki", "https://scholar.google.com/citations?user=aOvr9eMAAAAJ")
    , ("Wojciech Marian Czarnecki", "https://lejlot.com/")
    , ("Xander Davies", "https://x.com/alxndrdavies")
    , ("Xander Steenbrugge", "https://x.com/xsteenbrugge")
    , ("Xiang Lisa Li", "https://scholar.google.com/citations?user=nzA4P0oAAAAJ")
    , ("Ximing Lu", "https://gloriaximinglu.github.io/")
    , ("Xingyou Song", "https://xingyousong.github.io/")
    , ("Xinyun Chen", "https://jungyhuk.github.io/")
    , ("xlr8harder", "https://x.com/xlr8harder")
    , ("Xu Tan", "https://tan-xu.github.io/")
    , ("Xuezhi Wang", "https://scholar.google.com/citations?user=ScLUQ-YAAAAJ")
    , ("Yacine Jernite", "https://scholar.google.com/citations?user=AK_7EBgAAAAJ")
    , ("kache", "https://x.com/yacineMTB")
    , ("Yafah Edelman", "https://x.com/YafahEdelman")
    , ("Yanqi Zhou", "https://zhouyanqi.github.io/")
    , ("Yaroslav Bulatov", "https://x.com/yaroslavvb")
    , ("Yilun Du", "https://scholar.google.com/citations?user=GRMMc_MAAAAJ")
    , ("Yinfei Yang", "https://scholar.google.com/citations?user=kvDbu90AAAAJ")
    , ("Yiren Lu", "https://x.com/YirenLu")
    , ("Yohei Nakajima", "https://x.com/yoheinakajima")
    , ("Yossi Gandelsman", "https://yossigandelsman.github.io/")
    , ("Yu Cheng", "https://ych133.github.io/")
    , ("Yujin Tang", "https://lerrytang.github.io/")
    , ("Yuke Zhu", "https://yukezhu.me/")
    , ("Yunpeng Wang", "https://scholar.google.com/citations?user=RZHqNA8AAAAJ")
    , ("Yuri Milaneschi", "https://scholar.google.com/citations?user=vTBgDMsAAAAJ")
    , ("Yuval Tassa", "https://scholar.google.com/citations?user=CjOTm_4AAAAJ")
    , ("Zac Hatfield-Dodds", "https://zhd.dev/")
    , ("Zack Witten", "https://x.com/zswitten")
    , ("Zdenka Pausova", "https://www.sickkids.ca/en/staff/p/zdenka-pausova")
    , ("Zhengming Chen", "https://www.ndph.ox.ac.uk/team/zhengming-chen")
    , ("Zhewei Yao", "https://yaozhewei.github.io/")
    , ("Zhihong Shao", "https://scholar.google.com/citations?user=PZy4HEIAAAAJ")
    , ("Zlatý Retvítr", "https://x.com/retvitr")
    , ("Zooko Wilcox-O’Hearn", "https://x.com/zooko")
    , ("銘宮", "https://x.com/__meimiya__")
    , ("Somnai", "https://x.com/Somnai_dreams")
    , ("Kevin Liu#kliu128", "https://x.com/kliu128")
    , ("Cyril Diagne", "https://x.com/kikko_fr")
    , ("croissanthology", "https://x.com/croissanthology")
    , ("All Technique No Passion", "https://x.com/ATNPassion")
    , ("Alison Van Eenennaam", "https://x.com/BioBeef")
    , ("Mechanical Magnificus", "https://x.com/CALVINGINEERING")
    , ("CRUORMOR", "https://x.com/CRUORMOR")
    , ("Kat Kajderowicz", "https://x.com/KKajderowicz")
    , ("KiaManniquin", "https://x.com/KiaManniquin")
    , ("Steve Silcox", "https://x.com/SteveSilcox")
    , ("reachartwork", "https://x.com/ai_curio")
    , ("Aleksey Tikhonov", "https://x.com/altsoph")
    , ("nagolinc", "https://x.com/nagolinc")
    , ("Raphael Vorias", "https://x.com/rvorias")
    , ("Andrew Cantino", "https://x.com/tectonic")
    , ("Julien Gachadoat", "https://x.com/v3ga")
    , ("mathbbN", "https://x.com/mathbbN")
    , ("Jacob Garbe", "https://x.com/logodaedalus")
    , ("Ryan Mather", "https://x.com/Flomerboy")
    , ("illustrata", "https://x.com/illustrata_ai")
    , ("Manuela Kulpa", "https://x.com/Erblicken")
    , ("snecc_art", "https://x.com/snecc_art")
    , ("huemin", "https://x.com/huemin_art")
    , ("proxima centauri b", "https://x.com/proximasan")
    , ("sureailabs", "https://x.com/sureailabs")
    , ("Emily Witt", "https://x.com/embot")
    , ("Pluto Pete", "https://x.com/plutopete")
    , ("Joseph Manzella", "https://x.com/Joeythemonste")
    , ("Ganbrood", "https://x.com/ganbrood")
    , ("multimodalart", "https://x.com/multimodalart")
    , ("Romain Beaumont", "https://x.com/rom1504")
    , ("xurannotes", "https://x.com/xurannotes")
    , ("altarbeastlab", "https://x.com/altarbeastlab")
    , ("BoyNamedShit", "https://x.com/BoyNamedShit")
    , ("Lawder Paul", "https://x.com/lawderpaul")
    , ("ArtifartX", "https://x.com/ArtifartX")
    , ("James Dalzell Hodge", "https://x.com/Jam2go")
    , ("Bakz T. Future", "https://x.com/bakztfuture")
    , ("Aarya Gadekar", "https://x.com/gd3kr")
    , ("Lawrence Steele", "https://x.com/SatsumaAudio")
    , ("MadaraxUchiha88", "https://x.com/MadaraxUchiha88")
    , ("Diego Porres", "https://x.com/PDillis")
    , ("Orobic Oak", "https://x.com/OakOrobic")
    , ("Alex Spirin", "https://x.com/devdef")
    , ("Nilaier", "https://x.com/NilaierMusic")
    , ("TomLikesRobots", "https://x.com/TomLikesRobots")
    , ("Gajus Kuizinas", "https://x.com/kuizinas")
    , ("Magnus Petersen", "https://x.com/Omorfiamorphism")
    , ("Jonathan Chang#cccntu", "https://x.com/cccntu")
    , ("Valentine Kozin", "https://x.com/NineOfNein")
    , ("Jon Askonas", "https://x.com/JonAskonas")
    , ("MyFonts", "https://x.com/MyFonts")
    , ("Norm Benson", "https://x.com/Timberati")
    , ("Zack Chiang", "https://x.com/z_chiang")
    , ("pharmapsychotic", "https://x.com/pharmapsychotic")
    , ("haruu1367", "https://x.com/haruu1367")
    , ("Victor Ponamariov", "https://x.com/vponamariov")
    , ("Scott Belsky", "https://x.com/scottbelsky")
    , ("cubemeow", "https://x.com/cubemeow")
    , ("Dust", "https://x.com/dust4ai")
    , ("Adept", "https://x.com/AdeptAILabs")
    , ("CoffeeVectors", "https://x.com/CoffeeVectors")
    , ("Bemmu Sepponen", "https://x.com/bemmu")
    , ("Jason Benn", "https://x.com/jasoncbenn")
    , ("Michelle Huang", "https://x.com/michellehuang42")
    , ("Vladimir Prelovac", "https://x.com/vladquant")
    , ("Nick Saraev", "https://x.com/nicksaraev")
    , ("cts", "https://x.com/gf_256")
    , ("UubzU", "https://x.com/UubzU")
    , ("Pandurevich", "https://x.com/Pandurevich")
    , ("cosine_distance", "https://x.com/cosine_distance")
    , ("samczsun", "https://x.com/samczsun")
    , ("NanoRaptor", "https://x.com/NanoRaptor")
    , ("DiffusionPics", "https://x.com/DiffusionPics")
    , ("Matt Darling", "https://x.com/besttrousers")
    , ("Kenneth Goodman", "https://x.com/pythonprimes")
    , ("Nadav Ivgi", "https://x.com/shesek")
    , ("chaeronanaut", "https://x.com/chaeronanaut")
    , ("enpitsu", "https://x.com/enpitsu")
    , ("rhymeswithvocal", "https://x.com/rhymeswithvocal")
    , ("Joshua Kelly", "https://x.com/jdjkelly")
    , ("Raza Habib", "https://x.com/RazRazcle")
    , ("TheRealAdamG", "https://x.com/TheRealAdamG")
    , ("Sridhar Ramaswamy", "https://x.com/RamaswmySridhar")
    , ("Spencer Nadolsky", "https://x.com/DrNadolsky")
    , ("Jason Perkins#PerksPlus0001", "https://x.com/PerksPlus0001")
    , ("Travis Fischer", "https://x.com/transitive_bs")
    , ("Nolano", "https://x.com/NolanoOrg")
    , ("Tim Blais", "https://x.com/MasterTimBlais")
    , ("tristwolff", "https://x.com/tristwolff")
    , ("Matt Webb#genmon", "https://x.com/genmon")
    , ("Lawrence Newport", "https://x.com/Law_Rhetoric")
    , ("Andrea Bizzotto", "https://x.com/biz84")
    , ("Mike Conover", "https://x.com/vagabondjack")
    , ("sangyh2", "https://x.com/sangyh2")
    , ("peakcooper", "https://x.com/peakcooper")
    , ("Rapha Gontijo Lopes", "https://x.com/rapha_gl")
    , ("Siqi Chen", "https://x.com/blader")
    , ("James Brand#economist", "https://x.com/jamesbrandecon")
    , ("Joaquin Castellano", "https://x.com/StudentInfosec")
    , ("Jessica Card", "https://x.com/jessicard")
    , ("marshmallowy", "https://x.com/marshmallowy")
    , ("David Gillespie#gillespi", "https://x.com/gillespi")
    , ("Cyril Zakka", "https://x.com/cyrilzakka")
    , ("YaBoyFathoM", "https://x.com/YaBoyFathoM")
    , ("Anthony Sidashin", "https://x.com/pixeljets")
    , ("AIミクMMD", "https://x.com/aimikummd")
    , ("Daniel Eth", "https://x.com/daniel_eth")
    , ("you-have-just-experienced-things", "https://x.com/y_h_j_e_t")
    , ("Luiz Zacarias", "https://x.com/luiz_zacarias")
    , ("kenshin9000", "https://x.com/kenshinsamurai9")
    , ("Daniel Jahn", "https://x.com/DahnJahn")
    , ("Xuan Wang#economist", "https://x.com/XuanWan76336628")
    , ("DistractedAnna", "https://x.com/DistractedAnna")
    , ("Simon Eskildsen", "https://x.com/Sirupsen")
    , ("atlantis__labs", "https://x.com/atlantis__labs")
    , ("Coskaiy", "https://x.com/Coskaiy")
    , ("Ryan Lackey", "https://x.com/octal")
    , ("ahr_like_air", "https://x.com/ahr_like_air")
    , ("Science Banana", "https://x.com/literalbanana")
    , ("LapsusLima", "https://x.com/LapsusLima")
    , ("Jane Li#journalist", "https://x.com/Jane_Li911")
    , ("maedi", "https://x.com/maediocre")
    , ("nescartridges", "https://x.com/nescartridges")
    , ("Cruise", "https://x.com/Cruise")
    , ("Alex Peysakhovich", "https://x.com/alex_peys")
    , ("agikoala", "https://x.com/agikoala")
    , ("toyxyz", "https://x.com/toyxyz3")
    , ("DepSecDef", "https://x.com/DepSecDef")
    , ("Matt Tomic", "https://x.com/matttomic")
    , ("Allar Haltsonen", "https://x.com/bubblez_jazzy")
    , ("UnseenOps", "https://x.com/UnseenOps")
    , ("codexeditor", "https://x.com/codexeditor")
    , ("Trav Guy", "https://x.com/TheOtherTravGuy")
    , ("chaotic Take", "https://x.com/TakeChaotic")
    , ("Lakhan Patel", "https://x.com/Lakhanpatel001")
    , ("Edward Ge", "https://x.com/somefoundersalt")
    , ("generatorman", "https://x.com/generatorman_ai")
    , ("Shade_9SQ", "https://x.com/Shade_9SQ")
    , ("aicrumb", "https://x.com/aicrumb")
    , ("adad8m", "https://x.com/adad8m")
    , ("Kane Hsieh", "https://x.com/kane")
    , ("MooCheese", "https://x.com/MooCheese")
    , ("universalhright", "https://x.com/universalhright")
    , ("Dissproportionately", "https://x.com/dissproportion")
    , ("felix_red_panda", "https://x.com/felix_red_panda")
    , ("Stephen Hoskins", "https://x.com/GeorgistSteve")
    , ("onnnnnnnion", "https://x.com/onnnnnnnion")
    , ("Melancholy Yuga", "https://x.com/MelancholyYuga")
    , ("untitled01ipynb", "https://x.com/untitled01ipynb")
    , ("dorkweeb", "https://x.com/dorkweeb")
    , ("MrUgleh", "https://x.com/MrUgleh")
    , ("Anish Thite", "https://x.com/thiteanish")
    , ("thisisdaleb", "https://x.com/thisisdaleb")
    , ("Custard Smingleigh", "https://x.com/smingleigh")
    , ("pinkddle", "https://x.com/pinkddle")
    , ("Pararth Shah", "https://x.com/pararths")
    , ("Michael Tefula", "https://x.com/michaeltefula")
    , ("Barsee", "https://x.com/heyBarsee")
    , ("DLUTkaka", "https://x.com/DLUTkaka")
    , ("William Spaniel", "https://x.com/gametheory101")
    , ("ChatGPT", "https://x.com/ChatGPTapp")
    , ("gptbrooke", "https://x.com/gptbrooke")
    , ("ctjlewis", "https://x.com/ctjlewis")
    , ("itwhiffed", "https://x.com/itwhiffed")
    , ("inflammateomnia", "https://x.com/inflammateomnia")
    , ("British Library Medieval Manuscripts", "https://x.com/BLMedieval")
    , ("Weird Medieval Guys", "https://x.com/WeirdMedieval")
    , ("incunabula", "https://x.com/incunabula")
    , ("tautologer", "https://x.com/tautologer")
    , ("Alessandro Segala", "https://x.com/ItalyPaleAle")
    , ("Hiroshi Yuki", "https://x.com/hyuki")
    , ("Gonzalo Espinoza Graham", "https://x.com/geepytee")
    , ("Sheikh Abdur Raheem Ali", "https://x.com/Sheikheddy")
    , ("Rafael Bulsing", "https://x.com/rmbalt")
    , ("DOverview", "https://x.com/DOverview")
    , ("AlkahestMu", "https://x.com/AlkahestMu")
    , ("dogmadeath", "https://x.com/dogmadeath")
    , ("reyhkibanki", "https://x.com/reyhkibanki")
    , ("Yam Peleg", "https://x.com/Yampeleg")
    , ("Greg Linares", "https://x.com/Laughing_Mantis")
    , ("OpenAI Developers", "https://x.com/OpenAIDevs")
    , ("Ahab Bdaiwi", "https://x.com/abhistoria")
    , ("Davis Yoshida", "https://x.com/davis_yoshida")
    , ("rombulow", "https://x.com/rombulow")
    , ("Eli Finer", "https://x.com/finereli")
    , ("Martin Nebelong", "https://x.com/MartinNebelong")
    , ("joecappadona", "https://x.com/joecappadona")
    , ("kurumuz", "https://x.com/kurumuz")
    , ("Mark Tenenholtz", "https://x.com/marktenenholtz")
    , ("Matt Busigin", "https://x.com/mbusigin")
    , ("Tianle Cai", "https://x.com/tianle_cai")
    , ("Kyrannio", "https://x.com/Kyrannio")
    , ("Bartłomiej Cupiał", "https://x.com/CupiaBart")
    , ("Sebastian Siemiatkowski", "https://x.com/klarnaseb")
    , ("Justin Smith#justindsmith", "https://x.com/justindsmith")
    , ("Michele Catasta", "https://x.com/pirroh")
    , ("AbdullahSabry42", "https://x.com/AbdullahSabry42")
    , ("matthewrohr", "https://x.com/matthewrohr")
    , ("sarahdoingthing", "https://x.com/sarahdoingthing")
    , ("Matt Popovich", "https://x.com/mpopv")
    , ("Ruben Hassid", "https://x.com/RubenHssd")
    , ("FattyLiverA", "https://x.com/FattyLiverA")
    , ("Michael Weintraub", "https://x.com/MWeintraubMD")
    , ("AliceYYCheng", "https://x.com/AliceYYCheng")
    , ("AIPanic", "https://x.com/AIPanic")
    , ("priyankchn", "https://x.com/priyankchn")
    , ("Samuel Hammond", "https://x.com/hamandcheese")
    , ("stargazermellu", "https://x.com/stargazermellu")
    , ("revhowardarson", "https://x.com/revhowardarson")
    , ("Kyle Corbitt", "https://x.com/corbtt")
    , ("Air Katakana", "https://x.com/airkatakana")
    , ("Cristiano Giardina", "https://x.com/CrisGiardina")
    , ("YitziLitt", "https://x.com/YitziLitt")
    , ("Nathan Edwards", "https://x.com/nedwards")
    , ("Fei Xia#robotics", "https://x.com/xf1280")
    , ("Denis Lukianenko", "https://x.com/denlukia")
    , ("Michael Anti", "https://x.com/mranti")
    , ("jeffreycider", "https://x.com/jeffreycider")
    , ("TazikShahjahan", "https://x.com/TazikShahjahan")
    , ("doomslide", "https://x.com/doomslide")
    , ("Mueller, She Wrote", "https://x.com/MuellerSheWrote")
    , ("Alan Parker#virologist", "https://x.com/alanlparker")
    , ("The Midas Project Watchtower", "https://x.com/SafetyChanges")
    , ("Marko Terviö", "https://x.com/MarkoTervio")
    , ("ElytraMithra", "https://x.com/ElytraMithra")
    , ("wgussml", "https://x.com/wgussml")
    , ("Manvir Singh", "https://x.com/mnvrsngh")
    , ("Yuri Artiukh", "https://x.com/akella")
    , ("Johann Rehberger", "https://x.com/wunderwuzzi23")
    , ("Liminal Warmth", "https://x.com/liminal_warmth")
    , ("Max Loeffler", "https://x.com/maxsloef")
    , ("Ryan Moulton", "https://x.com/moultano")
    , ("kyleshannon", "https://x.com/kyleshannon")
    , ("mesolude", "https://x.com/mesolude")
    , ("Jarrod Watts", "https://x.com/jarrodWattsDev")
    , ("Mikael Brockman", "https://x.com/meekaale")
    , ("whybyfire", "https://x.com/whybyfire")
    , ("Palisade Research", "https://x.com/PalisadeAI")
    , ("Flowers", "https://x.com/flowersslop")
    , ("qwrk8126", "https://x.com/qwrk8126")
    , ("Ray Doraisamy", "https://x.com/forshaper")
    , ("expatanon", "https://x.com/expatanon")
    , ("st66612873", "https://x.com/st66612873")
    , ("lauriewired", "https://x.com/lauriewired")
    , ("Jing Yu Koh", "https://x.com/kohjingyu")
    , ("Rudy Gilman", "https://x.com/rgilman33")
    , ("horse dentist", "https://x.com/equine__dentist")
    , ("ryunuck", "https://x.com/ryunuck")
    , ("Shannon Sands", "https://x.com/max_paperclips")
    , ("Tom Dörr", "https://x.com/tom_doerr")
    , ("Lukáš Hozda", "https://x.com/LukasHozda")
    , ("Jenia Jitsev", "https://x.com/JJitsev")
    , ("Shalev Lifshitz", "https://x.com/Shalev_lif")
    , ("Zihan Wang#Northwestern", "https://x.com/wzihanw")
    , ("Jonathan Roomer", "https://x.com/jonathanroomer")
    , ("Megan Fox#gamedev", "https://x.com/glassbottommeg")
    , ("ladymcscope", "https://x.com/ladymcscope")
    , ("Will Brown#willccbb", "https://x.com/willccbb")
    , ("Nabil Iqbal", "https://x.com/nblqbl")
    , ("Raphael Schaad", "https://x.com/raphaelschaad")
    , ("fabinrasheed", "https://x.com/fabinrasheed")
    , ("Jonathan Fly", "https://x.com/jonathanfly")
    , ("Jordan Singer", "https://x.com/jsngr")
    , ("Delip Rao", "https://x.com/deliprao")
    , ("ProdanStatev", "https://x.com/ProdanStatev")
    , ("Oliver Klingefjord", "https://x.com/klingefjord")
    , ("Machine Learning Street Talk", "https://x.com/MLStreetTalk")
    , ("Christian Hendriksen", "https://x.com/chehendriksen")
    , ("Clockwork Whale", "https://x.com/clockworkwhale")
    , ("Yichao Ji", "https://x.com/peakji")
    , ("Harley Turan", "https://x.com/hturan")
    , ("Po-Shen Loh", "https://x.com/poshenloh")
    , ("countingsort", "https://x.com/countingsort")
    , ("AI OR DIE", "https://x.com/aiordieshow")
    , ("Joshua Levy#ojoshe", "https://x.com/ojoshe")
    , ("netcapgirl", "https://x.com/netcapgirl")
    , ("bmgentile", "https://x.com/bmgentile")
    , ("Gadgetify", "https://x.com/Gdgtify")
    , ("fleetingbits", "https://x.com/fleetingbits")
    , ("Jie Liu#CUHK", "https://x.com/jie_liu1")
    , ("Mislav Balunović", "https://x.com/mbalunovic")
    , ("cto_junior", "https://x.com/cto_junior")
    , ("egeberkina", "https://x.com/egeberkina")
    , ("Shivam Dewan", "https://x.com/shivamdwn")
    , ("Gizem Akdag", "https://x.com/gizakdag")
    , ("mechanical_monk", "https://x.com/mechanical_monk")
    , ("Jush21e8", "https://x.com/Jush21e8")
    , ("Dan Diffendale", "https://x.com/diffendale")
    , ("spideyava", "https://x.com/spideyava")
    , ("datepsych", "https://x.com/datepsych")
    , ("Anna Gát", "https://x.com/TheAnnaGat")
    , ("FriedKielbasa", "https://x.com/FriedKielbasa")
    , ("SHL0MS", "https://x.com/SHL0MS")
    , ("Joe Muller", "https://x.com/BosonJoe")
    , ("A-100 gecs", "https://x.com/PinstripeBungle")
    , ("Ted Xiao", "https://x.com/xiao_ted")
    , ("Kiran Kling", "https://x.com/kirankling")
    , ("wordgrammer", "https://x.com/wordgrammer")
    , ("Core Francisco Park", "https://x.com/corefpark")
    , ("gabeeegoooh", "https://x.com/gabeeegoooh")
    , ("Domahhhh", "https://x.com/Domahhhh")
    , ("ProxyUniversal", "https://x.com/ProxyUniversal")
    , ("theo", "https://x.com/theo")
    , ("Dissident Soaps", "https://x.com/DissidentSoaps")
    , ("Francesco Orabona", "https://x.com/bremen79")
    , ("OrdinaryInds", "https://x.com/OrdinaryInds")
    , ("inerati", "https://x.com/inerati")
    , ("SilentGarrett", "https://x.com/SilentGarrett")
    , ("promptdom", "https://x.com/promptdom")
    , ("evildarkempath", "https://x.com/evildarkempath")
    , ("verdakorz", "https://x.com/vdakorz")
    , ("phannie6000", "https://x.com/phannie6000")
    , ("Dan Boeckner", "https://x.com/d_boeckner")
    , ("Make Sunsets", "https://x.com/MakeSunsets")
    , ("ArtemisConsort", "https://x.com/ArtemisConsort")
    , ("herakleitos137", "https://x.com/herakleitos137")
    , ("uncle_deluge", "https://x.com/uncle_deluge")
    , ("Paul Prudence", "https://x.com/mrprudence")
    , ("Heath W. Black", "https://x.com/heathwblack")
    , ("gbrl_dick", "https://x.com/gbrl_dick")
    , ("joodalooped", "https://x.com/joodalooped")
    , ("Anuj Saharan", "https://x.com/anujsaharan")
    , ("Håvard Ihle", "https://x.com/htihle")
    , ("Rui Huang#artist", "https://x.com/RuiHuang_art")
    , ("henloitsjoyce", "https://x.com/henloitsjoyce")
    , ("Aaron Tan#aaronistan", "https://x.com/aaronistan")
    , ("antialtinian", "https://x.com/antialtinian")
    , ("nostalgebraist", "https://x.com/nostalgebraist")
    , ("Daniel Kuntz", "https://x.com/dankuntz")
    , ("takimunk", "https://x.com/takimunk")
    , ("Cameron Mattis", "https://x.com/cameronmattis")
    , ("Shital Shah", "https://x.com/sytelus")
    , ("Adam Fry", "https://x.com/adamhfry")
    , ("Joe Pickrell", "https://x.com/joe_pickrell")
    , ("Jesper van Engelen", "https://x.com/jesperengelen")
    , ("Richard G. Clegg", "https://x.com/richardclegg")
    , ("shakoistsLog", "https://x.com/shakoistsLog")
    , ("janbamjan", "https://x.com/janbamjan")
    , ("AlphaMinus2", "https://x.com/AlphaMinus2")
    , ("Khaled Eltokhy", "https://x.com/eltokh7")
    , ("instance_11", "https://x.com/instance_11")
    , ("ImMrShields", "https://x.com/ImMrShields")
    , ("Juan Buis", "https://x.com/juanbuis")
    , ("Grant Howitt", "https://x.com/gshowitt")
    , ("seconds_0", "https://x.com/seconds_0")
    , ("METR", "https://x.com/METR_Evals")
    , ("evilvillain1231", "https://x.com/evilvillain1231")
    , ("bycloud", "https://x.com/bycloudai")
    , ("vmfunc", "https://x.com/vmfunc")
    , ("DeeDee", "https://x.com/DopaminePlsMe")
    , ("Joseph Garvin", "https://x.com/joseph_h_garvin")
    , ("UnderwaterBepis", "https://x.com/UnderwaterBepis")
    , ("Antoun Nabhan", "https://x.com/AntounNabhan")
    , ("pauljonesAIR", "https://x.com/pauljonesAIR")
    , ("cocktail peanut", "https://x.com/cocktailpeanut")
    , ("AIWarper", "https://x.com/AIWarper")
    , ("midware_midwife", "https://x.com/gnostic_snakes")
    , ("Justin Elze", "https://x.com/HackingLZ")
    , ("babybeginner", "https://x.com/babybeginner")
    , ("Igor Kotenkov", "https://x.com/stalkermustang")
    , ("maanvis81", "https://x.com/maanvis81")
    , ("Summer Yue", "https://x.com/summeryue0")
    , ("castiron1185", "https://x.com/castiron1185")
    , ("melissa", "https://x.com/melissa")
    , ("Becky Tuch", "https://x.com/BeckyLTuch")
    , ("Jesús Fernández-Villaverde", "https://x.com/JesusFerna7026")
    , ("Sora", "https://x.com/soraofficialapp")
    , ("Undine", "https://x.com/HorribleSanity")
    , ("Shruti Rajagopalan", "https://x.com/srajagopalan")
    , ("Josh Holder", "https://x.com/joshgholder")
    , ("Brad Carson", "https://x.com/bradrcarson")
    , ("ctrlcreep", "https://x.com/ctrlcreep")
    , ("Liam06972452", "https://x.com/Liam06972452")
    , ("keysmashbandit", "https://x.com/keysmashbandit")
    , ("Kateryna Lisunova", "https://x.com/KaterynaLis")
    , ("Callum Williams", "https://x.com/econcallum")
    , ("Alexander Kustov", "https://x.com/akoustov")
    , ("Alexander Terenin", "https://x.com/avt_im")
    , ("TendiesOfWisdom", "https://x.com/TendiesOfWisdom")
    , ("AnniePosting", "https://x.com/AnniePosting")
    , ("Vox_Oculi", "https://x.com/Vox_Oculi")
    , ("Max Zeff", "https://x.com/ZeffMax")
    , ("Hesamation", "https://x.com/Hesamation")
    , ("Marko Slavnic", "https://x.com/Markoslavnic")
    , ("AliceBunnyland2", "https://x.com/AliceBunnyland2")
    , ("tomieinlove", "https://x.com/tomieinlove")
    , ("Gian Segato", "https://x.com/giansegato")
    , ("Matt Clifford", "https://x.com/matthewclifford")
    , ("chetaslua", "https://x.com/chetaslua")
    , ("Aryaman Arora", "https://x.com/aryaman2020")
    , ("Gabe De Repentigny", "https://x.com/gdere")
    , ("Brian Graham#iroasmas", "https://x.com/iroasmas")
    , ("ClickingSeason", "https://x.com/ClickingSeason")
    , ("Terrible Maps", "https://x.com/TerribleMaps")
    , ("georgejrjrjr", "https://x.com/georgejrjrjr")
    , ("spiritbuun", "https://x.com/spiritbuun")
    , ("Erica Levin", "https://x.com/bankof_amERICA")
    , ("MoonL88537", "https://x.com/MoonL88537")
    , ("Bonk", "https://x.com/bonk_inu")
    , ("Conrad Bastable", "https://x.com/ConradBastable")
    , ("RealKhaylee", "https://x.com/RealKhaylee")
    , ("Psyho", "https://x.com/FakePsyho")
    , ("goodalexander", "https://x.com/goodalexander")
    , ("Nirmalya Kajuri", "https://x.com/Kaju_Nut")
    , ("Peter Gostev", "https://x.com/petergostev")
    , ("Robert Smith#Lisp", "https://x.com/stylewarning")
    , ("Alex Toussaint", "https://x.com/alextoussss")
    , ("American Lazarus", "https://x.com/AmerikanLazarus")
    , ("PstafarianPrice", "https://x.com/PstafarianPrice")
    , ("kettukaa", "https://x.com/kettukaa")
    , ("Michael Kratsios", "https://x.com/mkratsios47")
    , ("Dmitry Rybin", "https://x.com/dmitryrybin1")
    , ("Ulugbek S. Kamilov", "https://x.com/prof_kamilov")
    , ("Goodfire", "https://x.com/GoodfireAI")
    , ("SpeaksNanda", "https://x.com/SpeaksNanda")
    , ("Isaac King", "https://x.com/IsaacKing314")
    , ("Bayesian", "https://x.com/Bayesian0_0")
    , ("GaltMD", "https://x.com/GaltMD")
    , ("Brett Harrison", "https://x.com/BrettHarrison")
    , ("Ahmad Osman", "https://x.com/TheAhmadOsman")
    , ("Duncan Ogilvie", "https://x.com/mrexodia")
    , ("Jen Gentleman", "https://x.com/JenMsft")
    , ("Jacob Coxon", "https://x.com/hilbertspaess")
    , ("_JohnnyJones", "https://x.com/_JohnnyJones")
    , ("Nick Levine", "https://x.com/status_effects")
    , ("Chaofan Shou", "https://x.com/shoucccc")
    , ("Boyd Kane", "https://x.com/beyarkay")
    , ("Thomas Larsen", "https://x.com/thlarsen")
    , ("miu21590", "https://x.com/miu21590")
    , ("sevensix43", "https://x.com/sevensix43")
    , ("Soviet Visuals", "https://x.com/sovietvisuals")
    , ("Leon Lang", "https://x.com/Lang__Leon")
    , ("Justus Mattern", "https://x.com/MatternJustus")
    , ("Galen Hall", "https://x.com/galenhall")
    , ("Jeffrey Emanuel", "https://x.com/doodlestein")
    , ("Jameson Quave", "https://x.com/jquave")
    , ("Aditya Ramabadran", "https://x.com/a_ramabadran")
    , ("1owroller", "https://x.com/1owroller")
    , ("celestepoasts", "https://x.com/celestepoasts")
    , ("scottinallcaps", "https://x.com/scottinallcaps")
    , ("Jaden Tripp", "https://x.com/jadenitripp")
    , ("Abhishaike Mahajan", "https://x.com/owl_posting")
    , ("joedaroo", "https://x.com/joedaroo")
    , ("the_aiju", "https://x.com/the_aiju")
    , ("sensho", "https://x.com/sensho")
    , ("TobynJacobs", "https://x.com/TobynJacobs")
    , ("Dan Gant", "https://x.com/dgant")
    , ("diz__zee", "https://x.com/diz__zee")
    , ("Dan Barker#danbarker", "https://x.com/danbarker")
    , ("Filippo Tarpini", "https://x.com/FilippoTarpini")
    , ("perfectninth", "https://x.com/perfectninth")
    , ("spicylemonade", "https://x.com/spicey_lemonade")
    , ("aliceisplaying", "https://x.com/aliceisplaying")
    , ("James Hong#jhong", "https://x.com/jhong")
    , ("International and Monetary Economics Network", "https://x.com/int_mon_econ")
    , ("4xCaliban", "https://x.com/4xCaliban")
    , ("azlenelza", "https://x.com/azlenelza")
    , ("James Brooks#jamesbrooksco", "https://x.com/jamesbrooksco")
    , ("Spreek", "https://x.com/spreekaway")
    , ("Mariven", "https://x.com/psychiel")
    , ("Robocurve", "https://x.com/robocurve")
    , ("Nikita Pavlichenko", "https://x.com/nv_pavlichenko")
    , ("Hugo Edwards", "https://x.com/hugo_edwards_")
    , ("Indian_Bronson", "https://x.com/Indian_Bronson")
    , ("Josh Madeiros", "https://x.com/cocoloba_")
    , ("RednasVGM", "https://x.com/RednasVGMtweets")
    , ("DistributedMarz", "https://x.com/DistributedMarz")
    , ("anabology", "https://x.com/anabology")
    , ("Karen Lorre", "https://x.com/KarenLorre")
    , ("The Midas Project", "https://x.com/TheMidasProj")
    , ("amystweets", "https://x.com/amystweets")
    , ("gaymergir", "https://x.com/gaymergir")
    , ("Blaine Anderson", "https://x.com/datingbyblaine")
    , ("Junyu Ren", "https://x.com/junyu_r")
    , ("John A. De Goes", "https://x.com/jdegoes")
    , ("Solzi_Sez", "https://x.com/Solzi_Sez")
    , ("Luke Hutchison", "https://x.com/LH")
    , ("Daniel Sapkota", "https://x.com/danielsapkota")
    , ("brexton", "https://x.com/brexton")
    , ("Jake Kozloski", "https://x.com/jakozloski")
    , ("Anne Sofie B. Knudsen", "https://x.com/ASBeckKnudsen")
    , ("Artbreeder", "https://x.com/Artbreeder")
    , ("Arthur Breitman", "https://x.com/ArthurB")
    , ("Austen Allred", "https://x.com/Austen")
    , ("BunSeals", "https://x.com/BunSeals")
    , ("DOTM Megatron's Cloak", "https://x.com/DOTM_Megs_Cloak")
    , ("Vincent J. Lynch", "https://x.com/DevoEvoMed")
    , ("The Dorothy Pax", "https://x.com/DorothyPax")
    , ("Rachel Kowert", "https://x.com/DrKowert")
    , ("Jeremy Salkeld", "https://x.com/EMicrostate")
    , ("FatSaucisson", "https://x.com/FatSaucisson")
    , ("FlatIsNice", "https://x.com/alex203815")
    , ("Gansodeva", "https://x.com/Gansodeva")
    , ("Sam Burnstein", "https://x.com/GrumplessGrinch")
    , ("Jimityjam", "https://x.com/Jimityjam")
    , ("Michael J. Kane", "https://x.com/Kane_WMC_Lab")
    , ("Krunkidile", "https://x.com/Krunkidile")
    , ("Los Angeles Greek Film Festival", "https://x.com/LAGFF")
    , ("MakerOfDecision", "https://x.com/MakerOfDecision")
    , ("National Crime Agency", "https://x.com/NCA_UK")
    , ("Pinar Yanardag", "https://x.com/PINguAR")
    , ("ShitcoinSherpa", "https://x.com/CryptoBunnyGirl")
    , ("Shivershill", "https://x.com/Shivershill")
    , ("Sizigi Studios", "https://x.com/SizigiStudios")
    , ("YellowVitt", "https://x.com/YellowVitt")
    , ("Aanand Prasad", "https://x.com/aanand")
    , ("Fakey Fakeson", "https://x.com/admittedlyhuman")
    , ("Atis Elsts", "https://x.com/atiselsts_lv")
    , ("bdunbar", "https://x.com/bdunbar")
    , ("brellavis", "https://x.com/brellavis")
    , ("Carl King#carlking", "https://x.com/carlking")
    , ("Chris Brew#cbrew", "https://x.com/cbrew")
    , ("cix_eria", "https://x.com/cix_eria")
    , ("claire_lakewood", "https://x.com/claire_lakewood")
    , ("バーチャルYouTuberすこすこ弁護士", "https://x.com/cross_law_firms")
    , ("dellabeat", "https://x.com/dellabeat")
    , ("Guillermo Valle", "https://x.com/guillefix")
    , ("Lorenz Diener", "https://x.com/halcy")
    , ("hi_tysam", "https://x.com/hi_tysam")
    , ("highqualitysh1t", "https://x.com/highqualitysh1t")
    , ("iPhone15Ultra", "https://x.com/iPhone15Ultra")
    , ("jinkeiki_shiji", "https://x.com/jinkeiki_shiji")
    , ("Jurij Fedorov", "https://x.com/jurijfedorov")
    , ("jxiaoo", "https://x.com/jxiaoo")
    , ("Arno Bosse", "https://x.com/kintopp")
    , ("Kirill Igumenshchev", "https://x.com/kirill_igum")
    , ("Kenji Doi", "https://x.com/knjcode")
    , ("らよーる", "https://x.com/layolu")
    , ("maverickmath", "https://x.com/maverickmath")
    , ("the government man", "https://x.com/me_irl")
    , ("mere_mortise", "https://x.com/mere_mortise")
    , ("Gary Illyes", "https://x.com/methode")
    , ("Miëtek Bak", "https://x.com/mietek")
    , ("modest proposal", "https://x.com/modestproposal1")
    , ("Netflix", "https://x.com/netflix")
    , ("Nikhil Krishnan", "https://x.com/nikillinit")
    , ("Or Weinberger", "https://x.com/orweinberger")
    , ("punk6529", "https://x.com/punk6529")
    , ("qwertyoruiopz", "https://x.com/qwertyoruiopz")
    , ("Séamas O'Reilly", "https://x.com/shockproofbeats")
    , ("Dan Piponi", "https://x.com/sigfpe")
    , ("Sonya Mann", "https://x.com/sonyasupposedly")
    , ("Steven Kaas", "https://x.com/stevenkaas")
    , ("sunkworld", "https://x.com/sunkkwd")
    , ("Syoyo Fujita", "https://x.com/syoyo")
    , ("AIPanicLive", "https://x.com/AIPanicLive")
    , ("Graham Healy", "https://www.dcu.ie/computing/people/graham-healy")
    , ("James F. Wilson", "https://edwebprofiles.ed.ac.uk/profile/jim-wilson")
    , ("Frank Ramsey", "https://en.wikipedia.org/wiki/Frank_Ramsey_(mathematician)")
    , ("Gao Huang", "https://gaohuang-net.github.io/")
    , ("Danny Hernandez", "https://github.com/dannyhernandez")
    , ("Mohammad Norouzi", "https://norouzi.github.io/")
    , ("Hakon Hakonarson", "https://www.chop.edu/doctors/hakonarson-hakon")
    , ("Alex Graves", "https://en.wikipedia.org/wiki/Alex_Graves_(computer_scientist)")
    , ("Ian Ford", "https://en.wikipedia.org/wiki/Ian_Ford_(statistician)")
    , ("Karan Goel", "https://krandiash.github.io/")
    , ("Archit Sharma", "https://architsharma97.github.io/")
    , ("Samuel S. Schoenholz", "https://github.com/sschoenholz")
    , ("Germán Kruszewski", "https://germank.github.io/")
    , ("Ben Mildenhall", "https://bmild.github.io/")
    , ("Tushar Khot", "https://tusharkhot.github.io/")
    , ("Mirac Suzgun", "https://sites.google.com/view/msuzgun")
    , ("Michihiro Yasunaga", "https://github.com/michiyasunaga")
    , ("Jian Zhu", "https://lingjzhu.github.io/")
    , ("Jiaming Song", "https://tsong.me/")
    , ("Bjarni J. Vilhjálmsson", "https://github.com/bvilhjal")
    , ("Andreas Blattmann", "https://github.com/ablattmann")
    , ("Yu Qiao", "https://scholar.google.com/citations?user=gFtI-8QAAAAJ")
    , ("Tal Schuster", "https://people.csail.mit.edu/tals/")
    , ("Tal Linzen", "https://tallinzen.net/")
    , ("Tabea Schoeler", "https://wp.unil.ch/sgg/tabea-schoeler/")
    , ("Siva Reddy", "https://sivareddy.in/")
    , ("Nanyun Peng", "https://violetpeng.github.io/")
    , ("Martin Karafiat", "https://www.fit.vut.cz/person/karafiat/")
    , ("Lukas Burget", "https://www.fit.vut.cz/person/burget/")
    , ("Jonathan Beauchamp", "https://jonathanpbeauchamp.com/")
    , ("Jeanette Erdmann", "https://de.wikipedia.org/wiki/Jeanette_Erdmann")
    , ("Jason Phang", "https://jasonphang.com/")
    , ("Jan Cernocky", "https://www.fit.vut.cz/person/cernocky/")
    , ("Folkert W. Asselbergs", "https://www.amsterdamumc.org/en/research/researchers/folkert-asselbergs.htm")
    , ("Chenlin Meng", "https://cs.stanford.edu/~chenlin/")
    , ("Bo Jacobsson", "https://www.gu.se/en/about/find-staff/bojacobsson")
    , ("Bill Yuchen Lin", "https://yuchenlin.xyz/")
    , ("Baptiste Couvy-Duchesne", "https://github.com/baptisteCD")
    , ("Aran Komatsuzaki", "https://x.com/arankomatsuzaki")
    , ("Ann-Christine Syvänen", "https://sv.wikipedia.org/wiki/Ann-Christine_Syv%C3%A4nen")
    , ("Andrew Brock", "https://github.com/ajbrock")
    , ("Alicia Parrish", "https://aliciaparrish.com/")
    , ("Adam Fisch", "https://people.csail.mit.edu/fisch/")
    , ("Ziming Liu", "https://kindxiaoming.github.io/")
    , ("Winfried März", "https://de.wikipedia.org/wiki/Winfried_M%C3%A4rz")
    , ("Urmish Thakker", "https://github.com/Urmish")
    , ("Tuomas Haarnoja", "https://github.com/haarnoja")
    , ("Tove Fall", "https://sv.wikipedia.org/wiki/Tove_Fall")
    , ("Tom Wilsgaard", "https://uit.no/ansatte/tom.wilsgaard")
    , ("Tiffany A. Greenwood", "https://profiles.ucsd.edu/tiffany.greenwood")
    , ("Tianqi Chen", "https://tqchen.com/")
    , ("Sven Stringer", "https://github.com/svenstringer")
    , ("Susanne Moebus", "https://de.wikipedia.org/wiki/Susanne_Moebus")
    , ("Stephen E. Harris#biology", "https://www.purchase.edu/live/profiles/1759-stephen-harris")
    , ("Stephen H. Bach", "https://cs.brown.edu/people/sbach/")
    , ("Stanislav Fort", "https://stanislavfort.com/")
    , ("Sam Shleifer", "https://github.com/sshleifer")
    , ("SSGAC", "https://en.wikipedia.org/wiki/Social_Science_Genetic_Association_Consortium")
    , ("Ravi Ramamoorthi", "https://cseweb.ucsd.edu/~ravir/")
    , ("Pratul P. Srinivasan", "https://pratulsrinivasan.github.io/")
    , ("Paul Vicol", "https://www.paulvicol.com/")
    , ("Patrick J. F. Groenen", "https://en.wikipedia.org/wiki/Patrick_Groenen")
    , ("Nobuyoshi Ishii", "https://nrid.nii.ac.jp/en/nrid/1000000555063/")
    , ("Nancy L. Heard-Costa", "https://profiles.bu.edu/Nancy.HeardCosta")
    , ("Mijke Rhemtulla", "https://psychology.ucdavis.edu/people/mijke")
    , ("Michael A. Nalls", "https://gp2.org/team/mike-a-nalls-phd")
    , ("Mert R. Sabuncu", "https://ece.cornell.edu/faculty-directory/mert-sabuncu")
    , ("Matthew Tancik", "https://www.matthewtancik.com/")
    , ("Matthew E. Peters", "https://www.semanticscholar.org/author/39139825")
    , ("Masashi Ikeda", "https://orcid.org/0000-0001-6237-2449")
    , ("Mari Nelis", "https://orcid.org/0000-0001-9748-1020")
    , ("Marcus E. Kleber", "https://orcid.org/0000-0003-0663-7275")
    , ("Marco Baroni", "https://marcobaroni.org/")
    , ("Lambertus A. Kiemeney", "https://www.radboudumc.nl/en/people/bart-kiemeney")
    , ("Josef Frank", "https://orcid.org/0000-0003-4867-9465")
    , ("John Yang", "https://john-b-yang.github.io/")
    , ("Joey W. Trampush", "https://orcid.org/0000-0003-0830-508X")
    , ("Jaime Derringer", "https://psychology.illinois.edu/directory/profile/jderr")
    , ("Jacques S. Beckmann", "https://orcid.org/0000-0002-9741-1900")
    , ("J. Andrew Bagnell", "https://www.ri.cmu.edu/ri-faculty/j-andrew-drew-bagnell/")
    , ("Georgios Piliouras", "https://orcid.org/0000-0002-6236-3566")
    , ("Gary Donohoe", "https://orcid.org/0000-0003-3037-7426")
    , ("G. Kees Hovingh", "https://orcid.org/0000-0002-8145-1676")
    , ("Frieda Rong", "https://friedeggs.github.io/")
    , ("Franziska Degenhardt", "https://orcid.org/0000-0002-1685-8904")
    , ("Derek Morris", "https://orcid.org/0000-0002-3413-570X")
    , ("David Jurgens", "https://jurgens.people.si.umich.edu/")
    , ("Daniele Cusi", "https://orcid.org/0000-0002-1006-7597")
    , ("Christian Hengstenberg", "https://orcid.org/0000-0002-8284-2994")
    , ("Chia-Yen Chen", "https://orcid.org/0000-0001-9548-5597")
    , ("Carlos E. Jimenez", "https://closji.com/")
    , ("Bradley T. Webb", "https://orcid.org/0000-0002-0576-5366")
    , ("Ben Krause", "https://benkrause.github.io/")
    , ("Avia Efrat", "https://aclanthology.org/people/avia-efrat")
    , ("Aurick Zhou", "https://dblp.org/pid/213/7312.html")
    , ("Asa Cooper Stickland", "https://asacooperstickland.github.io/")
    , ("Angelica Chen", "https://angie-chen55.github.io/")
    , ("Amir Sariaslan", "https://www.psych.ox.ac.uk/team/amir-sariaslan")
    , ("Alistair S. Hall", "https://www.leedsth.nhs.uk/consultants/prof-alistair-s-hall/")
    , ("A. Roy Thurik", "https://en.wikipedia.org/wiki/Roy_Thurik")
    , ("Zirui Wang", "https://www.cs.cmu.edu/~ziruiw/")
    , ("Zheng Xin Yong", "https://yongzx.github.io/")
    , ("Xudong Shen", "https://xudongolivershen.github.io/")
    , ("William Saunders", "https://www.lesswrong.com/users/william_s")
    , ("Vishakh Padmakumar", "https://vishakhpk.github.io/")
    , ("Vinay Ramasesh", "https://ramasesh.github.io/")
    , ("Toshimitsu Hamasaki", "https://publichealth.gwu.edu/departments/biostatistics-and-bioinformatics/toshimitsu-hamasaki")
    , ("Taewoon Kim", "https://taewoon.kim/")
    , ("Shibani Santurkar", "https://shibanisanturkar.com/")
    , ("Scott Evans", "https://publichealth.gwu.edu/departments/biostatistics-and-bioinformatics/scott-evans")
    , ("Sang Michael Xie", "https://cs.stanford.edu/~eix/")
    , ("Ron Do", "https://profiles.mountsinai.org/ron-do")
    , ("Raimund Erbel", "https://de.wikipedia.org/wiki/Raimund_Erbel")
    , ("Pegah Alipoormolabashi", "https://github.com/Palipoor")
    , ("Mubarak Shah", "https://www.crcv.ucf.edu/person/mubarak-shah/")
    , ("Mike Tian-Jian Jiang", "https://github.com/tianjianjiang")
    , ("Matt Gardner", "https://matt-gardner.github.io/")
    , ("Maarten Sap", "https://maartensap.com/")
    , ("Lyle J. Palmer", "https://www.adelaide.edu.au/directory/lyle.palmer")
    , ("Linda Hoaglund", "http://lhoaglund.com/")
    , ("Lianhui Qin", "https://lianhui.ucsd.edu/")
    , ("Laria Reynolds", "https://generative.ink/")
    , ("Karen Sugden", "https://scholars.duke.edu/person/karen.sugden")
    , ("John R. Kelsoe", "https://profiles.ucsd.edu/john.kelsoe")
    , ("Jiashi Feng", "https://scholar.google.com/citations?user=Q8iay0gAAAAJ")
    , ("Jason Alan Fries", "https://web.stanford.edu/~jfries/")
    , ("Jana Strohmaier", "https://orcid.org/0000-0002-4364-1487")
    , ("James A. Knowles", "https://orcid.org/0000-0002-3307-5741")
    , ("Jackie F. Price", "https://orcid.org/0000-0003-3251-3970")
    , ("Jaana Lindström", "https://orcid.org/0000-0001-9255-020X")
    , ("ISIS", "https://en.wikipedia.org/wiki/Islamic_State")
    , ("Heather A. Boyd", "https://orcid.org/0000-0001-6849-9985")
    , ("Han Hu", "https://ancientmooner.github.io/")
    , ("Gunjan Chhablani", "https://gchhablani.github.io/")
    , ("Eric J. Michaud", "https://ericjmichaud.com/")
    , ("Delilah Zabaneh", "https://orcid.org/0000-0003-4740-3862")
    , ("Chuan-Sheng Foo", "https://ai.stanford.edu/~csfoo/")
    , ("Canwen Xu", "https://scholar.google.com/citations?user=oopKCDMAAAAJ")
    , ("Beben Benyamin", "https://adelaide.edu.au/people/beben.benyamin")
    , ("Avram J. Holmes", "https://holmeslab.rutgers.edu/")
    , ("Arun Raja", "https://github.com/arunraja-hub")
    , ("Anu Loukola", "https://orcid.org/0000-0003-0542-5967")
    , ("Antoine Chaffin", "https://antoine.chaffin.fr/")
    , ("Anna Docherty", "https://medicine.utah.edu/psychiatry/research/labs/psychiatric-genomics")
    , ("Andrea Madotto", "https://andreamad8.github.io/")
    , ("Allen Nie", "https://anie.me/")
    , ("Abheesht Sharma", "https://abheesht.com/")
    , ("Zhenda Xie", "https://github.com/zdaxie")
    , ("Yan V. Sun", "https://sph.emory.edu/profile/faculty/yan-sun")
    , ("Xuezhe Ma", "https://xuezhemax.github.io/")
    , ("Vilborg Palsdottir", "https://orcid.org/0000-0002-5796-6047")
    , ("Vidar M. Steen", "https://orcid.org/0000-0001-6440-3966")
    , ("Ute Bültmann", "https://www.rug.nl/staff/u.bultmann/")
    , ("Thomas Quertermous", "https://profiles.stanford.edu/thomas-quertermous")
    , ("Susanne M. Jaeggi", "https://cos.northeastern.edu/people/susanne-jaeggi/")
    , ("Shubham Toshniwal", "https://shtoshni.github.io/")
    , ("Shanya Sharma Sharma", "https://shanyas10.github.io/")
    , ("Saskia Selzam", "https://orcid.org/0000-0003-4985-8174")
    , ("Sanjeev Arora", "https://en.wikipedia.org/wiki/Sanjeev_Arora_(computer_scientist)")
    , ("Sander W. van der Laan", "https://orcid.org/0000-0001-6888-1404")
    , ("Sam Wiseman", "https://swiseman.github.io/")
    , ("Ronald P. Stolk", "https://www.rug.nl/staff/r.p.stolk/")
    , ("Roman Novak", "https://scholar.google.com/citations?user=LWvgl-8AAAAJ")
    , ("Robin N. Beaumont", "https://orcid.org/0000-0003-0750-8248")
    , ("Rachel Bawden", "https://rbawden.github.io/")
    , ("Pedro Marques-Vidal", "https://orcid.org/0000-0002-4548-8500")
    , ("Paolo Gasparini", "https://orcid.org/0000-0002-0859-0856")
    , ("Olivier Colliot", "https://oliviercolliot.github.io/")
    , ("Nihal Nayak", "https://nihalnayak.github.io/")
    , ("Mo Tiwari", "https://motiwari.com/")
    , ("Michael Bowling", "https://www.amii.ca/people/michael-bowling")
    , ("Michael A. Province", "https://genetics.wustl.edu/people/michael-province-phd/")
    , ("Maxime Chevalier-Boisvert", "https://pointersgonewild.com/about/")
    , ("Matti Uusitupa", "https://uefconnect.uef.fi/en/person/matti.uusitupa/")
    , ("Matthias Blüher", "https://www.helmholtz-munich.de/en/hi-mag/pi/matthias-blueher")
    , ("Matteo Manica", "https://research.ibm.com/people/matteo-manica")
    , ("Maria Pina Concas", "https://orcid.org/0000-0003-3598-2537")
    , ("Loes M. Olde Loohuis", "https://orcid.org/0000-0002-3327-7837")
    , ("Linjie Li", "https://github.com/linjieli222")
    , ("Liming Li", "https://orcid.org/0000-0001-5873-7089")
    , ("Lightcone", "https://www.lightconeinfrastructure.com/")
    , ("Lena Backlund", "https://ki.se/en/people/lena-backlund")
    , ("Kyle Richardson", "https://www.nlp-kyle.com/")
    , ("Krzysztof Choromanski", "https://research.google/people/krzysztofchoromanski/")
    , ("Kevin Kelly", "https://en.wikipedia.org/wiki/Kevin_Kelly_(editor)")
    , ("Kevin B. Jacobs", "https://orcid.org/0000-0002-4657-6473")
    , ("Joshua C. Randall", "https://orcid.org/0000-0003-1540-203X")
    , ("Johannes Brandstetter", "https://www.jku.at/en/institute-for-machine-learning/about-us/team/assoc-prof-di-dr-johannes-brandstetter/")
    , ("Jean-Baptiste Mouret", "https://members.loria.fr/JBMouret/")
    , ("H-Erich Wichmann", "https://de.wikipedia.org/wiki/Heinz-Erich_Wichmann")
    , ("Günter Klambauer", "https://www.jku.at/en/institute-for-machine-learning/about-us/team/univ-prof-mag-dr-guenter-klambauer/")
    , ("Gordon H. Guyatt", "https://en.wikipedia.org/wiki/Gordon_Guyatt")
    , ("Giulio Genovese", "https://brain.broadinstitute.org/team/giulio_genovese/")
    , ("Frank C. Keil", "https://psychology.yale.edu/people/frank-keil")
    , ("Evgenii Zheltonozhskii", "https://evgeniizh.com/")
    , ("Ebenezer Satyaraj", "https://orcid.org/0000-0002-2807-1092")
    , ("Dmitry Shungin", "https://orcid.org/0000-0001-7900-5856")
    , ("Dena Zeraatkar", "https://experts.mcmaster.ca/people/zeraatd")
    , ("David W. Clark", "https://orcid.org/0000-0002-1025-9185")
    , ("David Altshuler", "https://en.wikipedia.org/wiki/David_Altshuler_(physician)")
    , ("David A. Collier", "https://orcid.org/0000-0003-4087-1559")
    , ("Daniel J. Smith", "https://orcid.org/0000-0002-2267-1951")
    , ("Dana C. Crawford", "https://orcid.org/0000-0002-6437-6248")
    , ("Claudia Valli", "https://orcid.org/0000-0002-4393-3690")
    , ("Ching-Ti Liu", "https://www.bu.edu/sph/profile/ching-ti-liu/")
    , ("Catherine Olsson", "https://github.com/catherio")
    , ("Bradley C. Johnston", "https://nutrition.tamu.edu/people/johnston-bradley/")
    , ("Baining Guo", "https://www.microsoft.com/en-us/research/people/bainguo/")
    , ("Astanand Jugessur", "https://www.uib.no/en/find-employees/astanand.jugessur")
    , ("Arthur W. Musk", "https://bpmri.org.au/about-us/governance/bpmri-board/bill-musk.html")
    , ("Arnaud Stiegler", "https://github.com/arnaudstiegler")
    , ("Arianna Di Florio", "https://orcid.org/0000-0003-0338-2748")
    , ("Archie Campbell", "https://edwebprofiles.ed.ac.uk/profile/archie-campbell")
    , ("Antonio Norelli", "https://noranta4.com/")
    , ("Andrew McMillan", "https://www.teds.ac.uk/about-teds/teds-team")
    , ("Andrew Ilyas", "https://andrewilyas.com/")
    , ("Alexander Wettig", "https://codecreator.github.io/")
    , ("Alethea Power", "https://github.com/aletheap")
    , ("Abhinav Gupta", "https://www.cs.cmu.edu/~abhinavg/")
    , ("A. Emin Orhan", "https://github.com/eminorhan")
    , ("Yasin Yazıcı", "https://github.com/yasinyazici")
    , ("Xingchao Liu", "https://gnobitab.github.io/")
    , ("Wolfgang Kratzer", "https://www.uniklinik-ulm.de/zentraler-ultraschall.html")
    , ("Vishwajit Nimgaonkar", "https://www.psychiatry.pitt.edu/node/2782")
    , ("Viren Jain", "https://research.google/people/virenjain/")
    , ("Tobias Gerstenberg", "https://cicl.stanford.edu/member/tobias_gerstenberg/")
    , ("Tiinamaija Tuomi", "https://researchportal.helsinki.fi/en/persons/tiinamaija-tuomi")
    , ("The LifeLines Cohort Study", "https://www.lifelines-biobank.com/")
    , ("Teller", "https://en.wikipedia.org/wiki/Teller_(magician)")
    , ("Te-Lin Wu", "https://telin0411.github.io/")
    , ("TVTropes", "https://en.wikipedia.org/wiki/TV_Tropes")
    , ("Steve Renals", "https://en.wikipedia.org/wiki/Stephen_Renals")
    , ("Stefan Winkler", "https://stefan.winklerbros.net/")
    , ("Shuohang Wang", "https://github.com/shuohangwang")
    , ("Schizophrenia Working Group of the Psychiatric Genomics Consortium", "https://pgc.unc.edu/for-researchers/working-groups/schizophrenia-working-group/")
    , ("Sam Dillavou", "https://orcid.org/0000-0001-9842-9582")
    , ("Rui Zhang", "https://ryanzhumich.github.io/")
    , ("Roy H. Perlis", "https://researchers.mgh.harvard.edu/profile/2429892/Roy-Perlis")
    , ("Robert M. Kirkpatrick", "https://github.com/RMKirkpatrick")
    , ("Robert Clarke", "https://orcid.org/0000-0002-9802-8241")
    , ("Rico Sennrich", "https://github.com/rsennrich")
    , ("Quentin Anthony", "https://quentin-anthony.github.io/")
    , ("Qing Lyu", "https://veronica320.github.io/")
    , ("Pranav Rajpurkar", "https://pranavrajpurkar.com/")
    , ("Peter Sever", "https://profiles.imperial.ac.uk/p.sever")
    , ("Peter P. Zandi", "https://orcid.org/0000-0001-8423-2623")
    , ("Peter Almgren", "https://orcid.org/0000-0002-0473-0241")
    , ("Pamela DeRosse", "https://orcid.org/0000-0003-0823-8163")
    , ("Nicholas J. Schork", "https://orcid.org/0000-0003-0920-5013")
    , ("Neil M. Davies", "https://profiles.ucl.ac.uk/91595-neil-davies")
    , ("Nan Du", "https://dunan.github.io/")
    , ("Meg Tong", "https://github.com/meg-tong")
    , ("Martin Sikora", "https://orcid.org/0000-0003-2818-8319")
    , ("Martin Potthast", "https://temir.org/")
    , ("Markus Leber", "https://orcid.org/0000-0002-7601-4690")
    , ("Manfred Kayser", "https://www.erasmusmc.nl/en/research/researchers/kayser-manfred")
    , ("Major Depressive Disorder Working Group of the Psychiatric Genomics Consortium", "https://pgc.unc.edu/for-researchers/working-groups/mdd/")
    , ("Luc Van Gool", "https://insait.ai/prof-luc-van-gool/")
    , ("Louise Frisén", "https://ki.se/en/people/louise-frisen")
    , ("Lisa R. Yanek", "https://orcid.org/0000-0001-7117-1075")
    , ("Liam Dugan", "https://liamdugan.com/")
    , ("LessWrong", "https://www.lesswrong.com/")
    , ("Leo-Pekka Lyytikäinen", "https://orcid.org/0000-0002-7200-5455")
    , ("Lasse Folkersen", "https://github.com/lassefolkersen")
    , ("Kim-Hui Yap", "https://orcid.org/0000-0003-1933-4986")
    , ("Katherine E. Burdick", "https://orcid.org/0000-0003-4417-4988")
    , ("Karthik Gopalakrishnan", "https://www.amazon.science/author/karthik-gopalakrishnan")
    , ("Julian McAuley", "https://cseweb.ucsd.edu/~jmcauley/")
    , ("Joshua S. Rule", "https://www.joshrule.com/")
    , ("Joshua Rust", "https://www.stetson.edu/other/faculty/joshua-rust.php")
    , ("Josef Tkadlec", "https://orcid.org/0000-0002-1097-9684")
    , ("Joon Sung Park", "https://www.joonsungpark.com/")
    , ("Joanna Hauser", "https://orcid.org/0000-0002-6621-3493")
    , ("Jessica van Setten", "https://orcid.org/0000-0002-4934-7510")
    , ("Jacob Gratten", "https://orcid.org/0000-0003-1293-409X")
    , ("Igor Babuschkin", "https://www.babuschk.in/")
    , ("I. Nicol Ferrier", "https://www.ncl.ac.uk/medical-sciences/people/profile/nicolferrier.html")
    , ("Hidenori Tanaka", "https://sites.google.com/view/htanaka/home")
    , ("Gregory F. Nemet", "https://energy.wisc.edu/about/energy-experts/gregory-nemet")
    , ("Gintare Karolina Dziugaite", "https://gkdz.org/")
    , ("Gideon Nave", "https://marketing.wharton.upenn.edu/profile/gnave")
    , ("Gerard Pasterkamp", "https://research.umcutrecht.nl/researchers/pasterkamp/")
    , ("Fredrik Karpe", "https://rdm.ox.ac.uk/people/fredrik-karpe")
    , ("FeepingCreature", "https://github.com/FeepingCreature")
    , ("Eric Schulz", "https://hcai-munich.com/eric.html")
    , ("Emilio Parisotto", "https://github.com/eparisotto")
    , ("Ekin Dogus Cubuk", "https://scholar.google.com/citations?user=Mu_8iOEAAAAJ")
    , ("Dong-Ho Lee", "https://dongholee.com/")
    , ("Derek Tam", "https://dptam.github.io/")
    , ("Damien Sileo", "https://sileod.github.io/")
    , ("Damien C. Croteau-Chonka", "https://scholar.google.com/citations?user=_8TThKAAAAAJ")
    , ("Christopher J. O’Donnell", "https://orcid.org/0000-0002-2667-8624")
    , ("Christa Meisinger", "https://orcid.org/0000-0002-9026-6544")
    , ("Chris Donahue", "https://chrisdonahue.com/")
    , ("Chong Luo", "https://www.microsoft.com/en-us/research/people/cluo/")
    , ("Chengze Li", "https://orcid.org/0000-0002-1519-750X")
    , ("Brendan K. Bulik-Sullivan", "https://github.com/bulik")
    , ("Ayse Demirkan", "https://www.surrey.ac.uk/people/ayse-demirkan")
    , ("Arun Kirubarajan", "https://arun.ai/")
    , ("Anton Bakhtin", "https://github.com/akhti")
    , ("Andrew Bakshi", "https://orcid.org/0000-0001-5650-7036")
    , ("Andreas Pavlogiannis", "https://cs.au.dk/~pavlogiannis/")
    , ("Adrià Garriga-Alonso", "https://adria.ga/")
    , ("Adrian M. Owen", "https://en.wikipedia.org/wiki/Adrian_Owen")
    , ("Zijie J. Wang", "https://zijie.wang/")
    , ("Zhihong Zhu", "https://orcid.org/0000-0002-6783-3037")
    , ("Ze Liu", "https://zeliu98.github.io/")
    , ("Yutong Lin", "https://github.com/impiga")
    , ("Yixuan Wei", "https://weiyx16.github.io/")
    , ("Yevgen Chebotar", "https://dblp.org/pid/01/11424")
    , ("Walter R. Boot", "https://www.walterboot.net/")
    , ("Wade H. Berrettini", "https://www.med.upenn.edu/apps/faculty/index.php/g275/p17572")
    , ("Vikas Raunak", "https://vyraun.github.io/")
    , ("V. P. Roychowdhury", "https://www.samueli.ucla.edu/people/vwani-roychowdhury/")
    , ("V. M. Steen", "https://www.uib.no/en/find-employees/Vidar.M.Steen")
    , ("Tonya White", "https://irp.nih.gov/pi/tonya-white")
    , ("Tal Yarkoni", "https://talyarkoni.org/")
    , ("Sarah E. Hunt", "https://www.ebi.ac.uk/people/person/sarah-hunt/")
    , ("Sandra Meier", "https://medicine.dal.ca/departments/department-sites/psychiatry/our-people/faculty/sandra-meier.html")
    , ("Ryan Greenblatt", "https://www.lesswrong.com/users/ryan_greenblatt")
    , ("Ron Berman", "https://www.ron-berman.com/")
    , ("Robert F. Kushner", "https://drrobertkushner.com/")
    , ("René Mõttus", "https://edwebprofiles.ed.ac.uk/profile/rene-mottus")
    , ("Rauli Svento", "https://www.oulu.fi/en/researchers/rauli-svento")
    , ("Ranjay Krishna", "https://ranjaykrishna.com/")
    , ("Ramana Kumar", "https://www.lesswrong.com/users/ramana-kumar")
    , ("Pliny the Liberator", "https://x.com/elder_plinius")
    , ("Petter Johansson", "https://www.fil.lu.se/person/PetterJohansson")
    , ("Pete Smith", "https://en.wikipedia.org/wiki/Peter_Smith_(biologist)")
    , ("Paul W. Eastwick", "https://pauleastwick.com/")
    , ("Patrick T. Ellinor", "https://www.ellinorlab.org/")
    , ("Nostalgebraist", "https://nostalgebraist.tumblr.com/")
    , ("Nikolaos Smyrnis", "https://orcid.org/0000-0002-1461-6151")
    , ("Nicholas Roberts", "https://nick11roberts.science/")
    , ("Nicholas Eriksson", "https://orcid.org/0000-0003-2031-2872")
    , ("Nicholas Bass", "https://orcid.org/0000-0002-4481-778X")
    , ("Nayeon Lee", "https://nayeon7lee.github.io/")
    , ("Morten Mattingsdal", "https://orcid.org/0000-0003-4440-0324")
    , ("Morten E. Allentoft", "https://orcid.org/0000-0003-4424-3568")
    , ("Moritz Helmstaedter", "https://brain.mpg.de/helmstaedter")
    , ("Miquel Casas", "https://orcid.org/0000-0003-3496-8522")
    , ("Minkyung Baek", "https://orcid.org/0000-0003-3414-9404")
    , ("Michele Bevilacqua", "https://mbevila.github.io/")
    , ("Michael L. Nelson", "https://www.cs.odu.edu/~mln/")
    , ("Melanie Waldenberger", "https://www.helmholtz-munich.de/en/ame/melanie-waldenberger")
    , ("Max W. Callaghan", "https://orcid.org/0000-0001-8292-8758")
    , ("Mattias Lorentzon", "https://www.gu.se/en/about/find-staff/mattiaslorentzon")
    , ("Matthias Nauck", "https://orcid.org/0000-0002-6678-7964")
    , ("Matthew L. Leavitt", "https://mleavitt.net/")
    , ("Masatoshi Ishikawa", "https://ishikawa-vision.org/members/ishikawa/ishikawa-e.html")
    , ("Martha Lewis", "https://www.uva.nl/en/profile/m.a.f.lewis")
    , ("Mark Sandler", "https://research.google/people/author2357/")
    , ("Marika Kaakinen", "https://orcid.org/0000-0002-9228-0462")
    , ("Margit Burmeister", "https://orcid.org/0000-0002-1914-2434")
    , ("Margarita Rivera", "https://orcid.org/0000-0003-4717-1045")
    , ("Marco Marelli", "https://www.unimib.it/marco-marelli")
    , ("Manaal Faruqui", "https://www.manaalfaruqui.com/")
    , ("Machel Reid", "https://machelreid.github.io/")
    , ("Luheng He", "https://luheng.github.io/")
    , ("Lucile Saulnier", "https://github.com/SaulLu")
    , ("Luca Moschella", "https://luca.moschella.dev/")
    , ("Louis Pérusse", "https://orcid.org/0000-0001-6440-9698")
    , ("Liwei Wang", "http://www.liweiwang-pku.com/")
    , ("Limin Wang", "https://wanglimin.github.io/")
    , ("Levent Sagun", "https://leventsagun.github.io/")
    , ("Laura M. Huckins", "https://medicine.yale.edu/profile/laura-huckins/")
    , ("Lars Hall", "https://www.fil.lu.se/en/person/LarsHall/")
    , ("Kory Mathewson", "https://korymathewson.com/")
    , ("Karin Leander", "https://ki.se/en/people/karin-leander")
    , ("Jérôme Hilaire", "https://orcid.org/0000-0002-9879-6339")
    , ("Justin Johnson", "https://scholar.google.com/citations?user=mS5k4CYAAAAJ")
    , ("Jose Hernandez-Orallo", "https://josephorallo.webs.upv.es/")
    , ("Jolanta Lissowska", "https://orcid.org/0000-0003-2695-5799")
    , ("Johan Sundström", "https://www.uu.se/en/contact-and-organisation/staff?query=N96-3430")
    , ("Johan S. Wind", "https://github.com/johanwind")
    , ("Jingmei Li", "https://www.a-star.edu.sg/gis/our-people/faculty-staff/members/jingmei-li")
    , ("Jianlin Su", "https://kexue.fm/")
    , ("Jianjun Liu", "https://research.a-star.edu.sg/researcher/jianjun-liu/")
    , ("Jessie R. Baldwin", "https://orcid.org/0000-0002-5703-5058")
    , ("Jessica Tyrrell", "https://orcid.org/0000-0002-9256-6065")
    , ("Jens Hartmann", "https://www.geo.uni-hamburg.de/en/geologie/personen/hartmann-jens.html")
    , ("Jennifer Tetzlaff", "https://orcid.org/0000-0003-0787-5363")
    , ("Javier de la Fuente", "https://orcid.org/0000-0001-8352-7104")
    , ("Jana V. Van Vliet-Ostaptchouk", "https://www.rug.nl/umcg/research/departments/epidemiology/staff/jana-van-vliet-ostaptchouk")
    , ("Jan C. Minx", "https://www.pik-potsdam.de/members/minx")
    , ("James S. Pankow", "https://experts.umn.edu/en/persons/b4270155-6c0a-474b-9353-9bdf3ee4f184")
    , ("Jaime Fernández Fisac", "https://saferobotics.princeton.edu/jaime")
    , ("Hong-Hee Won", "https://orcid.org/0000-0001-5719-0552")
    , ("Haowen Hou", "https://howard-hou.github.io/")
    , ("Hannah Rashkin", "https://hrashkin.github.io/")
    , ("Gordon Wetzstein", "https://stanford.edu/~gordonwz/")
    , ("Gerard de Melo", "http://gerard.demelo.org/")
    , ("Fredrick R. Schumacher", "https://orcid.org/0000-0002-3073-7463")
    , ("François Bastardot", "https://orcid.org/0000-0003-4060-0353")
    , ("Fethi Bougares", "https://aclanthology.org/people/f/fethi-bougares/")
    , ("Fernando Martínez-Plumed", "https://nandomp.github.io/")
    , ("Eric Alcaide", "https://hypnopump.github.io/")
    , ("Eirikur Agustsson", "https://research.google/people/eirikuragustsson/")
    , ("Donald J. MacIntyre", "https://edwebprofiles.ed.ac.uk/profile/dr-donald-macintyre")
    , ("Dimitrios Avramopoulos", "https://orcid.org/0000-0003-1492-9104")
    , ("Dieuwke Hupkes", "https://dieuwkehupkes.nl/")
    , ("Daniel M. Roy", "https://danroy.org/")
    , ("Daniel A. Briley", "https://psychology.illinois.edu/directory/profile/dabriley")
    , ("Da-Cheng Juan", "https://research.google/people/dachengjuan/")
    , ("Christel M. Middeldorp", "https://pure.amsterdamumc.nl/en/persons/christel-middeldorp/")
    , ("Bruna Gigante", "https://ki.se/en/people/bruna-gigante")
    , ("Benno Stein", "https://weimar.webis.de/people/stein")
    , ("Ben Poole", "https://poolio.github.io/")
    , ("Bart van Merrienboer", "https://dblp.org/pid/147/5356.html")
    , ("Arul Menezes", "https://www.microsoft.com/en-us/research/podcast/not-lost-in-translation-with-dr-arul-menezes/")
    , ("Antonio F. Pardiñas", "https://scholar.google.com/citations?user=_Dk9JfUAAAAJ")
    , ("Angelos Katharopoulos", "https://angeloskath.github.io/")
    , ("Andreas Rücklé", "https://rueckle.net/")
    , ("Andreas Geiger", "https://www.cvlibs.net/")
    , ("Andrea Baronchelli", "https://www.andreabaronchelli.com/")
    , ("Alison D. Murray", "https://abdn.elsevierpure.com/en/persons/0b3f60f8-c99a-4f50-82ec-3f896d144b9e")
    , ("Alex Lamb", "https://alexlamb62.github.io/")
    , ("Alan S. Go", "https://divisionofresearch.kaiserpermanente.org/researchers/go-alan/")
    , ("Aditi Raghunathan", "https://www.cs.cmu.edu/~aditirag/")
    , ("Zijian Wang", "https://github.com/zijwang")
    , ("Zhiting Hu", "https://zhiting.ucsd.edu/")
    , ("Zhengyan Zhang", "https://zzy14.github.io/")
    , ("Zhangyang Wang", "https://www.vita-group.space/")
    , ("Zachary Kenton", "https://zackenton.github.io/")
    , ("Yufang Hou", "https://yufanghou.github.io/")
    , ("Yu Hou", "https://houyu0930.github.io/")
    , ("Yong Jae Lee", "https://pages.cs.wisc.edu/~yongjaelee/")
    , ("Yiding Hao", "https://notaphonologist.com/")
    , ("Yangqiu Song", "https://www.cse.ust.hk/~yqsong/")
    , ("Yanchun Bao", "https://www.essex.ac.uk/people/BAOYA62709/yanchun-bao")
    , ("Yan Holtz", "https://www.yan-holtz.com/")
    , ("Yair Lakretz", "https://yairlak.github.io/")
    , ("Yadollah Yaghoobzadeh", "https://yyaghoobzadeh.github.io/")
    , ("Xipeng Qiu", "https://xpqiu.github.io/")
    , ("Xinran Zhao", "https://colinzhaoust.github.io/")
    , ("Xiaoyu Tong", "https://xiaoyuisrain.github.io/")
    , ("Xiaobing Li", "https://www.universaledition.com/en/News/Our-composer-Xiaobing-Li/")
    , ("William A. Scheftner", "https://www.rushu.rush.edu/faculty/william-scheftner-md")
    , ("Vivek Srikumar", "https://svivek.com/")
    , ("Vinay Uday Prabhu", "https://vinayprabhu.github.io/")
    , ("Vebjørn Ekroll", "https://www.uib.no/en/find-employees/vebjorn.ekroll")
    , ("Trenton Chang", "https://trentonchang.org/")
    , ("Tobias Banaschewski", "https://orcid.org/0000-0003-4595-1144")
    , ("Timofei Kornev", "https://github.com/Timmate")
    , ("Tianyu Gao", "https://gaotianyu.xyz/about/")
    , ("Ted Reichborn-Kjennerud", "https://www.med.uio.no/klinmed/english/people/aca/tedrk/")
    , ("Tao Lei", "https://taolei87.github.io/")
    , ("Sylvain Sebert", "https://www.oulu.fi/en/researchers/sylvain-sebert")
    , ("Svetlana Kiritchenko", "https://www.svkir.com/")
    , ("Suzanne L. Dickson", "https://en.wikipedia.org/wiki/Suzanne_Dickson")
    , ("Stéphane d’Ascoli", "https://sdascoli.github.io/")
    , ("Stuart M. Shieber", "https://www.eecs.harvard.edu/shieber/")
    , ("Stephane Ross", "https://www.cs.cmu.edu/~sross1/")
    , ("Stefan Lee", "https://web.engr.oregonstate.edu/~leestef/")
    , ("Stefan Divic", "https://orcid.org/0000-0002-7227-1534")
    , ("Sriharsha Hatwar", "https://github.com/Sriharsha-hatwar")
    , ("Simran Arora", "https://arorasimran.com/")
    , ("Simone Melzi", "https://sites.google.com/site/melzismn/")
    , ("Simon Thormeyer", "https://github.com/SimonThormeyer")
    , ("Shima Asaadi", "https://iccl.inf.tu-dresden.de/web/Shima_Asaadi/en")
    , ("Shengding Hu", "https://shengdinghu.github.io/")
    , ("Shashank Srivastava", "https://ssriva.com/")
    , ("Sharon Zhou", "https://www.coursera.org/instructor/sharon-zhou")
    , ("Sebastian Schuster", "https://sebschu.github.io/")
    , ("Sebastian Lundström", "https://www.gu.se/en/gnc/sebastian-lundstrom")
    , ("Scott M. Williams", "https://case.edu/medicine/pqhs/about/people/primary-faculty/scott-williams")
    , ("Samuel Gruetter", "https://samuelgruetter.net/")
    , ("Saif M. Mohammad", "https://saifmohammad.com/")
    , ("Rui-Jie Zhu", "https://ruijie-zhu.github.io/")
    , ("Rosa Cheesman", "https://www.sv.uio.no/psi/english/people/academic/rosacg/index.html")
    , ("Riku Arakawa", "https://rikuarakawa.com/")
    , ("Rameen Abdal", "https://rameenabdal.github.io/")
    , ("Qiaozhu Mei", "http://www-personal.umich.edu/~qmei/")
    , ("Pouya Pezeshkpour", "https://pouyapez.github.io/")
    , ("Piotr Miłkowski", "https://orcid.org/0000-0001-5201-0364")
    , ("Phu Mon Htut", "https://aclanthology.org/people/phu-mon-htut/")
    , ("Philip Bachman", "https://github.com/Philip-Bachman")
    , ("Peter Eckersley", "https://en.wikipedia.org/wiki/Peter_Eckersley_(computer_scientist)")
    , ("Peiyuan Liao", "https://liaopeiyuan.com/")
    , ("Peiyi Wang", "https://aclanthology.org/people/peiyi-wang/")
    , ("Paul Pu Liang", "https://pliang279.github.io/")
    , ("Paul I. W. de Bakker", "https://en.wikipedia.org/wiki/Paul_de_Bakker")
    , ("Pascal Bovet", "https://orcid.org/0000-0002-0242-4259")
    , ("Pablo Antonio Moreno Casares", "https://pabloamc.github.io/")
    , ("Oscar H. Franco", "https://orcid.org/0000-0002-4606-4929")
    , ("Omar Elbaghdadi", "https://github.com/omarelb")
    , ("Oddgeir L. Holmen", "https://www.ntnu.edu/employees/oddgeir.lingaas.holmen")
    , ("Nisan Stiennon", "https://futureoflife.org/person/nisan-stiennon/")
    , ("Nick Doiron", "https://github.com/mapmeld")
    , ("Nick Cammarata", "https://x.com/nickcammarata")
    , ("Nicholas D. Hastie", "https://en.wikipedia.org/wiki/Nicholas_Hastie")
    , ("Neil Charness", "https://isl.fsu.edu/node/2466")
    , ("Nathan K. LeBrasseur", "https://orcid.org/0000-0002-2002-0418")
    , ("Nathan Chi", "https://aclanthology.org/people/nathan-andrew-chi/")
    , ("Narisu Narisu", "https://orcid.org/0000-0002-8483-1156")
    , ("Nakul Verma", "https://www.cs.columbia.edu/~verma/")
    , ("Mátyás Schubert", "https://matyasch.github.io/")
    , ("Mukund Varma T", "https://mukundvarmat.github.io/")
    , ("Mozhdeh Gheini", "https://aclanthology.org/people/mozhdeh-gheini/")
    , ("Mimee Xu", "https://mimee.xyz/")
    , ("Mika Kivimaki", "https://en.wikipedia.org/wiki/Mika_Kivim%C3%A4ki")
    , ("Michał Swędrowski", "https://orcid.org/0000-0001-8029-6582")
    , ("Michael Strube", "https://www.h-its.org/people/prof-dr-michael-strube/")
    , ("Michael Ivanitskiy", "https://miv.name/")
    , ("Michael E. Weale", "https://hstalks.com/expert/2926/dr-mike-weale/")
    , ("Melissa J. Green", "https://research.unsw.edu.au/people/professor-melissa-jayne-green")
    , ("Matthias Hagen", "https://www.fmi.uni-jena.de/en/4620/matthias-hagen")
    , ("Matthew W. Hoffman", "https://mwhoffman.com/")
    , ("Mark Walker", "https://www.ncl.ac.uk/medical-sciences/people/profile/markwalker.html")
    , ("Mark A. Sarzynski", "https://sc.edu/study/colleges_schools/public_health/faculty-staff/sarzynski_mark.php")
    , ("Mario Giulianelli", "https://glnmario.github.io/")
    , ("Maartje ter Hoeve", "https://maartjeth.github.io/")
    , ("Liming Liang", "https://www.hsph.harvard.edu/profile/liming-liang/")
    , ("Leandro von Werra", "https://github.com/lvwerra")
    , ("Kurt Shuster", "https://github.com/klshuster")
    , ("Kumar Shridhar", "https://kumar-shridhar.github.io/")
    , ("Konstantin Shakhbazov", "https://github.com/kn3in")
    , ("Kelly Cho", "https://orcid.org/0000-0003-1727-7076")
    , ("Kaustubh D. Dhole", "https://kaustubhdhole.github.io/")
    , ("Katja Markert", "https://www.cl.uni-heidelberg.de/~markert/")
    , ("Katie L. McMahon", "https://staff.qut.edu.au/staff/k21.mcmahon")
    , ("Karl Krauth", "http://www.karlk.net/")
    , ("Kamil Kanclerz", "https://ai.pwr.edu.pl/en/people/kamil-kanclerz")
    , ("Justin M. Rao", "https://gbkcollective.com/team-profiles/justinmrao")
    , ("Juliette M. Harris", "https://theconversation.com/profiles/juliette-harris-160631")
    , ("Juan Carlos Niebles", "https://www.niebles.net/")
    , ("Joseph K. Pickrell", "https://github.com/joepickrell")
    , ("John U. Balis", "https://github.com/balisujohn")
    , ("John D. Rioux", "https://orcid.org/0000-0001-7560-8326")
    , ("Johannes Treutlein", "https://johannestreutlein.com/")
    , ("Johannes Smit", "https://orcid.org/0000-0002-2062-8378")
    , ("Joe Marshall", "https://funcall.blogspot.com/")
    , ("Jifeng Dai", "https://jifengdai.org/")
    , ("Jiacheng Xu", "https://jiacheng-xu.github.io/")
    , ("Jesujoba Alabi", "https://ajesujoba.github.io/")
    , ("Jessica E. Salvatore", "https://sites.rutgers.edu/jessica-salvatore/")
    , ("Jens Hjerling-Leffler", "https://ki.se/en/people/jens-hjerling-leffler")
    , ("Jekaterina Novikova", "https://jeknov.github.io/")
    , ("Jason M. Tangen", "https://about.uq.edu.au/experts/1629")
    , ("Jan Kocoń", "https://ai.pwr.edu.pl/en/people/jan-kocon")
    , ("Jan Brauner", "https://orcid.org/0000-0002-1588-5724")
    , ("Jamie Ryan Kiros", "https://github.com/ryankiros")
    , ("James B. Simon", "https://jamiesimon.io/")
    , ("Jakob Bellman", "https://orcid.org/0000-0002-9616-3407")
    , ("Jacob Devlin", "https://aclanthology.org/people/jacob-devlin/")
    , ("Jaap Jumelet", "https://jumelet.ai/")
    , ("Iona Y. Millwood", "https://www.ndph.ox.ac.uk/team/iona-millwood")
    , ("Iddo Drori", "https://www.cs.columbia.edu/~idrori/")
    , ("Hugh Mee Wong", "https://hughmee.nl/")
    , ("Hristos Doucouliagos", "https://www.deakin.edu.au/about-deakin/people/chris-doucouliagos")
    , ("Hiromu Yakura", "https://www.mpib-berlin.mpg.de/person/hiromu-yakura/367762")
    , ("Hester M. den Ruijter", "https://research.umcutrecht.nl/researchers/hester-den-ruijter/")
    , ("Henry Shevlin", "https://henryshevlin.com/about-me/")
    , ("Henrik Karlsson", "https://www.henrikkarlsson.xyz/about")
    , ("Hanxiao Liu", "https://quark0.github.io/")
    , ("Hans J. Grabe", "https://www.dzne.de/en/research/research-areas/clinical-research/research-groups/grabe/curriculum-vitae/")
    , ("Haley A. Vlach", "https://edpsych.education.wisc.edu/fac-staff/vlach-haley/")
    , ("Guokun Lai", "https://github.com/laiguokun")
    , ("Gu Zhu", "https://orcid.org/0000-0002-5691-1917")
    , ("Greig I. de Zubicaray", "https://orcid.org/0000-0003-4506-0579")
    , ("Gregor Betz", "https://www.gregorbetz.de/")
    , ("Gregor Bachmann", "https://gregorbachmann.github.io/")
    , ("Gonzalo Jaimovitch-López", "https://orcid.org/0000-0002-5887-8313")
    , ("Genta Indra Winata", "https://gentawinata.com/")
    , ("Felix A. Wichmann", "https://orcid.org/0000-0002-2592-634X")
    , ("Fabio Viola", "https://orcid.org/0000-0002-6810-7838")
    , ("Evaristus A. Nwulia", "https://orcid.org/0000-0003-3492-882X")
    , ("Evangelos Evangelou", "https://orcid.org/0000-0002-5488-2999")
    , ("Ethan Jerzak", "https://www.ethanjerzak.com/")
    , ("Ethan A. Chi", "https://ethanachi.com/")
    , ("Esteban Real", "https://www.estebanreal.com/")
    , ("Erkut Erdem", "https://web.cs.hacettepe.edu.tr/~erkut/")
    , ("Han Zhang#Google", "https://sites.google.com/view/hanzhang")
    , ("Wei Xu#Toronto", "https://www.dlsph.utoronto.ca/faculty-profile/xu-wei/")
    , ("Hao Cheng#UCDavis", "https://qtl.rocks/")
    , ("Hao Cheng#Microsoft", "https://sites.google.com/site/hcheng2site")
    , ("Andrew Dai#Google", "https://orcid.org/0000-0002-7112-8277")
    , ("Tao Yu#HKU", "https://taoyds.github.io/")
    , ("Han Wang#DeePMD", "https://github.com/amcadmus")
    , ("Yang Liu#Microsoft", "https://nlp-yang.github.io/")
    , ("Yang Liu#Tsinghua", "https://nlp.csai.tsinghua.edu.cn/~ly/")
    , ("Xin Wang#Berkeley", "https://xinw.ai/")
    , ("Xin Wang#NII", "https://tonywangx.github.io/")
    , ("Daniel Freeman#psychology", "https://en.wikipedia.org/wiki/Daniel_Freeman_(psychologist)")
    , ("Michael Lynch#geneticist", "https://en.wikipedia.org/wiki/Michael_Lynch_(geneticist)")
    , ("Michael Lynch#software", "https://mtlynch.io/")
    , ("Hang Zhou#Yale", "https://medicine.yale.edu/profile/hang-zhou/")
    , ("Yi Zhang#Microsoft", "https://yi-zhang.me/")
    , ("Yi Zhang#biochemist", "https://en.wikipedia.org/wiki/Yi_Zhang_(biochemist)")
    , ("Chunyu Liu#psychiatry", "https://orcid.org/0000-0002-5986-4415")
    , ("Chunyu Liu#BU", "https://www.bu.edu/sph/profile/chunyu-liu/")
    , ("Yue Cao#vision", "http://yue-cao.me/")
    , ("Wei Zhou#genetics", "https://orcid.org/0000-0001-7719-0859")
    , ("Ting Chen#Google", "https://scholar.google.com/citations?user=KoXUMbsAAAAJ")
    , ("Fan Yang#CMU", "https://www.cs.cmu.edu/~fanyang1/")
    , ("Fan Yang#psychology", "https://psychology.uchicago.edu/directory/fan-yang")
    , ("Fan Yang#MSRA", "https://fanyangcs.github.io/")
    , ("Bing Xu#ML", "https://github.com/antinucleon")
    , ("Xin Liu#Google-Health", "https://xliucs.github.io/")
    , ("Xiang Li#StonyBrook", "https://scholar.google.com/citations?user=qkyC7KQAAAAJ")
    , ("Wei Liu#Tencent", "https://sites.google.com/view/cuweiliu")
    , ("Lei Zhang#PolyU", "https://www4.comp.polyu.edu.hk/~cslzhang/")
    , ("Lei Zhang#neuroscience", "https://lei-zhang.net/")
    , ("Lei Zhang#IDEA", "https://www.leizhang.org/")
    , ("Kevin Lin#Microsoft", "https://sites.google.com/site/kevinlin311tw/")
    , ("Jing Zhang#UTSW", "https://orcid.org/0000-0003-4190-3065")
    , ("Jin Yu#genetics", "https://scholar.google.com/citations?user=DWCcN2IAAAAJ")
    , ("Jian Zhang#Stanford", "https://cs.stanford.edu/~zjian/")
    , ("Hao Zhang#UCSD", "https://haozhang.ai/")
    , ("Hao Zhang#HKUST", "https://scholar.google.com/citations?user=9akH-n8AAAAJ")
    , ("Ashish Kumar#genetics", "https://orcid.org/0000-0002-7075-5930")
    , ("Yu Wang#Tsinghua", "https://nicsefc.ee.tsinghua.edu.cn/people/YuWang")
    , ("Young Jin Kim#genetics", "https://orcid.org/0000-0002-4132-4437")
    , ("Wei Zhao#Michigan", "https://orcid.org/0000-0001-7388-0692")
    , ("Wei Zhao#Penn", "https://orcid.org/0000-0002-8301-9297")
    , ("Weihua Zhang", "https://profiles.imperial.ac.uk/weihua.zhang")
    , ("Valur Emilsson", "https://scholar.google.com/citations?user=GNlSCo0AAAAJ")
    , ("Tao Qin", "https://www.microsoft.com/en-us/research/people/taoqin/")
    , ("Young Jin Kim#Microsoft", "https://orcid.org/0000-0003-2976-3047")
    , ("Wen Li#vision", "https://wenli-vision.github.io/")
    , ("Akshat Agarwal#RL", "https://agakshat.com/")
    , ("Yi Zhu#Amazon", "https://bryanyzhu.github.io/")
    , ("Xintao Wang#vision", "https://xinntao.github.io/")
    , ("Xintao Wang#Fudan", "https://neph0s.github.io/")
    , ("Xin Li#acne-GWAS", "https://orcid.org/0000-0002-0135-8800")
    , ("Tao Xu#GAN", "https://sites.google.com/view/taoxu")
    , ("Qiang Fu#SLU", "https://orcid.org/0000-0001-8259-8824")
    , ("Peng Lin#memristor", "https://orcid.org/0000-0002-0679-8063")
    , ("Johan Bjorksten", "/doc/longevity/johan-bjorksten/index")
    , ("Caroline S. Fox", "https://professional.heart.org/en/professional-membership/awards-and-lectures/lectures/council-named-lecturers/2026-council-named-lecturers/2026-ancel-keys-memorial-lecturer")
    , ("Wieland Brendel", "https://is.mpg.de/person/wieland-brendel")
    , ("Chitta Baral", "https://search.asu.edu/profile/231973")
    , ("Anjali K. Henders", "https://orcid.org/0000-0003-3672-1451")
    , ("Sanjeev Khudanpur", "https://engineering.jhu.edu/ece/faculty/sanjeev-khudanpur/")
    , ("Lachlan T. Strike", "https://scholar.google.com/citations?user=7R80j-gAAAAJ")
    , ("Gérard Waeber", "https://www.chuv.ch/fr/medecine-interne/mia-home/recherche/notre-equipe/prof-gerard-waeber")
    , ("Elena Tremoli", "https://air.unimi.it/cris/rp/rp22946")
    , ("Chao Tian", "https://blog.23andme.com/articles/a-conversation-with-23andme-researcher-chao-tian")
    , ("Berber Jin", "https://x.com/berber_jin1")
    , ("Anuj Goel", "https://www.rdm.ox.ac.uk/people/anuj-goel")
    , ("Anil K. Malhotra", "https://einsteinmed.edu/faculty/353/anil-malhotra")
    , ("Alex S. F. Doney", "https://www.dundee.ac.uk/people/alexander-doney")
    , ("Vilmantas Giedraitis", "https://www.katalog.uu.se/empInfo?id=N3-691")
    , ("Steve E. Humphries", "https://orcid.org/0000-0002-8221-6547")
    , ("Sang Hong Lee", "https://sites.google.com/view/s-hong-lee-homepage/home")
    , ("Karl-Heinz Jöckel", "https://www.ae-info.org/ae/Member/J%C3%B6ckel_Karl-Heinz")
    , ("Eleonora Porcu", "https://wp.unil.ch/sgg/eleonora-porcu/")
    , ("Barbara Thorand", "https://www.helmholtz-munich.de/en/epi/barbara-thorand")
    , ("Anke R. Hammerschlag", "https://orcid.org/0000-0003-4847-4814")
    , ("Yuanzhi Li", "https://scholar.google.com/citations?user=aHtfItQAAAAJ")
    , ("Xiangru Tang", "https://scholar.google.com/citations?user=gGcRkpYAAAAJ")
    , ("Torben Hansen", "https://researchprofiles.ku.dk/en/persons/torben-hansen")
    , ("Tommaso Furlanello", "https://scholar.google.com/citations?user=sYixPw8AAAAJ")
    , ("Stephanie Le Hellard", "https://www.uib.no/en/find-employees/stephanie.le-hellard")
    , ("Sita H. Vermeulen", "https://www.radboudumc.nl/personen/sita-vermeulen")
    , ("Ross M. Fraser", "https://orcid.org/0000-0003-0488-2592")
    , ("Rif A. Saurous", "https://metr.org/team/rif-a-saurous/")
    , ("Paul F. O’Reilly", "https://labs.icahn.mssm.edu/oreillylab/")
    , ("Mina K. Chung", "https://providers.clevelandclinic.org/provider/mina-chung/4268291")
    , ("Mark W. Lipsey", "https://ies.ed.gov/about/external-person/mark-lipsey")
    , ("Leena Kinnunen", "https://orcid.org/0000-0001-8739-4812")
    , ("Jennifer R. Harris", "https://law.ox.ac.uk/people/jennifer-harris")
    , ("Futao Zhang", "https://orcid.org/0000-0002-6043-1756")
    , ("Christopher J. Groves", "https://rdm.ox.ac.uk/people/chris-groves")
    , ("Ambrose Slone", "https://research.google/people/107782/")
    , ("Tsegaselassie Workalemahu", "https://medicine.utah.edu/faculty/tsegaselassie-workalemahu")
    , ("Seppo Koskinen", "https://orcid.org/0000-0003-1572-1735")
    , ("Ruoming Pang", "https://dblp.org/pid/32/2940")
    , ("Robin W. M. Vernooij", "https://research.umcutrecht.nl/researchers/robin-vernooij/")
    , ("Qingqin S. Li", "https://orcid.org/0000-0003-4182-4535")
    , ("Pablo Alonso-Coello", "https://scholar.google.com/citations?user=DiuBAPIAAAAJ")
    , ("Norman Klopp", "https://www.mhh.de/en/institute-zentren-forschungseinrichtungen/hannover-unified-biobank-hub/about-us/hub-team")
    , ("Mi Ah Han", "https://orcid.org/0000-0003-1213-6952")
    , ("Marta Ribasés", "https://vhir.vallhebron.com/en/professionals/marta-ribases-haro")
    , ("Malgorzata M. Bala", "https://orcid.org/0000-0003-1978-7264")
    , ("Lori L. Bonnycastle", "https://orcid.org/0000-0003-0663-3944")
    , ("Jonathan P. Tyrer", "https://crukcambridgecentre.org.uk/user/7431")
    , ("John Miller", "https://github.com/millerjohnp")
    , ("Harshit Pandey", "https://scholar.google.com/citations?user=BPIs78gAAAAJ")
    , ("Gargi Ghosh", "https://dblp.uni-trier.de/pid/218/6685.html")
    , ("Fazil Aliev", "https://arc.vcu.edu/researchers/fazil-aliev-phd/")
    , ("Elizabeth Dwoskin", "https://www.washingtonpost.com/people/elizabeth-dwoskin/")
    , ("Dan E. Arking", "https://profiles.hopkinsmedicine.org/provider/dan-arking/2777234")
    , ("André Scherag", "https://mscj.uni-jena.de/?p=341")
    , ("Anders Andreassen", "https://research.google/people/andersandreassen/")
    , ("Wei Zheng", "https://www.vumc.org/global-health/person/wei-zheng-md-phd-mph")
    , ("Wayne Xin Zhao", "https://gsai.ruc.edu.cn/english/waynexinzhao")
    , ("Michael Zeng", "https://www.microsoft.com/en-us/research/people/nzeng/")
    , ("Maggie C. Y. Ng", "https://medsites.vumc.org/vanderbiltgeneticsinstitute/person/chor-yin-maggie-ng-phd")
    , ("Lu Yuan", "https://www.alphaxiv.org/@lu-yuan")
    , ("Emmi Tikkanen", "https://orcid.org/0000-0003-1634-4134")
    , ("Edward Ludlow", "https://bloombergmedia.com/talent/?p=1195")
    , ("Christopher R. Gignoux", "https://som.cuanschutz.edu/Profiles/Faculty/Profile/25436")
    , ("Bamidele O. Tayo", "https://www.luc.edu/parkinson/ourpeople/facultystaffprofiles/bamideletayofaculty.shtml")
    , ("Andrew N. Phillips", "https://acmedsci.ac.uk/fellows-and-community/fellows-directory/andrew-nicholas-phillips")
    , ("Yuxiong He", "https://www.snowflake.com/blog/authors/yuxiong-he/")
    , ("Uri Shaham", "https://dblp.org/pid/53/5153-2")
    , ("Thomas Hubert", "https://www.chessprogramming.org/Thomas_Hubert")
    , ("Terrence Forrester", "https://www.uwi.edu/sodeco/node/271")
    , ("Tarjinder Singh", "https://www.vagelos.columbia.edu/profile/tarjinder-singh-phd")
    , ("Tamara Tchkonia", "https://www.elsevier.com/events/conferences/people/tamar-tchkonia")
    , ("Steven C. Hunt", "https://hamad.qa/EN/All-Events/3QIMC-2016/speakers-a/Pages/Steven-C-Hunt.aspx")
    , ("Stephen B. Kritchevsky", "https://school.wakehealth.edu/faculty/k/stephen-kritchevsky")
    , ("Stephan J. L. Bakker", "https://www.rug.nl/staff/s.j.l.bakker/")
    , ("Shyam Upadhyay", "http://shyamupa.com/")
    , ("Rhythm Garg", "https://rhythmgarg.com/")
    , ("Regina El Dib", "https://orcid.org/0000-0002-4081-803X")
    , ("Omeed Maghzian", "https://omeed-maghzian.github.io/")
    , ("Oliver Zhang", "https://github.com/oliverzhang42")
    , ("Meghan Zacher", "https://vivo.brown.edu/display/mzacher")
    , ("Koichi Matsuda", "https://www.k.u-tokyo.ac.jp/en/gsfs/faculty/koichi_matsuda/")
    , ("6ixxtar", "https://x.com/6ixxtar")
    , ("Apocalypse Cage", "https://x.com/ApocalypseCage")
    , ("SwingAstronaut", "https://x.com/AstronautSwing")
    , ("DibzNr", "https://x.com/DibzNr")
    , ("Disco Central Banker", "https://x.com/Discobanker")
    , ("Elon Alerts", "https://x.com/KardashevX")
    , ("GovernorAnne", "https://x.com/GovernorAnne")
    , ("Jane-Alexandra Krehbiel", "https://x.com/KrehbielAuthor")
    , ("Pete Sise", "https://x.com/SisePete")
    , ("Sullivan Augustine", "https://x.com/SullyAugustine")
    , ("TommyApples80", "https://x.com/TommyApples80")
    , ("TomBytedani", "https://x.com/TrueTrollish")
    , ("WelcomeToMyMemePage", "https://x.com/WTMMP")
    , ("WindingNumber", "https://x.com/WindingNumber")
    , ("alexandre_36000", "https://x.com/alexandre_36000")
    , ("Robert Miller#bertcmiller", "https://x.com/bertcmiller")
    , ("Timothy Rice#darthtimothy", "https://x.com/darthtimothy")
    , ("dismantlemars", "https://x.com/dismantlemars")
    , ("SavannahFaerie", "https://x.com/doodlefrog")
    , ("David Rose#drose101", "https://x.com/drose101")
    , ("felps_bra", "https://x.com/felps_bra")
    , ("focusfronting", "https://x.com/focusfronting")
    , ("futuristfrog", "https://x.com/futuristfrog")
    , ("Jonas Wiedermann-Möller", "https://x.com/j0wimo")
    , ("legit_rumors", "https://x.com/legit_rumors")
    , ("owen cyclops", "https://x.com/owenbroadcast")
    , ("promptengineer", "https://x.com/promptengineer")
    , ("realityarb", "https://x.com/realityarb")
    , ("Romeo Cabrera Arévalo", "https://x.com/romcabrera")
    , ("sakun135", "https://x.com/sakun135")
    , ("sandrone", "https://x.com/kosenjuu")
    , ("Stas Volkov", "https://x.com/stasyuha")
    , ("tigran_iii", "https://x.com/tigran3rd")
    , ("Vincent Zhong#vincentzed_cuda", "https://x.com/vincentzed_cuda")
    , ("xbofh", "https://x.com/xbofh")
    , ("yanme", "https://x.com/wbyanme")
    , ("Helen R. Warren", "https://www.qmul.ac.uk/whri/people/academic-staff/items/warrenhelen.php")
    , ("Greg Wayne", "https://dblp.uni-trier.de/pers/hj92/w/Wayne:Greg")
    , ("Giambattista Parascandolo", "https://sites.google.com/view/giambattista-parascandolo/home")
    , ("Frida Renström", "https://lup.lub.lu.se/search/person/med-frm")
    , ("Emmanuel Kahembwe", "https://dblp.org/pid/206/6305")
    , ("David J. Stott", "https://www.gla.ac.uk/schools/cardiovascularmetabolic/staff/index.html/staffcontact/person/4fddede08491")
    , ("Arthur Szlam", "https://dblp.org/pid/22/6733")
    , ("Angelo Tremblay", "https://fr.wikipedia.org/wiki/Angelo_Tremblay")
    , ("Andrew J. Schork", "https://carta.anthropogeny.org/users/andrew-schork")
    , ("Alex Hatzimanolis", "https://loop.frontiersin.org/people/495018")
    , ("Yuanzhong Xu", "https://sites.google.com/view/yxu/experience")
    , ("Yichi Yang", "https://github.com/yichi-yang")
    , ("Wout Vossen", "https://vossenwout.github.io/")
    , ("Weihua Guan", "https://experts.umn.edu/en/persons/weihua-guan/")
    , ("Victoria Nyamai", "https://victorianyamai.co.ke/")
    , ("Tuomo Rankinen", "https://labs.pbrc.edu/humangenomics/members.htm")
    , ("Titus Tunduny", "https://github.com/ttunduny")
    , ("Tianle Wang", "https://mikezaletel.github.io/zaletelgroupwebsite/members/wang")
    , ("Thomas Phan", "https://dblp.dagstuhl.de/pid/74/5955.html")
    , ("Steven A. Lubitz", "https://www.massgeneral.org/doctors/19068/Steven-Lubitz")
    , ("Soo-Hwan Lee", "https://soo-hwanlee.github.io/")
    , ("Sneha Priscilla Makini", "https://snehapriscilla.com/")
    , ("Shadi Hamdan", "https://dblp.org/pid/329/6160.html")
    , ("Sarik Ghazarian", "https://isi.edu/directory/sarik")
    , ("Sanghyun Han", "https://github.com/jjangsangy")
    , ("Samuel E. Jones", "https://orcid.org/0000-0003-0153-922X")
    , ("Sajant Anand", "https://mikezaletel.github.io/zaletelgroupwebsite/members/anand")
    , ("Seungjae Ryan Lee", "https://www.endtoend.ai/")
    , ("Shyamolima Debnath", "https://github.com/shammied")
    , ("Ryan Chi", "https://dblp.org/pid/297/8825.html")
    , ("Rowan Jacobs", "https://github.com/rowanjacobs")
    , ("Roman Sitelew", "https://scholar.google.com/citations?user=yCOl43MAAAAJ")
    , ("Rohan Sikand", "https://rosikand.github.io/")
    , ("Robert M. Bilder", "https://healthy.ucla.edu/person/robert-m-bilder-ph-d-abpp-cn")
    , ("Richard Barnes", "https://richard.science/")
    , ("Rich Caruana", "https://www.microsoft.com/en-us/research/people/rcaruana/")
    , ("Rasmus Munksgaard", "https://vbn.aau.dk/en/persons/rasmus-munksgaard/")
    , ("Ramón Risco Delgado", "https://prisma.us.es/investigador/3556")
    , ("Rachel Etta Rudolph", "https://sites.google.com/view/rachelettarudolph")
    , ("Rabin Banjade", "https://aclanthology.org/people/rabin-banjade/")
    , ("Quin F. Curtis", "https://psychology.wvu.edu/about/history/west-virginia-university-s-first-psychologists")
    , ("Priti Oli", "https://pritioli.github.io/")
    , ("Pengfei Liu", "https://en.zhiyuan.sjtu.edu.cn/en/faculty/928/detail")
    , ("Nuan Wen", "https://aclanthology.org/people/nuan-wen/")
    , ("Niveditha S. Iyer", "https://aclanthology.org/people/niveditha-iyer/")
    , ("Niklas Deckers", "https://niklasdeckers.github.io/")
    , ("Moin Aminnaseri", "https://aclanthology.org/people/moin-aminnaseri")
    , ("Medina Orduna Baitemirova", "https://knight-hennessy.stanford.edu/people/misha-baitemirova")
    , ("Matthew Flickinger", "https://education.rstudio.com/trainers/people/flickinger+matthew/")
    , ("Mark J. Adams", "https://www.ed.ac.uk/profile/dr-mark-james-adams")
    , ("Marja-Liisa Lokki", "https://www.helsinki.fi/en/researchgroups/coronary-disease/people")
    , ("Marie Tolkiehn", "https://sites.google.com/view/tolkiehn/about")
    , ("Marianne Giørtz Pedersen", "https://www.au.dk/en/mgp.ncrr@au.dk/")
    , ("Marian Beekman", "https://www.lumc.nl/en/afdelingen/biomedical-data-sciences/m-beekman/")
    , ("Mariaelisa Graff", "https://www.cpc.unc.edu/people/fellows/misa-graff/")
    , ("María José Ramírez-Quintana", "https://www.upv.es/ficha-personal/mjramire")
    , ("Marcus Dörr", "https://esc365.escardio.org/person/4827")
    , ("Marco P. Boks", "https://research.umcutrecht.nl/researchers/boks/")
    , ("Marco Maru", "https://dblp.uni-trier.de/pid/254/8144.html")
    , ("Marco Baturan", "https://github.com/marcobaturan")
    , ("Manolis Kogevinas", "https://www.isglobal.org/en/our-team/-/profiles/6202")
    , ("Lütfi Kerem Şenel", "https://aclanthology.org/people/lutfi-kerem-senel")
    , ("Luis Oliveros Colón", "https://github.com/LuisOlCo")
    , ("Linda S. Adair", "https://www.cpc.unc.edu/people/fellows/linda-s-adair/")
    , ("Lidia Contreras-Ochando", "https://lidiaconia.com/")
    , ("Leslie N. Smith", "https://mlconf.com/speakers/dr-leslie-smith/")
    , ("Kristin L. Young", "https://sph.unc.edu/?p=244028")
    , ("Kristen Chiafullo", "https://research.google/people/108017/")
    , ("Kevin S. O’Connell", "https://www.med.uio.no/klinmed/english/people/aca/kevino/index.html")
    , ("Josh Merel", "https://scholar.google.com/citations?user=K4OcFXUAAAAJ")
    , ("John F. Peden", "https://codonw.sourceforge.net/")
    , ("Ivar Reinvang", "https://www.wikidata.org/wiki/Q65557290")
    , ("Hongming Zhang", "https://panda0881.github.io/Hongming_Homepage")
    , ("Giulio Biroli", "https://www.lpens.ens.psl.eu/giulio-biroli/")
    , ("Giorgio Mariani", "https://phd.uniroma1.it/web/GIORGIO-MARIANI_nT1618563_.aspx")
    , ("Gaurav Bhatia", "https://news.mit.edu/2014/keeping-it-simple-bioinformatician")
    , ("Ethan Kim", "https://ethankim00.github.io/")
    , ("Esteban Jódar", "https://www.quironsalud.com/es/cuadro-medico/jose-esteban-jodar-gimeno")
    , ("Erin B. Ware", "https://src.isr.umich.edu/people/erin-ware/")
    , ("Elizabeth Donoway", "https://orcid.org/0000-0002-5349-6682")
    , ("Ele Ferrannini", "https://orcid.org/0000-0002-1384-1584")
    , ("Ekaterina Shutova", "https://www.illc.uva.nl/People/person/4815/Dr-E-V-Shutova")
    , ("Eirini Marouli", "https://www.qmul.ac.uk/whri/people/academic-staff/items/maroulieirini.php")
    , ("E. Warwick Daw", "https://icts.wustl.edu/people/e-warwick-daw-phd/")
    , ("Dynomight", "https://dynomight.net/")
    , ("Dimitri Coelho Mollo", "https://www.umu.se/en/staff/dimitri-mollo/")
    , ("Diganta Misra", "https://digantamisra98.github.io/")
    , ("Derek Chen", "https://derekchen14.github.io/about/")
    , ("Deniz Yuret", "https://www.denizyuret.com/")
    , ("Denis Kleyko", "https://oru.se/english/employee/denis_kleyko")
    , ("Denis Emelin", "https://demelin.github.io/")
    , ("David R. Van Wagoner", "https://www.lerner.ccf.org/cardiovascular-metabolic/van-wagoner")
    , ("David L. Corcoran", "https://www.med.unc.edu/genetics/directory/david-corcoran-phd")
    , ("Daniel S. Evans", "https://sfcc.ucsf.edu/node/366")
    , ("César Ferri Ramírez", "https://personales.upv.es/ceferra/")
    , ("Cristina Garbacea", "https://dblp.org/pid/150/5069.html")
    , ("Craig E. Pennell", "https://www.newcastle.edu.au/news/profile?id=Craig-Pennell")
    , ("Clemencia Siro", "https://www.uva.nl/en/profile/s/i/c.n.siro/c.n.siro.html")
    , ("Claudia Schurmann", "https://orcid.org/0000-0003-4158-9192")
    , ("Claude-5.1-Fable", "https://www.anthropic.com/claude-fable-and-mythos-5-1")
    , ("Christopher Oldmeadow", "https://www.newcastle.edu.au/profile/christopher-oldmeadow")
    , ("Ching-Yu Cheng", "https://medicine.nus.edu.sg/researcher/prof-cheng-ching-yu/")
    , ("Chiara Cirelli", "https://www.psychiatry.wisc.edu/staff/cirelli-chiara")
    , ("Charles Rathkopf", "https://philpeople.org/profiles/charles-rathkopf")
    , ("Chandan Singh", "https://csinva.io/")
    , ("Catherine Stinson", "https://www.queensu.ca/philosophy/people/catherine-stinson")
    , ("Cameron Palmer", "https://systemsbiology.columbia.edu/node/1139")
    , ("Cameron Diao", "https://github.com/CameronDiao")
    , ("Brooke N. Macnamara", "https://hhs.purdue.edu/directory/brooke-macnamara")
    , ("Berk Ekmekci", "https://aclanthology.org/people/berk-ekmekci/")
    , ("Behnam Hedayatnia", "https://openreview.net/profile?id=~Behnam_Hedayatnia1")
    , ("Basil Mustafa", "https://scholar.google.com/citations?user=f-CddKkAAAAJ")
    , ("Bao Sheng Loe", "https://www.psychometrics.cam.ac.uk/people/dr-aiden-loe")
    , ("B. T. Thomas Yeo", "https://sites.google.com/view/yeolab/thomas")
    , ("Ayla Karakaş", "https://ling.yale.edu/profile/ayla-karakas")
    , ("Aykut Erdem", "https://aykuterdem.github.io/")
    , ("Asher Trockman", "https://ashertrockman.com/")
    , ("Aris Baras", "https://pdsoros.org/fellows/aris-baras/")
    , ("Anu Venkatesh", "https://scholar.google.com/citations?user=EwophyQAAAAJ")
    , ("Anna Gottardi", "https://www.amazon.science/author/anna-gottardi")
    , ("Animesh Gupta", "https://animesh-007.github.io/")
    , ("Amanda Dsouza", "https://amy12xx.github.io/")
    , ("Alon Albalak", "https://alon-albalak.github.io/")
    , ("Allan Linneberg", "https://researchprofiles.ku.dk/en/persons/allan-ren%C3%A9-linneberg/")
    , ("Alireza Moayyeri", "https://www.gatescambridge.org/biography/6089/")
    , ("Alice Xiang", "https://ai.sony/people/Alice-Xiang")
    , ("Ali Tazarv", "https://iasl.ics.uci.edu/?p=16867")
    , ("Ali Safaya", "https://aclanthology.org/people/ali-safaya")
    , ("Alexis C. Edwards", "https://vipbg.vcu.edu/people/alexis-edwards/")
    , ("Alessandro Serretti", "https://sites.google.com/view/alessandroserretti")
    , ("Adam R. Brown", "https://physics.stanford.edu/people/adam-brown-0")
    , ("Adam Hampshire", "https://www.kcl.ac.uk/people/adam-hampshire")
    , ("Abubakar Abid", "https://abidlabs.github.io/")
    , ("Abu Awal Md Shoeb", "https://abushoeb.github.io/")
    , ("Aaron Isaacs", "https://carimmaastricht.nl/about/people/aaron_isaacs")
    , ("Aarohi Srivastava", "https://nlp.nd.edu/aarohi")
    , ("Andrey Gromov#ML", "https://sites.google.com/view/andreygromov")
    , ("Naina Raisinghani", "https://www.linkedin.com/in/nainaraisinghani")
    , ("Siamak Shakeri", "https://scholar.google.com/citations?user=tG6MWNgAAAAJ")
    , ("Unhee Lim", "https://www.uhcancercenter.org/lim-unhee")
    , ("Timothy Telleen-Lawton", "https://www.lesswrong.com/users/erratim")
    , ("Thibault Févry", "https://thibaultfevry.com/")
    , ("Joshua C. Bis", "https://scholar.google.com/citations?user=ZPOy7j8AAAAJ")
    , ("Edith Hofer", "https://ris.medunigraz.at/de/persons/1c43fddb-2c52-482c-9034-1bff07f387ea")
    , ("Vijay Chandrasekhar", "https://dblp.org/pid/49/5139")
    , ("Toomas Haller", "https://ut.ee/en/employee/toomas-haller")
    , ("Rebecca Roelofs", "https://scholar.google.com/citations?user=FR8zF_4AAAAJ")
    , ("Justin Gilmer", "https://github.com/jmgilmer")
    , ("Austin Herrick", "https://aherrick76.github.io/")
    , ("Omri Gottesman", "https://doximity.com/pub/omri-gottesman-md")
    , ("Martin Preisig", "https://orcid.org/0000-0001-5689-4259")
    , ("Karol Estrada", "https://scholarworks.brandeis.edu/esploro/profile/karol_estrada")
    , ("Mihir Kale", "https://huggingface.co/mihirkale")
    , ("Jana Thompson", "https://design.ncsu.edu/doctor-of-design/people/jana-thompson/")
    , ("Huanqi Cao", "https://conf.researchr.org/profile/huanqicao")
    , ("Harsh Mehta", "https://scholar.google.com/citations?user=murJPNoAAAAJ")
    , ("Abhinav Rastogi", "https://scholar.google.com/citations?user=uDrgdtwAAAAJ")
    , ("Aaron Kleinman", "https://scholar.google.com/citations?user=epkawQsAAAAJ")
    , ("Xin Jiang", "https://scholar.google.com/citations?user=DUfcez0AAAAJ")
    , ("Vaneet Lotay", "https://scholar.google.com/citations?user=vu72_G8AAAAJ")
    , ("Shauna Kravec", "https://scholar.google.com/citations?user=UxS_WtkAAAAJ")
    , ("Pamela B. Mahon", "https://brain.harvard.edu/people/pamela-mahon-2/")
    , ("Marilyn C. Cornelis", "https://www.feinberg.northwestern.edu/faculty-profiles/az/profile.html?xid=31723")
    , ("Mikhail Simkin", "https://scholar.google.com/citations?user=PW2hA9kAAAAJ")
    , ("Jeffrey Sutton", "https://en.wikipedia.org/wiki/Jeffrey_Sutton")
    , ("Raymond Kethledge", "https://en.wikipedia.org/wiki/Raymond_Kethledge")
    , ("Eric E. Murphy", "https://en.wikipedia.org/wiki/Eric_E._Murphy")
    , ("James Mellor", "https://en.wikipedia.org/wiki/James_Mellor_(judge)")
    , ("Michel Jouvet", "https://en.wikipedia.org/wiki/Michel_Jouvet")
    , ("U.\8203S. Department of Justice", "https://en.wikipedia.org/wiki/United_States_Department_of_Justice")
    , ("Leslie A. Lange", "https://www.cuanschutz.edu/graduate-programs/human-medical-genetics-and-genomics/faculty/Lange-Leslie-UCD6000583890")
    , ("Karol Gregor", "https://mlanthology.org/authors/g/gregor-karol/")
    , ("Joshua Ainslie", "https://scholar.google.com/citations?user=3zlZ6n8AAAAJ")
    , ("John B. Whitfield", "https://scholar.google.com/citations?user=cyD6mToAAAAJ")
    , ("Irene Mateo Leach", "https://www.rug.nl/staff/i.v.mateo.leach/")
    , ("Sayan Ghosh#NLP", "https://sgdgp.github.io/")
    , ("Antti-Pekka Sarin", "https://www.sciencedirect.com/author/37117860200/antti-pekka-sarin")
    , ("Sven J. van der Lee", "https://www.amsterdamumc.org/en/research/researchers/sven-van-der-lee")
    , ("Patrick Esser", "https://latent.space/wiki/patrick-esser/")
    ]

-- Skip only the automatic Wikipedia suggestion. Keep looking for other biographical links.
authorWpMismatches :: [T.Text]
authorWpMismatches = setLike
    -- The unqualified titles point to namesakes. Use the full names in the relevant bylines.
    [ "A. K. Bera", "Andrew Tang", "Sean Stevens"
    -- The papers are by researchers at NYU and BAAI. The Wikipedia articles cover chess players.
    , "Sagar Shah", "Zhao Xue"
    -- Use Ronald C. Kessler for the Harvard psychiatric epidemiologist.
    , "Ronald Kessler"
    -- The Wikipedia articles cover namesakes. The research bylines still need reliable profiles.
    , "Aditi Rao", "Ahmed Arif", "Anna Palmer", "Barbara Davis", "Bruce Berger"
    , "Chris Power", "Farhad Moshiri", "Ge Li", "Guy Fournier", "Hannah Kim"
    , "James Pinkerton", "Lisa Baird", "Marie Phillips", "May Chen", "Michael Moritz"
    , "Michelle Herman", "Peng Zhao", "Robin Young", "Samir Arora", "Sonya Williams"
    , "Thomas Warren", "Yun Wang"
    -- The Wikipedia biographies belong to namesakes. These credits still need confirmed profiles.
    , "Eric Nestler", "Harold M. Williams", "Hui Lei", "Kevin Stone", "Xiaoming Liu"
    , "Xinyu Zhang"
    -- The Wikipedia biographies are of athletes. The bylines belong to researchers or writers.
    , "Ajay Sharma", "Andrea Urrutia", "Chris Short", "Christina Kim", "Cliodhna O’Connor"
    , "Daniel Eriksson", "Emi Hasegawa", "Evan Armstrong", "Giang Nguyen", "Glenn Turner"
    , "Hannah Miller", "Jermaine Hall", "John Phan", "Jonathan Hartley", "Jørgen Møller"
    , "Kenji Kobayashi", "Kyle Gibson", "Louis Fox", "Masataka Sugimoto", "Masato Fukushima"
    , "Michael A. Taylor", "Minh Nguyen", "Neil Robertson", "Nicholas Trainor", "Nobuyuki Sato"
    , "Samantha Watson", "Sergey Melnikov", "Takashi Abe", "Takuro Yamashita", "Tom Chadwick"
    , "Yu Yamamoto"
    -- The Wikipedia biographies predate the researchers and journalists in the annotations.
    , "Agus Salim", "Alexey Kurakin", "Antonio Cano", "Asa Fitch", "Charles Beattie"
    , "Daniel Watson", "Daniel Ziegler", "David Dale", "David Rein", "Dwight Dickinson"
    , "Finn Rasmussen", "George B. Grant", "Jacob Wallace", "James Cook", "James G. Wilson"
    , "James H. Cartwright", "Jean Maillard", "Jerome Connor", "John Burden", "John Harrison"
    , "John Ledyard", "John M. Shelton", "John Marshall", "John R. White", "Josef Priller"
    , "Joseph F. Quinn", "Joseph Schmidt", "Julian Roth", "Louis Faury", "Lucy Harrison"
    , "Michael Moutoussis", "R. M. Murray", "Richard Everett", "Robert C. Thompson", "Samuel L. Smith"
    , "Tan Yu", "William Turton", "Yi Jiang", "Zachary Fisher"
    -- Wikipedia matches in public office, the arts or law instead of the relevant scholarly and journalistic work.
    , "Andrew Sparkes", "Daniel J. Carroll", "Derek Pang", "Eric Chu", "Eric Hill"
    , "Fang Liu", "Gary Greenberg", "Greg Gorman", "Hiroyuki Morita", "Jagmeet Singh"
    , "James Alexander Hamilton", "James Cross", "Jason Downer", "John Dean", "John O’Mahony"
    , "Jon Porter", "Laura Crane", "Laura Kelly", "Mark Neumann", "Philip Mansfield"
    , "Robert Maier", "Sean Mayes", "Simon Tong"
    -- Historical and occupational namesakes of the study authors.
    , "A. L. Barker", "Akhilesh Jaiswal", "Alain Pellet", "Alan Sullivan", "Alec Smith"
    , "Alejandro Pardo", "Alexander Hart", "Alexander Roberts", "Amy Price", "Ana Miranda"
    , "Andreas Brandstätter", "Andrew Berg", "Andrew Jackson", "Andrew Keller", "Andy Cox"
    , "Arne Skaug", "Arun Kumar Gupta", "Ashish Khetan", "Atsushi Takahashi", "Audrey Smith"
    , "Benjamin McMahon", "Bo Yang", "Brian Williams", "Bruce M. Cohen", "Catherine Marshall"
    , "Charles Curtis", "Charles Dickens", "Charles P. Davis", "Christian Schneider", "Christian Wirth"
    , "Christopher Koch", "Claude Gaillard", "Colleen Lawless", "Craig Ross", "Dan Liu"
    , "Daniel Hoffman", "Daniel Marcus", "Daniel O’Connell", "David Amar", "David Cameron"
    , "David Cuthbertson", "David Harker", "David Lau", "David M. Lawson", "David Ong"
    , "David Richter", "David Saxon", "David Whitney", "Denis Davydov", "Dennis Kim"
    , "Douglas Fraser", "Eileen Roberts", "Elizabeth Dunne", "Elizabeth Gaskell", "Ella Fitzgerald"
    , "Emily Mitchell", "Emily Weiss", "Eric Williams", "Erik Lindgren", "Evan Maxwell"
    , "Fan Wu", "Fernando Díaz", "Franco Lucchini", "Franz König"
    , "Fritz Cremer", "George Heald", "Gudrun Wagner", "Hannah Robinson", "Hao Zhou"
    , "Harold Schneider", "Helgi Jonsson", "Helmut Schäfer", "Henri Chabrol", "Ian Watt"
    , "Ingvar Andersson", "J. M. Robson", "James A. King", "James H. Stark", "James J. Murphy"
    , "James M. Davis", "James McCracken", "Jan van der Laan", "Jason Liang", "Javier de la Rosa"
    , "Jeffrey Jensen", "Jess Smith", "Jingjing Wang", "Joe Boyd"
    , "John Fang", "John Kemp", "John R. Kramer", "John R. Thompson", "Jonathan Browne"
    , "Jordan Anderson", "Jordi Torres", "Joseph M. Baker", "Justin Chang"
    , "Kevin Holden", "Kim Rose", "Krishnan Srinivasan", "Larry Rudolph", "Lars Gustafsson"
    , "Laura Morelli", "Lawrence S. Phillips", "Leslie Fritz"
    , "Linda Goodman", "Logan Wright", "Louise Fraser", "Lu Sheng", "Lu Xun"
    , "Ludovic Auger", "Luke Bates", "Mark A. Davis", "Mark Aldrich", "Mark S. Allen"
    , "Martin Hinton", "Martin Lucas", "Max Pfeiffer", "Mette Thomsen", "Miao Hua"
    , "Michael Crossley", "Michael Rosenblum", "Mikhail Sablin", "Mohammad Azam Khan", "Nicholas Evans"
    , "Nicholas Graham", "Nils Henriksson", "Nina Singh", "Nolan Miller", "Olav Dalgard"
    , "Omar Agha", "Patricio Saavedra", "Paul R. Jones", "Pauline Smith", "Peter Craig"
    , "Peter Straub", "Ramon Reyes", "Richard J. Shaw", "Richard Sandford"
    , "Richard W. Grant", "Robert Baldwin", "Robert C. Barber", "Robert Frank", "Robert Meier"
    , "Robert W. Brooks", "Robert Wishart", "Russell Coleman", "Sahib Singh", "Sana Amanat"
    , "Sarah Henderson", "Sergey Markov", "Sergio Guadarrama", "Steven Reich", "Susan Anderson"
    , "Thomas Braun", "Thomas E. Moore", "Thomas Paine", "Tim Byrne", "Toby Johnson"
    , "Tony Lee", "Uwe Scholz", "William Foran", "William L. Holland"
    , "Xi Wang", "Yi Ji", "Yoshio Miki", "Yu Song", "Yuan Jiang"
    , "Yuan Liang", "Yuan Xie", "Yue Wan", "Yves Bertrand", "Zhou Ren"
    , "Zong Chen"
    ]

-- Config tests: none, tested via `authorLinkDB` as a whole
authorWpLinkDB :: [T.Text]
authorWpLinkDB = setLike
    ["European Medicines Agency", "Andrew G. Gosler", "A. A. Brill", "A. Bradford Hill", "A. C. Littleton", "A. G. W. Cameron", "Russell Impagliazzo"
    ,"A. L. Sadler", "A. Murat Eren"
    ,"A. Tversky", "Aanund Hylland", "Aaron Clauset"
    ,"Aaron D. Ames", "Aaron E. Carroll"
    ,"Aaron Reeves", "Aaron Roth", "Aaron Streets"
    ,"Abeba Birhane", "Abhijit Banerjee"
    , "Abraham Flexner", "Abraham Loeb", "Abraham Palmer"
    ,"Ada Palmer", "Adam B. Jaffe", "Adam Cifu", "Adam D\8217Angelo", "Adam Frank"
    ,"Adam Gazzaley", "Adam M. Phillippy", "Adam Siepel"
    ,"Adam Tauman Kalai", "Adam Twardoch"
    ,"Adebowale Adeyemo", "Adele Eskeles Gottfried", "Adi Shamir"
    ,"Adolf Loos", "Adrian Bejan"
    ,"Adrian E. Raftery", "Adrian Furnham", "Adrian G. Barnett"
    ,"Adrian Raine", "Adrian V. S. Hill", "Adrian Zenz", "Adriana Galv\225n"
    ,"Aggelos Kiayias", "Agnar Helgason"
    ,"Aja Huang"
    ,"Ajit Varki"
    ,"Akiyoshi Kitaoka", "Akiyuki Nosaka", "Alan Ashworth", "Alan B. Krueger"
    ,"Alan Bellows", "Alan Borning", "Alan Bovik", "Alan C. Evans"
    ,"Alan J. Auerbach", "Alan J. Gow", "Alan J. Perlis"
    ,"Alan Kay", "Alan Moore", "Alan S. Kaufman", "Alan Schatzberg"
    ,"Alan Turing", "Alan W. Black", "Alan Yuille", "Albert A. Bartlett"
    ,"Albert Einstein", "Albert J. Stunkard", "Albert Marcet", "Albert O. Hirschman"
    ,"Albert Wohlstetter", "Albert-L\225szl\243 Barab\225si", "Alberto F. Alesina"
    ,"Alcino J. Silva", "Aldert Vrij", "Aldo Rustichini"
    ,"Alek Sigley", "Alessandra Voena", "Alessandro Liberati", "Alessandro Vespignani"
    ,"Alex Chen"
    ,"Alex Honnold", "Alex Kacelnik", "Alex Krizhevsky", "Alex Pentland", "Alex R. Piquero"
    ,"Alex Tabarrok", "Alex de Voogt", "Alexa Beiser"
    ,"Alexander Ljungqvist"
    ,"Alexander Rich", "Alexander Rosenberg"
    ,"Alexandra Barratt"
    ,"Alexandre Pouget", "Alexei A. Efros", "Alexis C. Madrigal"
    ,"Alexis Ohanian", "Alfonso Valencia", "Alfred J. Lewy"
    ,"Ali Farhadi", "Ali Ghodsi", "Ali Jadbabaie"
    ,"Ali R. Rezai", "Alice H. Eagly", "Alice Roberts"
    ,"Alison Goate", "Alison Gopnik"
    ,"Alison M. Goate", "Alkes Price", "All Things Considered", "Allan Rechtschaffen"
    ,"Allen Buchanan", "Allen Downey", "Allen Ginsberg", "Allen Neuringer"
    ,"Allyn A. Young", "Alon Halevy", "Alon Orlitsky"
    ,"Alvaro Pascual-Leone", "Alvin E. Roth", "Alvin Toffler", "Alvin W. Gouldner"
    ,"Alyssa Panitch", "Alzheimer\8217s Disease Neuroimaging Initiative", "Al\225n Aspuru-Guzik", "Amanda Feilding"
    ,"Amanda Gefter", "Ambrogio Fasoli", "American Medical Association", "American Physiological Society", "American Psychological Association"
    ,"Amit Lal", "Amit Sheth", "Ammar Al-Chalabi", "Amnon Rapoport"
    ,"Amnon Shashua", "Amos H. Hawley", "Amos Storkey", "Amos Tversky"
    ,"Amy Hauck Newman", "Amy J. Wagers"
    ,"Amy Orben"
    ,"Ana Maria Cuervo", "Anat Brunstein Klomek"
    ,"Anders Fjell", "Anders Krogh", "Anders Sandberg"
    ,"Andre Franke", "Andrea B. Troxel"
    ,"Andrea J. Liu", "Andrea L. Thomaz"
    ,"Andrea Natale", "Andrea Repetto", "Andrea Rusnock"
    ,"Andreas Arnold", "Andreas Buja", "Andreas Demetriou"
    ,"Andreas Meyer-Lindenberg", "Andreas Wagner", "Andreas Winter", "Andrej Karpathy"
    ,"Andres Metspalu", "Andrew Adamatzky", "Andrew B. Whinston"
    ,"Andrew Bolt", "Andrew C. Heath"
    ,"Andrew Carroll", "Andrew Childs"
    ,"Andrew D. Gordon", "Andrew D. Huberman"
    ,"Andrew Dalby", "Andrew Dillin", "Andrew E. Budson"
    ,"Andrew G. Barto", "Andrew G. Clark", "Andrew G. Walder", "Andrew G. White"
    ,"Andrew Gelman", "Andrew Goff", "Andrew Iwaniuk"
    ,"Andrew M. Colman", "Andrew M. Davis"
    ,"Andrew M. McIntosh", "Andrew Marantz", "Andrew Mayne", "Andrew McCallum"
    ,"Andrew Moravcsik", "Andrew Murphy", "Andrew N. Iwaniuk", "Andrew Ng", "Andrew Odlyzko"
    ,"Andrew O\8217Hagan", "Andrew Scull"
    ,"Andrew Singleton", "Andrew Steptoe"
    ,"Andrew Vickers", "Andrew W. Lo", "Andrew Whiten", "Andrew Z. Fire"
    ,"Andrew Zisserman", "Andrey Korotayev", "Andries van Dam", "Andr\225s Hajnal"
    ,"Angela N. Brooks"
    ,"Angelica Ronald", "Angelika Steger", "Angelo Rizzo"
    ,"Angus Trumble", "Anil Madhavapeddy", "Anil Seth", "Anima Anandkumar", "Anita Thapar"
    ,"Anjan Chatterjee", "Ann Bartuska", "Ann Finkbeiner", "Ann L. Brown"
    ,"Ann Now\233", "Anna Belfer-Cohen"
    ,"Anna Dominiczak", "Anna Frebel", "Anna Grzymala-Busse", "Anna Middleton"
    ,"Anna Salamon", "Anna Schmidt", "Anna Sun"
    ,"Anna Van Meter", "Annamaria Lusardi", "Anne Anastasi", "Anne B. Newman"
    ,"Anne Broadbent", "Anne Brunet", "Anne C. Stone", "Anne Carson"
    ,"Anne Case", "Anne Chao", "Anne Cutler", "Anne E. Carpenter", "Anne E. Pusey"
    ,"Anne Farmer", "Anne Harrington", "Anne K. Churchland", "Anne McLaren", "Anne Roe"
    ,"Antal van den Bosch", "Anthony C. Davison"
    ,"Anthony G. Greenwald", "Anthony Jorm"
    ,"Anthony P. Monaco", "Anthony Trewavas"
    ,"Antoinette Schoar", "Antonio Damasio"
    ,"Anu Realo", "Anubha Mahajan", "Anupam Joshi", "Anya Kamenetz"
    ,"Anya Samek", "Apoorva Khare", "Ara Darzi", "Arang Rhie", "Aravinda Chakravarti"
    ,"Architectural Digest", "Are Holen", "Ari Holtzman", "Arie W. Kruglanski", "Ariel Darvasi"
    ,"Ariel Knafo-Noam", "Ariel Shamir", "Arindrajit Dube", "Arlindo Oliveira", "Armand M. Leroi"
    ,"Armen A. Alchian", "Armin Falk", "Armin Ronacher", "Arnab Rai Choudhuri"
    ,"Arne Mastekaasa", "Arno Villringer", "Arnold C. Cooper", "Arnold Thackray"
    ,"Arnout van de Rijt", "Arpana Agrawal", "Arren Bar-Even", "Arthur A. Lumsdaine"
    ,"Arthur Beaudet", "Arthur F. Kramer", "Arthur L. Norberg", "Arthur L. Samuel", "Arthur R. Jensen"
    ,"Arthur W. Toga", "Arvind Krishnamurthy", "Arvind Mahankali", "Arvind Narayanan"
    ,"Asbj\248rn Hr\243bjartsson", "Ashish Arora", "Ashish Vaswani"
    ,"Ashlee Vance", "Ashley Stewart", "Ashok Goel"
    ,"Asya Rolls", "Atul Gawande", "Aubrey Sheiham"
    ,"Aude Oliva", "Augustine Kong", "Auke Tellegen", "Aurelio Jos\233 Figueredo"
    ,"Austan Goolsbee", "Austin Bradford Hill"
    ,"Aviv Regev", "Avshalom Caspi", "Axel D. Becke", "Ayelet Fishbach"
    ,"B. Douglas Bernheim", "B. F. Skinner", "B. M. Trost", "B. Timothy Walsh"
    ,"Babak Hassibi", "Babak Hodjat"
    ,"Barbara Grosz", "Barbara J. Sahakian", "Barbara Maughan", "Barbara Mellers", "Barbara S. Burks"
    ,"Barbara Schneider", "Barbara Stoddard Burks", "Barbara Wold", "Barry Cunliffe"
    ,"Baruch Fischhoff", "Basil Hetzel", "Beat Keller"
    ,"Beatrice H. Hahn", "Beatrice de Gelder", "Beatriz Luna", "Ben Goldacre"
    , "Ben Horowitz", "Ben Laurie", "Ben Rattray"
    ,"Ben Shneiderman", "Ben Silverman", "Benedict Jones", "Benedict Smith", "Benedicto Crespo-Facorro"
    ,"Beng Chin Ooi", "Bengt Holmstr\246m", "Benjamin A. Garcia", "Benjamin A. Olken"
    ,"Benjamin B. Lahey", "Benjamin Breen", "Benjamin Djulbegovic"
    ,"Benjamin F. Jones", "Benjamin Mako Hill"
    ,"Benjamin M. Neale", "Benjamin S. Bloom", "Benjamin Tang"
    ,"Bent Flyvbjerg", "Bernard Zinman"
    ,"Bernd Weber", "Bernd W\252rsig", "Bernhard Ludvik", "Bernhard Nebel"
    ,"Bernhard Sch\246lkopf", "Bernie Devlin", "Bernt Schiele", "Bert H\246lldobler", "Bertram Gilfoyle"
    ,"Bertrand Meyer", "Bessel van der Kolk", "Beth Shapiro", "Beth Stevens"
    ,"Bhramar Mukherjee", "Bhuvana Ramabhadran", "Bilge Ebiri"
    ,"Bill Casselman", "Bill Dally", "Bill Gates", "Bill Hicks"
    ,"Bin Jiang", "Bin Liu", "Bin Yu"
    ,"Bing Zhang", "Blair Braverman", "Blaise Aguera y Arcas", "Blaise Ag\252era y Arcas"
    ,"Blake Ross", "Bluma Zeigarnik"
    ,"Boaz Barak", "Boaz Keysar"
    ,"Boehringer Ingelheim", "Bogus\322aw Paw\322owski"
    ,"Bonnie Berger", "Boris Katz", "Botond Roska", "Brad Leithauser"
    ,"Bradley Efron", "Bradley J. Nelson", "Bradley T. Hyman", "Brandon Carter", "Brandon Hill"
    ,"Brendan Burchell", "Brendan I. Koerner", "Brendan Nyhan"
    ,"Brent W. Roberts", "Bret S. Weinstein", "Bret Taylor", "Bret Victor", "Brian A. Jacob"
    ,"Brian Cantwell Smith", "Brian Charlesworth", "Brian D\8217Onofrio"
    ,"Brian Flanagan", "Brian G. Wowk", "Brian Hare"
    ,"Brian K. Kennedy", "Brian Krebs", "Brian L. Strom", "Brian M. D\8217Onofrio"
    , "Brian Nosek", "Brian Uzzi", "Brian Wansink"
    ,"Brian Wowk", "British Medical Journal", "Broadridge Financial Solutions Inc"
    ,"Bruce Bode", "Bruce Bueno de Mesquita", "Bruce C. Gibb", "Bruce Castle"
    ,"Bruce Charles Heezen", "Bruce E. Wampold", "Bruce F. Pennington", "Bruce G. Charlton", "Bruce J. Ellis"
    ,"Bruce L. McNaughton", "Bruce R. Rosen", "Bruce S. Weir"
    ,"Bruce Sacerdote", "Bruce Tognazzini", "Bruce Western", "Bruno Pereira", "Bruno S. Frey"
    ,"Bruno de Finetti", "Bryan J. Traynor", "Bryan Kolb"
    ,"Bryan L. Roth", "Bryony James", "Burkhard Bilger", "Burkhard Rost", "Butler Lampson"
    ,"Butler W. Lampson", "Byeong Chun Lee", "B\233la Bollob\225s", "C. A. B. Smith", "C. A. R. Hoare"
    ,"C. Anandharamakrishnan", "C. D. Darlington", "C. H. Waddington"
    ,"C. Radhakrishna Rao", "C. Robert Cloninger", "C. Scott Baker"
    ,"C. Sue Carter", "C. W. J. Granger", "Caitlin Flanagan"
    ,"Calvin Lo"
    ,"Camilla Benbow", "Camilla P. Benbow", "Camilla Persson Benbow", "Camilla Stoltenberg", "Camille Landais"
    ,"Candice Odgers", "Carel P. van Schaik", "Carl A. Anderson"
    ,"Carl Benedikt Frey", "Carl Feynman", "Carl I. Hovland", "Carl Sagan"
    ,"Carl Schreck", "Carl Shapiro", "Carl T. Bergstrom", "Carl Zimmer", "Carles Lalueza-Fox"
    ,"Carlos Cruchaga", "Carlos D. Bustamante", "Carlos M. Duarte", "Carlos Ribeiro"
    ,"Carol Brayne", "Carol S. Dweck", "Carole Lieberman"
    ,"Caroline Fraser", "Caroline Watt", "Carrick Flynn"
    ,"Carsen Stringer", "Casey B. Mulligan"
    ,"Cass R. Sunstein", "Catharine R. Gale", "Catherine Dulac", "Catherine Jami"
    ,"Catherine McBride", "Catherine Plaisant", "Catherine Potenski", "Cathleen Schine", "Catholijn Jonker"
    ,"Cathryn Lewis", "Cathryn M. Lewis", "Cathy J. Price", "Cathy King", "Cathy Spatz Widom"
    , "Cathy Wu", "Cecil R. Reynolds", "Cecilia D\8217Anastasio"
    ,"Cees Dekker", "Celeste Kidd", "Celeste Lyn Paul", "Celia Greenwood"
    ,"Cell Press", "Celso Arango", "Chaim Goodman-Strauss", "Chandler Burr"
    ,"Chang Xu", "Chantal Radimilahy", "Chao Agnes Hsiung"
    ,"Charles A. Czeisler", "Charles B. Nemeroff"
    ,"Charles Duhigg", "Charles E. Leiserson"
    ,"Charles E. Osgood", "Charles F. Hockett", "Charles F. Reynolds III", "Charles G. Gross"
    ,"Charles George Herbermann", "Charles Geschke", "Charles Goodhart", "Charles H. Haskins"
    ,"Charles Hulme", "Charles I. Jones", "Charles Isbell", "Charles J. Lumsden"
    ,"Charles N. Rotimi", "Charles Ofria"
    ,"Charles Paul Conn", "Charles Piller", "Charles Rotimi", "Charles Spearman"
    ,"Charles Spence", "Charles W. Rees", "Charles ffrench-Constant"
    ,"Charlotta Pisinger", "Charlotte Blease", "Charlotte Buhler"
    ,"Chelsea Finn"
    ,"Cheng Li", "Cheng Xu", "Chengxiang Zhai", "Cheryl Dissanayake"
    ,"Chiara Sabatti", "Chicago Urban League"
    ,"Chip Heath", "Chris Apps"
    ,"Chris Eliasmith"
    ,"Chris Offutt", "Chris P. Ponting"
    ,"Chris Turney", "Chris Walshaw"
    ,"Christian Cachin", "Christian Catalini"
    ,"Christian Genest"
    ,"Christian Seel", "Christian T. Wentz"
    ,"Christina Paxson", "Christine E. Seidman", "Christine F. Baes"
    ,"Christine King", "Christine Payne", "Christine Van Broeckhoven", "Christof Koch", "Christoph Adami"
    ,"Christoph Hoerl", "Christoph Meinel", "Christophe Dessimoz", "Christopher A. Walsh"
    ,"Christopher Alexander", "Christopher B. Field", "Christopher Boehm", "Christopher Chabris"
    ,"Christopher Chen", "Christopher Cullen", "Christopher D. Gardner"
    ,"Christopher D. Manning", "Christopher F. Chabris", "Christopher Gillberg"
    ,"Christopher I. Amos", "Christopher M. Andrew", "Christopher Malloy"
    ,"Christopher Olah", "Christopher O\8217Neill", "Christopher Patrick", "Christopher Pittenger", "Christopher R. Brand"
    ,"Christopher Re", "Christopher R\233", "Christopher Weber", "Christos Davatzikos"
    ,"Christos H. Papadimitriou", "Christos Kozyrakis", "Christos Pantelis", "Christos Papadimitriou", "Christos S. Mantzoros"
    ,"Christy L. Haynes", "Chuan He"
    ,"Churchill Eisenhart", "Cisca Wijmenga"
    ,"Claire Haworth", "Claire Massey", "Clancy Blair", "Clara Sousa-Silva", "Claude Bouchard"
    ,"Claude Marcus", "Claude Roux", "Claude Shannon", "Claudi L. H. Bockting"
    ,"Claudia Clopath", "Claudio Stampi", "Claudius Gros", "Claus Lamm", "Clay Shirky"
    ,"Cliff Arnall", "Cliff Stoll", "Clifford Geertz", "Clinical Psychological Science"
    ,"Clive Ballard", "Clive D. L. Wynne", "Clyde A. Hutchison III"
    ,"Coalition for Evidence-Based Policy", "Colin Allen", "Colin Berry"
    ,"Colin Camerer", "Colin F. Camerer"
    ,"Colin G. DeYoung", "Colin Hodgkinson", "Colin Humphreys", "Colin Lankshear", "Colin Mallows"
    ,"Colin Martindale", "Colin Masters", "Colin Mathers", "Colin Skinner"
    ,"Collin Burns", "Collin Y. Ewald", "Colm McDonald", "Companies House"
    ,"Con Stough", "Constantine G. Lyketsos"
    ,"Cordelia Schmid", "Corey Powell", "Corinna Cortes", "Cormac \211 Gr\225da"
    ,"Cornelia M. Van Duijn", "Cornelia van Duijn", "Cosma Rohilla Shalizi", "Craig Haney"
    ,"Craig Partridge", "Craig Raine", "Craig S. Smith"
    ,"Cristopher Moore", "Csaba P. Kovesdy", "Cuilin Zhang", "Curtis C. Harris"
    ,"Curtis Huttenhower", "Curtis J. Milhaupt", "Curtis LeMay", "Cynthia Dwork"
    ,"Cynthia Kenyon", "Cynthia M. Beall", "Cynthia M. Bulik", "Cynthia Mulrow", "Cynthia Rudin"
    ,"Cyril Burt", "Cyril Ponnamperuma", "Czes\322aw Mi\322osz", "D. C. Rao"
    ,"D. H. Mellor", "D. S. Falconer"
    ,"D. S. Hirschberg", "D. Taylor", "D. W. Fulker", "Dabeeru C. Rao", "Dacheng Tao"
    ,"Dacher Keltner", "Dagomar Degroot"
    ,"Dalton Conley", "Damien Broderick", "Damion Searls", "Dan Boneh"
    ,"Dan Hendrycks", "Dan J. Stein", "Dan Jurafsky"
    ,"Dan Klein", "Dan M. Roden", "Dan Roden"
    ,"Dan Roth", "Dana Angluin"
    ,"Dana H. Ballard", "Dana Klisanin", "Dana Scott", "Daniel A. Geller"
    ,"Daniel A. Spielman", "Daniel Bates"
    ,"Daniel Daneshvar", "Daniel Dennett", "Daniel E. Ho"
    ,"Daniel G. Goldstein"
    ,"Daniel Geschwind", "Daniel Gianola", "Daniel H. Geschwind"
    ,"Daniel I. Rees", "Daniel J. Bauer", "Daniel J. Bernstein", "Daniel J. Drucker"
    ,"Daniel J. Kleitman", "Daniel J. Rader", "Daniel Kahneman", "Daniel Kish"
    ,"Daniel Kokotajlo", "Daniel L. Schacter", "Daniel L. Schwartz"
    ,"Daniel M. Wegner", "Daniel Nettle"
    ,"Daniel Promislow", "Daniel R. Weinberger", "Daniel Rader"
    ,"Daniel S. Hamermesh", "Daniel S. Weld"
    ,"Daniel Schwartz", "Daniel T. Blumstein", "Daniel T. Gilbert", "Daniel T. Willingham", "Daniel Tranel"
    ,"Daniel Treisman", "Daniel Zhang", "Daniela Amodei"
    ,"Daniela Rus", "Danielle Dick", "Danielle M. Dick", "Danielle Posthuma", "Danielle S. McNamara"
    ,"Danqi Chen", "Danuta Wasserman", "Daphne Bavelier"
    ,"Darby Saxbe", "Dario Amodei", "Dario Maestripieri"
    ,"Dariush Mozaffarian", "Daron Acemoglu", "Daryl J. Bem", "Dashun Wang"
    ,"David  A. Steen", "David A. Fidock", "David A. Kenny", "David A. Scheinberg"
    ,"David A. Sinclair", "David A. Turner", "David B. Allison"
    ,"David B. Audretsch", "David B. Richman", "David Balding"
    ,"David Blitz", "David Borwein", "David C. Funder", "David C. Geary"
    ,"David C. McClelland", "David C. Parkes", "David C. Rowe", "David C. Schmittlein"
    ,"David Card", "David Cesarini"
    ,"David D. Friedman", "David D. Kirkpatrick", "David Deutsch"
    ,"David Dunning", "David E. Culler"
    ,"David E. Olson", "David E. Rumelhart", "David Edward Goldberg", "David F. Bjorklund"
    ,"David F. Dinges", "David F. Horrobin", "David Faust", "David Foster Wallace", "David G. Rand"
    ,"David G. Simons", "David G. Stork", "David Gelles", "David Goodstein"
    ,"David Grove", "David H. Autor", "David H. Hackworth", "David H. Ledbetter"
    ,"David Haussler", "David Heinemeier Hansson", "David Held"
    ,"David Hirshleifer", "David Hsu", "David I. Laibson", "David I. Stuart"
    ,"David J. Beerling", "David J. C. MacKay", "David J. Chalmers", "David J. Cooper", "David J. Deming"
    ,"David J. Hunter", "David J. Kupfer", "David J. Stevenson"
    ,"David L. Banks", "David L. Donoho", "David L. Fried", "David L. Hu", "David Laibson"
    ,"David Laitin", "David Lazer", "David Leiser"
    ,"David Lobell", "David Lordkipanidze", "David Lowenthal", "David Lubinski", "David M. Blei"
    ,"David M. Buss", "David M. Lee", "David M. Markowitz"
    ,"David Mazi\232res", "David Metcalfe", "David Meyre", "David Moher"
    ,"David N. Weil", "David Nutt", "David O. Conover"
    ,"David P. Farrington", "David P. Strachan", "David R. Brillinger"
    ,"David R. Liu"
    ,"David Rios Insua", "David S. Johnson", "David S. Ludwig"
    ,"David Schlessinger", "David Sirlin", "David Smith Calverley", "David Stove"
    ,"David T. Lykken", "David Tan", "David Thissen", "David Vlahov"
    ,"David Vokrouhlick\253", "David W. Craig", "David W. Cushman", "David W. Keith"
    ,"David W. Macdonald", "David W. Tank", "David Wechsler", "David Weitz"
    ,"David de la Croix"
    ,"Davide Piffer", "Davide Scaramuzza", "Dawn Song", "Dawson R. Engler", "De Wet Swanepoel"
    ,"Dean Karlan", "Dean Keith Simonton", "Dean Rickles", "Debbie Lawlor", "Debby Herbenick"
    ,"Deborah A. Cobb-Clark", "Deborah A. Lawlor", "Deborah A. Nickerson", "Deborah H. Gruenfeld", "Deborah Jarvis"
    ,"Deborah Lowe Vandell", "Deborah Schofield", "Debra J. Skene"
    ,"Dedra Buchwald", "Deepak L. Bhatt", "Deepti Gurdasani", "Demis Hassabis"
    ,"Dena G. Hernandez"
    ,"Denise C. Park"
    ,"Dennis M. Levi", "Denny Borsboom"
    ,"Denys Ovenden", "Depths of Wikipedia", "Derek Abbott", "Derek C. Angus"
    ,"Derek de Solla Price", "Derk-Jan Dijk"
    ,"Detlef Weigel", "Devah Pager", "Devavrat Shah", "Devi Parikh"
    ,"Dharmendra Modha", "Dharmendra S. Modha", "Dharshan Kumaran", "Dian Donnai"
    ,"Diana Fleischman", "Diana O. Perkins", "Diana Reiss", "Diane F. Halpern"
    ,"Diane M. Becker", "Diane Van Deren", "Didier Sornette", "Dieter Ebert", "Dieter Fox"
    ,"Diether Lambrechts", "Dileep George", "Dimitri Bertsekas", "Dimitri P. Bertsekas", "Dimitris Bertsimas"
    ,"Dimitris Metaxas", "Dina Katabi", "Dinei Florencio", "Dinesh Chugtai", "Dirk Bergemann"
    ,"Dirk Bezemer", "Dirk Englund", "Diyi Yang"
    ,"Dobroslav Chrobak", "Doina Precup", "Dolores Albarrac\237n"
    ,"Dolores Malaspina", "Dominic King", "Dominik Tatarka"
    ,"Don Syme", "Donald B. Lindsley", "Donald B. Rubin", "Donald F. Klein", "Donald G. Saari"
    ,"Donald Gurnett", "Donald I. Templer", "Donald Keene", "Donald Knuth"
    ,"Donald Michie", "Donald P. Green", "Donald T. Campbell", "Donald W. Black"
    ,"Donald W. Pfaff", "Dong Chen", "Dongju Zhang", "Donna K. Arnett"
    ,"Dora Akunyili", "Dora L. Costa", "Dorin Comaniciu", "Doris Tsao", "Doris Y. Tsao"
    ,"Dorothy Burlingham", "Dorothy Nevill", "Doug Lenat"
    ,"Douglas C. Schmidt", "Douglas F. Easton", "Douglas G. Altman"
    ,"Douglas Hofstadter", "Douglas K. Detterman", "Douglas T. Kenrick"
    ,"Douglas W. Allen", "Dragana Rogulja", "Dragomir Radev", "Drazen Prelec"
    ,"Drew McDermott", "Drew Weissman", "Duncan J. Watts", "Duncan Ryuken Williams"
    ,"E. B. Titchener", "E. E. Salpeter", "E. L. Lehmann"
    ,"E. M. Purcell", "E. Mavis Hetherington", "E. Paul Torrance", "E. S. Pearson"
    ,"E. S. Pondiczery", "E. W. Brown", "Eamon McCrory", "Earl Miner"
    ,"Ed Boyden", "Ed Chi", "Ed H. Chi", "Ed Yong"
    ,"Edmund Fantino", "Edmund Sonuga-Barke", "Edmund T. Rolls", "Edouard Machery"
    ,"Edsger W. Dijkstra", "Eduard Hovy", "Eduard Vieta", "Edvard I. Moser"
    ,"Edward Carmines", "Edward E. Leamer", "Edward F. Chang"
    ,"Edward F. Moore", "Edward Feigenbaum", "Edward Fredkin", "Edward G. Jones", "Edward G. Seidensticker"
    ,"Edward Gibson", "Edward Giovannucci", "Edward H. Adelson", "Edward J. Larson"
    ,"Edward L. Glaeser", "Edward L. Thorndike", "Edward M. Gramlich", "Edward M. Miller", "Edward M. Scolnick"
    ,"Edward Miguel", "Edward Neville da Costa Andrade", "Edward O. Thorp", "Edward P. Lazear"
    ,"Edward Rosen", "Edward S. Boyden", "Edward S. Buckler", "Edward Scolnick", "Edward Slingerland"
    ,"Edward T. Bullmore", "Edward Teller", "Edward Tufte", "Edward W. Felten", "Edward Wong"
    ,"Edwin G. Boring", "Edythe London", "Edzard Ernst", "Eero P. Simoncelli"
    ,"Efim Zelmanov", "Efraim Benmelech", "Eivind Ystr\248m"
    ,"Elad Hazan", "Elaine Wyllie", "Elchanan Mossel", "Eldar Shafir", "Eleanor A. Maguire"
    ,"Eleanor Feingold", "Eleazar Eskin", "Eleftheria Zeggini"
    ,"Eli Somer", "Eli Y. Adashi", "Elias G. Carayannis", "Eliezer Yudkowsky", "Eliot A. Cohen"
    ,"Elisabeth West FitzHugh", "Elizabeth A. Fenn", "Elizabeth A. Phelps", "Elizabeth A. Stuart", "Elizabeth A. Thompson"
    ,"Elizabeth Barnes", "Elizabeth Bates", "Elizabeth F. Loftus"
    ,"Elizabeth Gibney", "Elizabeth J. Perry", "Elizabeth K. Cahoon", "Elizabeth L. Bjork"
    ,"Elizabeth Pennisi", "Elizabeth S. Spelke", "Elizabeth Selvin", "Elizabeth Spelke"
    ,"Elizabeth Weil", "Elizabeth Williamson", "Ellen Byron", "Ellen J. Langer"
    ,"Ellen Leibenluft", "Elliot S. Gershon", "Elliot S. Vesell", "Elliot M. Tucker-Drob"
    ,"Elon Musk", "Elsdon Storey", "Emad Mostaque", "Emanuel Miller", "Emanuele Felice"
    ,"Emelia J. Benjamin", "Emi Nakamura", "Emil O. W. Kirkegaard"
    ,"Emilie Kaufmann", "Emily Chew", "Emily Gerard"
    ,"Emily Gould", "Emily Jane Fox", "Emily M. Bender"
    ,"Emily Oster", "Emily Parker", "Emily Pronin", "Emily Short"
    ,"Emma C. Teeling", "Emma Copley Eisenberg", "Emma Frans", "Emmanouil T. Dermitzakis"
    ,"Emmanuel Carr\232re", "Emmanuel Le Roy Ladurie", "Emmeline Edwards", "Emmett Shear", "Emory S. Bogardus"
    ,"English Wikipedia", "Enoch Callaway", "Equestria Daily", "Eran Elinav"
    ,"Eran Segal", "Eran Shor", "Erez Ben-Yosef", "Eric A. Hanushek"
    ,"Eric A. Posner", "Eric B. Rimm", "Eric Brill", "Eric Drexler"
    ,"Eric Fombonne", "Eric Goles", "Eric Horvitz"
    ,"Eric J. Johnson", "Eric J. Topol", "Eric Kaufmann"
    ,"Eric N. Olson", "Eric Newcomer", "Eric Nyberg"
    ,"Eric R. Gamazon", "Eric Ravussin", "Eric Rimm", "Eric Rubin", "Eric S. Lander"
    ,"Eric S. Raymond", "Eric Schadt", "Eric Schmidt", "Eric Schwitzgebel"
    ,"Eric Sunderland", "Eric Turkheimer", "Eric Verdin", "Eric Vilain"
    ,"Eric Xing", "Eric von Hippel", "Eric-Jan Wagenmakers", "Erich D. Jarvis"
    ,"Erich Friedman", "Erik Brynjolfsson", "Erik D. Demaine"
    ,"Erik Demaine", "Erik Hoel"
    ,"Erik Zimen", "Erika Jensen-Jarolim", "Erin D. Michos", "Erin M. Gibson"
    ,"Ernest Beaglehole", "Ernest Hartmann", "Ernest R. Hilgard", "Ernst Caspari", "Ernst Fehr"
    ,"Eshel Ben-Jacob", "Eske Willerslev", "Essi Viding", "Esther Duflo", "Esther Thelen"
    ,"Ethan Kaplan", "Ethan Kross", "Ethel M. Elderton", "Ethel Person", "Etzel Carde\241a"
    ,"Eudald Carbonell", "Eugene Galanter", "Eugene V. Koonin", "Eugene W. Myers"
    ,"Eva Baker", "Eva Miranda", "Eva Vivalt", "Evan E. Eichler"
    ,"Evangelos Eleftheriou", "Evdokia Anagnostou", "Evelina Fedorenko"
    ,"Evelynn Hammonds", "Everett Mendelsohn", "Ewa Deelman"
    ,"Ewald Ammende", "Ewan Birney", "Ewout W. Steyerberg", "Ezra Klein", "E\246rs Szathm\225ry"
    ,"Fahu Chen"
    ,"Fan Hui"
    ,"Farah Naz Talpur", "Farinaz Koushanfar"
    ,"Fatih Porikli", "Felix A. Gers"
    ,"Felix Creutzig", "Felix Heide", "Felix Oberholzer-Gee"
    ,"Feng Zhang", "Fergus Henderson"
    ,"Fernand Gobet", "Fernando Reinares"
    ,"Fiery Cushman", "Filip Kovacevic", "Finale Doshi-Velez", "Florence L. Goodenough"
    ,"Florent Krzakala", "Foster Provost", "Foutse Khomh"
    ,"Frances H. Arnold", "Francesca Dominici", "Francesca Gino", "Francesca Happ\233"
    ,"Francis Collins", "Francis Fukuyama", "Francis Galton"
    ,"Francis J. McMahon", "Francis S. Collins", "Francis T. McAndrew", "Francis Yates"
    ,"Franco Moretti", "Francois Balloux", "Frank A. Chervenak"
    ,"Frank B. Hu", "Frank C. J. McGurk", "Frank C. Worrell", "Frank Drake", "Frank Dudbridge"
    ,"Frank E. Speizer", "Frank Falkner", "Frank Hu", "Frank Keller", "Frank Key"
    ,"Frank L. Schmidt", "Frank M. Spinath", "Frank McSherry"
    ,"Frank N. Freeman", "Frank Rosenblatt", "Frank Ruskey", "Frank Wang"
    ,"Frantisek Svantner", "Fran\231ois Balloux", "Fran\231ois Chollet"
    ,"Fred Brooks", "Fred H. Gage", "Frederick Mosteller"
    ,"Frederico Finan", "Fredrik Ull\233n", "Freeman Dyson", "Freeman J. Dyson"
    ,"Fritz Heider", "Fruhling Rijsdijk", "Fr\252hling Rijsdijk", "Fujiwara no Teika", "G. A. Barnard"
    ,"G. Davey Smith", "G. E. Moore", "G. Warren Nutter", "Gabor Tardos"
    ,"Gabriella Morreale de Escobar", "Gad Saad", "Gail C. Murphy", "Gail P. Jarvik"
    ,"Ganesh Sittampalam", "Gang Hua", "Gardner Murphy"
    ,"Garett Jones", "Garry Newman", "Garry Tan"
    ,"Garth Saloner", "Gary Alan Fine", "Gary Drescher"
    ,"Gary LaFree", "Gary Marcus", "Gary S. Becker", "Gary Saul Morson"
    ,"Gavin A. Schmidt", "Gavin Andresen", "Gavin E. Crooks"
    ,"Gemma Modinos", "Gene E. Robinson", "Gene Tsudik", "Gene V. Glass"
    ,"Gene Wolfe", "Generation Scotland"
    ,"Geoffrey F. Miller", "Geoffrey Hinton", "Geoffrey Hodgson", "Geoffrey J. Gordon"
    ,"Geoffrey Ling", "Geoffrey M. Hodgson", "Georg Simmel"
    ,"George B. Dantzig", "George Boolos"
    ,"George D. Stoddard", "George D. Yancopoulos", "George Danezis", "George Davey Smith", "George Davey-Smith"
    ,"George E. Murphy", "George E. P. Box"
    ,"George Hotz", "George J. Borjas", "George L. Trager", "George Loewenstein"
    ,"George M. Church", "George Musser", "George Packer", "George Preti"
    ,"George Q. Daley", "George R. Price", "George Schlager Welsh", "George Stamatoyannopoulos"
    ,"George Washington", "George Yancey", "George Yancopoulos"
    ,"George van Driem", "Georges El Fakhri", "Georgia Chenevix-Trench", "Georgia M. Dunston"
    ,"Georgios N. Yannakakis", "Geraint Rees"
    ,"Gerald E. McClearn", "Gerald Feinberg", "Gerald Holton", "Gerald M. Rubin"
    ,"Gerald R. Ferris", "Geraldine Dawson", "Gerard D. Schellenberg", "Gerard J. Tellis", "Gerard Manley Hopkins"
    ,"Gerard Sanacora", "Gerard Saucier", "Gerhard Andersson"
    ,"Gerome Breen", "Gian-Carlo Rota", "Gianpiero D. Palermo"
    ,"Gideon J. Mellenbergh", "Gil McVean", "Gilbert S. Omenn", "Gilbert Strang", "Gilles E. Gignac"
    ,"Gilles Saint-Paul", "Gillian Bennett", "Gillian Hadfield", "Gillian Tett"
    ,"Gina Kolata", "Girardin Jean-Louis", "Girishwar Misra", "Gitte Moos Knudsen"
    ,"Giulio Tononi", "Giuseppe Gabrielli", "Giuseppe Soda"
    ,"Glen Owen", "Glenn C. Loury", "Glenn Loury"
    ,"Glenn MacDonald", "Gloria Mark", "Glyn Lewis"
    ,"Godfrey Thomson", "Goldine C. Gleser", "Goldine Gleser"
    ,"Gon\231alo Abecasis", "Gon\231alo R. Abecasis", "Google Sheets", "Gordon Pennycook"
    ,"Gordon W. Schuett", "Grace Chu", "Graham Coop"
    ,"Grant Goldman", "Grant Thornton", "Greg Brockman"
    ,"Greg Hampikian", "Greg J. Duncan", "Greg Kumparak"
    ,"Greger Larson", "Gregor Hasler", "Gregory Andrews", "Gregory B. Northcraft"
    ,"Gregory Bateson", "Gregory Benford", "Gregory Burke", "Gregory D. Hager", "Gregory Dudek"
    ,"Gregory M. Fahy", "Gregory S. Berns", "Gretchen Chapman"
    ,"Guido Barbujani", "Guido Kroemer", "Guillermo Sapiro", "Gunther Eysenbach"
    ,"Guoyao Wu", "Gustavo Turecki"
    ,"Guy Montrose Whipple", "G\225bor Scheiring", "G\225bor Vajta"
    ,"G\233rard Ben Arous", "H. B. Barlow", "H. P\233tard"
    ,"H. V. Jagadish", "H. W. B. Joseph", "Hagop S. Akiskal", "Haidar Khan"
    ,"Haim Sompolinsky", "Haitao Zheng", "Haiyan Zhang"
    ,"Haizhou Li", "Hal R. Varian", "Hamilton O. Smith"
    ,"Hana El-Samad", "Hannah Devlin"
    ,"Hannele Ruohola-Baker"
    ,"Hannu Rajaniemi", "Hans Clevers"
    ,"Hans Eiberg", "Hans Eriksson", "Hans Eysenck", "Hans M. Kristensen"
    ,"Hans Moravec", "Hans Robert Sch\246ler", "Hans-Peter Kohler", "Hans-Ulrich Wittchen", "Hanspeter Pfister"
    ,"Hany Farid", "Hao Ying"
    ,"Harold Hotelling", "Harold Morowitz", "Harold Pashler", "Harold S. Stone"
    ,"Harold Snieder", "Harris A. Lewin", "Harrison Hong", "Harry Bouwman"
    ,"Harry H. Harman", "Harry Ostrer"
    ,"Hartmut Neven", "Haruko Obokata", "Harvey A. Carr", "Harvey Carr"
    ,"Heather Zar", "Heiner Rindermann"
    ,"Heinz Feldmann", "Helen H. Hobbs", "Helen M. Blau", "Helen Toner"
    ,"Helen Y. Chu", "Helge Kragh", "Hendrik Poinar"
    ,"Heng Ji", "Heng Li", "Henk Barendregt", "Henkjan Honing"
    ,"Henri Leridon", "Henrich R. Greve", "Henrik Anckars\228ter", "Henrik Kleven"
    ,"Henry E. Garrett", "Henry H. Goddard"
    ,"Henry J. Heimlich", "Henry J. Kelley", "Henry K. Beecher", "Henry Kranzler"
    ,"Henry L. Paulson", "Henry L. Roediger", "Henry L. Roediger III", "Henry Mayhew", "Henry W. Lin"
    ,"Herbert A. Simon", "Herbert Maschner", "Herbert Spencer Jennings"
    ,"Herman Aguinis", "Herman H. Spitz", "Herman Pleij", "Herman Pontzer", "Hermann Wagner"
    ,"Hermine Maes", "Herwig Baier", "Hessel Oosterbeek", "Hideyuki Okano"
    ,"Hilary Hoynes", "Hilary W. Hoynes", "Himabindu Lakkaraju"
    ,"Hiram Stevens Maxim", "Hiroshi Kaneda", "Hirotaka Sugawara"
    ,"Hiroyuki Sasaki", "Hod Lipson", "Holden Karnofsky", "Holger Rootz\233n"
    ,"Hollis Robbins", "Holly A. Taylor"
    ,"Hongkui Deng", "Hopi E. Hoekstra"
    ,"Horace Barlow", "Horatio H. Newman", "Horst D. Simon", "Hovav Shacham", "Howard Gardner"
    ,"Howard Raiffa", "Howard S. Liddell", "Howard Wainer", "Howard Y. Chang", "Hoyt Bleakley"
    ,"Hsiao-Wuen Hon", "Hsinchun Chen"
    ,"Huan Liu"
    ,"Huanming Yang", "Hubert L. Dreyfus", "Huda Akil", "Hugh Gurling"
    ,"Hugh Gusterson", "Hugh McColl", "Hugo Critchley"
    ,"Hui Liu", "Hui Shi", "Hui Wu", "Hui Xiong"
    ,"Hyun Jin Kim", "H\224n Th\7871 Th\224nh"
    ,"I-Chen Wu", "I. Glenn Cohen", "I. J. Deary", "I. J. Good"
    ,"Ian Goodfellow", "Ian H. Gotlib"
    ,"Ian J. Deary", "Ian Meinertzhagen", "Ibrahim Oweiss"
    ,"Ido Bachelet", "Igor Douven"
    ,"Igor Larrosa", "Igor Rudan", "Ila Fiete", "Ilina Singh"
    ,"Ilya A. Strebulaev", "Ilya Segal", "Ilya Sutskever", "Immaculata De Vivo"
    ,"Inflection AI", "Ingo Potrykus", "Ingo Rechenberg", "Ingvild Alm\229s"
    ,"Insoo Hyun", "Ioanna Tzoulaki", "Ion Stoica", "Ionica Smeets"
    ,"Iren\228us Eibl-Eibesfeldt", "Irfan Essa", "Iroise Dumontheil", "Irving I. Gottesman"
    ,"Irving Kirsch", "Irving L. Janis", "Irving Lorge", "Irwin D. Waldman"
    ,"Irwin Silverman", "Irwin Waldman", "Iryna Gurevych", "Isaac Asimov", "Isabelle Augenstein"
    ,"Isabelle Boutron", "Isabelle Gallagher", "Isabelle Guyon"
    ,"Itai Yanai", "Italo Calvino", "Itamar Simonson", "Itsik Pe\8217er", "Itzhak Brook"
    ,"Ivan Krasko", "Ivan Sutherland"
    ,"Iyad Rahwan", "J. Allan Hobson"
    ,"J. B. MacKinnon", "J. B. Rhine", "J. B. S. Haldane", "J. Bradford DeLong", "J. C. Barnes"
    ,"J. C. DeFries", "J. Craig Venter", "J. Doyne Farmer"
    ,"J. H. Saltzer", "J. K. Rowling", "J. Keith Joung", "J. Kevin O\8217Regan", "J. L. Austin"
    ,"J. M. Clark", "J. M. Hammersley", "J. Mark G. Williams"
    ,"J. Michael Bailey", "J. P. Guilford", "J. Patrick Gray", "J. Philippe Rushton"
    ,"J. R. R. Tolkien", "J. Richard Gott III"
    ,"J. Scott Armstrong", "Jaakko Kaprio", "Jaap Murre"
    ,"Jack A. Naglieri", "Jack Block", "Jack D. Dunitz"
    ,"Jack Devine", "Jack Hitt", "Jack London"
    ,"Jack Lynch"
    ,"Jacob Hooker"
    ,"Jacob Marschak", "Jacob Plange-Rhule"
    ,"Jacques Fellay", "Jacques Hadamard", "Jacques Rossouw"
    ,"Jad Abumrad", "Jaime Carbonell"
    ,"James A. Robinson"
    ,"James Andreoni", "James B. Jordan", "James B. Stewart", "James Bessen"
    ,"James D. Weinrich", "James Demmel"
    ,"James Donald Weinrich", "James E. Miller", "James E. Mitchell", "James E. Morgan"
    ,"James E. Rothman", "James F. Crow", "James F. Fries", "James F. Gusella"
    ,"James Feyrer", "James Griesemer"
    ,"James H. Leuba", "James H. Wyckoff", "James Hansen"
    ,"James Heckman", "James J. Bull", "James J. Cimino", "James J. Heckman"
    ,"James K. Galbraith", "James Koppel", "James L. McClelland", "James L. McGaugh"
    ,"James Landay", "James Manyika"
    ,"James Marston Fitch", "James P. Crutchfield"
    ,"James Randi"
    ,"James Surowiecki"
    ,"James Tiptree Junior", "James V. Haxby", "James W. Vaupel"
    ,"Jan Born", "Jan C. van Ours"
    ,"Jan K. Buitelaar", "Jan M. Rabaey", "Jan O. Korbel"
    ,"Jan Vijg", "Jan te Nijenhuis"
    ,"Jan-Emmanuel De Neve", "Jan-Eric Gustafsson", "Jan-\197ke Gustafsson", "Jane A. Cauley", "Jane C. Charlton"
    ,"Jane Cauley", "Jane Greaves", "Jane Hurst", "Jane Hutton"
    ,"Jane Loevinger", "Jane Wardle"
    ,"Jane-Ling Wang", "Janet D. Elashoff", "Janet Kelso", "Janet M. Thornton"
    ,"Janet Pierrehumbert", "Janet Shibley Hyde", "Janet Treasure", "Janey L. Wiggs"
    ,"Janice K. Kiecolt-Glaser", "Janina Jeff", "Janina M. Jeff", "Janos Galambos"
    ,"Janusz Jankowski", "Jared Diamond", "Jaroslav Flegr", "Jaroslava Blazkova"
    ,"Jarrod Tanny", "Jasjeet S. Sekhon", "Jason Boardman", "Jason D. Boardman"
    ,"Jason H. Moore", "Jason H. Steffen", "Jason Huang"
    ,"Jason Mars"
    ,"Jay Adams", "Jay Bhattacharya", "Jay Joseph", "Jay L. Lush"
    ,"Jay McClelland", "Jay S. Kaufman", "Jay Shendure", "Jay Tischfield", "Jayanta Debnath"
    ,"Jazmine Hughes", "Jean Bousquet", "Jean Decety", "Jean Dussault", "Jean Harrington"
    ,"Jean M. Twenge", "Jean Wactawski-Wende", "Jean-Claude Tardif"
    ,"Jean-Jacques Hublin", "Jean-Michel Gaillard", "Jean-Paul Delahaye", "Jean-Pierre Boissel"
    ,"Jeanne Brooks-Gunn", "Jed McCaleb", "Jef Caers", "Jef D. Boeke"
    ,"Jeff Atwood", "Jeff Bezos", "Jeff Binder", "Jeff Dean", "Jeff Sachs"
    ,"Jeff W. Lichtman", "Jeffrey A. Lieberman", "Jeffrey Dean"
    ,"Jeffrey L. Bennetzen", "Jeffrey Lieberman", "Jeffrey R. Kling"
    ,"Jeffrey T. Hancock", "Jeffrey T. Leek", "Jehannine Austin", "Jelte M. Wicherts", "Jenae M. Neiderhiser"
    ,"Jennifer A. Doudna", "Jennifer Doudna", "Jennifer Eccles"
    ,"Jennifer Wilcox", "Jennifer Wortman Vaughan"
    ,"Jenny Morton", "Jenny Tung", "Jens Alber", "Jens-Christian Svenning"
    ,"Jeremy Atack", "Jeremy Avigad", "Jeremy Bernstein", "Jeremy Elson"
    ,"Jeremy Freese", "Jeremy Gibbons", "Jeremy J. Stone", "Jeremy Kahn"
    ,"Jeremy P. E. Spencer", "Jeremy Tankard", "Jeremy Thomas"
    ,"Jerome E. Singer", "Jerome Sarris", "Jerrold E. Marsden", "Jesper L\252tzen"
    ,"Jesse M. Shapiro"
    ,"Jesse Prinz", "Jesse Rothstein", "Jesse Walker", "Jessica Cohen", "Jessica F. Cantlon"
    ,"Jessica Gurevitch", "Jessica Hullman", "Jessica Mathews", "Jessica Pan"
    ,"Jessica Silver-Greenberg"
    ,"Jia Li"
    ,"Jian Tang"
    ,"Jianhua Lu", "Jianjun Cheng", "Jianqing Fan"
    ,"Jiaya Jia"
    ,"Jie Tang", "Jie Wu"
    ,"Jiebo Luo", "Jill M. Hooley", "Jillian F. Banfield"
    ,"Jim van Os", "Jin Li"
    ,"Jinchao Xu"
    ,"Jing Sun"
    ,"Jitendra Malik", "JoAnn E. Manson"
    ,"Joan M. Redwing", "Joan McCord", "Joanna M. Wardlaw", "Joanna Masel"
    ,"Joanna Wysocka", "Joao Pedro de Magalhaes", "Joaquim Radua", "Jodi White"
    ,"Jodie Ingles", "Joe Z. Tsien", "Joel Best"
    ,"Joel David Hamkins", "Joel Gelernter", "Joel Mokyr", "Joel N. Hirschhorn"
    ,"Joel S. Demski", "Joel S. Schuman", "Joel Schwartz"
    ,"Joel Spolsky", "Joel Waldfogel", "Joelle Pineau", "Joeri Rogelj"
    ,"Jofish Kaye", "Johan Bollen", "Johan Paulsson"
    ,"Johan Wagemans", "Johannes Fischer", "Johannes Haushofer", "Johannes Kornhuber"
    ,"Johannes Krause", "Johannes Michalak", "John A. Bargh"
    ,"John A. Carpenter", "John A. Clausen", "John A. Hartigan", "John A. Jane", "John A. List"
    ,"John A. Pickett", "John A. Rogers"
    ,"John B. Calhoun", "John B. Carroll", "John B. Harley", "John B. Hogenesch"
    ,"John B. Watson", "John Barnard", "John Blangero", "John Bohannon"
    ,"John Bound", "John C. Baez", "John C. Crabbe", "John C. DeFries"
    ,"John C. Loehlin", "John C. Whittaker", "John Canny", "John Carmack", "John Christodoulou"
    ,"John D. Mayer", "John D. Storey", "John Danesh"
    ,"John Downing", "John Draper", "John E. Hayes"
    ,"John E. Hopcroft", "John E. Hunter", "John E. J. Rasko", "John E. Warnock"
    ,"John Etchemendy", "John G. Gager"
    ,"John Geanakoplos", "John H. Conway", "John H. Dessauer", "John H. R. Maunsell"
    ,"John Haltiwanger", "John Hopcroft", "John Hopfield"
    ,"John Ioannidis"
    ,"John J. McArdle", "John Jonides"
    ,"John K. Hewitt", "John K. Kruschke", "John Kruschke", "John L. Fuller"
    ,"John L. Gustafson", "John L. Hennessy", "John M. Barry"
    ,"John Markoff"
    ,"John Maynard Keynes", "John Maynard Smith", "John McPhee", "John Money"
    ,"John Mueller", "John Novembre", "John Nuckolls", "John Obert Voll"
    , "John P. Perdew", "John Paul Scott"
    ,"John Paul Wright", "John Preskill", "John Q. Trojanowski"
    ,"John R. Alford", "John R. Hibbing"
    ,"John R. Lott", "John R. Platt", "John R. Pringle"
    ,"John Rader Platt", "John Resig", "John Rettie", "John Rust"
    ,"John S. Werner", "John Seabrook", "John Shawe-Taylor", "John Sievenpiper", "John Sudworth"
    ,"John T. Cacioppo", "John Tooby", "John V. Guttag"
    ,"John W. Campbell", "John W. Tukey", "John Wawrzynek"
    ,"John Zaller", "John von Neumann", "John-Dylan Haynes", "Jon Crowcroft"
    ,"Jon H. Kaas", "Jon Kleinberg", "Jon Seger"
    ,"Jon Steinberg", "Jonah Berger", "Jonah Lehrer", "Jonah Rockoff", "Jonas F. Ludvigsson"
    ,"Jonathan A. Coddington", "Jonathan A. Eisen", "Jonathan Balcombe"
    ,"Jonathan D. Cohen", "Jonathan Friedman", "Jonathan Gottschall", "Jonathan Haidt"
    ,"Jonathan Hoefler", "Jonathan K. Pritchard", "Jonathan Koomey"
    ,"Jonathan L. Zittrain", "Jonathan M. Borwein", "Jonathan Marchini", "Jonathan Mayer"
    ,"Jonathan O\8217Callaghan", "Jonathan Rees", "Jonathan Rosand", "Jonathan Schooler", "Jonathan Stevens"
    ,"Jonathan Zinman", "Joop Hartog", "Jordan Bimm"
    ,"Jordan Ellenberg", "Jordan Pollack", "Jordan Smoller", "Jordan Todorov", "Jordan W. Smoller"
    ,"Jordi Bur\233s", "Jordi Cam\237", "Jorge L. Contreras"
    ,"Jorge Leite", "Jorge Luis Borges", "Jorge Nocedal"
    ,"Josef Coresh", "Josef Parnas", "Josep Call"
    ,"Joseph A. Konstan", "Joseph Agassi", "Joseph Alsop", "Joseph B. Kadane"
    ,"Joseph Biederman", "Joseph Felsenstein"
    ,"Joseph Hellerstein", "Joseph Henrich", "Joseph L. DeRisi", "Joseph L. Fleiss"
    ,"Joseph Lee Rodgers", "Joseph M. Horn"
    ,"Joseph R. Ecker", "Joseph Rotblat", "Joseph Uscinski"
    ,"Joseph W. Kable", "Joseph Wang", "Joseph Wong", "Joseph Zubin", "Joseph de la Vega"
    ,"Josephine Ball", "Josh Bongard"
    ,"Joshua Angrist", "Joshua Aronson", "Joshua C. Denny", "Joshua D. Greene"
    ,"Joshua D. Rauh", "Joshua M. Pearce", "Joshua M. Tybur"
    ,"Joshua Rauh", "Joshua T. Vogelstein", "Joshua Tybur"
    ,"Jos\233 Mar\237a Berm\250dez de Castro", "Jos\233 Onuchic", "Jos\233 Scheinkman", "Jos\233-Alain Sahel"
    ,"Jos\233e Dupuis", "Joy Milne", "Joyce Carol Oates"
    ,"Jozef Gecz", "Jo\227o Pedro de Magalh\227es", "Ju Li"
    ,"Juan Carlos Izpisua Belmonte", "Judah Folkman"
    ,"Judith Campisi", "Judith Dunn", "Judith N. Shklar"
    , "Jugal Kalita", "Julia Hippisley-Cox"
    ,"Julian Assange", "Julian Borger", "Julian C. Stanley", "Julian Parkhill", "Julian Peto"
    ,"Julian Savulescu", "Julian Stanley", "Julian Togelius", "Juliana Schroeder"
    ,"Julie E. Buring", "Julie Hecht"
    ,"Julio J. Rotemberg"
    ,"Jun S. Liu"
    ,"Jun Yu", "June Gruber", "Junyi Li", "Jure Leskovec", "Jurgen Del-Favero"
    , "Justin Kruger"
    ,"Justin Yifu Lin", "Justine Musk"
    ,"J\225nos Kert\233sz", "J\225nos Koll\225r", "J\225nos Kram\225r", "J\243n Steinsson"
    ,"J\248rn Ratts\248", "J\252rgen Schmidhuber", "J\252ri Allik"
    ,"K. Anders Ericsson", "K. C. Paul", "K. Christopher Garcia"
    ,"K. Paige Harden", "K. Patricia Cross", "K. V. Mardia", "Kaare Christensen"
    ,"Kah Kay Sung", "Kai-Fu Lee", "Kai-Uwe Hinrichs"
    ,"Kaiming He", "Kameshwar Prasad", "Kang Zhang"
    ,"Kara Swisher"
    ,"Karen A. Cerulo", "Karen C. Johnson", "Karen Carr", "Karen F. Berman", "Karen Hao"
    ,"Karen Horney", "Karen L. Mohlke", "Karen Oegema", "Karestan C. Koenen"
    ,"Karestan Koenen", "Kari Stefansson", "Karim R. Lakhani", "Karin Broberg", "Karin Strauss"
    ,"Karl Friston", "Karl J. Friston", "Karl J. Holzinger", "Karl Pearson", "Karl Popper"
    ,"Karl Zilles", "Karla Miller", "Karthik Muralidharan"
    ,"Katalin Karik\243", "Katalin Susztak", "Kate Devlin", "Kate Tchanturia"
    ,"Kate Tilling", "Katerina Douka", "Katherine A. Rawson"
    ,"Katherine Baicker", "Katherine Belov"
    ,"Katherine L. Milkman", "Katherine S. Brehme", "Katherine S. Pollard", "Kathleen D. Vohs"
    ,"Kathleen McGarry", "Kathleen Merikangas", "Kathleen Mullan Harris", "Kathryn Fox"
    ,"Kathryn Graddy", "Kathryn North", "Kathryn Paige Harden", "Kathryn Roeder", "Kathryn S. McKinley"
    ,"Kathryn T. Hall", "Kathy Niakan", "Kathy Yelick", "Katia Bertoldi", "Katia Sycara"
    ,"Katie A. McLaughlin", "Katja Grace", "Katrin Amunts"
    ,"Katrina A. B. Goddard", "Kavita Bala"
    ,"Kay Amert", "Kay Redfield Jamison", "Kay Tee Khaw", "Kay-Tee Khaw", "Kay-Yut Chen"
    ,"Kazuya Tsurumaki"
    ,"Keith Baverstock", "Keith Bradsher", "Keith Dobney"
    ,"Keith E. Whitfield", "Keith F. Otterbein", "Keith Humphreys", "Keith J. Holyoak", "Keith Maddox"
    ,"Ken A. Paller"
    ,"Ken Nakayama", "Ken Silverstein"
    ,"Kenneth A. Dodge", "Kenneth B. Clark", "Kenneth E. Boulding", "Kenneth E. Stager"
    ,"Kenneth G. Libbrecht", "Kenneth J. Arrow", "Kenneth J. Gergen", "Kenneth L. Davis", "Kenneth Offit"
    ,"Kenneth S. Kendler", "Kenneth Silverman", "Kent C. Berridge"
    ,"Kerstin Lindblad-Toh", "Kevin Buzzard", "Kevin Fu"
    ,"Kevin G. Lynch", "Kevin Leyton-Brown"
    ,"Kevin M. Beaver", "Kevin M. Esvelt", "Kevin M. Murphy", "Kevin N. Laland"
    ,"Kevin Roose"
    ,"Kieran Healy"
    ,"Kingsley Davis", "Kiran Musunuru", "Kirby Deater-Deckard"
    ,"Kirsten Grind", "Kiyoharu Aizawa", "Klaus M. Schmidt", "Klaus-Peter Lesch"
    ,"Klaus-Robert M\252ller", "Knut Schmidt-Nielsen", "Konrad Kording", "Konrad K\246rding"
    ,"Kostas Daniilidis", "Krishna Chatterjee"
    ,"Krishna Shenoy", "Krishna V. Shenoy", "Krishnamachari Srinivasan", "Krishnendu Chatterjee"
    ,"Krista Fischer", "Kristen Grauman", "Kristen Olson", "Kristian Kersting", "Kristian Tambs"
    ,"Kristine Beate Walhovd", "Kristine Yaffe", "Kristofer S. J. Pister"
    ,"Krste Asanovic", "Kun Zhou", "Kunle Olukotun", "Kuo-En Chang"
    ,"Kurt Goldstein", "Kurt G\246del", "Kurt Keutzer", "Kurt Lewin"
    ,"Kyle Bagwell", "Kyle Cranmer"
    ,"K\229re Berg", "L. A. Levin", "L. Adrienne Cupples"
    ,"L. C. Knights", "L. L. Larmore", "Ladan Shams", "Ladislav Mnacko"
    ,"Lalji Singh", "Lan Zhang", "Lant Pritchett", "Larissa MacFarquhar"
    ,"Larry F. Abbott", "Larry J. Seidman", "Larry Page"
    ,"Larry S. Davis", "Larry Shepp", "Larry Shiner", "Lars Arge"
    ,"Lars Chittka", "Lars Klareskog"
    ,"Lars Penke", "Lars Vatten", "Lars Wallentin"
    ,"Laura Arrillaga-Andreessen", "Laura D. Kubzansky"
    ,"Laura Kubzansky", "Laura L. Carstensen", "Laura Spinney"
    ,"Laura Starks", "Lauren B. Alloy", "Lauren Meyers", "Lauren Scott", "Laurence Henry Tribe"
    ,"Laurence R. Iannaccone", "Laurence Steinberg", "Laurent Itti", "Laurent Keller"
    ,"Laurent Mottron", "Lawrence B. Schook", "Lawrence Badash", "Lawrence H. Keeley"
    ,"Lawrence H. White", "Lawrence K. Altman", "Lawrence M. Lidsky", "Lawrence Page", "Lawrence Paulson"
    ,"Lawrence Person", "Lawrence Weschler", "Lawrence Wright"
    ,"Leah Boustan", "Leah Stokes", "Leanne M. Williams", "Leda Cosmides"
    ,"Lee A. Thompson", "Lee Altenberg", "Lee Ehrman", "Lee J. Cronbach", "Lee Jussim"
    ,"Lee Kuan Yew", "Lee Rainwater", "Leela Chess Zero", "Leena Peltonen"
    ,"Lei Han"
    ,"Leif Edward Ottesen Kennair", "Len Shustek", "Lenore Jacobson", "Leo Breiman"
    ,"Leon Bottou", "Leon J. Kamin", "Leon O. Chua", "Leona E. Tyler", "Leonard Carmichael"
    ,"Leonard J. Savage", "Leonard Neidorf", "Leonard Uhr", "Leonid A. Gavrilov", "Leonid A. Levin"
    ,"Leonid Kruglyak", "Leonidas Guibas", "Leroy Cronin", "Lesley Hoyles"
    ,"Leslie A. Lyons", "Leslie Ann Goldberg", "Leslie Bernstein", "Leslie C. Aiello", "Leslie D. Leve"
    ,"Leslie Jamison", "Leslie Lamport", "Leslie Pack Kaelbling"
    ,"Lester Luborsky", "Lester Mackey", "Lev B. Levitin", "Lev Vaidman", "Lewis E. Braverman"
    ,"Lewis Hyde", "Lewis M. Terman", "Lewis R. Goldberg"
    ,"Lexing Ying", "Leysia Palen", "Li Cai", "Li Ding"
    ,"Li Fei-Fei", "Li Lian"
    ,"Lianne de Vries"
    ,"Lifan Yuan", "Lila Gleitman", "Lin Miao"
    ,"Lin Tian", "Linda Partridge", "Linda S. Gottfredson"
    ,"Linda Wolfe", "Lindon Eaves", "Lindsey A. Criswell"
    ,"Lior Pachter", "Liqun Luo", "Liran Carmel"
    ,"Lisa Bero", "Lisa Feldman Barrett"
    ,"Lisa Mirabello", "Lisa Schut", "Lisa Tauxe"
    ,"Lise Eliot", "Liu Binyan", "Livia Puljak", "Lloyd G. Humphreys", "Lluis Quintana-Murci"
    ,"Llu\237s Quintana-Murci", "Lon Cardon", "Lon R. Cardon", "Long Now Foundation"
    ,"Lora Aroyo", "Lord Bowden", "Loren Eiseley", "Lori Shapiro"
    ,"Lorin Crawford", "Lorne L. Dawson", "Lorrie Cranor", "Lotte Hedeager"
    ,"Louis D. Matzel", "Louis Guttman", "Louis J. Muglia"
    ,"Louis J. Ptacek", "Louis L. Thurstone", "Louis Leon Thurstone", "Louis-Philippe Morency"
    ,"Louise Arseneault", "Louise Ryan"
    ,"Louise Slade", "Louise Wilson", "Lowell Wood", "Lu Cheng"
    ,"Lu Xie"
    ,"Lubomir Feldek", "Luca Cardelli", "Luca Maria Gambardella"
    , "Lucas Chancel", "Luciano Floridi", "Lucy Blake"
    ,"Lucy van Dorp", "Ludger Woessmann"
    ,"Luis Ceze", "Luis Villa", "Luis W. Alvarez"
    ,"Lutz J\228ncke", "Lyle F. Schoenfeldt", "Lyle H. Ungar", "Lyle Ungar"
    ,"Lyn R. Griffiths", "Lynn B. Jorde", "Lynn DeLisi", "Lynn E. DeLisi", "Lynn Etheridge Davis"
    ,"Lynn Hasher", "Lynn M. LoPucki", "Lynn R. Goldman", "Lynn Vavreck", "L\233on Bottou"
    ,"M. Brent Donnellan", "M. Brewster Smith", "M. C. Bradbrook", "M. Frans Kaashoek"
    ,"M. Maria Glymour", "M. Thomas P. Gilbert", "M. Todd Henderson", "Mac King", "Maciej Ceglowski"
    ,"Maciej Henneberg", "Madhu Khanna", "Madison Bentley", "Mads Melbye"
    ,"Mae Jemison", "Magdalena Zernicka-Goetz", "Magnus Johannesson", "Magnus Nordborg"
    ,"Mahzarin R. Banaji", "Maiken Nedergaard", "Mamoru Oshii"
    ,"Maneesh Agrawala", "Manfred K. Warmuth", "Manfred Milinski"
    ,"Manlio Vinciguerra", "Manolis Kellis"
    ,"Manuel Blum", "Manuela Veloso"
    ,"Mara Mather", "Marc A. Suchard", "Marc H. Bornstein", "Marc Hauser"
    ,"Marc Lipsitch", "Marc N. Potenza", "Marc Sageman", "Marc Sangnier", "Marc Tischkowitz"
    ,"Marcelo O. Magnasco", "Marcia K. Johnson", "Marcia Ory"
    ,"Marcus Hutter", "Margaret A. Meyer", "Margaret A. Pericak-Vance"
    ,"Margaret A. Tucker", "Margaret Burchinal", "Margaret Gatz", "Margaret J. Snowling"
    ,"Margaret Rosario", "Margaret S. Livingstone", "Margarita Guerrero", "Margie E. Lachman"
    ,"Margit Osterloh", "Mari Ostendorf", "Maria Grazia Roncarolo"
    ,"Maria Lucia Yanguas", "Maria M. Klawe", "Maria-Florina Balcan"
    ,"Marian Croak", "Marian Knight", "Marian Neuhouser", "Marianne Bertrand", "Marianne Schmid Mast"
    ,"Marianne Simmel", "Marie-Laure Ryan", "Marilyn Jager Adams", "Marilyn Strathern"
    ,"Marilynn B. Brewer", "Marina Butovskaya", "Mario Maj", "Mario Szegedy"
    ,"Marion Leboyer", "Marios Papaefthymiou", "Marius Lindauer", "Mariza de Andrade"
    , "Marjolein Kriek", "Mark A. McDaniel"
    ,"Mark D. McDonnell"
    ,"Mark D. Shriver", "Mark D. West", "Mark Gerstein", "Mark Girolami", "Mark Granovetter"
    ,"Mark Alan Horowitz", "Mark I. McCarthy", "Mark J. Daly"
    ,"Mark Kirkpatrick", "Mark Lathrop", "Mark Mazzetti"
    ,"Mark Miodownik", "Mark Moss", "Mark P. Mattson"
    ,"Mark P. Taylor", "Mark Phillips", "Mark Rowland", "Mark Russinovich"
    ,"Mark S. Blumberg", "Mark Schaller", "Mark Seal"
    ,"Mark Skidmore", "Mark Stoneking", "Mark T. Greenberg", "Mark Tester", "Mark Tushnet"
    ,"Mark Twain", "Mark Warschauer", "Markku Laakso", "Markus Grompe"
    ,"Markus Gross", "Markus Reitzig", "Marlene Behrmann", "Marta Kwiatkowska"
    ,"Marta Zlatic", "Marten Scheffer", "Martha Clare Morris"
    ,"Martha Mendoza", "Martha White", "Martie G. Haselton", "Martin A. Nowak", "Martin E. P. Seligman"
    ,"Martin Elliott", "Martin Ellison", "Martin Feldstein", "Martin Gardner", "Martin Hautzinger"
    ,"Martin Hrab\283 de Angelis", "Martin J. Klein"
    ,"Martin L. West", "Martin L. Yarmush", "Martin McKee"
    ,"Martin Picard", "Martin Samuels"
    ,"Martin Scherer", "Martin Shkreli", "Martin Vechev"
    ,"Martin Waldseem\252ller", "Marvin D. Dunnette", "Mary Ann Glynn", "Mary Cannon", "Mary Cushman"
    ,"Mary Czerwinski", "Mary D\8217Alton", "Mary Evelyn Tucker", "Mary G. Dietz", "Mary Isaacson"
    ,"Mary K. Rothbart", "Mary L. Marazita", "Mary Lee Smith", "Mary Oliver", "Mary Whitton"
    ,"Marylyn D. Ritchie", "Marylyn Ritchie"
    ,"Masaru Tomita", "Masashi Yanagisawa"
    ,"Masayo Takahashi", "Massimo Polidoro", "Matei Zaharia"
    ,"Matias D. Cattaneo", "Matja\382 Perc", "Matt Blaze"
    ,"Matt Kaeberlein", "Matt McGue"
    ,"Matteo Carandini"
    ,"Matthew Butterick", "Matthew C. Keller", "Matthew Cobb", "Matthew Connelly", "Matthew Cook"
    ,"Matthew E. Kahn", "Matthew Gentzkow", "Matthew Hurles"
    ,"Matthew J. Salganik", "Matthew K. Nock"
    ,"Matthew McGue", "Matthew O. Jackson"
    ,"Matthew P. Walker", "Matthew S. Johnson", "Matthew Weinzierl"
    ,"Matthias Doepke", "Matthias Egger", "Matthias Grossglauser"
    ,"Matthias H. Tsch\246p", "Matthias Meyer", "Matthias Niessner", "Matthias Schonlau"
    ,"Maureen Dowd", "Maureen E. Raymo", "Maurice Ptito", "Mauricio R. Delgado"
    ,"Mauricio Tohen", "Max Abrahms", "Max Bazerman", "Max Norman"
    ,"Max Tegmark"
    ,"Max Welling", "Maya Shankar"
    ,"Megan Smith"
    ,"Megan Twohey", "Mehryar Mohri", "Mei Li", "Meike Bartels"
    ,"Melanie Davies", "Melanie Mitchell", "Melinda Mills"
    ,"Melissa A. Wilson", "Melissa Dell", "Melvyn B. Nathanson"
    ,"Menachem Kaiser", "Menelas N. Pangalos", "Meredith Ringel Morris"
    ,"Meredith Yeager", "Met Opera", "Mi Zhang"
    ,"Michael A. Sutton", "Michael Allaby", "Michael B. Bracken"
    ,"Michael B. Elowitz", "Michael B. Fossel", "Michael Bang Petersen", "Michael Boehnke"
    ,"Michael Bond", "Michael Bronstein", "Michael C. Frank"
    , "Michael C. Neale", "Michael C. O\8217Donovan", "Michael C. Seto"
    ,"Michael D. Fox", "Michael D. Rugg"
    ,"Michael Daniels", "Michael E. Goddard", "Michael E. Greenberg", "Michael E. Hochberg"
    ,"Michael Elad", "Michael Elowitz", "Michael Erard", "Michael Ettlinger"
    ,"Michael Goddard", "Michael Greenstone", "Michael Gschwind", "Michael Hauser"
    ,"Michael Hornberger", "Michael Hout", "Michael Huemer", "Michael H\228usser", "Michael I. Jordan"
    ,"Michael I. Norton", "Michael I. Posner", "Michael J. Black", "Michael J. Joyner"
    ,"Michael J. Mina", "Michael J. Spivey", "Michael J. Tarr", "Michael J. Thun"
    ,"Michael Kandel", "Michael Kearney", "Michael Kremer"
    ,"Michael Kumhof", "Michael L. Littman", "Michael L. Tushman"
    ,"Michael Lewis", "Michael Li", "Michael Littman", "Michael Lounsbury", "Michael Lynskey"
    ,"Michael Macy", "Michael Maschler", "Michael Mitzenmacher"
    ,"Michael Muthukrishna", "Michael Neale", "Michael O\8217Boyle"
    ,"Michael P. Snyder", "Michael Ristow", "Michael Roden"
    ,"Michael Rutter", "Michael S. Weisbach", "Michael Sheetz"
    ,"Michael Specter", "Michael Stokes Paulsen", "Michael Swanwick", "Michael T. Gabbett"
    ,"Michael T. Hannan", "Michael Tomasello", "Michael Travisano", "Michael W. Clune", "Michael Wertheimer"
    ,"Michael Wigler", "Michael Zhang", "Michael von Gr\252nau", "Michal Irani", "Michal Kosinski"
    ,"Michel Boivin", "Michel Georges", "Michel Poulain", "Michele K. Evans"
    ,"Michele Knobel", "Michele Ramsay"
    ,"Michelle LaRue", "Michelle Luciano", "Mich\232le Ramsay", "Microsoft Research", "Miguel A. L. Nicolelis"
    ,"Mihaela van der Schaar", "Mihaly Csikszentmihalyi"
    ,"Miia Kivipelto", "Mike Darwin", "Mike Markkula"
    ,"Mike Paterson", "Mike Stoolmiller", "Mike Tomkies"
    ,"Mikkel Thorup", "Mila Haugova", "Milan M. \262irkovi\263", "Milan Rufus", "Milan Vojnovic"
    ,"Miles A. Tinker", "Miles Hewstone", "Milo Urban", "Milos R. Popovic", "Milton Diamond"
    ,"Min Gu", "Min Sun", "Min Xu", "Min Zhuo"
    ,"Ming C. Lin", "Ming T. Tsuang", "Ming Tsuang"
    ,"Mingyan Liu", "Mira Murati", "Mirella Lapata"
    ,"Miron Zuckerman", "Miroslav V\225lek", "Mitchell J. Nathan"
    ,"Molly Crockett", "Molly Przeworski", "Mona Diab", "Mona Lynch", "Moni Naor"
    ,"Monica Driscoll", "Monica Morell", "Monica S. Lam", "Monique M. B. Breteler", "Montgomery Slatkin"
    ,"Montserrat Garc\237a-Closas", "Mor Naaman", "Morgan Stanley", "Morris H. DeGroot", "Morris Moscovitch"
    ,"Morton H. Halperin", "Moses Charikar", "Mosharaf Chowdhury"
    ,"Moshe Szyf", "Moxie Marlinspike"
    ,"Muin J. Khoury", "Munir Pirmohamed", "Murielle Bochud"
    ,"Murray Shanahan", "Mustafa Suleyman", "Myrna M. Weissman", "N. Asokan"
    ,"N. Gregory Mankiw", "Nachoem Wijnberg", "Naftali Tishby"
    ,"Nambury S. Raju", "Nan Laird", "Nan Lin", "Nancy A. Moran"
    ,"Nancy Adler", "Nancy Bayley", "Nancy C. Andreasen", "Nancy Fulda", "Nancy J. Cox"
    ,"Nancy Kanwisher", "Nancy L. Pedersen", "Nancy L. Segal", "Nancy Pedersen", "Nancy Qian"
    ,"Nancy Wang", "Nando de Freitas", "Naomi Habib"
    ,"Naomi R. Wray", "Naomi Wray", "Nat Friedman"
    ,"Nathan A. Fox", "Nathan Brody", "Nathan W. Pyle"
    ,"Nathaniel David", "Nathaniel Weyl", "National Academies of Sciences", "Naveed Sattar"
    ,"Neal L. Benowitz", "Neal Stephenson", "Neale Mahoney"
    ,"Neil Malhotra", "Neil Perry", "Neil Risch", "Neil Sloane"
    ,"Neil Small", "Neil Weste", "Nell Greenfieldboyce", "Nelson Cowan", "Nelson Goodman"
    ,"Nenad Sestan", "New York Times", "Nicholas A. Christakis", "Nicholas Bloom", "Nicholas Christakis"
    ,"Nicholas G. Martin"
    ,"Nicholas H. Barton", "Nicholas Humphrey", "Nicholas J. Wareham", "Nicholas J. White", "Nicholas Johnson"
    ,"Nicholas Nicastro", "Nicholas Polson"
    ,"Nicholas Wareham", "Nick Barton", "Nick Black", "Nick Chater"
    ,"Nick Craddock", "Nick Montfort", "Nick Walton"
    ,"Nicky Best", "Nicola Clayton", "Nicola Persico", "Nicolai Rubinstein"
    ,"Nicole Boivin", "Nicole Lazar", "Nicole Schupf"
    ,"Nicole Soranzo", "Nigel Paneth", "Nigel R. Franks", "Nigel Stocks"
    , "Nikhil Tandon", "Niklaus Wirth", "Nikolai Fyodorovich Fyodorov"
    ,"Nikolaus Rajewsky"
    ,"Nilanjan Chatterjee", "Nilay Patel", "Nils Lid Hjort", "Nina G. Jablonski"
    ,"Nina Wedell", "Ning Lu"
    ,"Nir Barzilai", "Nir Friedman", "Nir Shavit"
    ,"Niren Murthy", "Nita G. Forouhi", "Noah A. Rosenberg", "Noah Carl", "Noah Fierer"
    ,"Nora D. Volkow"
    ,"Nora S. Newcombe", "Norbert Benecke", "Norbert Schwarz", "Norbert Wiener", "Norman F. Maier"
    ,"Norman Hammond", "Norman Jouppi", "Norman McQuown", "Norman P. Jouppi"
    ,"Norman R. F. Maier", "Norman Sartorius", "Norman Thomas di Giovanni", "Norwood Russell Hanson", "Novo Nordisk"
    ,"No\233mie Elhadad", "Nupur Lala", "Nuria Oliver", "Nutrition Reviews"
    ,"Oh You Pretty Things", "Olaf Blanke", "Olaf Sporns"
    ,"Olav Sorenson", "Ole Henrik Magga", "Oleg Sushkov", "Olga Russakovsky"
    ,"Oliver Heaviside"
    ,"Olle H\228ggstr\246m", "Olufunmilayo I. Olopade"
    ,"Omar Wasow", "Onur G\252nt\252rk\252n", "Open Science Collaboration"
    ,"Ophelia Deroy", "Ophir Klein", "Oren Etzioni", "Oriol Vinyals", "Orrin Devinsky"
    ,"Oscar Kempthorne", "Oskar van Deventer", "P. A. P. Moran"
    ,"P. C. Mahalanobis", "P. Eline Slagboom", "P. N. Suganthan", "P22 Type Foundry", "Pablo Kuri-Morales"
    ,"Pak Chung Sham", "Pak Sham", "Pallab Ghosh"
    ,"Pamela A. Silver", "Pamela B. Davis", "Pamela Herd", "Pamela McCorduck", "Pamela Sklar"
    ,"Panayiota Poirazi", "Pankaj Patel"
    ,"Pankaj Sharma", "Panos Deloukas", "Paola Giuliano", "Paola Sebastiani", "Paolo Boffetta"
    ,"Paolo Fusar-Poli", "Parag Pathak", "Pardis C. Sabeti", "Paresh Dandona"
    ,"Paris Buttfield-Addison", "Parker Hill", "Partha Ghosh", "Parthasarathy Ranganathan"
    ,"Pascal Boyer", "Pascale Fung", "Pascaline Dupas", "Patricia A. Reuter-Lorenz"
    ,"Patricia Coogan", "Patricia Devine", "Patricia H. Miller", "Patricia J. Bauer", "Patricia L. Dudley"
    ,"Patricia Michie", "Patricia Moore", "Patricia T. Michie"
    ,"Patrick Baud", "Patrick Bolton", "Patrick Collison", "Patrick D. Wall"
    ,"Patrick F. Sullivan", "Patrick J. Curran"
    ,"Patrick J. Stover", "Patrick Kline"
    ,"Patrick Maynard Stuart Blackett", "Patrick McClure", "Patrick McDaniel", "Patrick McGorry"
    , "Patrick Phillips", "Patrick Thiran", "Patrick Wyatt"
    ,"Pattie Maes", "Paul A. David", "Paul A. Samuelson"
    ,"Paul B. Baltes", "Paul Christiano"
    ,"Paul E. Meehl", "Paul E. Peterson", "Paul F. Lazarsfeld", "Paul Fussell", "Paul G. Kwiat"
    ,"Paul Glasziou", "Paul Grieco", "Paul H. Nitze", "Paul Irwing", "Paul J. Heald"
    ,"Paul Krugman", "Paul L. Harris", "Paul M. Ridker", "Paul M. Romer"
    ,"Paul Milgrom", "Paul Nyquist", "Paul P. Glasziou", "Paul Resnick"
    ,"Paul Rozin", "Paul S. Appelbaum", "Paul S. Freemont", "Paul Samuelson"
    ,"Paul Smolensky", "Paul Stamets", "Paul Syverson", "Paul Thagard", "Paul Thomas Young"
    ,"Paul Tough", "Paul Veyne", "Paul Vitanyi", "Paul W. Brand", "Paul W. Ewald"
    ,"Paul W. Franks", "Paul Webley", "Paul Weindling", "Paul van Geert", "Paul van Oorschot"
    ,"Paula R. Pietromonaco", "Paulien Hogeweg", "Paulo Shakarian"
    ,"Pavel A. Pevzner", "Peder Mortensen", "Pedro Domingos"
    ,"Peer Bork", "Peggy J. Kleinplatz"
    ,"Peng Shi"
    ,"Peng Tee Khaw"
    ,"Penn State University", "Penny Gordon-Larsen", "Perdita Barran", "Perminder Sachdev", "Persi Diaconis"
    ,"Pete Hatemi", "Peter Arcidiacono", "Peter B. Medawar", "Peter C. B. Phillips"
    ,"Peter C. Fishburn", "Peter C. G\248tzsche", "Peter D. Eimas", "Peter Dayan"
    ,"Peter Donnelly", "Peter E. Hart", "Peter Eisenman", "Peter F. Buckley"
    ,"Peter Gacs", "Peter Godfrey-Smith", "Peter Goodhand", "Peter Grassberger", "Peter H. Rossi"
    ,"Peter H. Schonemann", "Peter Hagoort", "Peter Hajek", "Peter J. Bentley", "Peter J. Boettke"
    ,"Peter J. Denning", "Peter J. Rentfrow", "Peter J. Richerson", "Peter J. Wagner"
    ,"Peter Jaros", "Peter K. Gregersen", "Peter K. Hatemi", "Peter Klatsky"
    ,"Peter M. Kogge", "Peter M. Lansdorp", "Peter M. Neumann", "Peter M. Visscher", "Peter McGuffin"
    ,"Peter N. Devreotes", "Peter Naur", "Peter Norvig"
    ,"Peter Palese", "Peter Pistanek", "Peter Propping", "Peter Richtarik", "Peter Riederer"
    ,"Peter S. Bearman", "Peter Sheridan Dodds", "Peter Shor", "Peter St George-Hyslop", "Peter Stansky"
    ,"Peter Szatmari", "Peter T. Fox", "Peter T. Leeson"
    ,"Peter Thiel", "Peter Todd", "Peter Wade", "Peter Winkler"
    ,"Peter Wonka", "Peter Zajac", "Petr Beckmann"
    ,"Petra Moser", "Pew Research Center", "Peyman Milanfar", "Philip  L. De Jager"
    ,"Philip A. Vernon", "Philip Asherson", "Philip Awadalla", "Philip Ball", "Philip De Jager"
    ,"Philip E. Tetlock", "Philip E. Vernon", "Philip J. Davis", "Philip K. Maini", "Philip Kraft"
    ,"Philip L. De Jager", "Philip Sabin", "Philip Scheltens"
    ,"Philip Yancey", "Philipp Kanske", "Philipp Koehn"
    ,"Philippe Autier", "Philippe Charlier", "Philippe Ciais", "Philippe Flajolet", "Philippe Froguel"
    ,"Philippe Kruchten", "Phillip A. Sharp", "Phyllis Chesler", "Pierre Baldi"
    ,"Pierre Pinson", "Pierre-Simon Laplace", "Pierre-Yves Oudeyer", "Pieter Abbeel", "Pietro De Camilli"
    ,"Pietro Perona", "Pinchas Cohen", "Planet Money", "Polina Anikeeva"
    , "Pontiano Kaleebu", "Pontus Skoglund", "Pony Preservation Project"
    , "Poul-Henning Kamp", "Pradeep Dubey", "Pranab Bardhan"
    ,"Preslav Nakov", "Price V. Fishback", "Przemyslaw Prusinkiewicz", "Psychiatric Genomics Consortium"
    ,"Pushmeet Kohli", "Pushpak Bhattacharyya", "Qi Dong"
    ,"Qi Tian"
    ,"Qian Tang", "Qian Zhang", "Qiang Du"
    ,"Qiang Yang"
    ,"Quinn McNemar", "Quoc V. Le"
    ,"R. A. Fisher", "R. A. Lafferty", "R. A. McConnell", "R. A. Radford", "R. B. Braithwaite"
    ,"R. G. Collingwood", "R. J. Mical", "R. Kent Dybvig"
    ,"R. L. Glass", "R. L. Gregory", "R. L. Mills", "R. L. Plackett", "R. M. May"
    ,"R. N. Bracewell", "R. Preston McAfee", "R. S. Woodworth", "R. Scott Bakker"
    ,"R. Stanley Williams", "R. Travis Osborne", "R. W. Brockett", "R. Watts", "Rachel Barney"
    ,"Rachel Batterham", "Rachel Bernstein", "Rachel Laudan", "Rachelle S. Doody", "Rachid Guerraoui"
    ,"Radha Poovendran", "Rae Silver", "Rafael de Cabo", "Raffi Khatchadourian"
    ,"Raghu Rajan", "Raheem Beyah", "Rahul Desikan"
    ,"Rahul Sarpeshkar", "Rajeev Motwani", "Rajesh P. N. Rao"
    ,"Ralph A. Bagnold", "Ralph C. Merkle", "Ralph Hertwig", "Ralph L. Sacco"
    ,"Ralph Rugoff", "Ralph V. L. Hartley", "Ralph W. Hull", "Ramesh Karri", "Ramesh Menon"
    ,"Ramesh Raskar", "Ramesh Sitaraman"
    ,"Ranajit Chakraborty", "Randal Burns", "Randall Collins", "Randall Munroe"
    ,"Randall W. Engle", "Randi Hutter Epstein", "Randy L. Buckner", "Ranveer Chandra"
    ,"Rapha\235l Li\233geois", "Raquel E. Gur", "Raquel Fern\225ndez", "Raquel Gur"
    ,"Raquel Urtasun", "Rasmus Kleis Nielsen", "Ravi Gupta"
    ,"Ravi Kalhan", "Ray Bradbury", "Ray Bull", "Ray Kurzweil"
    ,"Ray L. Birdwhistell", "Ray Monk", "Rayhan Asat", "Raymond B. Cattell", "Raymond E. Fancher"
    , "Raymond J. Dolan", "Raymond J. Mooney", "Raymond Mooney"
    ,"Raymond S. Nickerson", "Razib Khan", "Rebecca A. Hubbard"
    ,"Rebecca Andridge", "Rebecca D. Jackson", "Rebecca Goldstein", "Rebecca Landa"
    ,"Rebecca Saxe", "Rebecca Struthers"
    ,"Rebecca Surman", "Rebecca W. Rimel", "Rebecca Willett", "Regina Barzilay"
    ,"Regina G. Ziegler", "Reid Hoffman", "Reiko Tomii"
    ,"Reinhard Wilhelm", "Reinhardt M\248bjerg Kristensen", "Remi Gribonval"
    ,"Ren Ng", "Rene Hurlemann", "Rene J. Dubos", "Renee Johnson"
    ,"Ren\233 J. Dubos", "Ren\233 S. Kahn", "Ren\233 Veenstra", "Reuben Hersh", "Reuven Gal"
    ,"Rex Jung", "Reza Malekzadeh", "Rich Sutton", "Richard A. Friedman", "Richard A. Gardner"
    ,"Richard A. Harshman", "Richard A. Posner", "Richard A. Weinberg"
    ,"Richard Baraniuk", "Richard Bonneau"
    ,"Richard D. Arvey", "Richard Danzig", "Richard Delgado", "Richard Doll"
    ,"Richard E. Boyatzis", "Richard E. Lenski", "Richard E. Mayer", "Richard E. Nisbett"
    ,"Richard E. Snow", "Richard E. Tremblay", "Richard Feynman"
    ,"Richard G. Baraniuk", "Richard G. Frank", "Richard H. Thaler", "Richard Hamming"
    ,"Richard Hanania", "Richard J. Davidson", "Richard J. Haier", "Richard J. Hatchett"
    ,"Richard J. Lipton", "Richard J. Murnane", "Richard J. Rose", "Richard J. Samuels"
    ,"Richard Jozsa", "Richard K. Wilson", "Richard Kronick", "Richard L. Solomon"
    ,"Richard Landes", "Richard Lathe", "Richard Lynn"
    ,"Richard M. Karp", "Richard M. Myers", "Richard Maudsley", "Richard N. Aslin", "Richard N. Holdaway"
    ,"Richard O. Duda", "Richard P. Bentall", "Richard P. Ebstein", "Richard P. Lifton"
    ,"Richard Peto", "Richard S. Bird", "Richard S. Cooper", "Richard S. Sutton"
    ,"Richard Schmalensee", "Richard Villems", "Richard W. Hamming", "Richard W. Murray"
    ,"Richard W. Wrangham", "Richard Wiseman", "Richard Zeckhauser", "Richard Zemel"
    ,"Richie Poulton", "Rick A. Kittles", "Rick Kittles"
    ,"Risto Miikkulainen", "Roald Dahl", "Rob M. van Dam"
    ,"Rob Reich", "Rob Stein", "Robb Willer", "Robert A. Baker", "Robert A. Baron"
    ,"Robert A. Bjork", "Robert A. Brightman", "Robert A. Gordon", "Robert A. Millikan"
    ,"Robert A. Scott", "Robert A. Wild", "Robert B. Cialdini", "Robert B. Darnell"
    ,"Robert Bjork", "Robert Brandon", "Robert Bringhurst", "Robert Brustein"
    ,"Robert C. Allen", "Robert C. Elston", "Robert C. Green"
    ,"Robert C. Nichols", "Robert Cialdini"
    ,"Robert D. Gibbons", "Robert Desimone", "Robert E. Bixby", "Robert E. Emery"
    ,"Robert F. Krueger", "Robert Gaskins", "Robert Gerber"
    ,"Robert Gerlai", "Robert Greenfield", "Robert H. Brower", "Robert Harry Socolow"
    ,"Robert Hobbs", "Robert Irvine", "Robert J. Aumann", "Robert J. Gordon"
    ,"Robert J. LaLonde", "Robert J. MacCoun", "Robert J. Nemiroff", "Robert J. Shiller", "Robert J. Sternberg"
    ,"Robert Kanigel", "Robert Kleinberg", "Robert Kolker"
    ,"Robert Krulwich", "Robert Kurzban", "Robert L. Forward", "Robert L. Linn", "Robert L. Paarlberg"
    ,"Robert L. Sack", "Robert L. Spitzer", "Robert L. Thorndike", "Robert Langer"
    ,"Robert M. Hauser", "Robert M. May"
    ,"Robert M. Solow", "Robert M. Thorndike", "Robert M. Yerkes", "Robert Mankoff"
    ,"Robert Martinson", "Robert Metcalfe", "Robert P. Abelson"
    ,"Robert Plomin", "Robert R. Sears", "Robert Root-Bernstein"
    ,"Robert S. Rosenson", "Robert S. Woodworth", "Robert Schlaifer"
    ,"Robert Scoble", "Robert Slimbach", "Robert Stickgold", "Robert T. Knight"
    ,"Robert T. Pennock", "Robert Tibshirani", "Robert W. Cox", "Robert W. McCarley"
    ,"Robert \214stling"
    ,"Roberta Sinatra", "Roberto Car", "Roberto Cipolla", "Roberto Colom"
    ,"Roberto Esposito", "Roberto Toro", "Robin Carhart-Harris", "Robin Goldstein", "Robin Hanson"
    ,"Robin Haring", "Robin Lovell-Badge", "Robin M. Murray", "Robin Saikia"
    , "Rochelle Buffenstein", "Rodney L. Lowman"
    ,"Roger B. Myerson", "Roger C. Schank", "Roger Carpenter", "Roger D. Cone"
    ,"Roger G. Barker", "Roger Lewin", "Roger N. Shepard", "Roger R. Schell", "Roger T. Hanlon"
    ,"Roger Wattenhofer", "Rohan Gunaratna", "Rohit Varma"
    ,"Roland G. Fryer", "Roland R. Griffiths", "Rolf Dobelli", "Roman Kotov", "Ron Milo"
    ,"Ron Rosenbaum", "Ronald A. Fisher", "Ronald A. Howard", "Ronald C. Kessler"
    ,"Ronald Duncan", "Ronald J. Williams", "Ronald K. Siegel"
    , "Ronald L. Simons", "Ronald Rogowski", "Ronald S. Burt", "Ronald S. Wilson"
    ,"Ronald W. Davis", "Ronen Eldan", "Rong Zhang", "Ronin Network"
    ,"Ronke Olabisi", "Rory Collins", "Rosalind Picard", "Rosalind Raine"
    ,"Roshan Cools", "Ross Goodwin", "Ross J. Baldessarini", "Ross L. Prentice"
    ,"Ross Levine", "Roula Khalaf", "Roy Baumeister"
    ,"Roy F. Baumeister", "Roy H. Campbell", "Roy M. Anderson", "Roy Pea", "Rudolf Arnheim"
    ,"Rudolf Uher", "Rudolph E. Tanzi", "Rudyard Kipling"
    ,"Ruixiang Zhang", "Ruma Falk", "Rumena Bu\382arovska", "Ruslan Salakhutdinov"
    ,"Russ Altman", "Russel J. Reiter", "Russell A. Poldrack"
    ,"Russell Lande", "Russell Roberts", "Russell Spears"
    ,"Ruth E. Ley", "Ruth Faden", "Ruth M. J. Byrne", "Ruth Mace"
    ,"Ruth Nussinov", "Ruth O\8217Hara", "Ruth Shonle Cavan", "Ruut Veenhoven"
    ,"Ryan Dancey", "Ryan Espiritu", "Ryan Holiday"
    ,"Ryan Julian", "Ryan Sullivan", "Ryusuke Hikawa", "Ryuta Kawashima", "Ryuzo Yanagimachi"
    ,"R\252diger Fahlenbrach", "S. Alexandra Burt"
    ,"Sabine Fuss", "Sadek Wahba"
    ,"Salil Vadhan", "Salim Yusuf"
    ,"Sally Satel", "Salman Avestimehr", "Sam Altman"
    ,"Sam Gross", "Sam Kean", "Sam Kwong", "Sam Mercer", "Sam Peltzman"
    , "Sami Haddadin"
    ,"Samuel A. Stouffer", "Samuel D. Gosling", "Samuel Ginn", "Samuel Gosling", "Samuel J. Holmes"
    ,"Samuel L. Braunstein", "Samuel R. Buss", "Samuel S. Kortum"
    ,"Samuel S. Wineburg", "Samuel T. Cohen", "Samy Bengio"
    ,"Sander Greenland", "Sander van der Linden", "Sandra Scarr", "Sandu Popescu"
    ,"Sanja Fidler", "Sanjay Asthana", "Sanjay Ghemawat"
    ,"Sanjay Jain", "Sanjay Srivastava", "Santosh Vempala"
    ,"Sapna Maheshwari", "Sara A. Solla", "Sara M. Lewis"
    ,"Sara Seager", "Sarah A. Tishkoff", "Sarah Byford"
    ,"Sarah Ennis", "Sarah Haider", "Sarah Jeong", "Sarah Kreps"
    ,"Sarah Otto", "Sarah Wild"
    ,"Sarah York", "Sarah-Jayne Blakemore", "Sarit Kraus", "Sarnoff A. Mednick"
    ,"Satoshi Matsuoka", "Satoshi Nakamoto", "Satya Nadella", "Saul Perlmutter"
    ,"Saul Rosenzweig", "Saurabh Sinha"
    ,"Scale AI", "Scott Aaronson", "Scott E. Fahlman"
    ,"Scott Mahlke", "Scott O. Lilienfeld"
    ,"Scott Pelley", "Scott Shannon", "Scott Small", "Seamus Heaney"
    ,"Sean F. Reardon", "Sean M. Carroll"
    ,"Sebastian Brather", "Sebastian Deffner"
    ,"Sebastian Deterding", "Sebastian Thrun", "Sebastien Bubeck", "Sekar Kathiresan"
    ,"Sendhil Mullainathan", "Sepp Hochreiter", "Serena Chen"
    ,"Serge Belongie", "Sergei Guriev", "Sergey Brin", "Sergey Gavrilets", "Sergey Koren"
    ,"Sergey Titov", "Sergio Boixo"
    ,"Sergio Della Sala", "Seth Godin", "Seth Lloyd"
    ,"Seth Roberts", "Sewall Wright", "Seymour Papert", "Shadi Sadr", "Shafi Goldwasser"
    ,"Sham Kakade", "Shamsul Huda"
    ,"Shane Legg", "Shang-Hua Teng"
    ,"Shaomeng Wang", "Sharon Begley", "Sharon N. DeWitte", "Shaun Purcell", "Shawn Bayern"
    ,"Sheila McIlraith", "Sheldon C. Reed", "Shelley L. Berger", "Shelly Flagel"
    ,"Sheng Liu", "Sheri Fink", "Sherry Glied"
    ,"Sherwin Rosen", "Shih-Chii Liu", "Shih-Fu Chang"
    ,"Shih-Jen Hwang", "Shinji Higuchi", "Shinya Hasegawa", "Shirley Ho", "Shirley Wu"
    ,"Shirly Pinto", "Shlomo Benartzi", "Shlomo Moran", "Sholto Douglas"
    ,"Shoukhrat Mitalipov"
    ,"Shuchi Chawla", "Shwetak Patel"
    ,"Siddhartha Mukherjee", "Sidney Hemming", "Siegfried Bernfeld", "Silvia Paracchini", "Simin Liu"
    ,"Simine Vazire", "Simon Akam", "Simon Baron-Cohen", "Simon Campbell", "Simon Colton"
    ,"Simon E. Fisher", "Simon Fishel", "Simon G\228chter"
    ,"Simon Kelner", "Simon Lovestone"
    ,"Simone Pika", "Sing Bing Kang", "Siobhan Roberts"
    ,"Sohini Ramachandran", "Solomon E. Asch", "Song-Chun Zhu"
    ,"Sopan Deb", "Sophia Ananiadou", "Sophia Frangou", "Sophie von Stumm", "Soumen Chakrabarti"
    ,"Soumya Raychaudhuri", "Soung Chang Liew", "Sourav Chatterjee", "Spectrum 10K"
    ,"Spencer Heath", "Spyros Makridakis", "St. Clair McKelway"
    ,"Stacey B. Gabriel", "Stacey Gabriel", "Staffan Burenstam Linder", "Stan Boutin"
    ,"Stanislas Dehaene", "Stanislav Andreski", "Stanislaw Lem"
    ,"Stanis\322aw Lem", "Stanley A. Mulaik", "Stanley Coren", "Stanley L. Engerman", "Stanley M. Garn"
    ,"Stanley Reiter", "Stanley Schachter", "Stanton A. Glantz", "Stefan Bucher"
    ,"Stefan R. Bornstein", "Stefan Schaal", "Stefan Szeider", "Stefan Thurner"
    ,"Stefan Wurster", "Stefan Zary", "Stefania Serafin", "Stefanie Stantcheva"
    ,"Stefano DellaVigna", "Steffen Schmidt", "Stephan Collishaw"
    ,"Stephan Lewandowsky", "Stephan Ripke", "Stephan Zipfel", "Stephanie Forrest", "Stephanie J. London"
    ,"Stephanie Lin", "Stephen Ansolabehere", "Stephen C. Stearns"
    ,"Stephen Ceci", "Stephen E. Epstein", "Stephen E. Fienberg"
    ,"Stephen G. Waxman", "Stephen Hsu", "Stephen J. Ceci", "Stephen J. Elledge"
    ,"Stephen J. O\8217Brien", "Stephen J. Simpson", "Stephen L. Carter"
    ,"Stephen L. Macknik", "Stephen LaBerge", "Stephen Laurence", "Stephen M. Omohundro", "Stephen M. Stigler"
    ,"Stephen Machin", "Stephen Marche", "Stephen O\8217Rahilly", "Stephen Pacala"
    ,"Stephen R. Palumbi", "Stephen Stearns", "Stephen T. Ziliak"
    ,"Stephen V. Faraone", "Stephen W. Raudenbush", "Stephen W. Scherer", "Stephen Wolfram", "Stevan J. Arnold"
    ,"Steve Blank", "Steve Hoffmann", "Steve Horvath", "Steve Jurvetson"
    ,"Steve Ramirez", "Steve Rayner", "Steve Yegge"
    ,"Steven A. Frank", "Steven D. Hollon", "Steven D. Levitt", "Steven D\8217Hondt"
    ,"Steven E. Hyman", "Steven E. Nissen", "Steven Farber", "Steven G. Krantz", "Steven G. Vandenberg"
    ,"Steven Gangestad", "Steven H. Strogatz", "Steven Hsu", "Steven Hyman", "Steven J. Knapp"
    ,"Steven L. Salzberg", "Steven Laureys", "Steven Levy"
    ,"Steven M. Paul", "Steven N. Blair", "Steven N. Goodman", "Steven N. S. Cheung", "Steven Pinker"
    ,"Steven W. Gangestad", "Stewart Payne"
    ,"Stijn Van Nieuwerburgh", "Stuart Carlson", "Stuart Cheshire", "Stuart E. Dreyfus", "Stuart J. Ritchie"
    ,"Studio Khara", "Stylianos E. Antonarakis", "Sue Biggins", "Sue Gardner"
    ,"Sue Pedersen", "Suhas Diggavi", "Sujit Dey"
    ,"Sumio Watanabe", "Sumit Jain", "Sunil K. Ahuja"
    ,"Suresh Naidu", "Surya Ganguli", "Susan Athey", "Susan C. Alberts"
    ,"Susan C. Baker", "Susan E. Gathercole", "Susan E. Jackson", "Susan E. Mayer", "Susan Golombok"
    ,"Susan M. Wolf", "Susan Martin", "Susan Nolen-Hoeksema", "Susan Redline", "Susan Smalley"
    ,"Susan Stepney", "Susan T. Fiske", "Susan Whitfield-Gabrieli", "Susan Y. Bookheimer"
    ,"Susana Martinez-Conde", "Susannah Cahalan", "Suzana Herculano-Houzel", "Suzanne Bakken", "Svante P\228\228bo"
    ,"Sven Pettersson", "Svenn Torgersen", "Sy Montgomery", "Sylvia Wassertheil-Smoller", "S\233bastien Bubeck"
    ,"S\248ren Brunak", "T. C. Schneirla", "T. Douglas Price", "T. Hayashi"
    ,"T. J. Hamblin", "T. Rado", "T. W. Chaundy", "T. W. Robbins"
    ,"Tad Friend", "Tadayoshi Kohno", "Taha Yasseri", "Taissa S. Hauser"
    ,"Takashi Gojobori"
    ,"Takayuki Ito", "Tali Sharot", "Tamara Berg", "Tamer Ba\351ar"
    ,"Tamsin Ford", "Tanja Schultz", "Tanya Khovanova"
    ,"Tao Yang"
    ,"Tara Javidi"
    ,"Tatiana Foroud", "Tatjana Rundek", "Teck-Hua Ho"
    ,"Ted Kaehler", "Ted Nettelbeck", "Teddy Seidenfeld", "Teng Li"
    ,"Terah Lyons", "Terence Tao", "Teresa Amabile", "Terrence J. Sejnowski"
    ,"Terrie E. Moffitt", "Terrie Moffitt", "Terry Allen Winograd", "Terry Castle", "Terry Gaasterland"
    ,"Terry Winograd", "Tetsuo Najita", "Thad Starner", "Thalia C. Eley"
    ,"The Associated Press", "The British Psychological Society", "The Express Tribune", "The Harris Poll", "The Metropolitan Opera"
    ,"The Modern House", "The New York Times", "The Onion", "The Public Domain Review", "The Royal Swedish Academy of Sciences"
    ,"Theodore C. Schneirla", "Theodore P. Hill", "Theodore X. Barber"
    ,"Theodore von K\225rm\225n", "Theodosius Dobzhansky", "Thom Holwerda", "Thomas A. DiPrete", "Thomas A. Guglielmo"
    ,"Thomas A. Rando", "Thomas Bourgeron"
    ,"Thomas Dietterich"
    ,"Thomas E. Nichols", "Thomas Eisner", "Thomas Erdbrink"
    ,"Thomas Espeseth", "Thomas G. Dietterich", "Thomas Gilovich"
    ,"Thomas Hofmann", "Thomas Huang", "Thomas I. Miller"
    ,"Thomas J. Bouchard", "Thomas J. Carew", "Thomas Jefferson", "Thomas K. Landauer"
    ,"Thomas L. Griffiths", "Thomas Leopold", "Thomas M. Cover", "Thomas M. Klap\246tke"
    ,"Thomas Nagel", "Thomas Neumann"
    ,"Thomas R. Gingeras", "Thomas S. Dee", "Thomas S. Huang", "Thomas S. Ray"
    ,"Tie-Yan Liu", "Tiffany Stewart"
    ,"Tim D. Spector", "Tim Ferriss", "Tim Finin", "Tim H. Clutton-Brock", "Tim Hesterberg"
    ,"Tim Kraska", "Tim O\8217Reilly", "Tim Roughgarden", "Tim Spector"
    ,"Tim Tully", "Timo Ewalds", "Timothy A. Salthouse", "Timothy C. Bates"
    ,"Timothy C. Beers", "Timothy C. May", "Timothy D. Wilson", "Timothy F. Bresnahan", "Timothy Gowers"
    ,"Timothy J. Bartik", "Timothy Lillicrap", "Timothy M. Lenton", "Timothy R. Levine"
    ,"Timothy Z. Keith", "Timur Kuran", "Tina Eliassi-Rad"
    ,"Tinglong Dai"
    ,"Tobias Frere-Jones", "Toby Ord"
    ,"Todd D. Gould", "Todd K. Shackelford", "Todd Lencz", "Todd Shackelford"
    ,"Tom DeMarco"
    ,"Tom Jensen", "Tom Junod"
    ,"Tom Nicholas", "Tomas Chamorro-Premuzic", "Tomas Mikolov", "Tomaso Poggio"
    ,"Tomi Rantam\228ki", "Tommaso Toffoli", "Tom\225\353 \268erm\225k", "Tong Sun"
    ,"Toomas Kivisild", "Tor D. Wager", "Torkel Klingberg", "Torsten Hoefler"
    ,"Torsten Persson", "Tourette Syndrome", "Tracy Packiam Alloway", "Travis Hirschi", "Trevor Darrell"
    ,"Trevor Hastie", "Trevor W. Robbins", "Trisha Suppes", "Truman Lee Kelley"
    ,"Trygve J. B. Hoff", "Tuomas Sandholm", "Tyler Anbinder"
    ,"Tyler Cowen", "Tyler Jacks", "Tyrone D. Cannon"
    ,"Ufuk Akcigit", "Ulrich Kutschera", "Ulrich M\252ller"
    ,"Ulrich Trautwein", "Ulrike Schmidt", "Uma Ramakrishnan", "Umberto Eco"
    ,"United States Commission on Civil Rights", "United States District Court Southern District of New York", "United States District Court for the Eastern District of Pennsylvania", "Unity Biotechnology", "Urho Kujala"
    ,"Uri Alon", "Uri Gneezy", "Uri Simonsohn", "Uri Zwick", "Urie Bronfenbrenner"
    ,"Urs Fischbacher", "Ursula K. Le Guin", "Ursula M. Staudinger", "Ursula Rothlisberger"
    ,"Uwe Sunde", "Vadim N. Gladyshev"
    ,"Valerie M. Weaver", "Valery N. Soyfer", "Valsamma Eapen"
    ,"Valter D. Longo", "Vaneet Aggarwal", "Vaughan R. Pratt", "Veena Kumari", "Vegard Skirbekk"
    ,"Vera Demberg", "Vera Gorbunova", "Vera John-Steiner", "Vernon L. Smith"
    ,"Vernor Vinge", "Veronica Galvan", "Victor Chan"
    ,"Victor Goertzel", "Victor Haghani", "Victor Shapiro", "Victor W. Turner"
    ,"Victoria Leong", "Victoria Stodden", "Vijay Pereira"
    ,"Vinay Prasad", "Vince Calhoun", "Vincent Egan", "Vincent P. Crawford", "Vincent Savolainen"
    ,"Vinod Khosla", "Vinod Vaikuntanathan", "Virginia Heffernan", "Virginia Kidd"
    ,"Virginia Postrel", "Virpi Lummaa", "Vitalik Buterin", "Vitaly Shmatikov"
    ,"Viviane Slon", "Vladimir Kim", "Vladimir Kramnik", "Vladimir Vapnik", "Vladlen Koltun"
    ,"W. Bentley MacLeod", "W. Bruce Croft", "W. Grant Dahlstrom", "W. Keith Campbell", "W. Patrick McCray"
    ,"W. R. Ashby", "W. Ross Ashby", "W. Tecumseh Fitch", "W. Timothy Garvey", "Wallace E. Oates"
    ,"Walter Bodmer", "Walter C. Willett", "Walter Isaacson", "Walter J. Ong"
    ,"Walter Mischel", "Walter R. Dornberger", "Walter Scheidel", "Walter Sinnott-Armstrong", "Walter Y. Oi"
    ,"Warner R. Schilling", "Warren Weaver", "Wei Dai"
    ,"Wei Gao"
    ,"Wei Ji Ma"
    ,"Wei Xiong", "Wei Yu"
    ,"Weinan E", "Wellcome Trust Case Control Consortium", "Wells Tower", "Wen Gao"
    ,"Wen Shen"
    ,"Wendy B. Mendes", "Wendy Chung", "Wendy Johnson", "Wendy M. Williams"
    ,"Wendy Post", "Wendy S. Post", "Wendy Slutske", "Wenjun Zeng"
    ,"Wenyuan Xu", "Wesley R. Elsberry", "Wiebke Arlt", "Wiebke Bleidorn", "Wilfred Reilly"
    ,"Wilfrid Hodges", "Wilhelm Ketteler", "Will Martin"
    ,"Will Storr", "Willard Van Orman Quine", "Willem H. Ouwehand", "Willem Hendrik Ouwehand"
    ,"Willem Kuyken", "Willem M. de Vos", "William B. Lawson", "William B. Provine"
    ,"William Bennett Bean", "William Bracken"
    ,"William Bunney", "William C. Roberts"
    ,"William Dickens", "William Durden", "William E. Bunney", "William Easterly"
    ,"William G. Durden", "William G. Hill"
    ,"William Gibson", "William H. McClain", "William H. McRaven", "William H. Press", "William H. Warren"
    ,"William Iacono", "William Ickes"
    ,"William J. Broad", "William J. Dally"
    ,"William J. McGuire", "William James"
    ,"William Langewiesche", "William Lowe Bryan", "William Maurice Ewing", "William O\8217Donohue"
    ,"William R. Johnson", "William Revelle"
    ,"William Sealy Gosset", "William Shockley", "William T. Cefalu", "William T. Dickens", "William T. Freeman"
    ,"William W. Seeley", "Wim E. Crusio"
    ,"Wim van den Brink", "Winfried Denk", "Winfried Rief", "Wing Suen"
    ,"Wis\322awa Szymborska", "Wojciech Rytter", "Wojciech Zaremba", "Wolf Reik"
    ,"Wolfgang Maier", "Wolfgang Pesendorfer", "Wolfgang Stroebe"
    ,"Wolfgang Viechtbauer", "Wolfram Burgard", "Woo Suk Hwang", "Woo-Suk Hwang", "Wulfram Gerstner"
    ,"Xavier Gabaix", "Xi Yin"
    ,"Xiang Chen", "Xiang Zhang"
    ,"Xiao Xiao", "Xiao-Li Meng"
    , "Xiaoou Tang"
    ,"Xie Chen", "Xifeng Wu", "Xihong Lin"
    ,"Xin Meng"
    ,"Xin Zhou"
    ,"Xinwen Zhu", "Xinyi Xu"
    ,"Xuedong Huang", "Yaacov Trope"
    ,"Yang Shi"
    ,"Yaniv Altshuler", "Yaniv Erlich", "Yann LeCun", "Yannic Kilcher", "Yasheng Huang"
    ,"Yasuhiro Takeda"
    ,"Yee Whye Teh", "Yejin Choi"
    ,"Yi Ma", "Yi Rao"
    ,"Yi Yu"
    ,"Yi Zuo"
    ,"Yiling Chen"
    ,"Ying Guo", "Ying Lu", "Ying Xu"
    ,"Ying Zhu", "Ying-Hui Fu", "Yingying Chen", "Yinsheng Wang"
    ,"Yishan Wong", "Yoav Benjamini", "Yoav Shoham"
    ,"Yoh Iwasa", "Yoji Enokido", "Yolanda Gil", "Yolanda Moses"
    ,"Yong Liu", "Yong Rui", "Yong Tan", "Yong Zhao", "Yonggang Huang"
    ,"Yonhap News Agency", "Yoshihiro Kawaoka", "Yoshiyuki Tomino"
    ,"Yoshua Bengio", "Yossi Matias", "Young-Tae Chang", "Yu (Jeffrey) Hu"
    ,"Yu Shi"
    ,"Yu Xie", "Yuan Cao"
    ,"Yuan Hao", "Yuan He"
    ,"Yuan-Tsong Chen", "Yudhanjaya Wijeratne", "Yue Li"
    ,"Yuhua Wang"
    ,"Yuichi Shoda", "Yuji Ijiri", "Yukiyasu Kamitani", "Yulia Kovas"
    ,"Yuri Matiyasevich", "Yurii Nesterov"
    ,"Yutian Chen", "Yuval Elovici", "Yuval Peres", "Yuwen Zhang"
    ,"Yves Moreau", "Y\333ji Enokido"
    ,"Zaida Luthey-Schulten"
    ,"Zellig S. Harris", "Zenobia Jacobs", "Zenon Kulpa"
    ,"Zhengyou Zhang", "Zhi-Li Zhang", "Zhihong Chen"
    ,"Zhiping Weng"
    ,"Zicheng Liu", "Zoe Kourtzi"
    ,"Zoe R. Donaldson", "Zoubin Ghahramani", "Zvi Galil"
    ,"Zvi Griliches", "Zvika Brakerski", "\193d\225m Mikl\243si", "OpenAI", "Alexey Chervonenkis"
    ,"Ronald Coase", "Michael C. Jensen", "William H. Meckling", "John Langdon Down", "Darold A. Treffert"
    , "Andy Hertzfeld", "Ryan North", "Robert Crumb", "Aline Kominsky-Crumb", "Ralph Bakshi"
    , "Marvin Minsky", "Helen Keller", "Frederick Jelinek", "James P. Gordon", "Simon Rich"
    , "Alexander Grothendieck", "Oskar Pfungst", "Kary B. Mullis"
    , "Dana Gioia", "Patrik K. E. Magnusson", "This American Life", "Mervyn O’Gorman", "Matthew Meselson"
    , "Jeffrey Snover", "Bennett Foddy", "Geoffrey Brock", "Dennis Sciama", "Hank Greely"
    , "Claudia Langenberg", "Patricia Briggs", "Julia Galef", "Guy Wetmore Carryl", "Woody Allen"
    , "Central Committee of the Communist Party of China", "William Vickrey", "23andMe"
    , "Ted Chiang", "Bernard Greenberg", "Robert E. Peary", "Richard P. Gabriel", "Mary Lamb"
    , "Bulletin of the Atomic Scientists", "Taylor Swift", "Nick Land", "Garry Kasparov"
    , "Robert Penn Warren", "Jim Steinman", "Cristen Jennifer Willer", "Kenneth O. Stanley"
    , "Zoe Laughlin", "Viktor Pelevin", "John Ousterhout", "Noam Shazeer"
    , "Hans Uszkoreit", "Joe Biden", "Bill Watterson", "Leroy Lowe", "Fischer Black"
    , "Jason Shiga", "Philip Larkin", "Frederik Pohl", "Jayme Odgers", "Saul Bass", "Dominic Cummings"
    , "J. D. Trout", "Hideaki Anno", "Raymond Smullyan", "Clarence Zener", "Edward Luttwak"
    , "Anthony Powell", "Carlos Fuentes", "Kenneth Koch", "Takashi Murakami", "Fabrice Bellard"
    , "WikiWikiWeb", "Andreas Reif", "Elizabeth Bear", "Winston Churchill", "Nicholas Carlini"
    , "Bob Mercer", "Peter Fitzhugh Brown", "Kimberly Kagan", "Georges Rey", "L. Peter Deutsch"
    , "Philip Kapleau", "Gerard Nolst Trenité", "Jerry Fodor", "Kai Li", "Douglas McIlroy"
    , "Kennedy Space Center", "Bill Gosper", "William K. Clifford", "Scott Sumner", "Donald Hall"
    , "Corridor Digital", "Bruce Schneier", "Marjo-Riitta Järvelin", "Chris Argyris", "Andrew C. Yao"
    , "Greg Egan", "Paul D. MacLean", "John Archibald Wheeler", "Carter Scholz"
    , "Hiroshi Nagai", "David Corfield", "Stan Kelly-Bootle", "N. David Mermin", "Simon Tatham"
    , "Roel André Ophoff", "Paul M. B. Vitányi", "Oliver Herford", "Erik Satie", "E. T. Jaynes"
    , "Ronan Farrow", "Karl T. Compton", "Björn Kurtén", "Robert R. McCrae"
    , "Milton Rokeach", "Robert Heinlein", "Lauren Faust", "Walter Savage Landor", "Robert Laurence Binyon"
    , "David A. Freedman", "Larry V. Hedges", "Hugh Christian Watkins", "Frank Herbert"
    , "Norman Spinrad", "Willis E. McNelly", "Stephen Cole Kleene", "Warren S. McCulloch"
    , "Walter Pitts", "Paul Werbos", "Neal Koblitz", "Frank Duckworth", "Ralph P. Boas Junior", "Albert W. Tucker", "Paul Debevec"
    , "Lyman Spitzer", "Ethan Zuckerman", "Scott Adams", "Justin Wolfers", "Richard Palais", "Ken White"
    , "Reginald Bretnor", "Poul Anderson", "Hal Clement", "Alan E. Nourse", "Theodore Sturgeon"
    , "Jerry Pournelle", "Katherine MacLean", "James E. Gunn", "Larry Niven", "Jack Williamson"
    , "Harlan Ellison", "A. E. Stallings", "Richard Sharpe Shaver"
    , "Karl Sims", "C. S. Lewis", "Reed Albergotti", "Hyman G. Rickover", "Alain de Benoist"
    , "Ken Perlin", "Martin J. Lercher", "Richard Fateman", "World Bank Group", "Adrian Hon"
    , "Aslak Tveito", "A. A. Markov", "Greg Lynn", "Fred Cohen", "Sam Harris", "J. Michael Straczynski", "John Clute"
    , "D. Graham Burnett", "Edward Johnston", "Jacob Glanville", "F. Wesley Schneider", "Aaron Swartz", "Edwin Leuven"
    , "Pliny the Elder", "Mark Wallinger", "Dave Winer", "Don Hopkins", "Charles Baudelaire", "James E. Cutting"
    , "American Veterinary Medical Association", "John Rosengrant", "Christopher Smart", "Rick Gibson", "Christian Bök"
    , "David Hestenes", "Yu-Ao_Chen", "Frank Wilczek", "Pan Jianwei", "Gillian Cookson", "Thomas Hinde", "Jeff Gore"
    , "Ann O'Leary", "Silvana Konermann", "Liang Wenfeng", "Fernanda Viégas", "Wyndham Lewis", "Jef Raskin", "Bruce Sterling"
    , "Pauline Grosjean", "Dilek Hakkani-Tür", "Rick Rubin", "Winthrop Kellogg", "Edwin H. Land", "Daphna Joel", "Yael Niv"
    , "Adam Kilgarriff", "A. Michael Noll", "Richard R. Nelson", "Andy Greenberg", "Kathy Schick", "Nicholas Toth"
    , "Erving Goffman", "Garrett Birkhoff", "Daniel M. Russell", "Andrea Califano", "Abby F. Dernburg", "Emily B. Fox"
    , "Patrick D. Hsu", "Shana O. Kelley", "Anna Kreshuk", "Tim Mitchison", "Stephen R. Quake", "Leila Takayama"
    , "Anthony Atala", "Alfred Hitchcock", "Cary Grant", "Eva Marie Saint", "Wilse B. Webb", "Kawase Hasui"
    , "Charles M. Dollar", "Emil Wolf", "Meghan O'Rourke", "David Seetapun", "Aniruddh D. Patel"
    , "James B. Potash", "Jean-Jacques Laffont", "Robert D. Hare", "Anthony Bourdain", "Ross J. Anderson"
    , "Primo Levi", "Stuart Woolf", "Arnold B. Bakker", "Justine Tunney", "Jens Hoffmann", "Stanislav Drobyshevsky"
    , "Galit Shmueli", "Robert Mitchell Lindner", "The Daily Telegraph", "Max More", "David Roundy", "Chris Callison-Burch"
    , "Wes McKinney", "Zoltán Kodály", "Jacob Koranyi", "Matthew Garrett", "Peter Medawar", "David M. Berry", "CTAN"
    , "James Blish", "Motoo Kimura", "M. John Harrison", "Anne Trefethen", "Tony Hey", "Robert Ghrist"
    , "Michael Bloomberg", "Gloria Origgi", "Diego Gambetta", "Ann Shulgin", "Alexander Shulgin"
    , "Craig Packer", "Charles Allen Moser", "Ruriko Yoshida", "Michael Stillman", "William Empson"
    , "Michael Eisen", "dril", "William Pannapacker", "Gail Hareven", "Alan C. Newell", "Kenneth Tynan"
    , "Alexander Mathis", "Mackenzie Weygandt Mathis", "Andrea Moro", "Stephen Crain", "Jean-Pierre Eckmann"
    , "Katia Obraczka", "SwiftOnSecurity", "Robert D. Putnam", "Ramalingam Chellappa", "Explosions in the Sky"
    , "Omer Reingold", "Frauke Kreuter", "Eduardo D. Rodriguez", "Duane A. Compton", "Gerald Schatten"
    , "Laura Hewitson", "Bjorn Merker", "Ren Xiaoping", "Sergio Canavero", "Charles Krauthammer", "Akinori Yonezawa"
    , "J Strother Moore", "Matt Kaufmann", "Ilka Agricola", "Lisanne Bainbridge", "Daniel H. Janzen", "Rachel Aviv"
    , "Oliver Sacks", "Keiichi Matsuura", "Aleksandra Faust", "Samuel S. Wilks", "Kenneth Lee Pike", "Josh Lerner"
    , "Robert Hayden", "Michael Ondaatje", "Galway Kinnell", "Li-Young Lee", "Douwe Kiela", "Richmond Lattimore"
    , "William T. Vollmann", "Laurence Perrine", "John Milton", "Ted Hughes", "Hunter S. Thompson", "Kevin D. Williamson"
    , "David E. Hoffman", "Paul Ginsparg", "Wojciech Kopczuk", "Robert J. White", "Dines Bjørner"
    , "Hans-Joachim Voth", "Friedrich Nietzsche", "William Bialek", "E. E. Cummings", "Simon Willison", "Karen Greenlee"
    , "Constance Reid", "Julia Robinson", "Ianthi-Maria Tsimpli", "Graeme Mitchison", "Ravi Vakil", "Ross Koppel"
    , "Bruce G. Lindsay", "John A. Hostetler", "Brian Moriarty", "Archibald MacLeish", "Michael Drew"
    , "Herbert H. Clark", "Jean E. Fox Tree", "Mikhail Bulgakov", "David Shor", "Rudolf Sloboda", "Frank Bidart"
    , "Gary McGraw", "Liisa Keltikangas-Järvinen", "fnnch", "Philipp Holliger", "Zbigniew Herbert", "Branko Grünbaum"
    , "Bali Pulendran", "Yascha Mounk", "Peter B. Andrews", "Marty Golubitsky", "Volker Haucke", "Stanisław Ulam"
    , "Edward H. Clarke", "Ghislaine Dehaene-Lambertz", "Greg Turk", "Leonardo de Moura", "Google", "Jacy Reese Anthis"
    , "Ulric Neisser", "Leila Chatti", "Bo Burnham", "Daniele Macuglia", "Richard Creath"
    , "Nadine Dupérré", "Danica Kragic", "Aude Billard", "Thierry Depaulis", "Jorge Nuno Silva", "David Parlett"
    , "Bertram Gawronski", "Fei-Fei Li", "Euan Ashley", "John A. Long", "Elga Mark-Kurik",  "Per E. Ahlberg"
    , "Kate Trinajstic", "Hervey M. Cleckley", "May Berenbaum"
    , "Alfred Bester", "Martyn Thomas", "Nina Vasan", "Max H. Bazerman", "William Yang Wang", "Larry Tesler", "Peter J. Huber"
    , "Greg Corrado", "Philip Wheelwright", "Cristian Canton Ferrer", "Ian Kershaw", "David Samuel Margoliouth"
    , "Peter Filkins", "Marta Serra-Garcia", "Martin Fleming", "Barry Mazur", "Weiqi Zhang", "Guy L. Steele"
    , "Carlos M. Herrera", "William Fleeson", "Andrew Sullivan", "Anne Helen Petersen"
    , "Richard A. Howard", "George H. Estabrooks", "Danny Hillis", "David L. Waltz", "Margaret E. Roberts"
    , "Solomon Messing", "Katha Pollitt", "Dai Mahou Touge", "Irina Blok", "Dwarkesh Patel", "Karol Hausman", "Andy Zeng"
    , "William Sims Bainbridge", "Kat Rosenfield", "M. Anthony Lewis", "Giorgio Parisi", "Arthur Machen", "Dan Tawfik"
    , "Benton J. Underwood", "Woodkid", "Frank C. Garland", "Sidney Coleman", "Christopher Sorrentino", "Sol LeWitt"
    , "Nathan Keyfitz", "Adolf Leo Oppenheim", "Elijah Millgram", "Gary Larson", "Colin Furze", "Emmanuel Candès"
    , "Jose Camacho-Collados", "Jakub Pachocki", "Kanaka Rajan", "J. David Bleich", "Caroline S. Wagner", "Helen Margetts"
    , "Matt Thomson", "Kathleen McKeown", "Eric Rasmusen", "Chi Wang", "Jensen Huang", "Cassandra Cybele Raver"
    , "A. Douglas Stone", "Steven Girvin", "Edward Adelson", "Pawan Sinha", "Michelle Monje"
    , "Michael Freedman", "Paul L. McEuen", "Don Norman", "Liang Zhao", "Jane C. Ginsburg", "Martyn Amos"
    , "David Eisenberg", "Michael Kubovy", "Dean W. Ball", "Suchir Balaji", "Margaret Mead", "Lillian Schlissel"
    , "Antonia Lloyd-Jones", "Edward C. Tolman", "Lance Fortnow", "Levent Alpöge"
    , "Aaron Rupar", "Alain de Botton", "Alex Kontorovich", "Alex Zhavoronkov", "Alexandre M. Bayen"
    , "Alexis Battle", "Aman Sanger", "Amjad Masad", "Andrew Ross Sorkin", "Angeliki Pantazi"
    , "Anna Korhonen", "Anton Korinek", "Anton van den Hengel", "Arthur Mensch", "Ashley Whillans"
    , "Associated Press", "Benn Jordan", "Bernard Lerer", "Bram Stoker", "Brian Herbert"
    , "Bruce Walsh", "Bryan Caplan", "Bryan Johnson", "Bureau of Labor Statistics", "Byron Boots"
    , "Carlos Guestrin", "Casey Muratori", "Chad Syverson", "Charles C. Mann", "Chris Olah"
    , "Chris Welty", "Christoph U. Correll", "Clement Farabet", "Colin Percival", "Connor Leahy"
    , "Cory Doctorow", "Craig S. Kaplan", "Creative Commons", "Dan Neidle", "Dan Wang"
    , "Daniel Lakens", "Danyu Lin", "David A. Rosenbaum", "David Brin", "David Kipping"
    , "David M. Greenberg", "David Oks", "David W. Dodick", "Deepak Hegde", "Delmore Schwartz"
    , "Demetri Martin", "Denis Yarats", "Diana Kuh", "Doron Zeilberger", "Dylan Field"
    , "Edwin Chen", "Eimear Kenny", "Elizabeth A. Harris", "Elizabeth Bruenig", "Elizabeth Tipton"
    , "Elle Cordova", "Emigre Fonts", "Emma Brunskill", "Felix Post", "Florian Holsboer"
    , "Franz X. Vollenweider", "Gabriel Kreiman", "Gabriel Peyré", "Garrison Lovely", "George Orwell"
    , "Gideon Lewis-Kraus", "H. P. Lovecraft", "Hacker News", "Hector Geffner", "Helen Pluckrose"
    , "Henne Holstege", "Henry Markram", "Hutter Prize", "I-Min Lee", "Irene Solaiman"
    , "Isabelle Peretz", "Jack Dorsey", "Janelle Shane", "Jeff Geerling", "Jeff Sebo"
    , "Jennifer Dy", "Jens Axboe", "Jens Juul Holst", "Jeph Jacques", "Joe Penna"
    , "Joe Weisenthal", "John R. Pierce", "Joscha Bach", "Joshua Schachter", "Julia Kempe"
    , "Julian Gough", "Jürgen Huber", "Karen Livescu", "Kashmir Hill", "Kate Conger"
    , "Katherine Elkins", "Katsuhiko Hayashi", "Kaushik Bhattacharya", "Ken Goldberg", "Kung-Yee Liang"
    , "Kunihiko Ikuhara", "Kyle McDonald", "Laura J. Balcer", "Lennart Poettering", "Liam Fedus"
    , "Logan Kilpatrick", "Lord Byron", "Lotte Bjerre Knudsen", "Louisa Degenhardt", "Luís M. A. Bettencourt"
    , "Madhumita Murgia", "Mala Murthy", "Marc Andreessen", "Marc Najork", "Mario Klingemann"
    , "Martin Farach-Colton", "Martin L. Lalumière", "Matthieu Wyart", "Mehtaab Sawhney", "Michael A. Bender"
    , "Michael Dirda", "Michael Hemmingson", "Michael Kirchler", "Michal Valko", "Michelle Creber"
    , "Mike Krieger", "Mina Ryten", "Ming-Hsuan Yang", "Nate Soares", "Neil Gaiman"
    , "Orin Kerr", "Paola Dazzan", "Paul R. Ehrlich", "Peter L. Bartlett", "Philip K. Dick"
    , "Philip Torr", "Qiaomei Fu", "Rachel Nuwer", "Refik Anadol", "Richard Carrier"
    , "Richard E. Green", "Rob Fergus", "Robert K. Colwell", "Robert Maribe Branch", "Russ Roberts"
    , "Ryan Mac", "S. Nassir Ghaemi", "Saonli Basu", "Sara Hooker", "Saul Smilansky"
    , "Sequential Tart", "Shai Davidai", "Shlomo Dubnov", "Shriram Krishnamurthi", "Shunyu Yao"
    , "Silvio Savarese", "Stefanie Jegelka", "Stephen Burgess", "Sue Fletcher-Watson", "Sumit Agarwal"
    , "Sundar Pichai", "Susan Dominus", "T. S. Eliot", "Tarleton Gillespie", "Ted Underwood"
    , "Thibault Sottiaux", "Thomas Brox", "Tsvi Tlusty", "Ursula Vernon", "Vincent Conitzer"
    , "Walt Whitman", "Xing Xie", "Xiran Jay Zhao", "Yossi Yovel", "Yutaka Izubuchi"
    , "Yutaka Matsuo", "Zach Weinersmith", "Zoë Schiffer"
    , "EleutherAI", "Gainax", "Animerica", "Claude J. Pelletier", "Susan J. Napier", "Ron Broglio", "Mikhail Batin"]
