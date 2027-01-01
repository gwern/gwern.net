{-# OPTIONS_GHC -O0 #-}
{-# LANGUAGE OverloadedStrings #-}

module Config.Metadata.Format (balancedBracketTestCases, filterMetaBadSubstrings, filterMetaBadWholes, htmlAutolinkRegexps, htmlRewriteFixed,
                               htmlRewriteFixedTitle, htmlRewriteOrderSamples, htmlRewriteRegexpAfter, htmlRewriteRegexpBefore, htmlRewriteTestCases,
                               printDoubleTests, titleHTMLTestCases) where

import qualified Data.Text as T (Text)
import Numeric.Natural (Natural)

import Utils (setLike)

import Config.Metadata.Sitewide (sitewideRewrites)

-- Titles, for `Metadata.Format.cleanTitleHTML`:
titleHTMLTestCases :: [(T.Text, T.Text)]
titleHTMLTestCases = setLike
    [ ("El Ten Eleven—‘You Are Enough’", "El Ten Eleven—‘You Are Enough’")
    , ("Scientific Reproducibility: Begley’s Six Rules", "Scientific Reproducibility: Begley’s Six Rules")
    , ("The Big Five correlates of GPA", "The Big Five correlates of GPA")
    , ("dlau/sr-data: accompanying data for http://lau.im/articles/", "dlau/sr-data: accompanying data for http://lau.im/articles/") -- no links inside titles, which are themselves links
    , ("Polygenic Penetrance in the 20th Century", "Polygenic Penetrance in the 20<sup>th</sup> Century") -- but typography & markup do still apply
    ]

-- Testing: unique keys
balancedBracketTestCases :: [(T.Text, T.Text)]
balancedBracketTestCases = setLike
    [ ("PRs welcome (sorry for the backlog) :-)", "")
  , ("smile ;) and [wink ;-)]", "")
  , ("(Except for the last one :-) (GPT-3 output in red).", "")
  , ("frown :( unclosed", "( unclosed")
  , ("not an emoticon:) here", ") here")
  , ("(abc [de] {fg} \"hi\")", "")
  -- comments: prose is skipped (even if it would balance the text), but punctuation alone is a counterweight
  , ("tests (1,378<!-- TODO: proofread flags “tests (1,378”: suggested “tests (1,386” --> panels) ordered", "")
  , ("unclosed (paren <!-- TODO: close this) --> here", "(paren  here")
  , ("bumming me out :( <!-- :) --> Sleep is difficult.", "")
  , ("<!-- ( -->\na)s w(e loo)k", "")
    , ("((abc)", "((abc)")
    , ("[abc]]", "]")
    , ("{[(abc)]}", "")
    , ("(abc]def)", "]def)")
    , ("\"abc \"def\" ghi\"", "")
    , ("\"abc", "\"abc")
    , ("", "")
    , ("{[()]}]", "]")
    , ("({\"[abc (def) 'ghi']\"})", "")
    , ("(((", "(((")
    , ("{\"abc [de}f]\"", "}f]\"")
    , ("abc", "")
    , ("\"\"", "")
    , ("\"\"abc\"\"", "")
    , ("(abc(def)ghi)", "")
    , ("[\"abc(def)ghi\"]", "")
    , ("{\"key\": \"value\"}", "")
    , ("(abc(def]ghi)", "]ghi)")
    , ("(abc{def)ghi}", ")ghi}")
    , ("abc\"", "\"")
    , ("[abc", "[abc")
    , ("abc]", "]")
    , ("{abc", "{abc")
    , ("abc}", "}")
    , ("(abc\"def)ghi\"", ")ghi\"")
    , ("\"abc(def\"ghi)", ")")
    ]

-- Testing: none; no `isUniqueKeys` check for zeros because keys are not unique by value (eg. −0.0 == 0 == 0.00 etc), but we need to test that they print out the same in the test-suite anyway
printDoubleTests :: [(Double, Natural, T.Text)]
printDoubleTests = setLike
            [
            (-0, 0, "0")
            , (-0.0, 0, "0")
            , (-0.00, 0, "0")
            , (0, 0, "0")
            , (0.0, 0, "0")
            , (0.00, 0, "0")
            ] ++ [
            (1.0, 0, "1")
            , (100, 0, "100")
            , (-1200, 0, "-1,200")
            , (99.9, 0, "100")
            , (-0.001, 2, "0")
            , (1.1, 1, "1.1")
            , (10.01, 2, "10.01")
            , (1000000.01, 2, "1,000,000.01")
            , (123456789.123456789, 15, "123,456,789.12345679")
            , (1.000000000000001, 15, "1.000000000000001")
            , (3.141592653589793, 15, "3.141592653589793")
            , (-3.141592653589793, 15, "-3.141592653589793")
            , (-1.000000000000001, 15, "-1.000000000000001")
            , (-123456789.123456789, 15, "-123,456,789.12345679")
            , (-1000000.01, 2, "-1,000,000.01")
            , (-10.01, 2, "-10.01")
            , (-1.1, 2, "-1.1")
            , (-1.0, 2, "-1")
            , (0.000000000000001, 15, "0.000000000000001")
            , (-0.000000000000001, 15, "-0.000000000000001")
            , (0.9999999999999999, 15, "1")
            , (-0.9999999999999999, 15, "-1")
            , (1.0000000000000002, 15, "1")
            , (-1.0000000000000002, 15, "-1")
            , (0.224, 0, "0")
            , (0.224, 1, "0.2")
            , (0.224, 2, "0.22")
            , (9876543210.98765, 5, "9,876,543,210.98765")  -- Large number with decimals
            , (-9876543210.98765, 5, "-9,876,543,210.98765")  -- Negative large number with decimals
            , (0.0000001, 7, "0.0000001")  -- Very small positive number
            , (-0.0000001, 7, "-0.0000001")  -- Very small negative number
            , (1234567890123456, 0, "1,234,567,890,123,456")  -- Very large integer
            , (-1234567890123456, 0, "-1,234,567,890,123,456")  -- Very large negative integer
            , (0.1234567890123456, 16, "0.1234567890123456")  -- Many decimal places
            , (-0.1234567890123456, 16, "-0.1234567890123456")  -- Negative with many decimal places
            , (999999.999999, 6, "999,999.999999")  -- Edge case for comma placement
            , (-999999.999999, 6, "-999,999.999999")  -- Negative edge case for comma placement
            , (1000000.000001, 6, "1,000,000.000001")  -- Just over million with small decimal
            , (-1000000.000001, 6, "-1,000,000.000001")  -- Negative just over million with small decimal
            , (-1.23e-10, 15, "-0.000000000123")  -- Negative small scientific notation
            , (pi, 15, "3.141592653589793")  -- Pi
            , (-pi, 15, "-3.141592653589793")  -- Negative Pi
            ]

-- NOTE: the author-field cleanup rules (`cleanAuthorsRegexps`/`cleanAuthorsFixedRewrites`) live in `Config.Metadata.Author`.

-- 'author' metadata to be blacklisted: usually either nonsense, a third party, software tool, etc
-- Testing: unique list
filterMetaBadSubstrings, filterMetaBadWholes :: [T.Text]
filterMetaBadSubstrings = setLike ["ABBYY", "Adobe", "InDesign", "Arbortext", "Total Publishing", "pdftk", "aBBYY"
                          , "FineReader", "LaTeX", "hyperref", "Microsoft", "Office Word", "Acrobat", "Plug-in", "ocrmypdf"
                          , "tesseract", "JstorPdfGenerator", "Mozilla", "Chromium", "Gecko", "QuarkXPress", "AppleWorks"
                          , ".tif", "3628", "4713", "AR PPG", "ActivePDF", "Administrator"
                          , "Administratör", "American Association for the Advancement of Science", "Appligent", "BAMAC6", "CDPUBLICATIONS", "CDPublications", "Chennai India", "DesktopOperator"
                          , "G42", "GmbH", "IEEE", "Image2PDF", "J-00", "JN-00", "LSA User", "LaserWriter"
                          , "Org-mode", "PDF Generator", "PScript5.dll", "PageMaker", "PdfCompressor", "PrimoPDF", "PrincetonImaging.com"
                          , "Print Plant", "Radical Eye", "RealPage", "SDK", "SYSTEM400", "Sci Publ Svcs", "Scientific American", "Springer", "TIF"
                          , "XPP", "apark", "bhanson", "cairo 1", "cairographics.org", "dvips", "easyPDF"
                          , "eguise", "epfeifer", "fdz", "ftfy", "gscan2pdf", "jsalvatier", "jwh1975", "kdx", "pdf"
                          , " OVID ", "imogenes", "firefox", "Firefox", "Mac1", "EBSCO", "faculty.vp", ".book", "PII"
                          , "Typeset", ".pmd", "affiliations", "list of authors", ".doc", "untitled", "Untitled", "FrameMaker", "PSPrinter"
                          , "qxd", "INTEGRA", "Xyvision", "CAJUN", "PPT Extended", "Secure Data Services", "MGS V", "mgs;", "COPSING"
                          , "- AAAS", "Science Journals", "Serif Affinity", "Google Analytics", "rnvb085", ".indd", "hred_", "penta@", "WorkStation"
                          , "ORDINATO+", ":Gold:", "XeTeX", "Aspose", "Abbyy", "Archetype Publishing Inc.", "AmornrutS", "OVID-DS", "PAPER Template"
                          , "IATED", "TECHBOOKS", "Word 6.01", "TID Print Plant", "8.indd", "pdftk-java", "OP-ESRJ", "JRC5", "klynch"
                          , "pruich", "Anonymous Submission", "KBarry2", ",-0", "fi-5530C2dj", "FUJIT S. U."
                          , "LEVET_Layout", "Digitized by the ", "shaniahl", ".orig.pdf", ".dvi", ".qxd", ".ps", "doi:10", "DOI"
                          , ".tmp", ".pdf", ".eps", ".PDF", "APA template", "Author Guidelines", "156x234mm", "C:\\", "D:\\"
                          , "CUP_JBS", ".vp", ".wpd", "EBSCOhost", ".docx", ".qxp", "PDF_Banner", "MergedFile", "No Job Name"
                          , "PII: ", "ProQuest Dissertation", "ScanGate", "Science Magazine", ".CHP", ".chp", ".tex", ".fm", "http://content.nejm.org/cgi/content/"
                          , "stdin", "Corel PHOTO-PAINT", "Thomson Press India", "B L Ganju", "Meta˚Analytic", "RealObjects", "PDFreactor(R)", "Licensed for: Oxford University", "CoVantage"
                          , "RYALS327-SCAN", "WWS-5ZM9", "<unknown>", "[ M1C44 ]", "WWS-5ZM", "html2ps ", "version 1.0 beta2", "jmaynard"
                          , "jmcfadde", "k.albert", "macftz01", "markj", "mcdonaldm", "mchahino", "meiersa"
                          , "pilc2501", "pm016", "pm025", "pm054", "pubdat", "randerer", "renee.lojewski", "tiff2ps"
                          , "C U. P. Printing", "Debenu ", "Quick P. D. F. Library 9.12", "www.debenu.com", "JPL 99", "MinnickD"
                          , "SPDF", "jcpham", "DLE4&lt;8", "8AB@0B&gt", "psjoin 0.2", "Elsevier Science"
                          , "PsycINFO", "kristine gallo", "PDFplus", "Elsevier", "N/A", "OmniPage", "scansoft", "Articlizer"
                          , "ARTICLIZER", "c:/ncn", "1QS4P", "2-0crc", "REV_ISS", "WEB_CDEV", "HelenMartin"
                          , "DALiM", "HP PDF", "PDF Formatter", "Xerox D125", "Copier-Printer", "PubTeX"
                          , "C:My Documents", ".wp", "Nova India", "/var/www", "oup_cercor"
                          , "oup_humrep", "Print Publisher", "11.1.4012/W", "PDFium"
                          , "Internet Archive (Scribe Version", "4.0-initial-155-gbba175a5"
                          -- specific junk phrases, replacing bare ordinary words ("Office", "TeX", "Copyright"…) which blanked real titles & are now whole-string-only below:
                          , "OpenOffice", "LibreOffice", "PDF Writer", "PDFWriter", "pdfTeX", "TeX output", "MiKTeX", "TeX Live", "Apache FOP", "GNU Emacs", "Copyright ©", "Copyright (c)", "Copyright (C)", "Acrobat Capture"
                          , "Asura Version", "(SR 3)", "EPSON", "Perfection 3170", "Nature User", "DVIPSONE"
                          , "(32) 2.1.3", "http://www.YandY. com", "XyEnterprise", "XPP 8.0", "AppleWebKit", "Intel Mac OS X", "KHTML"]

filterMetaBadWholes = setLike ["Linux", "2001", "2014", "Copyright", "Preview", "Capture", "Unicode", "Office", "Writer", "Owner", "Admin", "Apex", "Asterisk", "Emacs", "Micron", "Utilities", "Trove", "Penta", "TeX", "Apache" -- ordinary words/years: junk only as the entire field (as substrings they blanked eg. "… Tutorial (Windows)")
                      , "P", "b", "cretu", "user", "yeh", "Canon", "times", "is2020", "downes", "American Medical Association"
                      , "om", "lhf", "comp", "Science Magazine", "Josh Lerner, Scott Stern (Editors)", "rssa_a0157 469..482", "Schniederjans_lo", "PrintServer140"
                      , "mcdonaldm", "ET35-4G.vp", "spco_037.fm", "LaTeX2e", "Paperless", "fulvio", "Winter", "markj"
                      , "Vahrenhorst", "vahrenhorst", "Vahrenhorst 2004", "Vahrenhorst 2008", "pilc2501", "yeh 2008", "markj 2009", "021186U129", "02_ASQ523602 1..33"
                      , "03_gbb155 240..248", "1)", "1.0b", "110s(6) Science. 555-", "1247", "2913 | 01 Chorney", "301246", "378787 1100..1105", "4559"
                      , "459119", "4AD004/Prov9 FMV/4P", "52457938", "7.0 psym 7#1 2002", "72508-danigelis.q41", "9757 van Stuijvenberg", "99202", "BBS1200319 661..726", "BBS1300119 297..350"
                      , "Backtalk", "Backups", "BatesTalk", "Brookings draft v", "CAM200", "CDP370136 177..182", "CMMI10", "COLLINCH01", "COMM34$U44"
                      , "COPSINGOLEVET", "DO00010384 643..650", "DP 14-009", "Digestion", "Final_EXIT_text", "Gerontotherapeutics", "Harrison J", "II", "IMD JATS"
                      , "ISO/IEC 9899:yyyy", "Information", "JC162160 1642..1651", "JEOBP_14_2_2011", "JMCB16U208", "Journal06-04b.cdr", "Latvala", "Layout 1", "MASTER THESIS 5"
                      , "MIT-LCS:MIT/LCS/TR-164", "MSS21283 927..934", "Masters' Thesis", "Nowicka, R", "OP-ESRJ170071 1..13", "OP-QJEC150001 571..614 ++", "P:TEXSICOMP 9-1 8849 8849", "PEDS20142707_pap_peds 1..9"
                      , "PEDS_20173872 1..11", "S0747-5632(00)00043-1", "PME00042", "PSCI13124", "Print", "RAAG_A_1310021_O", "RULES-2014-P-CON", "Review", "SIA"
                      , "Slide 1", "Standards 05-06", "TF-TPDR120086 1..8 ++", "Title", "Title:", "Tobler_CameraReady", "US020180204116A120180719", "Unknown", "VJMB_A_1327416_O"
                      , "Ventura - 12JBR8", "Vol 9#5", "WR02015.fm", "Wildcats", "ZP577", "ajps_461_HR", "anp060-79 407..506", "bhm211 1737..1747", "btn127 1381..1385"
                      , "c011.tex", "cns_317_LR", "ddl206 2721..2731", "default", "desc_745.fm", "e08:9", "ejn_5217 3532..3540", "emon-84-04-01 3..28", "es-2013-03688w 1..9"
                      , "foo", "hcrj901068 151..157", "hred_91_110.42_66", "inhy_60_205.213_218", "ipg1200217a", "jasar08282 841..854", "jcp20186 373..378", "jcp25202 175..179", "jcpp_1798 1192..1199"
                      , "jn169326 872..877", "khan", "mbev_16_1218.1791_1798", "mgs;01jan95", "osteo-1203 257..264", "oup_cercor_bhy157 1..11 ++", "pnas201201895 1..8", "pnp06457 1125..1128", "s00221-005-2334-6ca-web 23..30"
                      , "stdin", "template", "title", "vsp0092 187..211", "ÿþ1", "ÿþ14-226", "“Alt", "chowe", "comp5"
                      , "dan", "decosta", "van den Hurk", "Word", "pdftk-java 3.0.9"
                      , "bar", "tmp", "jvore", "ÿþ", "I.R.I.S.", "C&M", "C&amp;M", "()", "[]", "{}"
                      , "Gundars Strads", "Error - CORE file server", "comp2", "u2ps", "mac2"
                      , "Chrome", "Chromium", "Firefox", "Safari", "Author", "Binsbench"
                      , "Western Publishing", "John Wiley, Sons", "40505-40237-1-PB.pdf", "Gresham College", "Pages", "normicro.com", "TRIGONIX"]

-- tests: unique-all
htmlRewriteTestCases :: [(T.Text, T.Text)]
htmlRewriteTestCases = setLike [("a highly-cited, randomly-selected statistically-significant early-stage family-based trial", "a highly cited, randomly selected statistically-significant early-stage family-based trial")
                       , ("non-genetically-modified; infinitely-many-sites; <a href=\"/doc/fully-connected\">fully-connected</a>", "non-genetically-modified; infinitely-many-sites; <a href=\"/doc/fully-connected\">fully-connected</a>")
                       , ("effects were statistically non-significant", "effects were non-statistically-significant")
                       , ("when moving from 8 to 256 GPUs", "when moving 8 → 256 GPUs")
                                , ("given as a once-weekly injection", "given as a once-weekly injection")
                                , ("often a euphemism for it", "often a euphemism for it")
                                , ("only twenty-four passengers, a twenty-five-year-old, & the twenty-fourth section", "only 24 passengers, a 25-year-old, & the 24<sup>th</sup> section")
                                -- a tens word + a unit word is 1 number, hyphenated or spaced, & must not be half-converted ('Eighty 5'):
                                , ("the ‘Eighty Five Percent Rule’ beat the eighty-five trials & the Ninety Ninth percentile", "the ‘85 Percent Rule’ beat the 85 trials & the 99<sup>th</sup> percentile")
                                , ("by two hundred eight subjects, one hundred and twenty four men, & two thousand five hundred twenty-six women", "by two hundred eight subjects, one hundred and twenty four men, & two thousand five hundred twenty-six women")
                                , ("it was fifty-five years after the forty second and the seventy-three", "it was 55 years after the 42<sup>nd</sup> and the 73")
                                -- …but a hyphenated compound must not be rewritten inside a path or slug, nor the novel's name anywhere:
                                , ("<p>see <a href=\"https://en.wikipedia.org/wiki/Nineteen_Eighty-Four\">Nineteen Eighty-Four</a>, x_forty-two_y</p>", "<p>see <a href=\"https://en.wikipedia.org/wiki/Nineteen_Eighty-Four\">Nineteen Eighty-Four</a>, x_forty-two_y</p>")
                                , ("a oneness & a one-time fee, but a onerous rule & a oneiric scene", "a oneness & a one-time fee, but an onerous rule & an oneiric scene")
                                , ("such a oncology ward is a open area with a ion source, a element, and a axis", "such an oncology ward is an open area with an ion source, an element, and an axis")
                                , ("the model of 2019-02-11 was retrained", "the model of 2019-02-11 was retrained")
                                , ("released on 2019-02-11.", "released on 2019-02-11.")
                                , ("with a CI of 0.10-0.28.", "with a CI of 0.10–0.28.")
                       , ("*foo* bar", "<em>foo</em> bar")
                       -- list markers are numbered only as a run from the first marker on, & never a function's argument (`Metadata.Format.numberListMarkers`):
                       , ("<p>We show (i) foo, (ii) bar, and (iii) baz.</p>", "<p>We show (1) foo, (2) bar, and (3) baz.</p>")
                       , ("<p>We show i) foo and ii) bar.</p>", "<p>We show (1) foo and (2) bar.</p>")
                       , ("<p>a) foo; b) bar; c) baz</p>", "<p>(1) foo; (2) bar; (3) baz</p>")
                       , ("<p>4 types: 1) foo 2) bar, and 3) baz</p>", "<p>4 types: (1) foo (2) bar, and (3) baz</p>")
                       , ("<p>We show (1) foo and (2) bar (see Figure 1) in 2) cases.</p>", "<p>We show (1) foo and (2) bar (see Figure 1) in 2) cases.</p>")
                       , ("<p>Let F(x) be f<sub>N</sub>(x) or <em>g</em>(x), at (x).</p>", "<p>Let F(x) be f<sub>N</sub>(x) or <em>g</em>(x), at (x).</p>")
                       , ("<p>(i) solve f(f(i)) = 16; (ii) plot (t, i) and K(y, x).</p>", "<p>(1) solve f(f(i)) = 16; (2) plot (t, i) and K(y, x).</p>")
                       , ("<p>a lone (v) or (ii) is not a list</p>", "<p>a lone (v) or (ii) is not a list</p>")
                       , ("<p>Here we utilized ~one year of data, which can be utilized.</p>", "<p>Here we used ~1 year of data, which can be used.</p>")
                       , ("<jats:title>ABSTRACT</jats:title>\n                  <jats:p>The traditional conception.</jats:p>", "<p>The traditional conception.</p>")
                       , ("<jats:title>ABSTRACT</jats:title>\n <jats:p>\n <jats:bold>Background\8194</jats:bold>\n Numerous studies.</jats:p>", "<p>\n <strong>Background\8194</strong>\n Numerous studies.</p>")
                       , ("<jats:title>Abstract</jats:title><jats:sec>\n  <jats:title>Introduction</jats:title>\n  <jats:p>Genomic variability.</jats:p>\n </jats:sec>", "<p><strong>Introduction</strong>: Genomic variability.</p>")
                       , ("<p>this issue p. <jats:related-article ext-link-type=\"doi\" page=\"365\">365</jats:related-article></p>", "<p>this issue p. 365</p>")
                       , ("Code is available at github.com/microsoft/SPACH.</p>", "Code is available at <a href=\"https://github.com/microsoft/SPACH\">github.com/microsoft/SPACH</a>.</p>")
                       , ("...biochemical programs (preconditioning)2,3,4. Under...", "...biochemical programs (preconditioning)<sup>2,3,4</sup>. Under...")
                       , ("or strokes (n = 7). Both presurgical and", "or strokes (<em>n</em> = 7). Both presurgical and")
                       -- (the regex rules must give these whatever order they are listed in: `Test.rewriteListsUnordered`)
                       , ("<p>It cost $1,000,000. Then it rose.</p>", "<p>It cost $1,000,000. Then it rose.</p>") -- '$1,000,000.' is not a citation list
                       , ("<p>biochemical programs (preconditioning)2,3,4,5. Under stress</p>", "<p>biochemical programs (preconditioning)<sup>2,3,4,5</sup>. Under stress</p>")
                       , ("<p>generation of 1024 x 1024 images</p>", "<p>generation of 1024×1024 images</p>")
                       , ("<p>features of 16 x 16 px each</p>", "<p>features of 16×16px each</p>")
                       , ("<p>both **bold** and *italic*, but 5 * 3 * 2 is arithmetic</p>", "<p>both <strong>bold</strong> and <em>italic</em>, but 5 * 3 * 2 is arithmetic</p>")
                       , ("<p>(95% CI: .10-.28) in adults aged 39 to 73</p>", "<p>(95% CI: 0.10–0.28) in adults aged 39–73</p>")
                       , ("<p>sold 1234567 or 12345678901 units, not 123456</p>", "<p>sold 1,234,567 or 12,345,678,901 units, not 123456</p>") -- exact digit-groups; 6 digits are left alone
                       , ("<p>about 10^4 or 10^-4.5, ie. <span class=\"math inline\">\\(12^12\\)</span></p>", "<p>about 10<sup>4</sup> or 10<sup>−4.5</sup>, ie. 12<sup>12</sup></p>")
                       , ("<p>a 12 percent rise (10.1x faster)</p>", "<p>a 12% rise (10.1× faster)</p>")
                       , ("<p>the correlation (r=-.25) held</p>", "<p>the correlation (<em>r</em> = −0.25) held</p>")
                       , ("<p>Approximately this many, approximately this much; approximately 50% and approximately linearly, Approximately half.</p>", "<p>Approximately this many, approximately this much; ~50% and linearly, ~half.</p>") -- exceptions (a rule of a phrase to itself)
                       , ("<p>We found p&lt;.05 and P &lt; .01 (P<0.001), r>.5, N > 100.</p>", "<p>We found <em>p</em> &lt; 0.05 and <em>p</em> &lt; 0.01 (<em>p</em> &lt; 0.001), <em>r</em> &gt; 0.5, <em>n</em> &gt; 100.</p>") -- comparison signs stay escaped
                       ]

-- Inputs for the order-independence check of the 3 regex lists (`Test.rewriteListsUnordered`): 2 machine-generated strings
-- matching each regex rule (so every rule fires on something), which must clean to the same result however the lists are
-- ordered. They are not test-cases with an intended output (for those, see `htmlRewriteTestCases`); when a rule is added,
-- adding a string which it matches keeps the check meaningful for it.
htmlRewriteOrderSamples :: [T.Text]
htmlRewriteOrderSamples =
  [ "<p>Foo bar (JEL A00). baz quux.</p>"
  , "<p>Foo bar (JEL C22). baz quux.</p>"
  , "<p>Foo bar  (JEL A00, w A00) baz quux.</p>"
  , "<p>Foo bar  (JEL C22, w C22) baz quux.</p>"
  , "<p>Foo bar from 0 to 0 baz quux.</p>"
  , "<p>Foo bar from 2 to 2 baz quux.</p>"
  , "<p>Foo bar (-0 baz quux.</p>"
  , "<p>Foo bar (-2 baz quux.</p>"
  , "<p>[<strong>Keywords</strong>: w]</p>"
  , "<p>Foo bar <li>aw</li> baz quux.</p>"
  , "<p>Foo bar <li>2w</li> baz quux.</p>"
  , "<p>Foo bar 0E10-0 baz quux.</p>"
  , "<p>Foo bar 2E10\8211\&2 baz quux.</p>"
  , "<p>Foo bar 0- millisecond baz quux.</p>"
  , "<p>Foo bar 2- minute baz quux.</p>"
  , "<p>Foo bar \\emph{a} baz quux.</p>"
  , "<p>Foo bar \\emph{2} baz quux.</p>"
  , "<p>Foo bar \\textit{a} baz quux.</p>"
  , "<p>Foo bar \\textit{2} baz quux.</p>"
  , "<p>Foo bar *w*x baz quux.</p>"
  , "<p>Foo bar x*ww* baz quux.</p>"
  , "<p>Foo bar **x** baz quux.</p>"
  , "<p>Foo bar <p>This paper was accepted by Aa Aa, w.</p> baz quux.</p>"
  , "<p>Foo bar <p>This paper was accepted by Cc Cc, w.</p> baz quux.</p>"
  , " ### Author Declarations w"
  , " ### Author Declarations "
  , " ### Competing Interest Statement w"
  , " ### Competing Interest Statement "
  , "<p>Foo bar  Study 0a baz quux.</p>"
  , "<p>Foo bar  Study 2c baz quux.</p>"
  , "<p>Foo bar  Experiment 0a baz quux.</p>"
  , "<p>Foo bar  Experiment 2c baz quux.</p>"
  , "<p>Foo bar <strong>Section a</strong> baz quux.</p>"
  , "<p>Foo bar <strong>Section 2</strong> baz quux.</p>"
  , "<p>Foo bar **Section a** baz quux.</p>"
  , "<p>Foo bar **Section 2** baz quux.</p>"
  , "<p>Foo bar a0,0. baz quux.</p>"
  , "<p>Foo bar \8221\&2,2. baz quux.</p>"
  , "<p>Foo bar 0 x 0(0) baz quux.</p>"
  , "<p>Foo bar 2 x 2(-) baz quux.</p>"
  , "<p>Foo bar  a aa baz quux.</p>"
  , "<p>Foo bar  a ic baz quux.</p>"
  , "<p>Foo bar  0012012w baz quux.</p>"
  , "<p>Foo bar  2234234w baz quux.</p>"
  , "<p>Foo bar  0012012012w baz quux.</p>"
  , "<p>Foo bar  2234234234w baz quux.</p>"
  , "<p>Foo bar  0012012012012w baz quux.</p>"
  , "<p>Foo bar  2234234234234w baz quux.</p>"
  , "<p>Foo bar 0\160\&012w baz quux.</p>"
  , "<p>Foo bar 2\160\&234w baz quux.</p>"
  , "<p>Foo bar 0\8201\&012w baz quux.</p>"
  , "<p>Foo bar 2\8201\&234w baz quux.</p>"
  , "<p>Foo bar 0\8239\&012w baz quux.</p>"
  , "<p>Foo bar 2\8239\&234w baz quux.</p>"
  , "<p>Foo bar 0 percent  baz quux.</p>"
  , "<p>Foo bar 2 percent, baz quux.</p>"
  , "<p>Foo bar (0x  baz quux.</p>"
  , "<p>Foo bar (2x) baz quux.</p>"
  , "<p>Foo bar 00 x 00  baz quux.</p>"
  , "<p>Foo bar 22 x 22  baz quux.</p>"
  , "<p>Foo bar 00 x 00 px baz quux.</p>"
  , "<p>Foo bar 22 \215 22 px baz quux.</p>"
  , "<p>Foo bar 0 fold baz quux.</p>"
  , "<p>Foo bar 2 fold baz quux.</p>"
  , "<p>Foo bar 0 times baz quux.</p>"
  , "<p>Foo bar 2 times baz quux.</p>"
  , "<p>Foo bar 0\215--0\215 baz quux.</p>"
  , "<p>Foo bar 2\215--2\215 baz quux.</p>"
  , "<p>Foo bar <br> <strong>Aa</strong><p> baz quux.</p>"
  , "<p>Foo bar <br> <strong>Cc</strong><p> baz quux.</p>"
  , "<p>Foo bar </p><strong>Aa</strong><p> baz quux.</p>"
  , "<p>Foo bar </p><strong>Cc</strong><p> baz quux.</p>"
  , "<p>Foo bar <p><strong>Aa</strong>:</p> <p> baz quux.</p>"
  , "<p>Foo bar <p><strong>Cc</strong>:</p> <p> baz quux.</p>"
  , "<p>Foo bar <p><strong>Aa A</strong>:</p> <p> baz quux.</p>"
  , "<p>Foo bar <p><strong>Cc C</strong>:</p> <p> baz quux.</p>"
  , "<p>Foo bar <p><strong>Aa A A</strong>:</p> <p> baz quux.</p>"
  , "<p>Foo bar <p><strong>Cc C C</strong>:</p> <p> baz quux.</p>"
  , "<p>Foo bar <p><strong>Aa A A A</strong>:</p> <p> baz quux.</p>"
  , "<p>Foo bar <p><strong>Cc C C C</strong>:</p> <p> baz quux.</p>"
  , "<p>Foo bar <xref rid=\"sec0\" ref-type=\"sec\">A 0</xref> baz quux.</p>"
  , "<p>Foo bar <xref rid=\"sec2\" ref-type=\"sec\">C 2</xref> baz quux.</p>"
  , "en"
  , "<p>Foo bar  0 h  baz quux.</p>"
  , "<p>Foo bar  2 h  baz quux.</p>"
  , "<p>Foo bar aged 0 to 0 baz quux.</p>"
  , "<p>Foo bar aged 2 to 2 baz quux.</p>"
  , "<p>Foo bar  0-0 baz quux.</p>"
  , "<p>Foo bar  2-2 baz quux.</p>"
  , ".0"
  , ".2"
  , "<p>Foo bar  .0 baz quux.</p>"
  , "<p>Foo bar  .2 baz quux.</p>"
  , "<p>Foo bar (.0 baz quux.</p>"
  , "<p>Foo bar (.2 baz quux.</p>"
  , "<p>Foo bar \8211.0 baz quux.</p>"
  , "<p>Foo bar \8211.2 baz quux.</p>"
  , "<p>Foo bar \8722.0 baz quux.</p>"
  , "<p>Foo bar \8722.2 baz quux.</p>"
  , "<p>Foo bar \215.0 baz quux.</p>"
  , "<p>Foo bar \215.2 baz quux.</p>"
  , "<p>Foo bar \8804.0 baz quux.</p>"
  , "<p>Foo bar \8804.2 baz quux.</p>"
  , "<p>Foo bar \8805.0 baz quux.</p>"
  , "<p>Foo bar \8805.2 baz quux.</p>"
  , "<p>Foo bar =.0 baz quux.</p>"
  , "<p>Foo bar =.2 baz quux.</p>"
  , "<p>Foo bar <.0 baz quux.</p>"
  , "<p>Foo bar <.2 baz quux.</p>"
  , "<p>Foo bar ~.0 baz quux.</p>"
  , "<p>Foo bar ~.2 baz quux.</p>"
  , "<p>Foo bar -.0 baz quux.</p>"
  , "<p>Foo bar -.2 baz quux.</p>"
  , "<p>Foo bar &lt;.0 baz quux.</p>"
  , "<p>Foo bar &lt;.2 baz quux.</p>"
  , "<p>Foo bar &gt;.0 baz quux.</p>"
  , "<p>Foo bar &gt;.2 baz quux.</p>"
  , "<p>Foo bar range: 0 to 0 baz quux.</p>"
  , "<p>Foo bar range: . to . baz quux.</p>"
  , "<p>Foo bar between 0 and 0 baz quux.</p>"
  , "<p>Foo bar between 2 and 2 baz quux.</p>"
  , "<p>Foo bar 0 \8211 0 baz quux.</p>"
  , "<p>Foo bar 2 \8211 2 baz quux.</p>"
  , "<p>Foo bar 0 \8211 a baz quux.</p>"
  , "<p>Foo bar 2 \8211 c baz quux.</p>"
  , "<p>Foo bar a \8211 . baz quux.</p>"
  , "<p>Foo bar c \8211 ; baz quux.</p>"
  , "<p>Foo bar . \8211 a baz quux.</p>"
  , "<p>Foo bar ; \8211 c baz quux.</p>"
  , "<p>Foo bar a \8211 a baz quux.</p>"
  , "<p>Foo bar \8217 \8211 c baz quux.</p>"
  , "<p>Foo bar a - a baz quux.</p>"
  , "<p>Foo bar \8217 - c baz quux.</p>"
  , "<p>Foo bar  -0 baz quux.</p>"
  , "<p>Foo bar  -2 baz quux.</p>"
  , "<p>Foo bar \215\&10-0 baz quux.</p>"
  , "<p>Foo bar \215\&10\8212\&2 baz quux.</p>"
  , "<p>Foo bar  \215 10-0 baz quux.</p>"
  , "<p>Foo bar  \215 10\8212\&2 baz quux.</p>"
  , "<p>Foo bar 0 x 10-0 baz quux.</p>"
  , "<p>Foo bar 2 X 10\8212\&2 baz quux.</p>"
  , "<p>Foo bar 0 x 10(-0) baz quux.</p>"
  , "<p>Foo bar 2 X 10(\8212\&2) baz quux.</p>"
  , "<p>Foo bar <sup>-0</sup> baz quux.</p>"
  , "<p>Foo bar <sup>-2</sup> baz quux.</p>"
  , "<p>Foo bar 0^0.0w baz quux.</p>"
  , "<p>Foo bar 2^2.2w baz quux.</p>"
  , "<p>Foo bar 0^-0.0w baz quux.</p>"
  , "<p>Foo bar 2^-2.2w baz quux.</p>"
  , "<p>Foo bar  0%-0%  baz quux.</p>"
  , "<p>Foo bar  2%-2%  baz quux.</p>"
  , "<p>Foo bar  0-0%  baz quux.</p>"
  , "<p>Foo bar  2-2%  baz quux.</p>"
  , "<p>Foo bar 0 % baz quux.</p>"
  , "<p>Foo bar 2 % baz quux.</p>"
  , "<p>Foo bar  0 out of the 0  baz quux.</p>"
  , "<p>Foo bar  2 out of the 2  baz quux.</p>"
  , "<p>Foo bar  0 out of 0  baz quux.</p>"
  , "<p>Foo bar  2 out of 2  baz quux.</p>"
  , "<p>Foo bar  000 of 000  baz quux.</p>"
  , "<p>Foo bar  222 of 222  baz quux.</p>"
  , "<p>Foo bar 0 of 0 baz quux.</p>"
  , "<p>Foo bar 2 of 2 baz quux.</p>"
  , "<p>Foo bar  ~x baz quux.</p>"
  , "<p>Foo bar  2x baz quux.</p>"
  , "<p>Foo bar =-0.. baz quux.</p>"
  , "<p>Foo bar =-0.3. baz quux.</p>"
  , "<p>Foo bar 00th  baz quux.</p>"
  , "<p>Foo bar 24th  baz quux.</p>"
  , "<p>Foo bar 01st  baz quux.</p>"
  , "<p>Foo bar 21st  baz quux.</p>"
  , "<p>Foo bar 03rd  baz quux.</p>"
  , "<p>Foo bar 23rd  baz quux.</p>"
  , "<p>Foo bar CI=. baz quux.</p>"
  , "<p>Foo bar CI=3 baz quux.</p>"
  , "<p>Foo bar RR=. baz quux.</p>"
  , "<p>Foo bar RR=3 baz quux.</p>"
  , "<p>Foo bar OR=. baz quux.</p>"
  , "<p>Foo bar OR=3 baz quux.</p>"
  , "<p>Foo bar AOR=. baz quux.</p>"
  , "<p>Foo bar AOR=3 baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(a\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(c\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(0\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(2\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\((\\leq 0)\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\((\\leq 2)\\)</span> baz quux.</p>"
  , "$. \\cdot .^.$"
  , "$3. \\cdot 3.^3.$"
  , "$. \\cdot .^{.}$"
  , "$3. \\cdot 3.^{3.}$"
  , "<p>Foo bar <span class=\"math inline\">\\(0 \\times\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(2 \\times\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(0 \\times 0\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(2 \\times 2\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(0 \\%\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(2 \\%\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(0\\%\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(2\\%\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(\\texttt{A}\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(\\texttt{C}\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(\\textbf{A}\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(\\textbf{C}\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(\\times\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(0^0\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(2^2\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(0^{0}\\)</span> baz quux.</p>"
  , "<p>Foo bar <span class=\"math inline\">\\(2^{2}\\)</span> baz quux.</p>"
  , "<p>Foo bar Aa\160et\160al\160(0000) baz quux.</p>"
  , "<p>Foo bar Cc\160et\160al\160(2222) baz quux.</p>"
  , "<p>Foo bar Aa and Aa, 0 baz quux.</p>"
  , "<p>Foo bar Cc and Cc, 2 baz quux.</p>"
  , "<p>Foo bar Aa &amp; Aa, 1000 baz quux.</p>"
  , "<p>Foo bar Cc &amp; Cc, 1222 baz quux.</p>"
  , "<p>Foo bar Aa & Aa, 1000 baz quux.</p>"
  , "<p>Foo bar Cc & Cc, 1222 baz quux.</p>"
  , "<p>Foo bar . Copyrightw1000 John w Ltd. baz quux.</p>"
  , "<p>Foo bar . Copyrightw1222 John w Ltd. baz quux.</p>"
  , "<p>Foo bar <br>    <strong>a</strong><br><p> baz quux.</p>"
  , "<p>Foo bar <br>    <strong>c</strong><br><p> baz quux.</p>"
  , "<p>Foo bar <strong>a</strong>:<p> baz quux.</p>"
  , "<p>Foo bar <strong>2</strong>:<p> baz quux.</p>"
  , "<p>Foo bar <jats:title>a:</jats:title><jats:p> baz quux.</p>"
  , "<p>Foo bar <jats:title>2:</jats:title><jats:p> baz quux.</p>"
  , "<p>Foo bar <jats:title>a.</jats:title><jats:p> baz quux.</p>"
  , "<p>Foo bar <jats:title>2.</jats:title><jats:p> baz quux.</p>"
  , "<p>Foo bar <jats:styled-content style=\"fixed-case\">A</jats:styled-content> baz quux.</p>"
  , "<p>Foo bar <jats:styled-content style=\"fixed-case\">C</jats:styled-content> baz quux.</p>"
  , "<p>Foo bar <jats:sec id=\"a\"> baz quux.</p>"
  , "<p>Foo bar <jats:sec id=\"2\"> baz quux.</p>"
  , "<p>Foo bar <sec id=\"a\"> baz quux.</p>"
  , "<p>Foo bar <sec id=\"2\"> baz quux.</p>"
  , "<p>Foo bar <jats:sec id=\"a\" sec-type=\"a\"> baz quux.</p>"
  , "<p>Foo bar <jats:sec id=\"2\" sec-type=\"c\"> baz quux.</p>"
  , " \169 0 European Association of Personality Psychologyw"
  , " \169 2 European Association of Personality Psychologyw"
  , "\9734"
  , "<p>Foo bar    baz quux.</p>"
  , "<p>Foo bar   baz quux.</p>"
  , "<p>Foo bar <br> </p> baz quux.</p>"
  , "<p>Foo bar <p>  baz quux.</p>"
  , "<p>Foo bar  </p> baz quux.</p>"
  , ","
  , "<p>Foo bar  NCT0  baz quux.</p>"
  , "<p>Foo bar  NCT2  baz quux.</p>"
  , "at: githubwcom/aa."
  , "at: githubwcom/22."
  , " https://aa."
  , " https://22."
  , "<p>Foo bar  https://aa) baz quux.</p>"
  , "<p>Foo bar  https://22) baz quux.</p>"
  , "<p>Foo bar  https://aa . baz quux.</p>"
  , "<p>Foo bar  https://22 . baz quux.</p>"
  ]

-- Run only on prose text outside anchors. In particular, a trial number in an
-- existing ClinicalTrials.gov label must not acquire a second, nested anchor.
-- Keep the deliberately limited URL alphabet: unsupported query strings and
-- entities remain unchanged rather than acquiring a truncated link target.
htmlAutolinkRegexps :: [(T.Text, T.Text)]
htmlAutolinkRegexps =
  [ (" (NCT[0-9]+)([^[:alnum:]_]|$)", " <a href=\"https://clinicaltrials.gov/show/\\1\">\\1</a>\\2")
  -- digit groups: joined only across a NO-BREAK/THIN/NARROW NO-BREAK SPACE, only in 3s; an ordinary space never joins 2 numbers:
  , ("<p>A sample of 50\160\&000 people, 1\8201\&234\8201\&567 units, and 17\8239\&989 individuals.</p>", "<p>A sample of 50,000 people, 1,234,567 units, and 17,989 individuals.</p>")
  , ("<p>In 2020 500 of 9\160\&000 people, see Table\160\&2 for 10 items; 5\160\&12345 or 12\160\&34 are not groups.</p>", "<p>In 2020 500 of 9,000 people, see Table\160\&2 for 10 items; 5\160\&12345 or 12\160\&34 are not groups.</p>")
  , ("(at:?) (github.com/[a-zA-Z0-9_.?/-]*[a-zA-Z0-9_?/-])(\\.?)$", "\\1 <a href=\"https://\\2\">\\2</a>\\3")
  , (" (" <> url <> ")(\\.?)$", " <a href=\"\\1\">\\1</a>\\2")
  , (" (" <> url <> ")\\)", " <a href=\"\\1\">\\1</a>)")
  , (" (" <> url <> ") \\.", " <a href=\"\\1\">\\1</a>.")
  ]
  where url = "https?://[a-zA-Z0-9_.?/-]*[a-zA-Z0-9_?/-]"

-- Testing: unique keys, valid regex keys; used with `sedMany`
htmlRewriteRegexpAfter, htmlRewriteRegexpBefore, htmlRewriteFixed, htmlRewriteFixedTitle :: [(T.Text, T.Text)]
htmlRewriteRegexpAfter = [
         ("from ([0-9\\.]+) to ([0-9\\.]+)", "\\1 → \\2") -- "when moving from 8 to 256 GPUs" → "when moving 8 → 256 GPUs"
         , ("\\(-([0-9])", "(−\\1") -- "5.5 (-10 to +10)" → "5.5 (−10 to +10)"
         , ("^(<p>\\[<strong>Keywords</strong>: [^<>]+\\]</p>)$", "") -- useless: inconsistent between publishers, and redundant with tags
         -- NOTE: we do *not* do `("<span>(.*)</span.","\\1")` to strip attribute-less Spans (which are useless) because they often denote some sort of missing formatting or error, and suppressing them would mask problems & make debugging much harder. We leave them in for manual examination.
         , ("<li>([a-zA-Z0-9][^<>]*)</li>", "<li><p>\\1</p></li>") -- wrap plain-text items only; never span inline markup or sibling list items
         , ("([0-9.]+)E10[-−–—]([0-9]+)", "\\1 × 10<sup>−\\2</sup>")
         , ("([0-9])- (millisecond|second|minute|hour|day|week|month|year)", "\\1-\\2") -- line-break errors like 'we observed the mice for 2- minutes or 10-minutes afterwards'
         , ("\\\\emph\\{([a-zA-Z0-9-]+)\\}", "<em>\\1</em>")
         , ("\\\\textit\\{([a-zA-Z0-9-]+)\\}", "<em>\\1</em>")
         -- rewrite *Markdown italics* to <em>HTML italics</em>, and strong/bold:
         -- (the italics rule must not match the asterisks of `**bold**`, or the result depends on which rule runs first)
         , ("(^|[^*])\\*([^* ]|[^* ][^*]*[^* ])\\*([^*]|$)", "\\1<em>\\2</em>\\3") -- (no space inside the asterisks: '5 * 3 * 2' is arithmetic)
         , ("\\*\\*([^*]+)\\*\\*", "<strong>\\1</strong>")
         , ("<p>This paper was accepted by [A-Z][a-z]+ [A-Z][a-z]+, .*\\.</p>", "")
         , (" ### Author Declarations .*$", "")
         , (" ### Competing Interest Statement .*$", "")
         , (" Study ([0-9][a-z]?)", " <strong>Study \\1</strong>")
         , (" Experiment ([0-9][a-z]?)", " <strong>Experiment \\1</strong>")
         , ("<strong>Section ([a-zA-Z0-9.-]+)</strong>", "§\\1")
         , ("\\*\\*Section ([a-zA-Z0-9.-]+)\\*\\*", "§\\1")
         -- Autolinking is separate: these substitutions must not run in
         -- attributes, code, or the visible contents of existing links.
         -- citations: eg '...biochemical programs (preconditioning)2,3,4. Under...'; we require 2 because 1 number is ambiguous & collides with chemistry/genetics.
         -- (1 rule for any length of list, rather than 1 per length, where a shorter rule could superscript just the tail of a longer list;
         -- & only after a letter or closing punctuation, never '$' or ',': '$1,000,000.' is not a citation.)
         , ("([a-z)”’\"'?!;:>]|\\])([0-9]{1,3}(,[0-9]{1,3})+)\\.", "\\1<sup>\\2</sup>.") -- '2,3,4.' 
         , ("([0-9]) x ([0-9]+)\\(([0-9−-]+)\\)", "\\1 × \\2<sup>\\3</sup>") -- '~2.5 x 10(13)' → '~2.5 × 10<sup>13</sup>'
         -- common spelling error, 'a' → 'an'; but not before a 'w'/'y' sound: 'a once-weekly', 'a one-time', 'a euphemism', 'a ewe':
         -- (spelled out, as there is no lookahead; a 2nd rule to undo it would loop, because the rules are run to a fixed point)
         , (" a ([ai][a-z]+|e[a-tvx-z][a-z]*|o[a-mo-z][a-z]*|on[abdf-z][a-z]*|onc[a-df-z][a-z]*|oner[a-z]+|onei[a-z]+)", " an \\1")
         -- - comma-separate at thousands for consistency:
         -- skip thousands, since clobbers citations like 'Herring 2009' (which turns into 'Herring 2,009')
         -- (each rule matches an exact number of digit-groups, so no rule can half-format a number which belongs to a longer rule)
         , (" ([0-9]{1,3})([0-9]{3})([0-9]{3})([^0-9]|$)",                     " \\1,\\2,\\3\\4")         -- millions
         , (" ([0-9]{1,3})([0-9]{3})([0-9]{3})([0-9]{3})([^0-9]|$)",           " \\1,\\2,\\3,\\4\\5")     -- billions
         , (" ([0-9]{1,3})([0-9]{3})([0-9]{3})([0-9]{3})([0-9]{3})([^0-9]|$)", " \\1,\\2,\\3,\\4,\\5\\6") -- trillions
         -- digit groups separated by a NO-BREAK SPACE (\160), THIN SPACE (\8201) or NARROW NO-BREAK SPACE (\8239): '50 000' → '50,000'.
         -- (written as escapes because the characters look like an ordinary space, which would join any 2 adjacent numbers.)
         , ("([0-9])\160([0-9]{3})([^0-9]|$)",  "\\1,\\2\\3")
         , ("([0-9])\8201([0-9]{3})([^0-9]|$)", "\\1,\\2\\3")
         , ("([0-9])\8239([0-9]{3})([^0-9]|$)", "\\1,\\2\\3")
         , ("([0-9]+) percent([ [:punct:]]|$)", "\\1%\\2") -- eg '$22,000 (46 percent) higher annual early-career wages than they would'
         , ("\\(([0-9\\.]+)[xX]([ ,)]|$)", "(\\1×\\2") -- "we are faster (10.1x faster) than a competitor" → "we are faster (10.1× faster) than a competitor"; "to more than 3,000x,"
         , ("([0-9][0-9]+) [xX] ([0-9][0-9]+) ", "\\1×\\2 ") -- "high fidelity generation of 1024 x 1024 images" / "0.85 X 30 mEq/kg"
         , ("([0-9][0-9]+) ?[xX×] ?([0-9][0-9]+) ?px", "\\1×\\2px") --  "Alexnet performance for 16 x16 px features)."
         , ("([0-9]+)[ -]fold", "\\1×")
         , ("([0-9]+)[ -]times", "\\1×")
         , ("([0-9]+)×[-–]-?([0-9]+)×", "\\1–\\2×") -- '5×-10×' → '5--10×'
         , ("<br> <strong>([A-Z][a-z]+)<\\/strong><p>", "<p><strong>\\1</strong>: ") --         <br> <strong>Background</strong><p>
         , ("</p><strong>([A-Z][a-z]+)<\\/strong><p>", "</p> <p><strong>\\1</strong>: ")
         , ("<p><strong>([A-Z][a-z]+)<\\/strong>:</p> <p>", "<p><strong>\\1</strong>: ")
         , ("<p><strong>([A-Z][a-z]+ [A-Za-z]+)<\\/strong>:</p> <p>", "<p><strong>\\1</strong>: ")
         , ("<p><strong>([A-Z][a-z]+ [A-Za-z]+ [A-Za-z]+)<\\/strong>:</p> <p>", "<p><strong>\\1</strong>: ")
         , ("<p><strong>([A-Z][a-z]+ [A-Za-z]+ [A-Za-z]+ [A-Za-z]+)<\\/strong>:</p> <p>", "<p><strong>\\1</strong>: ")
         , ("<xref rid=\"sec[0-9]+\" ref-type=\"sec\">([A-Za-z]+ [0-9]+)</xref>", "<strong>\\1</strong>") -- PLOS: '<xref rid="sec022" ref-type="sec">Experiment 3</xref>' etc.
         , ("^en$", "")
         , (" ([0-9]) h ", " \\1h ") -- hour abbreviation
         , ("aged ([0-9.]+) to ([0-9.]+)", "aged \\1–\\2") -- eg "aged 39 to 73" → "aged 39–73"
         , (" ([0-9.]+)-([0-9.]+)([^-0-9.]|$)", " \\1–\\2\\3") -- CI EN DASH: "CI: 0.10-0.28" → "CI: 0.10–0.28"; but not when a 3rd hyphenated number follows, which is an ISO date ("2019-02-11"), phone number, or version, not a range
         -- restore missing zero: "CI: .91-1.28" → "CI: 0.91-1.28", "CI: 0.10-.28" → "CI: 0.10-0.28", "CI: .10-.28" → "CI: 0.10-0.28"
         -- (after a range dash/operator as well as a space, so both ends of a range are fixed whether or not the dash has been rewritten yet; 1 rule per preceding character because a replacement cannot say "\1 then '0'": "\10" is group 10)
         , ("^\\.([0-9])", "0.\\1")
         , (" \\.([0-9])", " 0.\\1")
         , ("\\(\\.([0-9])", "(0.\\1")
         , ("–\\.([0-9])", "–0.\\1")
         , ("−\\.([0-9])", "−0.\\1")
         , ("×\\.([0-9])", "×0.\\1")
         , ("≤\\.([0-9])", "≤0.\\1")
         , ("≥\\.([0-9])", "≥0.\\1")
         , ("=\\.([0-9])", "=0.\\1")
         , ("<\\.([0-9])", "&lt;0.\\1") -- (no rule for a raw '>': that is usually the end of a tag, as in '</em>.5')
         , ("~\\.([0-9])", "~0.\\1")
         , ("-\\.([0-9])", "-0.\\1")
         , ("&lt;\\.([0-9])", "&lt;0.\\1")
         , ("&gt;\\.([0-9])", "&gt;0.\\1")
         , ("range: ([0-9%.]+) to ([0-9%.]+)", "range: \\1–\\2") -- eg. "range: 0.59 to 43.89"
         , ("between ([0-9%]+) and ([0-9]+)", "\\1–\\2") -- "range between 2 and 10" → "range 2–10"
         , ("([0-9%]) – ([0-9])", "\\1–\\2") -- space-separated en-dash ranges eg. "with a range of ~0.60 – 0.71 for height"
         , ("([0-9%]) – ([a-z])", "\\1—\\2") -- a number-alphabet en-dash is usually an em-dash eg. "a Fréchet Inception Distance (FID) of 10.59 – beating the baseline BigGAN model—at"
         , ("([a-zA-Z]) – ([[:punct:]]|$)", "\\1—\\2") -- en dash errors in WP abstracts: usually meant em-dash. eg. 'disc format – <a href="https://en.wikipedia.org/wiki/Universal_Media_Disc">Universal'
         , ("([[:punct:]]) – ([a-zA-Z])", "\\1—\\2")
         , ("([a-zA-Z’]) – ([a-zA-Z])", "\\1—\\2") -- eg: "Aspects of General Intelligence – a Deep Phenotyping Approach"
         , ("([a-zA-Z’]) - ([a-zA-Z])", "\\1—\\2") -- spaced hyphens: also usually em dashes: "Towards personalized human AI interaction - adapting the behavior of AI agents"
         , (" -([0-9])", " −\\1") -- eg. 'β = -0.08', HYPHEN to MINUS SIGN; review of annotations shows that this is almost always safe to do except in a few very rare cases like a psychiatry paper abbreviating 'DSM-3, -4, and -5'.
         , ("×10[-–—]([0-9]+)", " × 10<sup>−\\1</sup>")
         , (" × 10[-–—]([0-9]+)", " × 10<sup>−\\1</sup>") -- the Unicode '×' seems to never match when used inside a range...?
         , ("([0-9]) [x×X] 10[-–—]([0-9]+)", "\\1 × 10<sup>−\\2</sup>")
         , ("([0-9]) [x×X] 10\\([-–—]([0-9]+)\\)", "\\1 × 10<sup>−\\2</sup>")
         , ("<sup>-([0-9]+)</sup>", "<sup>−\\1</sup>") -- eg. '10<sup>-7</sup>', HYPHEN to MINUS SIGN
         , ("([0-9]+)\\^([0-9]+(\\.[0-9]+)?)([^\\\\0-9]|$)", "\\1<sup>\\2</sup>\\4") -- eg '(p<10^4)'; but not inside TeX like '\(10^4\)', which has its own rule
         , ("([0-9]+)\\^[-−]([0-9]+(\\.[0-9]+)?)([^\\\\0-9]|$)", "\\1<sup>−\\2</sup>\\4") -- eg '(p<10^-4)'
         , (" ([0-9]+)%-([0-9]+%) ", " \\1–\\2 ") -- " of 95%-99%" → " 95–99%"
         , (" ([0-9]+)-([0-9]+%) ", " \\1–\\2 ") -- " of 95-99%" → " 95–99%"
         , ("([0-9]) %", "\\1%")
         , (" ([0-9]+) out of the ([0-9]+) ", " \\1⁄\\2 ")
         , (" ([0-9]+) out of ([0-9]+) ", " \\1⁄\\2 ") -- need space-separation due to examples like 'smartphones are now used by 5.8 out of 7.0 billion people on earth'
         , (" ([0-9][0-9]?[0-9]?) of ([0-9][0-9]?[0-9]?) ", " \\1⁄\\2 ")
         , ("([0-9]+) of ([0-9]+)", "\\1⁄\\2")
         , (" ([~.0-9]+)[xX]", " \\1×")
         , ("=-0?\\.([.0-9]+)", " = -0.\\1")
         , ("([0-9]*[02456789])th ", "\\1<sup>th</sup> ")
         , ("([0-9]*[1])st ",        "\\1<sup>st</sup> ")
         , ("([0-9]*[3])rd ",        "\\1<sup>rd</sup> ")
         , ("CI=([.0-9])", "CI = \\1") -- 'CI=0.90' → 'CI = 0.90'
         , ("RR=([.0-9])", "RR = \\1") -- 'RR=2.9' → 'RR = 2.09'
         , ("OR=([.0-9])", "OR = \\1") -- 'OR=2.9' → 'OR = 2.09'
         , ("AOR=([.0-9])", "AOR = \\1") -- 'AOR=2.9' → 'AOR = 2.09'
         -- NOTE TO SELF: all math-inline expressions may be deletable if the OA API latex2unicode.py script works out well.
         -- math regexes
         , ("<span class=\"math inline\">\\\\\\(([a-zA-Z])\\\\\\)</span>", "<em>\\1</em>") -- '<span class="math inline">\(d\)</span>', 'the state matrix <span class="math inline">\(A\)</span>'
         , ("<span class=\"math inline\">\\\\\\(([0-9.]+)\\\\\\)</span>", "\\1") -- '<span class="math inline">\(30\)</span>'
         , ("<span class=\"math inline\">\\\\\\(\\(\\\\leq ([0-9.]+)\\)\\\\\\)</span>", "(≤\\1)") -- "<span class=\"math inline\">\\((\\leq 500)\\)</span>" -> '(≤500)'
         , ("\\$([.0-9]+) \\\\cdot ([.0-9]+)\\^([.0-9]+)\\$",             "\\1 × \\2^\\3^")
         , ("\\$([.0-9]+) \\\\cdot ([.0-9]+)\\^\\{([.0-9]+)\\}\\$",       "\\1 × \\2^\\3^")
         , ("<span class=\"math inline\">\\\\\\(([0-9.]+) ?\\\\times\\\\\\)</span>", "\\1×") -- '<span class="math inline">\(1.5\times\)</span>'
         , ("<span class=\"math inline\">\\\\\\(([0-9.]+) ?\\\\times ([0-9.]+)\\\\\\)</span>", "\\1×\\2") -- '<span class="math inline">\(224\times\ 224)</span>'
         , ("<span class=\"math inline\">\\\\\\(([0-9.]+) \\\\\\%\\\\\\)</span>", "\\1%") -- '<span class="math inline">\(90 \%\)</span>'
         , ("<span class=\"math inline\">\\\\\\(([0-9.]+)\\\\\\%\\\\\\)</span>", "\\1%") -- '<span class=\"math inline\">\\(83.6\\%\\)</span>'
         , ("<span class=\"math inline\">\\\\\\(\\\\texttt\\{([A-Za-z]+)\\}\\\\\\)</span>", "<code>\\1</code>") -- 'we present the <span class=\"math inline\">\\(\\texttt{GamePhysics}\\)</span> dataset'
         , ("<span class=\"math inline\">\\\\\\(\\\\textbf\\{([A-Za-z]+)\\}\\\\\\)</span>", "<strong>\\1</strong>") -- 'We dub ρ the <span class="math inline">\(\textbf{polarity}\)</span> parameter'
         , ("<span class=\"math inline\">\\\\\\(\\\\times\\\\\\)</span>", "×") -- '<span class="math inline">\(\times\)</span>'
         , ("<span class=\"math inline\">\\\\\\(([0-9]*)\\^([0-9]*)\\\\\\)</span>", "\\1<sup>\\2</sup>") -- '<span class="math inline">\(10^4\)</span>'
         , ("<span class=\"math inline\">\\\\\\(([0-9]*)\\^\\{([0-9]*)\\}\\\\\\)</span>", "\\1<sup>\\2</sup>") -- '<span class="math inline">\(10^{40}\)</span>'
         , ("([A-z][a-z]+) ?et ?al ?\\(([0-9][0-9][0-9][0-9])\\)", "\\1 et al \\2") -- 'Dette et al (2013)'
         , ("([A-Z][a-z]+) and ([A-Z][a-z]+),? ([0-9]+)", "\\1 & \\2 \\3") -- 'Foo and Bar 1999', 'Foo and Bar, 1999' → 'Foo & Bar 1999'; 'et al' is handled by Pandoc already
         , ("([A-Z][a-z]+) &amp; ([A-Z][a-z]+), ([12][0-9][0-9][0-9])", "\\1 & \\2 \\3")
         , ("([A-Z][a-z]+) & ([A-Z][a-z]+), ([12][0-9][0-9][0-9])",     "\\1 & \\2 \\3")
         , ("\\. Copyright.*[12][0-9][0-9][0-9] John .* Ltd\\.", ".") -- 'Copyright © 2013 John Wiley &amp; Sons, Ltd.'
         , ("<br>    <strong>([a-zA-Z]+)</strong><br><p>", "<p><strong>\\1</strong>: ")
         , ("<strong>([a-zA-Z0-9_]+)</strong>:<p>", "<p><strong>\\1</strong>: ")
         , ("<jats:title>([a-zA-Z0-9_]+):</jats:title><jats:p>", "<p><strong>\\1</strong>: ")
         , ("<jats:title>([a-zA-Z0-9_]+)\\.</jats:title><jats:p>", "<p><strong>\\1</strong>: ")
         , ("<jats:styled-content style=\"fixed-case\">([A-Z.]+)</jats:styled-content>", "\\1") -- odd acronym markup
         , ("<jats:sec id=\"[a-zA-Z0-9_]+\">", "")
         , ("<sec id=\"[a-zA-Z0-9_-]+\">", "")
         , ("<jats:sec id=\"[a-zA-Z0-9_]+\" sec-type=\"[a-z]+\">", "")
         , (" © [0-9]+ European Association of Personality Psychology.*$", "")
         , ("☆$", "")
         , ("  *", " ") -- squeeze whitespace
         , ("<br> *</p>", "</p>")
         , ("<p> *", "<p>")
         , (" *</p>", "</p>")
         , (",$", "")
         ]

-- simple string substitutions:
-- Testing: unique keys
-- Titles get only `htmlRewriteFixedTitle`: a title is a name, so its typography, markup & spelling may be converted to house style, but
-- not its wording: the rules for prose turned the band "El Ten Eleven" into 'El 10 11' & a "Plan (f)" into 'Plan (6)'.
-- Put any new rule which is appropriate only to running prose in `proseOnly`.
(htmlRewriteFixed, htmlRewriteFixedTitle) = (titleSafe ++ proseOnly, titleSafe)
  where
    proseOnly = numberWords -- (list markers, `(ii)` → `(2)`, need context: `Metadata.Format.numberListMarkers`)
    titleSafe = concat    [sitewideRewrites, -- shared with the site-wide source cleanup: `Config.Metadata.Sitewide`
                           sectionHeadings, publisherXML, statisticsMarkup, markupRepair, blockLayout, mathInline, tex,
                           encoding, punctuation, fractions, ordinals, unitsExponents, notation, statisticalVariables,
                           speciesNames, statisticalSignificance, americanize, articles, pdfExtraction, hyphenation,
                           typos, properNames, houseStyle]
  -- Sub-lists by purpose. The order of the rules, & of the sub-lists, does not matter: `Metadata.Format.htmlFixedRewrites`
  -- applies them longest-key-first, so a specific rule (`"</ol> <p>"`) always runs before a general one it contains (`" <p>"`),
  -- and `Test.rewriteListsUnordered` checks that reordering the list changes nothing. Corollaries when adding a rule:
  -- - an *exception* to a general rule cannot be written as a longer rule which undoes it afterwards (it would run first).
  --   Either narrow the general rule's key (eg. " R2=", " R2," … rather than " R2", which also hit 'R2D2'), or protect the
  --   phrase by listing it as a rule to itself: `("Approximately this", "Approximately this")` is never touched by any rule.
  -- - a rule's replacement should not contain its own key (anchor the key on a preceding space/parenthesis instead).
  -- - these are literal strings, not regexps: regexps go in `htmlRewriteRegexpBefore`/`htmlRewriteRegexpAfter`.
    -- abstract section headings (Background/Methods/Results…) in their many publisher variants → `<strong>Heading</strong>: `, & boilerplate lines (190 rules)
    sectionHeadings :: [(T.Text, T.Text)]
    sectionHeadings =
      [ ("<strong>One Sentence Summary</strong></p>\n<p>", "<strong>One Sentence Summary</strong>: ")
      , ("<strong>One Sentence Summary</strong></p> <p>", "<strong>One Sentence Summary</strong>: ")
      , ("<p><strong>Conclusion</strong></p>\n<p>", "<p><strong>Conclusion</strong>: ")
      , ("<p><strong>Motivation</strong></p>\n<p>", "<p><strong>Motivation</strong>: ")
      , ("<p><strong>Importance</strong></p>\n<p>", "<p><strong>Motivation</strong>: ")
      , ("<p><strong>Main Outcomes & Measures</strong></p>\n<p>", "<p><strong>Outcomes & Measures</strong>: ")
      , ("<p>[<strong>Keywords</strong>: ]</p>", "")
      , ("<p><strong>Abstract</strong>:T", "<p>T")
      , ("<strong>ABSTRACT</strong>: ", "")
      , ("<strong>Abstract</strong>: <p>", "<p>")
      , ("<p><strong>ABSTRACT</strong><p>", "<p>")
      , ("<p><strong>Abstract</strong><p>", "<p>")
      , ("<h2>", "<p><strong>")
      , ("<h3>", "<p><strong>")
      , ("<p><strong>Significance Statement</strong></p>\n<p>", "<p><strong>Significance Statement</strong>: ")
      , ("<p>CONCLUSIONS. ", "<p><strong>Conclusions</strong>: ")
      , (". <strong>Conclusion</strong>: ", ".</p> <p><strong>Conclusio</strong>: ")
      , (". <strong>Conclusions</strong>: ", ".</p> <p><strong>Conclusion</strong>: ")
      , ("<strong>Conclusions & Significance</strong>", "<strong>Conclusion</strong>")
      , ("<strong>Conclusions and Significance</strong>", "<strong>Conclusion</strong>")
      , ("<strong>Conclusions</strong>\n<p>", "<p><strong>Conclusion</strong>: ")
      , ("<p>Conclusions: ", "<p><strong>Conclusion</strong>: ")
      , ("\n <strong>Conclusion</strong>\n<p>", "<p><strong>Conclusion</strong>: ")
      , ("<strong>CONCLUSIONS</strong>", "<strong>Conclusion</strong>")
      , ("<p>RESULTS. ", "<p><strong>Results</strong>: ")
      , (". <strong>Results</strong>: ", ".</p> <p><strong>Results</strong>: ")
      , ("\n <strong>Results</strong>\n<p>", "<p><strong>Results</strong>: ")
      , ("<p>Results: ", "<p><strong>Results</strong>: ")
      , ("<p>Aims: ", "<p><strong>Aims</strong>: ")
      , ("<p>BACKGROUND. ", "<p><strong>Background</strong>: ")
      , ("<strong>BACKGROUND</strong>", "<strong>Background</strong>")
      , ("<p><strong>AbstractBackground &amp; Aims</strong>:</p>\n<p>", "<p><strong>Background</strong>: ")
      , ("<p>Background. ", "<p><strong>Background</strong>: ")
      , ("<strong>Background</strong>\n<p>", "<p><strong>Background</strong>: ")
      , ("<p>Background: ", "<p><strong>Background</strong>: ")
      , ("<p>METHODS. ", "<p><strong>Methods</strong>: ")
      , ("<strong>Methods and Findings</strong>", "<strong>Method & Findings</strong>")
      , ("<strong>Methods and findings</strong>", "<strong>Method & Findings</strong>")
      , ("<strong>Methods And Findings</strong>", "<strong>Method & Findings</strong>")
      , ("<strong>Methods</strong>\n<p>", "<p><strong>Method</strong>: ")
      , (". <strong>Methods</strong>: ", ".</p> <p><strong>Method</strong>: ")
      , (" \n <strong>Methods</strong>\n<p>", "<p><strong>Method</strong>: ")
      , ("<p>Methods: ", "<p><strong>Method</strong>: ")
      , ("<p>Outcomes: ", "<p><strong>Outcomes</strong>: ")
      , ("<p>Interpretation: ", "<p><strong>Interpretation</strong>: ")
      , ("<p>Funding: ", "<p><strong>Funding</strong>: ")
      , ("<strong>AUTHOR SUMMARY</strong>", "<strong>Author Summary</strong>")
      , ("<p><strong>Author Summary</strong></p> <p>", "<p><strong>Author Summary</strong>: ")
      , ("<p><strong>Author Summary</strong></p>\n<p>", "<p><strong>Author Summary</strong>: ")
      , ("<strong>Author Summary</strong> :", "<strong>Author Summary</strong>:")
      , ("<h3>ABSTRACT</h3>", "")
      , ("<h3>Abstract:</h3>", "")
      , ("<h3>Abstract</h3>", "")
      , ("<h3>SUMMARY</h3>", "")
      , ("<h3>Summary/Abstract</h3>", "")
      , ("<h3>Summary</h3>", "")
      , ("<p><strong>Abstract</strong>: ", "<p>")
      , ("<p><strong>Abstract</strong>: <strong>Objective</strong>: ", "<p><strong>Objective</strong>: ")
      , ("<p><strong>Abstract</strong></p>", "")
      , ("<p><strong>\nAuthor summary\n</strong>:</p>\n<p>\n", "<p><strong>\nAuthor summary\n</strong>: ")
      , ("<p>Abstract. ", "<p>")
      , ("<strong>ABSTRACT</strong><br>              <p>", "<p>")
      , ("<strong>ABSTRACT</strong><br>", "")
      , ("<strong>Abstract</strong>:        ", "")
      , ("<strong>Abstract</strong>: ", "")
      , ("<strong>Abstract</strong>:<p>", "<p>")
      , ("<strong>Abstract</strong><br>", "")
      , ("<strong>Abstract</strong>\n \n ", "")
      , ("<strong>Abstract</strong>\n<p>", "<p>")
      , ("<strong>AIM:</strong>", "<strong>Aim</strong>:")
      , ("<strong>METHODS:</strong>", "<strong>Method</strong>:")
      , ("<strong>RESULTS:</strong>", "<strong>Results</strong>:")
      , ("<strong>CONCLUSION:</strong>", "<strong>Conclusion</strong>:")
      , ("<strong>AIM</strong>:", "<strong>Aim</strong>:")
      , ("<strong>METHODS</strong>:", "<strong>Method</strong>:")
      , ("<strong>RESULTS</strong>:", "<strong>Results</strong>:")
      , ("<strong>CONCLUSION</strong>:", "<strong>Conclusion</strong>:")
      , ("\nHighlights: ", "\n<strong>Highlights</strong>: ")
      , ("\nBackground: ", "\n<strong>Background</strong>: ")
      , ("\nAbstract: ", "\n<strong>Abstract</strong>: ")
      , ("<p>Abstract: ", "<p>")
      , ("\nContext: ", "\n<strong>Context</strong>: ")
      , ("<strong>Purpose</strong>\n<p>", "<p><strong>Purpose</strong>: ")
      , ("\nPurpose: ", "\n<strong>Purpose</strong>: ")
      , ("<p>Purpose. ", "\n<strong>Purpose</strong>: ")
      , ("\nRationale: ", "\n<strong>Rationale</strong>: ")
      , ("<strong>OBJECTIVE</strong>: ", "<strong>Objective</strong>: ")
      , ("<strong>METHOD</strong>: ", "<strong>Method</strong>: ")
      , ("<strong>RESULTS</strong>: ", "<strong>Results</strong>: ")
      , ("<strong>CONCLUSIONS</strong>: ", "<strong>Conclusion</strong>: ")
      , ("<strong>CLINICAL RELEVANCE</strong>: ", "<strong>Clinical Relevance</strong>: ")
      , ("<strong>PROCEDURES</strong>: ", "<strong>Procedures</strong>: ")
      , ("</p><strong>Setting & Participants</strong>:<p>", "</p><p><strong>Setting & Participants</strong>: ")
      , ("<strong>OBJECTIVE</strong></p>\n", "<strong>Objective</strong>: ")
      , ("<strong>METHOD</strong></p>\n", "<strong>Method</strong>: ")
      , ("<strong>RESULTS</strong></p>\n", "<strong>Results</strong>: ")
      , ("<strong>CONCLUSIONS</strong></p>\n         ", "<strong>Conclusion</strong>: ")
      , ("<strong>CLINICAL RELEVANCE</strong></p>\n         ", "<strong>Clinical Relevance</strong>: ")
      , ("<p><strong>OBJECTIVE</strong></p>\n<p>", "<p><strong>Objective</strong>: ")
      , ("<p><strong>METHOD</strong></p>\n<p>", "<p><strong>Method</strong>: ")
      , ("<p><strong>RESULTS</strong></p>\n<p>", "<p><strong>Results</strong>: ")
      , ("<p><strong>CONCLUSIONS</strong></p>\n<p>         ", "<p><strong>Conclusion</strong>: ")
      , ("<p><strong>CLINICAL RELEVANCE</strong></p>\n<p>         ", "<p><strong>Clinical Relevance</strong>: ")
      , ("\nObjective: ", "\n<strong>Objective</strong>: ")
      , ("\nObjectives: ", "\n<strong>Objectives</strong>: ")
      , ("\nQuestion: ", "\n<strong>Question</strong>: ")
      , ("\nDescription: ", "\n<strong>Description</strong>: ")
      , ("Design and</p>\n<p><strong>Methods</strong>: ", "</p> <p><strong>Method</strong>: ")
      , ("\nDesign: ", "\n<strong>Method</strong>: ")
      , ("\nMethods: ", "\n<strong>Method</strong>: ")
      , ("\nDesign and Methods: ", "\n<strong>Method</strong>: ")
      , ("<strong>Materials and Methods</strong>", "<strong>Method</strong>")
      , ("<strong>Materials and methods</strong>", "<strong>Method</strong>")
      , ("\nSetting: ", "\n<strong>Setting</strong>: ")
      , ("\nParticipants: ", "\n<strong>Participants</strong>: ")
      , ("\nMeaning: ", "\n<strong>Meaning</strong>: ")
      , ("\nDesign, Setting, and Participants: ", "\n<strong>Methods, Setting, & Participants</strong>: ")
      , ("\nIntervention: ", "\n<strong>Intervention</strong>: ")
      , ("\nData Sources: ", "\n<strong>Data Sources</strong>: ")
      , ("\nMain Outcomes & Measures: ", "\n<strong>Main Outcomes & Measures</strong>: ")
      , ("<strong>Main Outcomes and Measures</strong", "<strong>Main Outcomes & Measures</strong")
      , ("\nMeasurements: ", "\n<strong>Measurements</strong>: ")
      , ("\nResults: ", "\n<strong>Results</strong>: ")
      , ("\nSignificance: ", "\n<strong>Significance</strong>: ")
      , ("\nConclusion: ", "\n<strong>Conclusion</strong>: ")
      , ("\nConclusions: ", "\n<strong>Conclusion</strong>: ")
      , ("\nConclusions & Relevance: ", "\n<strong>Conclusion & Relevance</strong>: ")
      , ("\nIntroduction: ", "\n<strong>Background</strong>: ")
      , ("\nTrial Registration: ", "\n<strong>Trial Registration</strong>: ")
      , ("<h3>Highlights</h3>\n<p>", "<p><strong>Highlights</strong>: ")
      , ("<h3>Background</h3>\n<p>", "<p><strong>Background</strong>: ")
      , ("<h3>Abstract</h3>\n<p>", "<p><strong>Abstract</strong>: ")
      , ("<h3>Context</h3>\n<p>", "<p><strong>Context</strong>: ")
      , ("<h3>Purpose</h3>\n<p>", "<p><strong>Purpose</strong>: ")
      , ("<h3>Rationale</h3>\n<p>", "<p><strong>Rationale</strong>: ")
      , ("<h3>Objective</h3>\n<p>", "<p><strong>Objective</strong>: ")
      , ("<h3>Objectives</h3>\n<p>", "<p><strong>Objectives</strong>: ")
      , ("<h3>Question</h3>\n<p>", "<p><strong>Question</strong>: ")
      , ("<h3>Description</h3>\n<p>", "<p><strong>Description</strong>: ")
      , ("<h3>Design</h3>\n<p>", "<p><strong>Method</strong>: ")
      , ("<h3>Methods</h3>\n<p>", "<p><strong>Method</strong>: ")
      , ("<h3>Setting</h3>\n<p>", "<p><strong>Setting</strong>: ")
      , ("<h3>Participants</h3>\n<p>", "<p><strong>Participants</strong>: ")
      , ("<h3>Meaning</h3>\n<p>", "<p><strong>Meaning</strong>: ")
      , ("<h3>Design, Setting, and Participants</h3>\n<p>", "<p><strong>Methods, Setting, & Participants</strong>: ")
      , ("<strong>Design, Setting, and Participants</strong>", "<strong>Methods, Setting, & Participants</strong>")
      , ("<h3>Intervention</h3>\n<p>", "<p><strong>Intervention</strong>: ")
      , ("<h3>Data Sources</h3>\n<p>", "<p><strong>Data Sources</strong>: ")
      , ("<h3>Main Outcomes & Measures</h3>\n<p>", "<p><strong>Main Outcomes & Measures</strong>: ")
      , ("<h3>Measurements</h3>\n<p>", "<p><strong>Measurements</strong>: ")
      , ("<h3>Results</h3>\n<p>", "<p><strong>Results</strong>: ")
      , ("<h3>Significance</h3>\n<p>", "<p><strong>Significance</strong>: ")
      , ("<h3>Conclusion</h3>\n<p>", "<p><strong>Conclusion</strong>: ")
      , ("<h3>Conclusions</h3>\n<p>", "<p><strong>Conclusion</strong>: ")
      , ("<h3>Conclusions & relevance</h3>\n<p>", "<p><strong>Conclusion & Relevance</strong>: ")
      , ("<h3>Conclusions & Relevance</h3>\n<p>", "<p><strong>Conclusion & Relevance</strong>: ")
      , ("<h3>Trial Registration</h3>\n<p>", "<p><strong>Trial Registration</strong>: ")
      , ("<br><h3>", "<h3>")
      , ("<em>Background:</em>", "<strong>Background</strong>:")
      , ("<em>Objective:</em> ", "<strong>Objective</strong>:")
      , ("<em>Results:</em> ", "<strong>Results</strong>:")
      , ("<em>Conclusions:</em>", "<strong>Conclusion</strong>:")
      , ("<strong>Originality/value</strong>", "<strong>Conclusion</strong>:")
      , ("<strong>Conclusions and Relevance</strong>", "<strong>Conclusion</strong>:")
      , ("<strong>Conclusions and relevance</strong>", "<strong>Conclusion</strong>:")
      , ("<strong>Conclusions and Clinical Relevance</strong>", "<strong>Conclusion</strong>")
      , ("<strong>Clinical Relevance</strong>", "<strong>Conclusion</strong>")
      , ("<strong>CLINICAL RELEVANCE</strong><p>", "<p><strong>Conclusion</strong>: ")
      , ("(PsycINFO Database Record", "")
      , ("AbstractBackground and Aim", "Background & Aim")
      , (" Interpretation. ", "</p> <p><strong>Interpretation</strong>: ")
      , (" Findings. ", "</p> <p><strong>Results</strong>: ")
      , (" Methods. ", "</p> <p><strong>Method</strong>: ")
      , ("▪ Abstract", "")
      , ("Background and Aims", "Background & Aims")
      , ("Setting and Participants", "Setting & Participants")
      , (". Results. ", ".</p> <p><strong>Results</strong>: ")
      , (". Conclusions. ", ".</p> <p><strong>Conclusion</strong>: ")
      , ("\91Keywords: ", "\91<strong>Keywords</strong>: ")
      , ("<p><strong>Availability</strong></p>\n<p>", "<p><strong>Availability</strong>: ")
      , ("<strong>Null</strong>: ", "")
      , (":</strong>", "</strong>:")
      , (":</strong></p> <p>", "</strong>: ")
      , (" :</strong>", "</strong>:")
      , ("</strong> :</p>", "</strong>:</p>")
      , ("</strong> :</p> <p>", "</strong>: ")
      , ("</strong> :</p>\n<p>", "</strong>: ")
      , ("strong>Author summary</strong>", "strong>Author Summary</strong>")
      , ("<strong>ANIMALS</strong>: ", "<strong>Animals</strong>: ")
      , (" Copyright</p>", "")
      ]
    -- publisher XML & CMS markup (JATS, `<sec>`, MediaWiki classes…) → HTML, or deleted (112 rules)
    publisherXML :: [(T.Text, T.Text)]
    publisherXML =
      [ ("</p> <figure>", "</p>\n<figure>")
      , ("</figure> <p>", "</figure>\n<p>")
      , ("/><figcaption", "/>\n    <figcaption")
      , (" </sec>", "")
      , ("   <title/>    <p>", "<p>")
      , ("<list list-type=\"bullet\">", "<ul>")
      , ("</list>", "</ul>")
      , ("</list-item>", "</li>")
      , ("<list-item>", "<li>")
      , ("<list list-type=\"simple\">", "<ul>")
      , ("<jats:sec>", "")
      , ("<jats:sec>\n ", "")
      , ("</p>\n\n<jats:sec>\n<strong>", "</p> <p><strong>")
      , ("</p>\n \n <jats:sec><p>", "</p> <p>")
      , ("</p>\n \n <jats:sec>\n<p>", "</p> <p>")
      , ("<strong>Abstract</strong>\n <jats:sec>\n<p>", "<p>")
      , ("<sec>", "")
      , ("</sec>", "")
      , ("  </sec><br>  ", "")
      , ("<sec><br>    ", "")
      , ("</jats:sec>", "")
      , ("<jats:sec><br>", "")
      , ("</jats:sec><br>", "")
      , ("  </sec> <br>", "")
      , ("<sec id=\"sec001\">", "")
      , ("<sec id=\"sec002\">", "")
      , ("<sec id=\"sec003\">", "")
      , ("<sec id=\"sec004\">", "")
      , ("<sec id=\"sec005\">", "")
      , ("<sec id=\"sec006\">", "")
      , ("<sec id=\"sec007\">", "")
      , ("<sec id=\"sec008\">", "")
      , ("<sec id=\"sec009\">", "")
      , ("<sec id=\"sec010\">", "")
      , ("<sec id=\"english\">", "")
      , ("<sec id=\"st1\">", "")
      , ("<sec id=\"st2\">", "")
      , ("<sec id=\"st3\">", "")
      , ("<sec id=\"sb1a\">", "")
      , ("<sec id=\"sb1b\">", "")
      , ("<sec id=\"sb1c\">", "")
      , ("<sec id=\"sb1d\">", "")
      , ("<sec id=\"sb1e\">", "")
      , ("<sec sec-type=\"headed\">", "")
      , ("<p><sec sec-type=\"headed\"></p>", "")
      , ("<strong>Abstract</strong>\n<jats:sec>\n<strong>", "<p><strong>")
      , ("</title>", "</strong>:</p>")
      , ("<title/>", "")
      , ("<title>", "<p><strong>")
      , ("</title><br>", "</title>")
      , ("<jats:sec><strong>", "<strong>")
      , ("<jats:title>Abstract</jats:title><br>               ", "")
      , ("</jats:p>", "</p>")
      , ("<jats:sub>", "<sub>")
      , ("</jats:sub>", "</sub>")
      , ("<jats:sup>", "<sup>")
      , ("</jats:sup>", "</sup>")
      , ("<jats:title content-type=\"abstract-subheading\">", "<strong>")
      , ("<jats:title>", "<strong>")
      , ("</jats:title>", "</strong>")
      , (".</jats:title>", "</strong>")
      , ("<jats:p xml:lang=\"en\">", "<p>")
      , ("<jats:p>", "<p>")
      , ("</Emphasis>", "</em>")
      , ("<Emphasis Type=\"Italic\">", "<em>")
      , ("<jats:italics>", "<em>")
      , ("</jats:italics>", "</em>")
      , ("<jats:italic>", "<em>")
      , ("</jats:italic>", "</em>")
      , ("<italic>", "<em>")
      , ("</italic>", "</em>")
      , ("<jats:bold>", "<strong>")
      , ("<bold>", "<strong>")
      , ("</jats:bold>", "</strong>")
      , ("</bold>", "</strong>")
      , ("<jats:title>Abstract</jats:title>\n\t  <jats:p>", "<p>")
      , ("<jats:title>Abstract</jats:title><jats:p>The</jats:p>", "")
      , ("<jats:title>SUMMARY</jats:title>", "")
      , ("<jats:title>Summary</jats:title>", "")
      , ("</abstract>", "")
      , ("<abstract abstract-type=\"editor\">", "")
      , ("<abstract abstract-type=\"summary\">", "")
      , ("<abstract abstract-type=\"summary\"><br>", "")
      , ("<abstract abstract-type=\"synopsis\">", "")
      , ("<abstract abstract-type=\"toc\">", "")
      , ("<abstract>", "")
      , ("<abstract>\n  ", "")
      , ("<p></abstract></p>", "")
      , ("<p><abstract abstract-type=\"short\"></p>", "")
      , ("<strong>Abstract</jats:title>", "")
      , ("<strong>SUMMARY</jats:title>", "")
      , ("\n</abstract>", "")
      , ("<code class=\"mw-highlight mw-highlight-lang-text mw-content-ltr\" dir=\"ltr\"", "<code")
      , ("</jats:ext-link>", "</a>")
      , ("<jats:ext-link xmlns:xlink=\"http://www.w3.org/1999/xlink\" ext-link-type=\"uri\" xlink:href=", "<a href=")
      , ("<ext-link xlink:href=", "<a href=")
      , ("<ext-link ext-link-type=\"uri\"", "<a")
      , ("<ext-link ext-link-type=\"uri\" xlink:href=", "<a href=")
      , ("xlink:type=\"simple\"", "")
      , ("</ext-link>", "</a>")
      , ("<code class=\"mw-highlight mw-highlight-lang-bash mw-content-ltr\" dir=\"ltr\">", "<code>")
      , ("<italic toggle=\"yes\">", "<em>")
      , ("\n            <jats:italic>k</jats:italic>\n            ", "<em>k</em>")
      , ("\n            <jats:sup>–6</jats:sup>\n            ", "<sup>–6</sup>")
      , ("\n            <jats:italic>in vitro</jats:italic>\n", " <em>in vitro</em>")
      , ("\n            <jats:italic>R</jats:italic>\n", "<em>R</em>")
      , ("<bold>Summary:\8195</bold>", "")
      , ("<bold>Summary:</bold>", "")
      , ("<label></label>", "")
      , ("<sc>ad</sc>", "AD")
      , ("<sc>bc</sc>", "BC")
      , (" < jats:sub>", "<sub>")
      ]
    -- statistics & comparisons written with tags/entities (`P &lt; .05`, `R <sup>2</sup>`, `-&gt;`) (72 rules)
    statisticsMarkup :: [(T.Text, T.Text)]
    statisticsMarkup =
      [ ("<em>R</em> <sup>2</sup>", "<em>R</em><sup>2</sup>") -- (was a regex, `  *`, which a literal rule never matched)
      , ("&amp;gt;", "&gt;")
      , ("&lt;=", "≤")
      , ("&gt;=", "≥")
      , ("<em>P</em>=", "<em>p</em> = ")
      , ("<em>p</em>=", "<em>p</em> = ")
      , ("<sup>+</sup>", "⁺")
      , (" O<em>n</em> log n)", " 𝒪(<em>n</em> log <em>n</em>)")
      , ("O(<em>n</em> log <em>n</em>)", "𝒪(<em>n</em> log <em>n</em>)")
      , ("O(log <em>n</em>)", "𝒪(log <em>n</em>)")
      , ("<sup>*</sup>", "<sup>✱</sup>")
      , ("<em>k</em>^2 ", "<em>k</em><sup>2</sup> ")
      , ("( <em>n</em> =", "(<em>n</em> =")
      , ("<em>N</em> =", "<em>n</em> =")
      , ("<i><em>h</em><sup>2</sup></i>", "<em>h</em><sup>2</sup>")
      , ("<i><em>h</em><sup>2</sup><sub>SNP</sub></i>", "<em>h</em><span class=\"subsup\"><sub>SNP</sub><sup>2</sup></span>")
      , ("h<sup>2</sup>", "<em>h</em><sup>2</sup>")
      , ("R <sup>2</sup>", "R<sup>2</sup>")
      , ("<em>r</em> <sub>g</sub>", "<em>r</em><sub>g</sub>")
      , ("U_d&gt;", "<em>U<sub>d</sub></em> &gt; ")
      , ("U_d&lt;", "<em>U<sub>d</sub></em> &lt; ")
      , ("-&gt;", "→")
      , (" r&gt;", "<em>r</em> &gt; ")
      , (" &lt; .0", " &lt; 0.0")
      , (" p &amp;gt; ", " <em>p</em> &gt; ")
      , (" p &amp;lt; ", " <em>p</em> &lt; ")
      , ("<em>P</em> &lt; ", "<em>p</em> &lt; ")
      , ("<em>p</em>&lt; ", "<em>p</em> &lt; ")
      , ("<em>p<\\/em>=", "<em>p</em> = ")
      , (" P &lt; .", " <em>p</em> &lt; 0.")
      , (" P &lt;", " <em>p</em> &lt;")
      , (" P &lt;", " <em>p</em> &lt;")
      , ("(r&gt;", "9<em>r</em> &gt; ")
      , ("<em>P</em> = 0", "<em>p</em> = 0")
      , (" p&lt;", " <em>p</em> &lt; ")
      , (" p&gt;", " <em>p</em> &gt; ")
      , (" p&gte;", " <em>p</em> ≥ ")
      , (" p&lte;", " <em>p</em> ≤ ")
      , (" P&lt;", " <em>p</em> &lt; ")
      , (" P&gt;", " <em>p</em> &gt; ")
      , (" P&gte;", " <em>p</em> ≥ ")
      , (" P&lte;", " <em>p</em> ≤ ")
      , ("<em>p</em> = .", "<em>p</em> = 0.")
      , ("<em>p</em> < .", "<em>p</em> &lt; 0.")
      , (" k &gt; ", " <em>k</em> &gt; ")
      , (" N &gt; ", " <em>n</em> &gt; ")
      , (" N<sub>effective</sub>", " <em>N<sub>effective</sub></em>")
      , ("(P &amp;lt;", "(<em>p</em> &lt;")
      , ("<em>p</em> &lt; .05", "<em>p</em> &lt; 0.05")
      , (" &gt; .05", " &gt; 0.05")
      , (" &gt; .01", " &gt; 0.01")
      , (" -&gt; ", " → ")
      , ("( <em>p</em>", "(<em>p</em>")
      , ("(<em>P</em> &lt;", "(<em>p</em> &lt;")
      , ("<span>0,1</span>^n", "{0,1}<sup><em>n</em></sup>")
      , (" n&lt;", " <em>n</em> &lt; ")
      , ("(p &lt; .", "(<em>p</em> &lt; 0.")
      , ("(P&lt;", "(<em>p</em> &lt; ")
      , ("(P&gt;", "(<em>p</em> &gt; ")
      , ("(P &lt;", "(<em>p</em> &lt;")
      , ("(P &gt;", "(<em>p</em> &gt;")
      , ("&gt; &gt;0", "≫0")
      , ("(p&lt;", "(<em>p</em> &lt; ")
      , ("(p&gt;", "(<em>p</em> &gt; ")
      , ("(p &lt;", "(<em>p</em> &lt;")
      , ("(p &gt;", "(<em>p</em> &gt;")
      , (" p &lt;", " <em>p</em> &lt;")
      , (" p &gt;", " <em>p</em> &gt;")
      , ("(P &lt; ", "(<em>p</em> &lt;")
      , ("<em>b</em> = ", "β = ")
      , ("<sup>~</sup>", "~")
      , ("<i>25th", "<i>25<sup>th</sup>")
      ]
    -- redundant, empty, obsolete, misspelled or misnested tags (47 rules)
    markupRepair :: [(T.Text, T.Text)]
    markupRepair =
      [ ("<em><em>", "<em>")
      , ("</em></em>", "</em>")
      , ("<p><p>", "<p>")
      , ("</a></p>", "</a>.</p>")
      , ("<sup></sup>", "")
      , ("<sub></sub>", "")
      , ("<i>", "<em>")
      , ("</i>", "</em>")
      , ("<hr/>", "<hr>")
      , ("</h2>", "</strong></p>")
      , ("</h3>", "</strong></p>")
      , ("<p><ul></p>", "<ul>")
      , ("<p></p>", "")
      , ("<b>", "<strong>")
      , ("</b>", "</strong>")
      , ("</strong><p>", "</strong>: <p>")
      , ("<var>", "<em>")
      , ("</var>", "</em>")
      , ("</monospace>", "</code>")
      , ("<monospace>", "<code>")
      , ("<wbr/>", "")
      , ("<wbr>", "")
      , ("<wbr></wbr>", "")
      , ("<abbr>", "<span>")
      , ("</abbr>", "</span>")
      , ("<small></small>", "")
      , ("<strong><strong>", "<strong")
      , ("</strong></strong>", "</strong")
      , ("href=\"github.com", "href=\"https://github.com")
      , ("</sub>=", "</sub> = ") -- eg. '<em>r</em><sub>A</sub>=0.28'
      , ("<span></span>-greedy", "ε-greedy")
      , ("<li> <p>➢ ", "<li>")
      , ("<wbr />&#8203;", "")
      , ("<wbr></wbr>\8203", "")
      , ("</a> .", "</a>.")
      , (" target=\"_blank\"", "")
      , ("< sub>", "<sub>")
      , ("< /b>", "</strong>")
      , ("</ italic>", "</em>")
      , ("< /italic>", "</em>")
      , ("< /i>", "</i>")
      , ("&lt;/i&gt;&lt;/b&gt;", "</em>")
      , ("&lt;b&gt;&lt;i&gt;", "<em>")
      , ("<span style=\"font-weight:normal\"> </span>", "")
      , ("<span style=\"display:inline-block;vertical-align:-0.4em;font-size:80%;text-align:left\"><sup></sup><br><sub>", "")
      , (" <i> </i>", " ") -- Wikipedia {{ety}} weirdness, but just in Ancient Greek instances?
      , ("<wbr />", "")
      ]
    -- whitespace & line-breaks around block tags (34 rules)
    blockLayout :: [(T.Text, T.Text)]
    blockLayout =
      [ ("</p> <p>", "</p>\n<p>")
      , ("</ol> <p>", "</ol>\n<p>")
      , ("</ul> <p>", "</ul>\n<p>")
      , ("</blockquote> <p>", "</blockquote>\n<p>")
      , ("</p>\n \n<p>", "</p>\n<p>")
      , (" </p>", "</p>")
      , ("</li> <li>", "</li>\n<li>")
      , ("</p> <table>", "</p>\n<table>")
      , ("</table> <p>", "</table>\n<p>")
      , ("  <p>", "<p>")
      , ("<br> <br>", "<br>")
      , (" <p>", "<p>")
      , ("</p> ", "</p>")
      , (" </p>", "</p>")
      , ("</p><br>", "</p>")
      , ("</p> <br>", "</p>")
      , ("<p><br>", "<p>")
      , ("<p></li> </ul> </p>", "</li> </ul>")
      , ("</li><br>", "</li>")
      , ("</strong></p>    <p>", "</strong> ")
      , ("<p>\n\n", "<p>")
      , ("<br></p>", "</p>")
      , ("\n<br>\n", "")
      , ("<br><p>", "<p>")
      , ("</strong>\n<p>", "</strong>: ")
      , ("</h3><br>", "</h3>")
      , ("<p> ", "<p>")
      , ("</sup><br>", "</sup>")
      , ("\n \n ", "\n")
      , ("</p><p>", "</p>\n<p>")
      , ("</p> <p>. ", ".</p> <p>")
      , ("</p> <div", "</p>\n<div")
      , ("</p>\\n<p>", "</p> <p>")
      , ("1.<p>", "<p>")
      ]
    -- Pandoc/MathJax inline-math spans (`<span class="math inline">\\(…\\)</span>`) → Unicode & HTML (275 rules)
    mathInline :: [(T.Text, T.Text)]
    mathInline =
      [ ("O(<span class=\"math inline\">\\(L^2\\)</span>", "𝒪(<em>L</em><sup>2</sup>)")
      , ("O(<span class=\"math inline\">\\(L\\log L\\)</span>", "𝒪(<em>L</em> log <em>L</em>)")
      , ("<span class=\"math inline\">\\(0.15{-}1.3 {\\rm M}_{\\odot}\\)</span>", "0.15–1.3M<sub>☉</sub>")
      , ("<span class=\"math inline\">\\([0,1]\\)</span>", "[0,1]")
      , ("<span class=\"math inline\">\\(0.96\\)</span>", "0.96")
      , ("<span class=\"math inline\">\\(0&lt;p&lt;1\\)</span>", "0 &lt; <em>p</em> &lt; 1")
      , ("<span class=\"math inline\">\\(100,\\!000\\)</span>", "100,000")
      , ("<span class=\"math inline\">\\(1,\\!000\\times\\)</span>", "1,000×")
      , ("<span class=\"math inline\">\\(1,000\\times\\)</span>", "1,000×")
      , ("<span class=\"math inline\">\\(10^5\\times\\)</span>", "10<sup>5</sup>×")
      , ("<span class=\"math inline\">\\(\119978(<em>n</em><sup>2</sup>)\\)</span>", "𝒪(<em>n</em><sup>2</sup>)")
      , ("<span class=\"math inline\">\\(124/144\\)</span>", "124⁄144")
      , ("<span class=\"math inline\">\\(128/255\\)</span>", "128⁄255")
      , ("<span class=\"math inline\">\\(1/2 H_n\\)</span>", "1⁄2<em>H<sub>n</sub></em>")
      , ("<span class=\"math inline\">\\(1/(3n)\\)</span>", "1⁄(3<em>n</em>)")
      , ("<span class=\"math inline\">\\(1.644934\\approx \\pi^2/6\\)</span>", "1.644934 ≈ π<sup>2</sup>⁄6")
      , ("<span class=\"math inline\">\\(_{16}\\)</span>", "<sub>16</sub>")
      , ("<span class=\"math inline\">\\(1 - \\frac{1}{e}\\)</span>", "1 − 1⁄<em>e</em>")
      , ("<span class=\"math inline\">\\(1/n\\)</span>", "1⁄<em>n</em>")
      , ("<span class=\"math inline\">\\(1,...,n\\)</span>", "1,...,<em>n</em>")
      , ("<span class=\"math inline\">\\(1-\\tilde \\Omega(n^{-1/3})\\)</span>", "1 − Ω̃(<em>n</em><sup>−1⁄3</sup>)")
      , ("<span class=\"math inline\">\\(1-\\tilde O(n^{-1/3})\\)</span>",       "1 − 𝑂̃(<em>n</em><sup>−1⁄3</sup>)")
      , ("<span class=\"math inline\">\\(2.4\\)</span>", "2.4")
      , ("<span class=\"math inline\">\\(2\\cdot \\mathtt{OPT}\\)</span>", "2 ⋅ <strong>OPT</strong>")
      , ("<span class=\"math inline\">\\(2^{\\Omega(k)}\\)</span>", "2<sup>Ω(<em>k</em>)</sup>")
      , ("<span class=\"math inline\">\\(2^S \\to \\mathbb{R}\\)</span>", "2<sup><em>S</em></sup> ⟶ ℝ")
      , ("<span class=\"math inline\">\\(3,\\!000\\times\\)</span>", "3,000×")
      , ("<span class=\"math inline\">\\(42.5\\)</span>", "42.5")
      , ("<span class=\"math inline\">\\(4.5\\%\\)</span>", "4.5%")
      , ("<span class=\"math inline\">\\(47.1\\)</span>", "47.1")
      , ("<span class=\"math inline\">\\(4\\sim 16\\times\\)</span>", "4–16×")
      , ("<span class=\"math inline\">\\(_{50}\\)</span>", "<sub>50</sub>")
      , ("<span class=\"math inline\">\\(5\\%-35\\%\\)</span>", "5%–35%")
      , ("<span class=\"math inline\">\\(6\\times 10^{-6}\\)</span>", "6×10<sup>−6</sup>")
      , ("<span class=\"math inline\">\\(7.5\\sim9.5\\times\\)</span>", "7.5–9.5×")
      , ("<span class=\"math inline\">\\(8/255\\)</span>", "8⁄255")
      , ("<span class=\"math inline\">\\(86\\%\\)</span>", "86%")
      , ("<span class=\"math inline\">\\(9.3\\%\\)</span>", "9.3%")
      , ("<span class=\"math inline\">\\9<em>r</em> &gt; 1</span>", "<em>r</em> &gt; 1")
      , ("<span class=\"math inline\">\\(\\alpha &gt; 0\\)</span>", "α &gt; 0")
      , ("<span class=\"math inline\">\\(\\alpha\\)</span>", "α")
      , ("<span class=\"math inline\">\\(a^nb^{2n}\\)</span>", "<em>a<sup>n</sup>b<sup>2n</sup></em>")
      , ("<span class=\"math inline\">\\(a^nb^mc^{n+m}\\)</span>", "<em>a<sup>n</sup>b<sup>m</sup>c<sup>n+m</sup></em>")
      , ("<span class=\"math inline\">\\(a^nb^nc^n\\)</span>", "<em>a<sup>n</sup>b<sup>n</sup>c<sup>n</sup></em>")
      , ("<span class=\"math inline\">\\(a^nb^n\\)</span>", "<em>a<sup>n</sup>b<sup>n</sup></em>")
      , ("<span class=\"math inline\">\\(\\approx\\)</span>", "~")
      , ("<span class=\"math inline\">\\(\\beta&gt;0\\)</span>", "<em>β</em> &gt; 0")
      , ("<span class=\"math inline\">\\(\\boldsymbol{sponge} \\sim\\boldsymbol{examples}\\)</span>", "<strong>sponge examples</strong>")
      , ("<span class=\"math inline\">\\(B(u,u)\\)</span>", "<em>B</em>(<em>u</em>, <em>u</em>)")
      , ("<span class=\"math inline\">\\(c&gt;0\\)</span>", "<em>c</em> &gt; 0")
      , ("<span class=\"math inline\">\\(C &gt; 1\\)</span>", "<em>C</em> &gt; 1")
      , ("<span class=\"math inline\">\\(^\\circ\\)</span>", "°")
      , ("<span class=\"math inline\">\\(c n^{1/3}\\)</span>", "<em>cn</em><sup>1⁄3</sup>")
      , ("<span class=\"math inline\">\\(c\\)</span>", "<em>c</em>")
      , ("<span class=\"math inline\">\\(d^{3/2}\\)</span>", "<em>d</em><sup>3⁄2</sup>")
      , ("<span class=\"math inline\">\\(d^{5/4}\\)</span>", "<em>d</em><sup>5⁄5</sup>")
      , ("<span class=\"math inline\">\\(\\Delta^0_n\\)</span>", "Δ<span class=\"subsup\"><sub><em>n</em></sub><sup>0</sup></span>")
      , ("<span class=\"math inline\">\\(\\dot{M}\\)</span>", "<em>̇M</em>")
      , ("<span class=\"math inline\">\\(\\dot{x} = Ax + Bu, y = Cx + Du\\)</span>", "<em>͘x</em> = <em>Ax</em> + <em>Bu</em>, <em>y</em> = <em>Cx</em> + <em>Du</em>")
      , ("<span class=\"math inline\">\\(D\\)</span>", "<em>D</em>")
      , ("<span class=\"math inline\">\\(e^{-kq^2}.\\)</span>", "<em>e</em><sup>−<em>kq</em><sup>2</sup></sup>")
      , ("<span class=\"math inline\">\\(\\ell_1/\\ell_2\\)</span>", "𝓁<sub>1</sub>/𝓁<sub>2</sub>")
      , ("<span class=\"math inline\">\\(\\ell_1\\)</span>", "𝓁<sub>1</sub>")
      , ("<span class=\"math inline\">\\(\\ell_2\\)</span>", "𝓁<sub>2</sub>")
      , ("<span class=\"math inline\">\\(\\ell_\\infty\\)</span>", "𝓁<sub>∞</sub>")
      , ("<span class=\"math inline\">\\(\\ell_p\\)</span>", "𝓁<sub>p</sub>")
      , ("<span class=\"math inline\">\\<em>n</em> \\geq 3f+1\\)</span>", "<em>n</em> ≥ 3<em>f</em> + 1")
      , ("<span class=\"math inline\">\\<em>n</em> \\geq 6f+1\\)</span>", "<em>n</em> ≥ 6<em>f</em> + 1")
      , ("<span class=\"math inline\">\\(<em>r</em> = 0.99\\)</span>", "<em>r</em> = 0.99")
      , ("<span class=\"math inline\">\\(\\epsilon <em>n</em> \\log <em>n</em> + \\U0001D4AA(<em>n</em>)\\)</span>", "ε <em>n</em> log <em>n</em> + 𝒪(<em>n</em>)")
      , ("<span class=\"math inline\">\\(\\epsilon=\\epsilon(\\eta)\\)</span>", "ε = ε(η)")
      , ("<span class=\"math inline\">\\(\\epsilon \\leq C\\cdot\\mathtt{OPT} + O(\\mathtt{VC}(\\mathcal{H})\\cdot \\eta)\\)</span>", "ε ≤ <em>C</em> ⋅ <strong>OPT</strong> + 𝒪(<strong>VC</strong>(ℋ) ⋅ η)")
      , ("<span class=\"math inline\">\\(\\epsilon\\)</span>", "ε")
      , ("<span class=\"math inline\">\\(\\epsilon=\\Theta_{\\mathcal{H}}(\\eta)\\)</span>", "ε = Θ<sub>ℋ</sub>(η)")
      , ("<span class=\"math inline\">\\(\\epsilon=\\Theta(\\mathtt{VC}(\\mathcal{H})\\cdot \\eta)\\)</span>", "ε = Θ(<strong>VC</strong>(ℋ) ⋅ η)")
      , ("<span class=\"math inline\">\\(\\eta\\)</span>", "η")
      , ("<span class=\"math inline\">\\(\\exp({\\mathcal{O}}(k))\\)</span>", "exp(𝒪(<em>k</em>))")
      , ("<span class=\"math inline\">\\(\\exp({\\Omega}(d))\\)</span>", "exp(Ω(<em>d</em>))")
      , ("<span class=\"math inline\">\\(F(G(X)) \\approx X\\)</span>", "<em>F(G(X)) ≈ X</em>")
      , ("<span class=\"math inline\">\\(f &lt; n\\)</span>", "<em>f</em> &lt; <em>n</em>")
      , ("<span class=\"math inline\">\\(f_\\theta\\)</span>", "<em>f</em><sub>θ</sub>")
      , ("<span class=\"math inline\">\\(f(x) = x \\cdot \\text{sigmoid}(\\beta x)\\)</span>", "<em>f(x)</em> = <em>x</em> × sigmoid(β <em>x</em>)")
      , ("<span class=\"math inline\">\\(F: Y \\rightarrow X\\)</span>", "<em>F : Y → X</em>")
      , ("<span class=\"math inline\">\\(\\gamma = 0.999\\)</span>", "γ = 0.999")
      , ("<span class=\"math inline\">\\(\\gamma = 0.99\\)</span>", "γ = 0.99")
      , ("<span class=\"math inline\">\\(G\\)</span>", "<em>G</em>")
      , ("<span class=\"math inline\">\\(&gt;\\)</span>", "&gt;")
      , ("<span class=\"math inline\">\\(G: X \\rightarrow Y\\)</span>", "<em>G : X → Y</em>")
      , ("<span class=\"math inline\">\\(G(X)\\)</span>", "<em>G(X)</em>")
      , ("<span class=\"math inline\">\\(\\hbar\\)</span>", "ℏ")
      , ("<span class=\"math inline\">\\(H_n \\sim \\ln n\\)</span>", "<em>H<sub>n</sub></em> ln <em>n</em>")
      , ("<span class=\"math inline\">\\(iii\\)</span>", "3")
      , ("<span class=\"math inline\">\\(ii\\)</span>", "2")
      , ("<span class=\"math inline\">\\(i\\)</span>", "1")
      , ("<span class=\"math inline\">\\(\\infty\\)</span>", "∞")
      , ("<span class=\"math inline\">\\(\\it and\\)</span>", "<span class=\"math inline\">\\(\\it also\\)</span> <em>and also</em>")
      , ("<span class=\"math inline\">\\(\\it<br>performance\\)</span>", "<em>performance</em>")
      , ("<span class=\"math inline\">\\(iv\\)</span>", "4")
      , ("<span class=\"math inline\">\\(k=2\\)</span>", "<em>k</em> = 2")
      , ("<span class=\"math inline\">\\(k=3\\)</span>", "<em>k</em> = 3")
      , ("<span class=\"math inline\">\\(\\kappa\\)</span>", "𝜅")
      , ("<span class=\"math inline\">\\(k \\leq d\\)</span>", "<em>k</em> ≤ <em>d</em>")
      , ("<span class=\"math inline\">\\(k \\ll d\\)</span>", "<em>k</em> ≪ <em>d</em>")
      , ("<span class=\"math inline\">\\(k = \\log n\\)</span>", "<em>k</em> = log <em>n</em>")
      , ("<span class=\"math inline\">\\(k \\rightarrow \\infty\\)</span>", "<em>k</em> → ∞")
      , ("<span class=\"math inline\">\\(k\\)</span>", "<em>k</em>")
      , ("<span class=\"math inline\">\\(K\\)</span>", "<em>K</em>")
      , ("<span class=\"math inline\">\\(L_0\\)</span>", "<em>L</em><sub>0</sub>")
      , ("<span class=\"math inline\">\\(L_1\\)</span>", "<em>L</em><sub>1</sub>")
      , ("<span class=\"math inline\">\\(l_1\\)</span>", "𝓁<sub>1</sub>")
      , ("<span class=\"math inline\">\\(L_2\\)</span>", "<em>L</em><sub>2</sub>")
      , ("<span class=\"math inline\">\\(\\langle B(u,u), u\\rangle=0\\)</span>", "〈<em>B</em>(<em>u</em>, <em>u</em>), <em>u</em>〉 = 0")
      , ("<span class=\"math inline\">\\(\\leftarrow\\)</span>", "←")
      , ("<span class=\"math inline\">\\(L_\\infty\\)</span>", "𝓁<sub>∞</sub>")
      , ("<span class=\"math inline\">\\(\\log n\\)</span>", "log <em>n</em>")
      , ("<span class=\"math inline\">\\(L\\)</span>", "<em>L</em>")
      , ("<span class=\"math inline\">\\(&lt;2\\%\\)</span>", "&lt;2%")
      , ("<span class=\"math inline\">\\(&lt;4\\%\\)</span>", "&lt;4%")
      , ("<span class=\"math inline\">\\(m^{1+o(1)}\\)</span>", "<em>m</em><sup>1+<em>o</em>(1)</sup>")
      , ("<span class=\"math inline\">\\(\\mathbf{R}^3\\)</span>", "𝐑<sup>3</sup>")
      , ("<span class=\"math inline\">\\(\\mathcal{H}\\)</span>", "ℋ")
      , ("<span class=\"math inline\">\\(\\mathcal{M}\\)</span>", "𝓜")
      , ("<span class=\"math inline\">\\(\\mathcal{O}(100)\\)</span>", "𝒪(100)")
      , ("<span class=\"math inline\">\\(\\mathcal{O}(1)\\)</span>", "𝒪(1)")
      , ("<span class=\"math inline\">\\(\\mathcal{O}(1/\\sqrt{d})\\)</span>", "𝒪(1⁄√<em>d</em>)")
      , ("<span class=\"math inline\">\\(\\mathcal{O}(L^2)\\)</span>", "𝒪(<em>L</em><sup>2</sup>)")
      , ("<span class=\"math inline\">\\(\\mathcal{O}(L\\log(L))\\)</span>", "𝒪(log <em>L</em>)")
      , ("<span class=\"math inline\">\\(\\mathcal{O}(L\\sqrt{L})\\)</span>", "𝒪(√<em>L</em>)")
      , ("<span class=\"math inline\">\\(\\mathcal{O}(n\\log n)\\)</span>", "𝒪(<em>n</em> log <em>n</em>)")
      , ("<span class=\"math inline\">\\(\\mathsf L = \\mathsf P\\)</span>", "<strong>L</strong> = <strong>P</strong>")
      , ("<span class=\"math inline\">\\(\\mathsf{TC}^0\\)</span>", "<strong>TC</strong><sup>0</sup>")
      , ("<span class=\"math inline\">\\(\\mathtt{VC}(\\mathcal{H})\\)</span>", "<strong>VC</strong>(ℋ)")
      , ("<span class=\"math inline\">\\(\\mu\\)</span>", "μ")
      , ("<span class=\"math inline\">\\mu</span>", "μ")
      , ("<span class=\"math inline\">\\(n^{-1/2}\\)</span>", "<em>n</em><sup>−1⁄2</sup>")
      , ("<span class=\"math inline\">\\(n^{1/2}\\)</span>", "<em>n</em><sup>1⁄2</sup>")
      , ("<span class=\"math inline\">\\(n^{1/3}\\)</span>", "<em>n</em><sup>1⁄3</sup>")
      , ("<span class=\"math inline\">\\(n^{1/4}\\)</span>", "<em>n</em><sup>1⁄4</sup>")
      , ("<span class=\"math inline\">\\(n^{-1}\\)</span>", "<em>n</em><sup>−1</sup>")
      , ("<span class=\"math inline\">\\(n^3{(n^2)}^n\\)</span>", "<em>n</em><sup>3</sup>(<em>n</em><sup>3</sup>)<sup><em>n</em></sup>")
      , ("<span class=\"math inline\">\\(\\nabla \\log p_t\\)</span>", "∇ log <em>p<sub>t</sub></em>")
      , ("<span class=\"math inline\">\\(N_A \\ll N_B\\)</span>", "<em>N<sub>A</sub></em> ≪ <em>N<sub>B</sub></em>")
      , ("<span class=\"math inline\">\\(n^{-\\alpha}\\)</span>", "<em>n</em><sup>−α</sup>")
      , ("<span class=\"math inline\">\\(N_A/(N_A+N_B)\\)</span>", "<em>N<sub>a</sub></em> / (<em>N<sub>A</sub></em> + <em>N<sub>B</sub></em>)")
      , ("<span class=\"math inline\">\\(n \\approx d^p\\)</span>", "<em>n</em> ≈ <em>d<sup>p</sup></em>")
      , ("<span class=\"math inline\">\\(n \\approx d\\)</span>", "<em>n</em> ≈ <em>d</em>")
      , ("<span class=\"math inline\">\\(N_A\\)</span>", "<em>N<sub>A</sub></em>")
      , ("<span class=\"math inline\">\\(n^{-\beta}\\)</span>", "<em>n<sup>−β</sup></em>")
      , ("<span class=\"math inline\">\\(N_B\\)</span>", "<em>N<sub>B</sub></em>")
      , ("<span class=\"math inline\">\\(n^{n^{n^{n^{n^n}}}}\\)</span>", "<em>n</em><sup><em>n</em><sup><em>n</em><sup><em>n</em><sup><em>n</em><sup><em>n</em></sup></sup></sup></sup></sup>")
      , ("<span class=\"math inline\">\\(n^{O(k)}\\)</span>", "<em>n</em><sup>𝒪(<em>k</em>)</sup>")
      , ("<span class=\"math inline\">\\(n\\)</span>", "<em>n</em>")
      , ("<span class=\"math inline\">\\(N\\)</span>", "<em>N</em>")
      , ("<span class=\"math inline\">\\(N \\times T\\)</span>", "<em>N</em> × <em>T</em>")
      , ("<span class=\"math inline\">\\(\\nu\\)</span>", "ν")
      , ("<span class=\"math inline\">\\(O(1)\\)</span>", "𝒪(1)")
      , ("<span class=\"math inline\">\\(O(C)\\)</span>", "𝒪(<em>C</em>)")
      , ("<span class=\"math inline\">\\(O(D^3)\\)</span>", "𝒪(<em>D</em><sup>3</sup>)")
      , ("<span class=\"math inline\">\\(O(<em>n</em> \\log n)\\)</span>", "𝒪(<em>n</em> log <em>n</em>)")
      , ("<span class=\"math inline\">\\(O(<em>n</em><sup>2</sup>)\\)</span>", "𝒪(<em>n</em><sup>2</sup>)")
      , ("<span class=\"math inline\">\\(O(K^2 \\log T)\\)</span>", "𝒪(<em>K</em><sup>2</sup> log <em>T</em>)")
      , ("<span class=\"math inline\">\\(O(k\\cdot n\\log (n/k))\\)</span>", " 𝒪(<em>k</em> × log(<em>n</em>⁄<em>k</em>))")
      , ("<span class=\"math inline\">\\(O(K \\log T + K^2 \\log \\log T)\\)</span>", "𝒪(<em>K</em> log <em>T</em> + <em>K</em><sup>2</sup> log log <em>T</em>)")
      , ("<span class=\"math inline\">\\(O(L(\\log L)^{2})\\)</span>", "𝒪(<em>L</em>(log <em>L</em>)<sup>2</sup>)")
      , ("<span class=\"math inline\">\\(O(\\log n)\\)</span>", "𝒪(log <em>n</em>)")
      , ("<span class=\"math inline\">\\(O(\\log T)\\)</span>", "𝒪(log <em>T</em>)")
      , ("<span class=\"math inline\">\\(O(n^2 \\log T)\\)</span>", "𝒪(<em>n</em><sup>2</sup> log<em>T</em>")
      , ("<span class=\"math inline\">\\(O(n^2)\\)</span>", "𝒪(<em>n</em><sup>2</sup>)")
      , ("<span class=\"math inline\">\\(O(N^2)\\)</span>", "𝒪(<em>n</em><sup>2</sup>)")
      , ("<span class=\"math inline\">\\(O(n \\sqrt{n})\\)</span>", "𝒪(<em>n</em> √<em>n</em>)")
      , ("<span class=\"math inline\">\\(\\operatorname{bessel0}(x)\\approx \\frac{\\sin(x)+\\cos(x)}{\\sqrt{\\pi x}}\\)</span>", "<code>bessel0(<em>x</em>) ≈ sin(<em>x</em>)+cos(<em>x</em>) / √π<em>x</em></code>")
      , ("<span class=\"math inline\">\\(O\\sqrt{n})\\)</span>", "𝒪(√<em>n</em>)")
      , ("<span class=\\\"math inline\\\">\\\\(O(\\\\sqrt{n})\\\\)</span>", "𝒪(√<em>n</em>)")
      , ("<span class=\"math inline\">\\(O(\\sqrt{nT})\\)</span>", "𝒪(√<em>nT</em>)")
      , ("<span class=\"math inline\">\\(O(\\sqrt{T})\\)</span>", "𝒪(√<em>T</em>)")
      , ("<span class=\"math inline\">\\(O(l)\\)</span>", "𝒪(<em>l</em>)")
      , ("<span class=\"math inline\">\\(O(l^2)\\)</span>", "𝒪(<em>l</em><sup>2</sup>)")
      , ("<span class=\"math inline\">\\(O(l \\log_{2} l)\\)</span>", "𝒪(<em>l</em> log<sub>2</sub> <em>l</em>")
      , ("<span class=\"math inline\">\\(o(T)\\)</span>", "<em>o</em>(<em>T</em>)")
      , ("<span class=\"math inline\">\\(\\partial_t u = \\Delta u + B(u,u)\\)</span>", "∂<sub><em>t</em></sub><em>u</em> = Δ<em>u</em> + <em>B</em>(<em>u</em>, <em>u</em>)")
      , ("<span class=\"math inline\">\\(\\partial_t u = \\Delta u + \\tilde B(u,u)\\)</span>", "∂<sub><em>t</em></sub><em>u</em> = Δ<em>u</em> + <em>B̃</em>(<em>u</em>, <em>u</em>)")
      , ("<span class=\"math inline\">\\(P_B(f\\mid S)\\)</span>", "<em>P</em><sub><em>b</em></sub>(<em>f</em>|<em>S</em>)")
      , ("<span class=\"math inline\">\\(\\perp\\)</span>", "⟂")
      , ("<span class=\"math inline\">\\(^{\\perp}\\)</span>", "<sup>⟂</sup>")
      , ("<span class=\"math inline\">\\(\\Phi(x)\\)</span>", "Φ(<em>x</em>)")
      , ("<span class=\"math inline\">\\(\\pi_1\\)</span>", "π<sub>1</sub>")
      , ("<span class=\"math inline\">\\(\\pi\\)</span>", "π")
      , ("<span class=\"math inline\">\\(\\pi^*\\)</span>", "π<sup>✱</sup>")
      , ("<span class=\"math inline\">\\(\\Pr(\text{text} | \\alpha)\\)</span>", "Pr(text | α)")
      , ("<span class=\"math inline\">\\(P_{SGD}(f\\mid S)\\)</span>", "<em>P</em><sub><em>SGD</em></sub>(<em>f</em>|<em>S</em>)")
      , ("<span class=\"math inline\">\\(p_T\\)</span>", "<em>p<sub>T</sub></em>")
      , ("<span class=\"math inline\">\\(Q\\)</span>", "<em>Q</em>")
      , ("<span class=\"math inline\">\\(R^2\\)</span>", "<em>R</em><sup>2</sup>")
      , ("<span class=\"math inline\">\\({\\raise.17ex\\hbox{<span class=\"math inline\">~</span>}}\\)</span>", "~")
      , ("<span class=\"math inline\">\\(rho &gt; 0\\)</span>", "ρ &gt; 0")
      , ("<span class=\"math inline\">\\(rho &lt; 0\\)</span>", "ρ &lt; 0")
      , ("<span class=\"math inline\">\\(rho\\)</span>", "ρ")
      , ("<span class=\"math inline\">\\(\\rightarrow\\)</span>", "→")
      , ("<span class=\"math inline\">\\({\\rm M}_{\\odot}\\)</span>", "M<sub>☉</sub>")
      , ("<span class=\"math inline\">\\(_r\\)</span>", "<sub><em>r</em></sub>")
      , ("<span class=\"math inline\">\\(r \\to\\infty\\)</span>", "<em>r</em> → ∞")
      , ("<span class=\"math inline\">\\(S&#39;\\)</span>", "<em>S</em>′")
      , ("<span class=\"math inline\">\\(S&#39; \\subset S\\)</span>", "<em>S</em>′ ⊂ <em>S</em>")
      , ("<span class=\"math inline\">\\(S^3\\)</span>", "<em>S</em><sup>3</sup>")
      , ("<span class=\"math inline\">\\(S^</em>(0.8)\\)</span>", "<em>S</em><sup>✱</sup>(0.8)")
      , ("<span class=\"math inline\">\\(S^</em>(0)\\)</span>", "<em>S</em><sup>✱</sup>(0)")
      , ("<span class=\"math inline\">\\(S^<em>(0)\\)</span>", "<em>S</em><sup>✱</sup>(0)")
      , ("<span class=\"math inline\">\\({\\sim}0.02 {\\rm M}_{\\mathrm{Ceres}}\\)</span>", "~0.02M<sub><a href=\"https://en.wikipedia.org/wiki/Ceres_(dwarf_planet)\">Ceres</a></sub>")
      , ("<span class=\"math inline\">\\({\\sim} 0.3 {\\rm M}_{\\odot}\\)</span>", "~0.3M<sub>☉</sub>")
      , ("<span class=\"math inline\">\\(\\sim 10^3\\)</span>", "~10<sup>3</sup>")
      , ("<span class=\"math inline\">\\(\\sim5\\%\\)</span>", "~5%")
      , ("<span class=\"math inline\">\\(\\sim 6\\)</span>", "~6")
      , ("<span class=\"math inline\">\\(\\sim\\)</span>", "~")
      , ("<span class=\"math inline\">\\({\\sim}\\)</span>", "~")
      , ("<span class=\"math inline\">\\(\\sin\\Theta\\)</span>", "sinΘ")
      , (" <span class=\"math inline\">\\(-\\)</span> ", "—")
      , ("<span class=\"math inline\">\\(\\sqrt{H}\\)</span>", "√<em>H</em>")
      , ("<span class=\"math inline\">\\(\\sqrt{n/k}\\)</span>", "√<em>n</em>⁄<em>k</em>")
      , ("<span class=\"math inline\">\\(\\sqrt{T}\\)</span>", "√<em>T</em>")
      , ("<span class=\"math inline\">\\(tanh\\)</span>", "<em>tanh</em>")
      , ("<span class=\"math inline\">\\(TC^0\\)</span>", "<em>TC</em><sup>0</sup>")
      , ("<span class=\"math inline\">\\(\\textit{Embedded agents}\\)</span>", "<em>Embedded agents</em>")
      , ("<span class=\"math inline\">\\(\\textit{Magic}\\)</span>", "<em>Magic</em>")
      , ("<span class=\"math inline\">\\(\\textit{Magic: The Gathering}\\)</span>", "<em>Magic: The Gathering</em>")
      , ("<span class=\"math inline\">\\(\\textit{wirehead}\\)</span>", "<em>wirehead</em>")
      , ("<span class=\"math inline\">\\(\textit{zero-shot}\\)</span>", "<em>zero-shot</em>")
      , ("<span class=\"math inline\">\\(\\text{RL}^2\\)</span>", "RL<sup>2</sup>")
      , ("<span class=\"math inline\">\\(\\Theta_{\\mathcal{H}}\\)</span>", "Θ<sub>ℋ</sub>")
      , ("<span class=\"math inline\">\\(\\tilde B\\)</span>", "<em>B̃</em>")
      , ("<span class=\"math inline\">\\(\\tilde O(n^{-1/4})\\)</span>",         "1 − 𝑂̃(<em>n</em><sup>−1⁄4</sup>)")
      , ("<span class=\"math inline\">\\(\\tilde{O}(\\sqrt{H^3 SAT})\\)</span>", "𝒪(√<em>H</em><sup>3</sup><em>SAT</em>)")
      , ("<span class=\"math inline\">\\(\\times\\)</span>", "×")
      , ("<span class=\"math inline\">\times</span>", "×")
      , ("<span class=\"math inline\">\\(\\tt KRISSBERT\\)</span>", "<code>KRISSBERT</code>")
      , ("<span class=\"math inline\">\\(\\tt KRISS\\)</span>", "<code>KRISS</code>")
      , ("<span class=\"math inline\">\\(u \\mapsto y\\)</span>", "<em>u</em> ↦ <em>y</em>")
      , (" <span class=\"math inline\">\\(\\unicode{x2014}\\)</span> ", "—")
      , ("<span class=\"math inline\">\\(\\unicode{x2014}\\)</span>", "—")
      , ("<span class=\"math inline\">\\(\\varphi\\)</span>", "ϕ")
      , ("<span class=\"math inline\">\\(W \\in {\\mathbb R}^{p \\times d}\\)</span>", "<em>W</em> ∈ ℝ<sup><em>p</em>×<em>d</em></sup>")
      , ("<span class=\"math inline\">\\(W z_i\\)</span>", "<em>Wz<sub>i</sub></em>")
      , ("<span class=\"math inline\">\\(X_1,\\ldots,X_p\\)</span>", "<em>X</em><sub>1</sub>,...,<em>X</em><sub><em>p</em></sub>")
      , ("<span class=\"math inline\">\\(x&#39;(t) = Ax(t) + Bu(t), y(t) = Cx(t) + Du(t)\\)</span>", "<em>x&#39;(t)</em> = <em>Ax(t)</em> + <em>Bu(t)</em>, <em>y(t)</em> = <em>Cx(t)</em> + <em>Du(t)</em>")
      , ("<span class=\"math inline\">\\((x, f(x))\\)</span>", "(<em>x</em>, <em>f</em>(<em>x</em>))")
      , ("<span class=\"math inline\">\\(x_i \\in {\\mathbb R}^p\\)</span>", "<em>x<sub>i</sub></em> ∈ ℝ<sup><em>p</em></sup>")
      , ("<span class=\"math inline\">\\(x_i = \\Sigma^{1/2} z_i\\)</span>", "<em>x<sub>i</sub></em> = ∑<sup>1⁄2</sup><em>z<sub>i</sub></em>")
      , ("<span class=\"math inline\">\\(x_i = \\varphi(W z_i)\\)</span>", "<em>x<sub>i</sub></em> = ϕ(<em>Wz<sub>i</sub></em>")
      , ("<span class=\"math inline\">\\(x &lt; 1\\)</span>", "<em>x</em> &lt; 1")
      , ("<span class=\"math inline\">\\(x\\mathbf{1}_{x&gt;0}\\)</span>", "<em>x</em><strong>1</strong><sub><em>x</em>&gt;0</sub>")
      , ("<span class=\"math inline\">\\(x\\Phi(x)\\)</span>", "<em>x</em>Φ(<em>x</em>)")
      , ("<span class=\"math inline\">\\(z=0\\)</span>", "<em>z</em> = 0")
      , ("<span class=\"math inline\">\\(z_i \\in {\\mathbb R}^d\\)</span>", "<em>z<sub>i</sub></em> ∈ ℝ<sup><em>d</em></sup>")
      , ("<span class=\"math inline\">\\(z_i \\in {\\mathbb R}^p\\)</span>", "<em>z<sub>i</sub></em> ∈ ℝ<sup><em>p</em></sup>")
      , ("<span class=\"math inline\">\\(μ\\)</span>", "𝜇")
      , ("<span class=\"texhtml \">2 + 3<i>i</i></span>", "2 + 3<em>i</em>")
      , ("<span class=\"texhtml \">ℂ</span>", "ℂ")
      , ("<span class=\"texhtml \"><i>a</i> + <i>b i</i></span>", "<em>a</em> + <em>b i</em>")
      , ("<span class=\"texhtml \"><i>X</i> = exp(<i>Y</i>)</span>", "<em>X</em> = exp(<em>Y</em>)")
      , ("<span class=\"texhtml \"><i>x</i><sup>2</sup> + 1 = 0</span>", "<em>x</em><sup>2</sup> + 1 = 0")
      , ("<span class=\"texhtml \"><i>Y</i> = ln(<i>X</i>)</span>", "<em>Y</em> = ln(<em>X</em>)")
      , ("<span class=\"texhtml \">\\mathcal{O}(log <i>n</i>)</span>", "𝒪(log <em>n</em>)")
      , ("<span class=\"texhtml \">\\mathrm{sinc}(ax)</span>", "sinc(<em>ax</em>)")
      , ("<span class=\"texhtml mvar\" style=\"font-style:italic\">a</span>", "<em>a</em>")
      , ("<span class=\"texhtml mvar\" style=\"font-style:italic\">b</span>", "<em>b</em>")
      , ("<span class=\"texhtml mvar\" style=\"font-style:italic\">c</span>", "<em>c</em>")
      , ("<span class=\"texhtml mvar\" style=\"font-style:italic\">i</span>", "<em>i</em>")
      , ("<span class=\"texhtml mvar\" style=\"font-style:italic\">n</span>", "<em>n</em>")
      , ("<span class=\"texhtml mvar\" style=\"font-style:italic\">p</span>", "<em>p</em>")
      , ("<span class=\"texhtml mvar\" style=\"font-style:italic\"><strong>c</strong></span>", "<strong><em>c</em></strong>")
      , ("<span class=\"texhtml mvar\" style=\"font-style:italic\">x</span>", "<em>x</em>")
      , ("<span class=\"texhtml mvar\" style=\"font-style:italic\">Y</span>", "<em>Y</em>")
      , ("<span class=\"texhtml mvar\" style=\"font-style:italic\">π</span>", "<em>π</em>")
      , ("<span class=\"texhtml \">O(log <i>n</i>)</span>", "𝒪(log <em>n</em>)")
      , ("<span class=\"texhtml \"><strong>C</strong></span>", "<strong>C</strong>")
      , ("<span><span class=\"texhtml mvar\" style=\"font-style:italic\">π</span></span>", "<em>π</em>")
      ]
    -- other TeX fragments (`$…$`, stray `\\(`, macros) → Unicode & HTML (17 rules)
    tex :: [(T.Text, T.Text)]
    tex =
      [ (" \\( ", " (")
      , ("$e=mc^2$", "<em>e</em> = <em>mc</em><sup>2</sup>")
      , ("$\frac{4}{3} \\cdot \\pi \\cdot r^3$", "4⁄3 × π × _r_^3^")
      , ("$f(x; x_0,\\gamma)$", "<em>f(x; x<sub>0</sub>,γ)</em>")
      , ("$\\mathcal{O}(log n)$", "𝒪(log <em>n</em>)")
      , ("$\\mathrm{sinc}(0)=1$", "sinc(0) = 1")
      , ("$\\mathrm{sinc}(ax)$", "sinc(<em>ax</em>)")
      , ("$\\mathrm{sinc}(x)=\\sin(x)/x$", "sinc(<em>x</em>) = sin(<em>x</em>)⁄<em>x</em>")
      , ("$\\mu$", "μ")
      , ("$O(log n)$", "𝒪(log <em>n</em>)")
      , ("$x$", "<em>x</em>")
      , ("$(x_0,\\gamma)$", "<em>(x<sub>0</sub>, γ)</em>")
      , ("{\\epsilon}-greedy", "ε-greedy")
      , ("({\\lambda})", "(λ)")
      , ("\\(10^{-16}—10^{-10} \\sim \\textrm{M}_\\odot\\)", "10<sup>−16</sup>–10<sup>−10</sup>M<sub>☉</sub>")
      , ("\\aka", "a.k.a.")
      , ("\\xmlpi{\\\\}", "") -- (also in the sync script: a deletion cannot go in `Config.Metadata.Sitewide`, `gwsed` takes no empty replacement there)
      ]
    -- character-level damage: mojibake, broken entities, ligatures, control & formatting characters (28 rules)
    encoding :: [(T.Text, T.Text)]
    encoding =
      [ ("Alzheimer9", "Alzheimer'")
      , ("h20ttps://", "https://")
      , ("amp#x02019;", "’")
      , ("Oamp#x02019;", "O’")
      , ("amp#x000ED;", "í")
      , ("amp#x000E9", "é")
      , ("amp#x000E9,", "é")
      , ("amp#x00142;", "ł")
      , ("amp#x000F6;", "ö")
      , ("amp#x000E9;", "é")
      , ("\t", "")
      , ("\t\t", "")
      , ("\t\t\t\t\t", "")
      , ("²", "<sup>2</sup>")
      , ("₂", "<sub>2</sub>")
      , ("\173", "") -- all web browsers now do hyphenation so strip soft-hyphens
      , ("‰", "%") -- PER MILLE SIGN https://en.wikipedia.org/wiki/Per_mille - only example I've ever seen was erroneous
      , (" â\200\224 ", "—")
      , ("â\128", "’")
      , ("ﬀ", "ff")
      , ("ﬄ", "ffl")
      , ("ﬁ", "fi")
      , ("ﬂ", "fl")
      , ("ﬅ", "ft")
      , ("ﬃ", "ffi")
      , ("\8236", "") -- POP DIRECTIONAL FORMATTING
      , ("\8234", "") -- LEFT-TO-RIGHT EMBEDDING
      , ("\8235", "") -- RIGHT-TO-LEFT EMBEDDING
      , ("\8206", "") -- LEFT-TO-RIGHT MARK (app-store & video titles)
      , ("\8207", "") -- RIGHT-TO-LEFT MARK
      , ("\65279", "") -- BYTE-ORDER MARK
      , ("�", "") -- REPLACEMENT CHARACTER
      ]
    -- dashes, quotes, & spacing around operators (27 rules)
    punctuation :: [(T.Text, T.Text)]
    punctuation =
      [ (" \\) ", " )")
      , ("  = ", " = ")
      , (" >= ", " ≥ ")
      , (" =< ", " ≤ ")
      , ("β=", "β = ")
      , ("\8217=", "\8217 = ")
      , ("---", "&mdash;")
      , (" - ", "—")
      , (" —", "—")
      , ("— ", "—")
      , (" -- ", "—") -- eg. 'Darknet Data Mining -- A Canadian Cyber-crime Perspective'
      , (" =  ", " = ")
      , (" = .",    " = 0.")
      , ("=−", " = −")
      , (" ≥ .", " ≥ 0.")
      , (" >> ", " ≫ ")
      , (" << ", " ≪ ")
      , ("∼", "~")
      , ("+/-", "±")
      , (" +- ", "±")
      , ("“ ", "“")
      , ("% ,", "%,")
      , (") ,", "),")
      , (". . . ,", "…,")
      , (", … ,", ", …,")
      , ("‘’", "")
      , ("“”", "") -- never valid
      ]
    -- `1/2` → `1⁄2` (FRACTION SLASH), & fraction words (48 rules)
    fractions :: [(T.Text, T.Text)]
    fractions =
      [ ("1/3-approximation", "1⁄3-approximation")
      , (" 1/100 ", " 1⁄100 ")
      , ("~1/250", "~1⁄250")
      , (" 2/3 ", " 2⁄3 ")
      , (" 3/3 ", " 3⁄3 ")
      , (" 1/10 ", " 1⁄10 ")
      , (" (4/8 ", " (4⁄8 ")
      , (" (5/8 ", " (5⁄8 ")
      , (" 1/2 ", " 1⁄2 ")
      , (" 1/3 ", " 1⁄3 ")
      , (" 1/4 ", " 1⁄4 ")
      , (" 4/5 ", " 4⁄5 ")
      , (" 5/8 ", " 5⁄8 ")
      , (" 5/9 ", " 5⁄9 ")
      , (" 6/13 ", " 6⁄13 ")
      , (" 7/13 ", " 7⁄13 ")
      , (" 8/13 ", " 8⁄13 ")
      , (" 9/13 ", " 9⁄13 ")
      , (" 15/16 ", " 15⁄16 ")
      , (" 5/16 ", " 5⁄16 ")
      , (" 15/20 ", " 15⁄20 ")
      , (" (23/96) ", " (23⁄96) ")
      , (" (24/50) ", " (24⁄50) ")
      , (" (30/96) ", " (30⁄96) ")
      , (" (35/96) ", " (35⁄96) ")
      , (" (39/50) ", " (39⁄50) ")
      , (" (41/50) ", " (41⁄50) ")
      , (" (43/50) ", " (43⁄50) ")
      , (" (48/96) ", " (48⁄96) ")
      , (" (50/96) ", " (50⁄96) ")
      , (" (6/96), ", " (6⁄96), ")
      , (" (68/96) ", " (68⁄96) ")
      , (" (90/96) ", " (90⁄96) ")
      , (" 11/90 ", " 11⁄90 ")
      , (" 33/96 ", " 33⁄96 ")
      , (" 42/50 ", " 42⁄50 ")
      , ("(11/31)", "(11⁄31)")
      , ("(9/11)", "(9⁄11)")
      , ("(2/7)", "(2⁄7)")
      , ("(28/31)", "(28⁄31)")
      , ("(9/10)", "(9⁄10)")
      , (" one tenth ", " 1⁄10<sup>th</sup> ")
      -- (longer than, so applied before, the `numberWords` rule for " five " etc., which made "5 sixths")
      , (" five sixths ", " 5⁄6<sup>ths</sup> ")
      , (" four fifths ", " 4⁄5<sup>ths</sup> ")
      , (" three fifths ", " 3⁄5<sup>ths</sup> ")
      , (" two thirds ", " 2⁄3<sup>rds</sup> ")
      , ("one-third", "1⁄3<sup>rd</sup>")
      , ("one-quarter", "1⁄4<sup>th</sup>")
      ]
    -- `20th` → `20<sup>th</sup>` (33 rules)
    ordinals :: [(T.Text, T.Text)]
    ordinals =
      [ (" 11th", " 11<sup>th</sup>")
      , (" 12th", " 12<sup>th</sup>")
      , (" 13th", " 13<sup>th</sup>")
      , (" 14th", " 14<sup>th</sup>")
      , (" 15th", " 15<sup>th</sup>")
      , (" 16th", " 16<sup>th</sup>")
      , (" 17th", " 17<sup>th</sup>")
      , (" 18th", " 18<sup>th</sup>")
      , (" 19th", " 19<sup>th</sup>")
      , (" 20th", " 20<sup>th</sup>")
      , (" 21st", " 21<sup>st</sup>")
      , ("\"21st", "\"21<sup>st</sup>")
      , ("early-12th", "early-12<sup>th</sup>")
      , ("mid-21st", "mid-21<sup>st</sup>")
      , ("early-20th-century", "early-20<sup>th</sup>-century")
      , (">15th", ">15<sup>th</sup>")
      , ("mid-17th", "mid-17<sup>th</sup>")
      , ("mid-16th", "mid-16<sup>th</sup>")
      , (">21st", ">21<sup>st</sup>")
      , ("–19th", "–19<sup>th</sup>")
      , ("late-20th", "late-20<sup>th</sup>")
      , ("64,000th", "64,000<sup>th</sup>")
      , ("(5th", "(5<sup>th</sup>")
      , ("(12th", "(12<sup>th</sup>")
      , (" 14th ", " 14<sup>th</sup> ")
      , (" 22nd", " 22<sup>nd</sup>")
      , (" 30th", " 30<sup>th</sup>")
      , (" 50th", " 50<sup>th</sup>")
      , (" 1st", " 1<sup>st</sup>")
      , (" 2nd", " 2<sup>nd</sup>")
      , (" 3rd", " 3<sup>rd</sup>")
      , (" 5th", " 5<sup>th</sup>")
      , (" 4th", " 4<sup>th</sup>")
      ]
    -- powers of 10, units with exponents (`kg/m2`), & multipliers (`10x`) (42 rules)
    unitsExponents :: [(T.Text, T.Text)]
    unitsExponents =
      [ ("10(-10)", "10<sup>−10</sup>")
      , ("10(-11)", "10<sup>−11</sup>")
      , ("10(-13)", "10<sup>−13</sup>")
      , ("10(-15)", "10<sup>−15</sup>")
      , ("10(-19)", "10<sup>−19</sup>")
      , ("10(-26)", "10<sup>−26</sup>")
      , ("10(-3)", "10<sup>−3</sup>")
      , ("10(-4)", "10<sup>−4</sup>")
      , ("10(-5)", "10<sup>−5</sup>")
      , ("10(-6)", "10<sup>−6</sup>")
      , ("10(-7)", "10<sup>−7</sup>")
      , ("10(-8)", "10<sup>−8</sup>")
      , ("10(-9)", "10<sup>−9</sup>")
      , ("10(-)(3)", "10<sup>−3</sup>")
      , ("10(-)(4)", "10<sup>−4</sup>")
      , ("10(-)(5)", "10<sup>−5</sup>")
      , ("10(-)(6)", "10<sup>−6</sup>")
      , ("10(-)(7)", "10<sup>−7</sup>")
      , ("10(-)(8)", "10<sup>−8</sup>")
      , ("10(-)(9)", "10<sup>−9</sup>")
      , ("10(-)(10)", "10<sup>−10</sup>")
      , ("10(-16)", "10<sup>−16</sup>")
      , ("10(-33)", "10<sup>−33</sup>")
      , ("10(-14)", "10<sup>−14</sup>")
      , ("d(-1)", "d<sup>−1</sup>")
      , ("min(-1)", "min<sup>−1</sup>")
      , ("cm3", "cm<sup>3</sup>")
      , (" cm(3)", " cm<sup>3</sup>")
      , (" 5e-8/53", "(5 × 10<sup>−8</sup>) / 53") -- https://www.biorxiv.org/content/10.1101/2023.09.10.557084v1.full.pdf#page=2
      , (" 10x", " 10×")
      , (" 100x", " 100×")
      , (" 2x", " 2×")
      , (" 3x", " 3×")
      , ("ml-1", "ml<sup>−1</sup>")
      , ("10(9)", "10<sup>9</sup>")
      , ("(10(9))", "(10<sup>9</sup>)")
      , ("kg/m(2)", "kg⁄m<sup>2</sup>")
      , ("kg/m2", "kg⁄m<sup>2</sup>")
      , ("kg/m^2", "kg⁄m<sup>2</sup>")
      , ("cd/m(2)", "cd/m<sup>2</sup>")
      , ("mm(2)", "mm<sup>2</sup>")
      , (" m/s", " m⁄s")
      ]
    -- mathematical/statistical/chemical symbols written in plain text: 𝓁-norms, 𝒪(), h², r_g, CO₂… (89 rules)
    notation :: [(T.Text, T.Text)]
    notation =
      [ (" L0", " 𝓁<sub>0</sub>")
      , ("l1-distance", "𝓁<sub>1</sub>-distance")
      , ("L1 loss", "𝓁<sub>1</sub> loss")
      , (" L1", " 𝓁<sub>1</sub>")
      , ("L1-penalized", "𝓁<sub>1</sub>-penalized")
      , ("L1-regularized", "𝓁<sub>1</sub>-regularized")
      , ("l2-distance", "𝓁<sub>2</sub>-distance")
      , (" L2", " 𝓁<sub>2</sub>")
      , (" L-infinity", " 𝓁<sub>∞</sub>")
      , (" L-∞", " 𝓁<sub>∞</sub>")
      , (" L∞", " 𝓁<sub>∞</sub>")
      , (" Lp", " 𝓁<sub><em>p</em></sub>")
      , (" O(1)", " 𝒪(1)")
      , ("O((log n log log n)^2)", "𝒪(log<sup>2</sup> <em>n</em> log log <em>n</em>)")
      , ("O(m log^2 n)", "𝒪(<em>m</em> log <em>n</em> + <em>n</em> log<sup>2</sup> <em>n</em>)")
      , ("O(n^2)", "𝒪(<em>n</em><sup>2</sup>)")
      , ("𝒪(n^2)", "𝒪(<em>n</em><sup>2</sup>)")
      , (" A* ", " A<sup>✱</sup> ") -- rewrite A-star to a form which avoids lints & any Markdown interpretation
      , ("I^2 =", "I<sup>2</sup> =")
      , ("I(2)", "I<sup>2</sup>")
      , (" h2",     " <em>h</em><sup>2</sup>")
      , ("h(2)",    "<em>h</em><sup>2</sup>")
      , (" N1 =", " <em>n</em><sub>1</sub> =")
      , (" N2 =", " <em>n</em><sub>2</sub> =")
      , ("(N1 =", "(<em>n</em><sub>1</sub> =")
      , ("(N2 =", "(<em>n</em><sub>2</sub> =")
      , ("M full-scale", "M<sub>full-scale</sub>")
      , (" M age", " M<sub>age</sub>")
      , ("R (2) ", "R<sup>2</sup> ")
      , ("CO(2)", "CO<sub>2</sub>")
      , ("2^n-1",  "2<sup><em>n</em>−1</sup>")
      , ("2^n-1)", "2<sup><em>n</em>−1</sup>)")
      , ("h2SNP", "<em>h</em><span class=\"subsup\"><sub>SNP</sub><sup>2</sup></span>")
      , ("ηp2", "η<span class=\"subsup\"><sub>p</sub><sup>2</sup></span>")
      , ("|rA|", "|r<sub>A</sub>|")
      , ("|rE|", "|r<sub>E</sub>|")
      , ("r g =", "<em>r<sub>g</sub></em> =")
      , ("r(g)",    "<em>r</em><sub><em>g</em></sub>")
      , (" rg:", " <em>r</em><sub><em>g</em></sub>:")
      , (" rg ", " <em>r</em><sub><em>g</em></sub> ")
      , (" rg=", " <em>r</em><sub><em>g</em></sub> = ")
      , (" rg = ", " <em>r</em><sub><em>g</em></sub> = ")
      , ("(rg)", "(<em>r</em><sub><em>g</em></sub>)")
      , ("(rg", "(<em>r</em><sub><em>g</em></sub>")
      , ("|rg|=", "|<em>r</em><sub><em>g</em></sub>| = ")
      , ("U_d=", "<em>U<sub>d</sub></em>")
      , ("U_d>", "<em>U<sub>d</sub></em> &gt; ")
      , ("U_d<", "<em>U<sub>d</sub></em> &lt; ")
      , ("U_d~", "<em>U<sub>d</sub></em> ~ ")
      , (" = 0", " = 0")
      , ("R2 <", "R<sup>2</sup> &lt;")
      , ("R2 ", "R<sup>2</sup> ")
      -- (not a bare " R2", which also hits names like 'R2D2')
      , (" R2=", " R<sup>2</sup>=")
      , (" R2,", " R<sup>2</sup>,")
      , (" R2.", " R<sup>2</sup>.")
      , (" R2)", " R<sup>2</sup>)")
      , (" R2;", " R<sup>2</sup>;")
      , (" R2:", " R<sup>2</sup>:")
      , (" R(2)", " R<sup>2</sup>")
      , ("Neff ", "<em>n</em><sub>effective</sub> ")
      , ("Neffective", "<em>n</em><sub>effective</sub>")
      , ("Neffective=", "<em>n</em><sub>effective</sub> = ")
      , ("Padjusted", "<em>p</em><sub>adjusted</sub>")
      , ("Padjusted=", "<em>p</em><sub>adjusted</sub> = ")
      , ("P for linear trend", "<em>p</em><sub>linear trend</sub>")
      , ("P for quadratic trend", "<em>p</em><sub>quadratic trend</sub>")
      , ("Cmax", "C<sub>max</sub>")
      , ("p16INK4a", "p16<sup>INK4a</sup>")
      , ("FROH", "<em>F<sub>ROH</sub></em>")
      , (" Ne ", " <em>N<sub>e</sub></em> ")
      , (" CO2", " CO<sub>2</sub>")
      , (" O2", " O<sub>2</sub>")
      , (" O(log n)", " 𝒪(log <em>n</em>)")
      , ("O(log n) ", "𝒪(log <em>n</em>) ")
      , ("O(n log n)", "𝒪(<em>n</em> log <em>n</em>)")
      , ("O(nm)", "𝒪(<em>n</em>×<em>m</em>)")
      , ("O(n)", "𝒪(<em>n</em>)")
      , (" O(N)", " 𝒪(<em>N</em>)")
      , ("O(N) ", "𝒪(<em>N</em>) ")
      , (" O(sqrt(n)) ", " 𝒪(√<em>n</em>) ")
      , (" O(T)", " 𝒪(<em>T</em>)")
      , (" TD()", " TD(λ)")
      , ("beta=", "β = ")
      , ("GxE", "G×E")
      , ("NAD+", "NAD⁺")
      , ("<math>A</math>", "<em>A</em>")
      , ("<math>B</math>", "<em>B</em>")
      , ("<math>C</math>", "<em>C</em>")
      , ("<math>S</math>", "<em>S</em>")
      ]
    -- italicized single-letter variables in statistics: <em>n</em>, <em>p</em>, <em>r</em>, <em>d</em>, <em>k</em>… (113 rules)
    statisticalVariables :: [(T.Text, T.Text)]
    statisticalVariables =
      [ ("a n layer", "a <em>n</em> layer")
      , (" N pixels", " <em>N</em> pixels")
      , (" n-step", " <em>n</em>-step")
      , ("N = ", "<em>N</em> = ")
      , ("n = ", "<em>n</em> = ")
      , (" gf ", " <em>gf</em> ")
      , (" gc ", " <em>gc</em> ")
      , ("( g = ", "(<em>g</em> = ")
      , (" g-factor", " <em>g</em>-factor")
      , (" r = ", " <em>r</em> = ")
      , (" r=", "<em>r</em> = ")
      , (" r>", " <em>r</em> &gt; ")
      , (" r<", " <em>r</em> &lt; ")
      , ("r≥", "<em>r</em> ≥ ")
      , ("r≤", "<em>r</em> ≤ ")
      , ("≤n≤", " ≤ <em>n</em> ≤ ")
      , ("top-k", "top-<em>k</em>")
      , ("Top-k", "Top-<em>k</em>")
      , ("Top-K", "Top-<em>k</em>")
      , (" z = ", " <em>z</em> = ")
      , ("z-score", "<em>z</em>-score")
      , ("Z-score", "<em>z</em>-score")
      , ("z-scores", "<em>z</em>-scores")
      , (" z-latent", "<em>z</em>-latent")
      , (" w-latent", "<em>w</em>-latent")
      , ("P = ", "<em>p</em> = ")
      , ("P values", "<em>p</em>-values")
      , (" p value", " <em>p</em>-value")
      , ("≤p≤",     " ≤ <em>p</em> ≤ ")
      , ("Cohen’s d", "Cohen’s <em>d</em>")
      , ("Cohen's d", "Cohen’s <em>d</em>")
      , (" d = ", " <em>d</em> = ")
      , ("( d = ", "(<em>d</em> = ")
      , ("(d = ", "(<em>d</em> = ")
      , ("(d < ", "(<em>d</em> &lt; ")
      , ("(d > ", "(<em>d</em> &gt; ")
      , ("(rs)", "(<em>r</em>s)")
      , ("(r=",     "(<em>r</em> = ")
      , ("(R=",     "(<em>r</em> = ")
      , ("(R = ",   "(<em>r</em> = ")
      , ("(r = ",   "(<em>r</em> = ")
      , ("(N = ",   "(<em>N</em> = ")
      , ("(n = ",   "(<em>n</em> = ")
      , ("(n=",     "(<em>n</em> = ")
      , ("(N=",     "(<em>N</em> = ")
      , (" N ~ ",     " <em>n</em> ~ ")
      , ("( N = ", "(<em>n</em> = ")
      , ("( n = ", "(<em>n</em> = ")
      , ("( ns = ", "(<em>ns</em> = ")
      , ("( n = ", "(<em>n</em> = ")
      , (" n≥", " <em>n</em>≥")
      , ("n = ", "<em>n</em> = ")
      , ("(minimum p ", "(minimum <em>p</em> ")
      , ("(p = ", "(<em>p</em> = ")
      , (" n-vertex", " <em>n</em>-vertex")
      , ("(N~", "(<em>n</em> ≈ ")
      , (" n)", " <em>n</em>)")
      , (" n ", " <em>n</em> ")
      , ("(n ", "(<em>n</em> ") -- it's safe to replace 'n', but not 'N' because 'N' is used fairly often in chemistry for nitrogen, and chemical names often have parentheses, so we can't search-and-replace it in general
      , (" N=",     " <em>N</em> = ")
      , (" N = ",     " <em>N</em> = ")
      , (" n = ",     " <em>n</em> = ")
      , ("(N =",      "(<em>N</em> =")
      , ("(p=",     "(<em>p</em> = ")
      , (" n=",     " <em>n</em> = ")
      , ("( n=", "( <em>n</em> = ")
      , (" n-gram", " <em>n</em>-gram")
      , (" N-gram", " <em>n</em>-gram")
      , (" k > ", " <em>k</em> &gt; ")
      , (" N > ", " <em>n</em> &gt; ")
      , (" N-weighted", " <em>N</em>-weighted")
      , (" n-back", " <em>n</em>-back")
      , ("N-back", "<em>N</em>-back")
      , ("p = 0",   "<em>p</em> = 0")
      , (" P=",     " <em>p</em> = ")
      , (" P = ",   " <em>p</em> = ")
      , ("(P = ",   "(<em>p</em> = ")
      , (" p = ",   " <em>p</em> = ")
      , (" p=",     " <em>p</em> = ")
      , (" P<",     " <em>p</em> &lt; ")
      , ("P ≤ ", "<em>p</em> ≤ ")
      , ("(P<",     "(<em>p</em> &lt; ")
      , ("(n = ", "(<em>n</em> = ")
      , ("(n = ", "(<em>n</em> = ")
      , (" k=2", " <em>k</em> = 2")
      , (" r ≥ 0.", " <em>r</em> ≥ 0.")
      , (" P(t) ", " <em>P(t)</em> ")
      , (" t ", " <em>t</em> ")
      , (" t test", " <em>t</em>-test")
      , ("(P≤", "(<em>p</em> ≤ ")
      , ("(p≤", "(<em>p</em> ≤ ")
      , (" P < ",   " <em>p</em> &lt; ")
      , (" p < ",   " <em>p</em> &lt; ")
      , (" p<",     " <em>p</em> &lt; ")
      , (" p<.",    " <em>p</em> &lt; 0.")
      , ("(P < 0.", "(<em>p</em> &lt; 0.")
      , ("(P < .", "(<em>p</em> &lt; 0.")
      , ("(P=",     "(<em>p</em> = ")
      , ("P-value", "<em>p</em>-value")
      , ("p-value", "<em>p</em>-value")
      , (" p-level ", " <em>p</em>-level ")
      , (" p-hacking", " <em>p</em>-hacking")
      , ("level-k ", "level-<em>k</em> ")
      , (" level-k", " level-<em>k</em>")
      , (" k ", " <em>k</em> ")
      , (" k-shot", " <em>k</em>-shot")
      , (" k-nearest", " <em>k</em>-nearest")
      , ("high- g", "high-<em>g</em>")
      , ("n-of-1", "<em>n</em>-of-1")
      , ("_X_s", "<em>X</em>s")
      , ("x-axis", "<em>x</em>-axis")
      , ("y-axis", "<em>y</em>-axis")
      , ("z-axis", "<em>z</em>-axis")
      ]
    -- italicized Latin binomials (53 rules)
    speciesNames :: [(T.Text, T.Text)]
    speciesNames =
      [ (" Homo floresiensis", " <em>Homo floresiensis</em>")
      , (" Bacopa monnieri", " <em>Bacopa monnieri</em>")
      , ("(Bacopa monnieri)", "(<em>Bacopa monnieri</em>)")
      -- (anchored on the preceding character so that a rule cannot match inside its own output & nest `<em>`s)
      , (" Streptococcus sanguis", " <em>Streptococcus sanguis</em>")
      , ("(Streptococcus sanguis", "(<em>Streptococcus sanguis</em>")
      , (" S. sanguis", " <em>S. sanguis</em>")
      , ("(S. sanguis", "(<em>S. sanguis</em>")
      , (" S. mutans", " <em>S. mutans</em>")
      , ("(S. mutans", "(<em>S. mutans</em>")
      , (" Streptococcus mutans", "<em>Streptococcus mutans</em>")
      , ("(Canis Familiaris)", "(<em>Canis Familiaris</em>)")
      , ("(Canis familiaris)", "(<em>Canis familiaris</em>)")
      , (" Canis familiaris", " <em>Canis familiaris</em>")
      , (" Escherichia coli", " <em>Escherichia coli</em>")
      , ("Escherichia coli ", " <em>Escherichia coli</em> ")
      , (" E. coli", " <em>E. coli</em>")
      , ("E. coli ", " <em>E. coli</em> ")
      , (" Saccharomyces cerevisiae", " <em>Saccharomyces cerevisiae</em>")
      , ("(Calcarius lapponicus) ", "(<em>Calcarius lapponicus)</em> ")
      , ("(Corvus brachyrhynchos) ", "(<em>Corvus brachyrhynchos)</em> ")
      , ("(Felis Catus)", "(<em>Felis Catus</em>)")
      , ("(Felis catus)", "(<em>Felis catus</em>)")
      , ("(Felis silvestris catus)", "(<em>Felis silvestris catus</em>)")
      , ("(Panthera leo)", "(<em>Panthera leo</em>)")
      , ("(Macaca fascicularis) ", "(<em>Macaca fascicularis)</em> ")
      , ("(Orcinus orca) ", "(<em>Orcinus orca)</em> ")
      , ("(Plectrophenax nivalis)", "(<em>Plectrophenax nivalis</em>)")
      , ("(Poecilia reticulata)", "(<em>Poecilia reticulata</em>)")
      , (" Pan Troglodytes", " <em>Pan Troglodytes</em>")
      , ("(Bacopa monniera)", "(<em>Bacopa monniera</em>)")
      , ("(Canis latrans)", "(<em>Canis latrans</em>)")
      , ("(Herpestes ichneumon)", "(<em>Herpestes ichneumon</em>)")
      , ("(Lynx canadensis)", "(<em>Lynx canadensis</em>)")
      , ("(Mammuthus primigenius)", "(<em>Mammuthus primigenius</em>)")
      , ("(Pan Troglodytes)", "(<em>Pan Troglodytes</em>)")
      , ("(Psilocybe cubensis)", "(<em>Psilocybe cubensis</em>)")
      , ("(Rattus norvegicus) ", "(<em>Rattus norvegicus)</em> ")
      , ("(Mus musculus)", "(<em>Mus musculus</em>)")
      , ("(Taxidea taxus)", "(<em>Taxidea taxus</em>)")
      , ("(Peromyscus leucopus)", "(<em>Peromyscus leucopus</em>)")
      , ("(Globicephala melas)", "(<em>Globicephala melas</em>)")
      , (" Arabidopsis thaliana", " <em>Arabidopsis thaliana</em>")
      , ("(Heterocephalus glaber)", "(<em>Heterocephalus glaber</em>)")
      , ("(Drosophila melanogaster", "(<em>Drosophila melanogaster</em>")
      , (" Drosophila melanogaster", " <em>Drosophila melanogaster</em>")
      , (" Arabidopsis Thaliana", " <em>Arabidopsis Thaliana</em>")
      , (" Caenorhabditis elegans", " <em>Caenorhabditis elegans</em>")
      , (" C. elegans", " <em>C. elegans</em>")
      , (" Bacillus subtilis", " <em>Bacillus subtilis</em>")
      , (" Octopus insularis", " <em>Octopus insularis</em>")
      , (" T. gondii", " <em>T. gondii</em>")
      , (" Equus ", " <em>Equus</em> ")
      , ("<em>C</em>. <em>elegans</em>", "<em>C. elegans</em>")
      ]
    -- "significant" → "statistically-significant" (or "important", where that is what was meant) (58 rules)
    statisticalSignificance :: [(T.Text, T.Text)]
    statisticalSignificance =
      [ (" statistically insignificant", " non-statistically-significant")
      , (" significant allele-phenotype associations", " statistically-significant allele-phenotype associations")
      , ("statistically significant", "statistically-significant")
      , ("clinical significance", "clinical-significance")
      , ("signifi- cantly", "significantly")
      , ("was significantly diminished", "was statistically-significantly diminished")
      , ("decreased significantly", "decreased statistically-significantly")
      , ("is significantly better than", "is statistically-significantly better than")
      , (" significant increase", " statistically-significant increase")
      , (" significantly less", " statistically-significantly less")
      , (" significantly more", " statistically-significantly more")
      , ("boundary of significance", "boundary of statistical-significance")
      , ("robustly significant", "robustly statistically-significant")
      , (" significant trend", " statistically-significant trend")
      , (" non-significant trend", " non-statistically-significant trend")
      , (" significant difference", " statistically-significant difference")
      , (" significant genetic correlation", " statistically-significant genetic correlation")
      , (" significant association", " statistically-significant association")
      , (" significant correlation", " statistically-significant correlation")
      , ("the significant SNPs", "the statistically-significant SNPs")
      , (" significantly associated", " statistically-significantly associated")
      , (" significantly correlated", " statistically-significantly correlated")
      , (" significantly higher (", " statistically-significantly higher (")
      , (" significant interaction effect", "  statistically-significant interaction effect")
      , (" significant effect", " statistically-significant effect")
      , (" significance testing", " statistical-significance testing")
      , ("nominally significant", "nominally statistically-significant")
      , (" nonsignificant result", " non-statistically-significant result")
      , (" significant excess", " statistically-significant excess")
      , (" significantly enriched", " statistically-significantly enriched")
      , (" significant at the ", " statistically-significant at the ")
      , ("genome-wide significance", "genome-wide statistical-significance")
      , ("genome-wide significant", "genome-wide statistically-significant")
      , ("statistically non-significant", "non-statistically-significant")
      , ("non-significant", "non-statistically-significant")
      , ("non-significance", "non-statistical-significance")
      , ("statistically statistically-significant", "statistically-significant")
      , ("GW significance", "genome-wide statistical-significance")
      , ("Most of the significance for", "Most of the statistical-significance for")
      , ("a significance test", "a statistical-significance test")
      , (" significance test", " statistical-significance test")
      , ("The significance of melatonergic", "The importance of melatonergic")
      , (", with significance for the ", ", with implications for the ")
      , ("variants of uncertain significance", "variants of uncertain importance")
      , ("philosophical significance", "philosophical importance")
      , ("study-wide significance", "study-wide statistical-significance")
      , (" significance threshold", " statistical-significance threshold")
      , (" significance measures", " statistical-significance measures")
      , ("but not significance criteria", "but not statistical-significance criteria")
      , ("unique biological significance of", "unique biological importance of")
      , ("epidemiological significance", "epidemiological importance")
      , ("assess its significance", "assess its importance")
      , ("nominal significance level", "nominal statistical-significance level")
      , ("strict significance level", "strict statistical-significance level")
      , ("levels of significance", "levels of statistical-significance")
      , ("Excess significance", "Excess statistical-significance")
      , ("their scientific significance", "their scientific importance")
      , ("behavioral significance", "behavioral importance")
      ]
    -- spellings which should also be enforced in the essays themselves go in `Config.Metadata.Sitewide` instead.
    -- British → American spelling, as /style-guide requires ("Adhere strictly to American spelling", even in quotes & titles) (85 rules)
    americanize :: [(T.Text, T.Text)]
    americanize =
      [ ("Hazard Ratio", "hazard ratio")
      , ("labell", "label")
      , ( "optimise", "optimize")
      , ( "optimisation", "optimization")
      , ("organise", "organize")
      , ("totall ", "total ")
      -- (the "-is-" stems are spelled out with their following vowel, because the bare stem also matches "-ism"/"-ist" & Latin:
      -- "initialisms" → "initializms", "localism" → "localizm", "de minimis" → "de minimiz")
      , ("minimise", "minimize")
      , ("minimisi", "minimizi")
      , ("minimisa", "minimiza")
      , ("maximise", "maximize")
      , ("maximisi", "maximizi")
      , ("maximisa", "maximiza")
      , (" Bacopa Monnieri", " Bacopa monnieri")
      , (" standardised", " standardized")
      , (" Standardised", " Standardized")
      , (" memoise", " memoize")
      , (" hypothesise" ," hypothesize")
      , ("factorise" ,"factorize")
      , ("initialise", "initialize")
      , ("initialisi", "initializi")
      , ("initialisa", "initializa")
      , (" signalling", " signaling")
      , (" metre", " meter")
      , (" centre ", " center ")
      , (" Centre ", " Center ")
      , (" behaviour", " behavior")
      , (" neighbour", " neighbor")
      , (" Utilisation", " Utilization")
      , (" summarising", " summarizing")
      , ("factorisation", "factorization")
      , ("synthesising", "synthesizing")
      , (" rivall", " rival")
      , ("hospitalisation", "hospitalization")
      , (" localise", " localize")
      , (" localisi", " localizi")
      , (" localisa", " localiza")
      , ("capitalise ", "capitalize ")
      , ("capitalised", "capitalized")
      , ("capitalisation", "capitalization")
      , ("capitalising", "capitalizing")
      , ("capitalises", "capitalizes")
      , ("crystallised", "crystallized")
      , ("discretise", "discretize")
      , ("memorisation", "memorization")
      , ("Memorisation", "Memorization")
      , ("parameterise", "parameterize")
      , ("normalise", "normalize")
      , ("normalisi", "normalizi")
      , ("normalisa", "normaliza")
      , ("generalise", "generalize")
      , ("generalisi", "generalizi")
      , ("generalisa", "generaliza")
      , ("Generalisation", "Generalization")
      , (" visualisation", " visualization")
      , (" incentivis", " incentiviz")
      , ("stabilising", "stabilizing")
      , ("stabilisation", "stabilization")
      , ("personalised ", "personalized ")
      , ("favouritism", "favoritism")
      , ("non-institutionalised", "non-institutionalized")
      , (" datacentre", " datacenter")
      , ("regularisation", "regularization")
      , ("organisation", "organization")
      , ("diarisation", "diarization")
      , (" tokenisation", " tokenization")
      , ("vectorised", "vectorized")
      , ("disfavour", "disfavor")
      , ("fertilised", "fertilized")
      , ("systematise", "systematize")
      , ("contextualise", "contextualize")
      , ("metabolising", "metabolizing")
      , ("PsycArticles", "PsycARTICLES")
      , ("behaviour", "behavior")
      , (" rigour", " rigor")
      , ("de Novo", "De Novo")
      , (" XSUM", " XSum")
      , (" Xsum", " XSum")
      , (" xsum", " XSum")
      , ("CityScapes", "Cityscapes")
      , ("focussed", "focused")
      , (" practise", " practice")
      , ("parametris", "parameteriz")
      , (" disincentivis", " disincentiviz")
      , ("urbanisation", "urbanization")
      ]
    -- a/an (8 rules)
    articles :: [(T.Text, T.Text)]
    articles =
      [ (" a imbalance", " an imbalance")
      , (" an universe", " a universe")
      , (" a improvement",  " an improvement")
      , (" a enrichment", " an enrichment")
      , (" a insertional", " an insertional")
      , (" a overlap", " an overlap")
      , (" a audio", " an audio")
      , (" a interaction", " an interaction")
      ]
    -- words hyphenated across a line-break or run together by PDF text extraction (43 rules)
    pdfExtraction :: [(T.Text, T.Text)]
    pdfExtraction =
      [ ("learn-ing", "learning")
      , ("Per- formance", "Performance")
      , ("per- formance", "performance")
      , ("Swed-ish", "Swedish")
      , (" itis ", " it is ")
      , ("lan- guage", "language")
      , ("pro-posed", "proposed")
      , ("case- control", "case-control")
      , ("ap-proach", "approach")
      , ("AsRL", "As RL")
      , ("spaceusing", "space using")
      , ("withits", "with its")
      , ("languagemodel", "language model")
      , ("questiongeneration", "question generation")
      , ("wethen", "we then")
      , ("successfullylearns", "successfully learns")
      , ("long- term", "long-term")
      , ("long -term", "long-term")
      , ("value- added", "value-added")
      , ("dis -ambiguate", "disambiguate")
      , ("chrono- logical", "chronological")
      , ("co- occurring", "co-occurring")
      , ("CLIP- based", "CLIP-based")
      , ("be- tween", "between")
      , ("profit-able", "profitable")
      , ("real- world", "real-world")
      , ("ap- proach", "approach")
      , (" touse", " to use")
      , ("teachinga", "teaching a")
      , ("introducea", "introduce a")
      , ("andevaluate", "and evaluate")
      , ("areused", "are used")
      , ("insteaduse", "instead use")
      , ("tobenchmarks", "to benchmarks")
      , ("thususe", "thus use")
      , (" ofsmoking", " of smoking")
      , (" ofthe", " of the")
      , (" ofdata", " of data")
      , ("onCIFAR", "on CIFAR")
      , ("thatuse", "that use")
      , ("paperuses", "paper uses")
      , ("Weuse", "We use")
      , ("weuse", "we use")
      ]
    -- house hyphenation: `nonstationary` → `non-stationary`, `long term` compounds (23 rules)
    hyphenation :: [(T.Text, T.Text)]
    hyphenation =
      [ (" back-prop", " backprop")
      , ("longstanding", "long-standing")
      , ("eyetracking", "eye tracking")
      , ("apriori", "a priori")
      , ("nonstationary", "non-stationary")
      , ("posttraumatic", "post-traumatic")
      , ("antisociality", "anti-sociality")
      , ("risktaking", "risk-taking")
      , ("humanlike", "human-like")
      , ("nevermind", "never mind")
      , ("noninsight", "non-insight")
      , ("nonadherence", "non-adherence")
      , ("nonspecifically", "non-specifically")
      , ("attentionless", "attention-less")
      , ("nonpredictive", "non-predictive")
      , ("subquadratic-time", "sub-quadratic-time")
      , ("nonimmersive", "non-immersive")
      , ("webscale", "web-scale")
      , ("submodels", "sub-models")
      , ("Nonblind", "Non-blind")
      , (" mid ", " mid-")
      ]
    -- misspellings (14 rules)
    typos :: [(T.Text, T.Text)]
    typos =
      [ ("heterogenous", "heterogeneous")
      , ("mulitple",  "multiple")
      , ("nonnatural", "unnatural")
      , ("assocation", "association")
      , ("foscussing", "focusing")
      , ("generalizt", "generalist")
      , ("benefitt", "benefit")
      , ("schizohrenia", "schizophrenia")
      , ("quantitive", "quantitative")
      , ("Langrangians", "Lagrangians")
      , ("small saple", "small sample")
      , ("nuture", "nurture")
      , (" controled", " controlled")
      , (" model s ", " model’s ")
      ]
    -- names of people, models, datasets & organizations (18 rules)
    properNames :: [(T.Text, T.Text)]
    properNames =
      [ ("GPT 4", "GPT-4")
      , ("GPT 2", "GPT-2")
      , ("GPT 3", "GPT-3")
      , ("UCF-101", "UCF101")
      , ("WikiText103", "WikiText-103")
      , ("ADE20k", "ADE20K")
      , (" Imagenet-1k", " ImageNet-1k")
      , ("Oliver Bryne", "Oliver Byrne")
      , ("Norbert Weiner",  "Norbert Wiener")
      , (" UNet", " U-Net")
      , ("Lee Sidol", "Lee Sedol")
      , ("DeepBlue", "Deep Blue")
      -- TeX/LaTeX logos are added to text in Typography.texLogotypeInline.
      -- HTML-wide replacements here also inserted unescaped markup into title/alt attributes.
      , ("DALL-E", "DALL·E")
      , ("Twitter (now X)", "Twitter")
      , ("Lempel–Ziv–Markov", "Lempel-Ziv-Markov")
      , ("Fr’echet", "Fréchet")
      , ("Frechet", "Fréchet")
      , ("Frechette", "Frechette") -- exception: the surname
      -- exception: the novel's title is a name, not 2 numbers ("19 84"): " Nineteen" → " 19" & the tens-compound rules both hit it
      , ("Nineteen Eighty-Four", "Nineteen Eighty-Four")
      ]
    -- spelled-out numbers → numerals (38 + 864 generated rules + 396 exceptions)
    numberWords :: [(T.Text, T.Text)]
    numberWords =
      [ ("five times", "5×")
      , ("three and a half", "3.5")
      , (" three ", " 3 ")
      , (" Three ", " 3 ")
      , (" four ", " 4 ")
      , (" Four ", " 4 ")
      , (" five ", " 5 ")
      , (" Five ", " 5 ")
      , (" six ", " 6 ")
      , (" Six ", " 6 ")
      , (" seven ", " 7 ")
      , (" Seven ", " 7 ")
      , (" eight ", " 8 ")
      , (" Eight ", " 8 ")
      , (" nine ", " 9 ")
      , (" Nine ", " 9 ")
      , (" ten ", " 10 ")
      , (" Ten ", " 10 ")
      , (" eleven", " 11")
      , (" Eleven", " 11")
      , (" twelve", " 12")
      , (" Twelve", " 12")
      , (" thirteen", " 13")
      , (" Thirteen", " 13")
      , (" fourteen", " 14")
      , (" Fourteen", " 14")
      , (" fifteen", " 15")
      , (" Fifteen", " 15")
      , (" sixteen", " 16")
      , (" Sixteen", " 16")
      , (" seventeen", " 17")
      , (" Seventeen", " 17")
      , (" eighteen", " 18")
      , (" Eighteen", " 18")
      , (" nineteen", " 19")
      , (" Nineteen", " 19")
      , (" twenty", " 20")
      , (" Twenty", " 20")
      ] ++
      -- Exceptions: a number after 'hundred' or 'thousand' is the end of a bigger number, so leave it all in words ("two hundred eight", not "two hundred 8"):
      [ (phrase, phrase) | scale <- [" hundred ", " thousand "], conjunction <- ["", "and "]
                         , rest <- units ++ teens ++ tensWords ++ [t <> " " <> u | t <- tensWords, u <- units]
                         , let phrase = scale <> conjunction <> rest ] ++
      -- A tens word + a unit word is 1 number, so it must be rewritten as 1 number. Only the unit words below 'twenty' are
      -- rewritten on their own, so a compound was half-converted into nonsense: " twenty" → " 20" left 'twenty-four' as
      -- '20-four' (fixed 2026-12-31 in the abstract cleaner, for the hyphenated 'twenty' case only), & " Five " → " 5 "
      -- left "the ‘Eighty Five Percent Rule’" as "the ‘Eighty 5 Percent Rule’". These keys are longer than " five"/
      -- " twenty", so they win (`htmlFixedRewrites` applies longest-key-first). Case: both lower ("eighty five"), both
      -- title ("Eighty Five", a quoted title), & title+lower ("Twenty six", opening a sentence); "eighty Five" is not
      -- English, so it is not generated. Bare 'thirty'…'ninety' are deliberately *not* rewritten: that is a wider change
      -- than fixing the mangling, & a lone tens word is often a name ("the Thirty Years' War").
      -- The 2 separators are anchored differently, because these are substring matches, not regexps:
      -- - spaced: no leading anchor is needed, because the key's own space cannot occur inside a word or a URL. This also
      --   catches a compound opening an abstract ("<p>Twenty six of the 30 patients"), where " six " still fired.
      -- - hyphenated: a leading space is REQUIRED. Without it the key matches inside a path or slug, which is how an
      --   earlier version of this rule rewrote `/wiki/Nineteen_Eighty-Four` to `/wiki/Nineteen_84` (test-case below).
      --   So a hyphenated compound opening an abstract is left alone: not numeralized, but not mangled either.
      [ (anchor <> tens <> sep <> unit, anchor <> tensDigit <> unitDigit)
      | (tensLower, tensUpper, tensDigit) <- [ ("twenty", "Twenty", "2"), ("thirty", "Thirty", "3"), ("forty", "Forty", "4")
                                             , ("fifty", "Fifty", "5"), ("sixty", "Sixty", "6"), ("seventy", "Seventy", "7")
                                             , ("eighty", "Eighty", "8"), ("ninety", "Ninety", "9") ]
      , (sep, anchor) <- [(" ", ""), ("-", " ")]
      , (unitLower, unitUpper, unitDigit) <- [ ("one", "One", "1"), ("two", "Two", "2"), ("three", "Three", "3"), ("four", "Four", "4"), ("five", "Five", "5")
                                             , ("six", "Six", "6"), ("seven", "Seven", "7"), ("eight", "Eight", "8"), ("nine", "Nine", "9")
                                             , ("first", "First", "1<sup>st</sup>"), ("second", "Second", "2<sup>nd</sup>"), ("third", "Third", "3<sup>rd</sup>")
                                             , ("fourth", "Fourth", "4<sup>th</sup>"), ("fifth", "Fifth", "5<sup>th</sup>"), ("sixth", "Sixth", "6<sup>th</sup>")
                                             , ("seventh", "Seventh", "7<sup>th</sup>"), ("eighth", "Eighth", "8<sup>th</sup>"), ("ninth", "Ninth", "9<sup>th</sup>") ]
      , (tens, unit) <- [(tensLower, unitLower), (tensUpper, unitUpper), (tensUpper, unitLower)] ]
      where units     = ["one", "two", "three", "four", "five", "six", "seven", "eight", "nine"]
            teens     = ["ten", "eleven", "twelve", "thirteen", "fourteen", "fifteen", "sixteen", "seventeen", "eighteen", "nineteen"]
            tensWords = ["twenty", "thirty", "forty", "fifty", "sixty", "seventy", "eighty", "ninety"]
    -- everything else: abbreviations (ie./eg./et al), `approximately` → `~`, `X- and Y-` → `X & Y`, wordiness (60 rules)
    houseStyle :: [(T.Text, T.Text)]
    houseStyle =
      [ ("(95% CI, ", "(95% CI: ")
      , ("D1 receptor- and dopamine D2 receptor-expressing", "D1 receptor-expression & dopamine D2 receptor-expressing")
      , ("one- or five-shot", "one-shot or five-shot")
      , ("https://github.com/deepmind/ deepmind-research/", "https://github.com/deepmind/deepmind-research/")
      , ("i . e .,", "ie.")
      , (" the the ", " the ")
      , ("non–", "non-")
      , ("acc.:", "accuracy:")
      -- many uses of 'approximately' are weasel-wordy which add nothing whatsoever semantically, so we can drop the '~':
      , ("~linearly", "linearly")
      , ("~every", "every")
      , ("~isometrically", "isometrically")
      , ("~solving", "solving")
      , ("~simulate", "simulate")
      -- (but here it is the subject of the sentence: an exception, see `Metadata.Format.htmlFixedRewrites`)
      , ("Approximately this", "Approximately this")
      , ("approximately this", "approximately this")
      , ("~equivalent", "equivalent")
      , ("~the", "the")
      , ("~one ", "~1 ")
      , ("~zero ", "~0 ")
      , ("~identical", "near-identical")
      , ("approximately ", "~")
      , ("Approximately ", "~")
      , ("approx ", "~")
      , ("~twice", "~2×")
      , ("tertile", "third")
      , ("Prof. ", "Professor ")
      , (" et al ", " et al ") -- et al: try to ensure no linebreaking of citations
      , (" et al. ", " et al ")
      , (" et al.’s", " et al’s"), ("<em>et al.</em>", "et al"), ("<em>et al</em>", "et al")
      , ("(ie, ", "(ie. ")
      , ("(i.e.,", "(ie.")
      , (" e.g.", " eg.")
      , ("(e.g.", "(eg.")
      , ("eg., ", "eg. ")
      , ("e.g., ", "eg. ")
      , ("semi– structured", "semi-structure")
      , ("resp. ", "respectively ")
      , ("zero- and few-shot", "zero-shot & few-shot")
      , ("within- and cross", "within & cross")
      , ("self- and parent-reported", "self & parent-reported")
      , ("self- and psychiatrist-rated", "self-rated & psychiatrist-rated")
      , ("full- and half-sibling", "full & half-sibling")
      , ("full- and half-sibling pairs", "full & half-sibling pairs")
      , ("Human–Cat", "Human-Cat")
      , (" wk ", " week ")
      , ("sex- and age-matched", "sex & age-matched")
      , ("self– and informant", "self & informant")
      , ("quasi–causal", "quasi-causal")
      , ("self–reported", "self-reported")
      , ("peer–reported", "peer-reported")
      , (" utilise", " use")
      , (" utilize", " use")
      , (" utilising", " using")
      , (" utilizing", " using")
      , (" utilisation", " usage")
      , (" utilization", " usage")
      , ("polygenetic", "polygenic")
      , (" U.S.", " US")
      , (" u.s. ", " U.S. ")
      , ("<em>i</em>.<em>e</em>.,", "ie.")
      , ("<em>e</em>.<em>g</em>.,", "eg.")
      ]


-- regexps we need to run *before* we run the bulk of the fixed-string
-- tests: unique keys, valid regexp keys
htmlRewriteRegexpBefore = [
         -- Crossref abstracts: drop the redundant leading 'Abstract' heading, *before* the fixed rules turn it into a `<strong>` & merge it
         -- with the first paragraph, losing that paragraph's `<p>`; and unwrap cross-references, which are not HTML:
           ("^<jats:title>(ABSTRACT|Abstract)</jats:title>[[:space:]]*", "")
         , ("</?(jats:)?related-article[^>]*>", "")
         -- likewise, the 1st section's title loses its paragraph's `<p>` (the later ones are handled by the fixed rules):
         , ("^(<jats:title>(ABSTRACT|Abstract)</jats:title>)?[[:space:]]*<jats:sec[^>]*>[[:space:]]*<jats:title>([a-zA-Z0-9_ ]+)</jats:title>[[:space:]]*<jats:p>[[:space:]]*", "<p><strong>\\3</strong>: ")
         , ("\\(JEL [A-Z][0-9][0-9]+\\)\\.?", "")
         , (" \\(JEL [A-Z][0-9][0-9], .* [A-Z][0-9][0-9]\\)", "") -- rm AERA classification tags they stick into the Crossref abstracts; must be run *before* because JEL codes like 'R2' or 'L2' will be rewritten into sub/superscript under the assumption they are the scientific concepts, which then breaks the JEL match.
         ]
