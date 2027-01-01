{-# LANGUAGE LambdaCase, OverloadedStrings #-}
module AnnotationProbeTest (main) where

import Control.Exception (try, IOException)
import Control.Monad (forM_, unless, (>=>))
import qualified Data.Map.Strict as M (empty, singleton)
import qualified Data.Text as T (isInfixOf, null, pack, replace, unpack, Text)
import qualified Data.Text.IO as TIO (readFile, writeFile)
import System.Directory (createDirectoryIfMissing, withCurrentDirectory)
import System.Environment (getArgs, getExecutablePath, setEnv)
import System.Exit (ExitCode(ExitSuccess))
import System.Posix.Files (setFileMode)
import System.Process (callProcess)

import Control.Concurrent.Async (mapConcurrently)

import System.IO.Temp (withSystemTempDirectory)

import Text.Pandoc (nullAttr, Block(Para), Inline(Emph, Image, Link, Str), Meta(Meta), MetaValue(MetaInlines), Pandoc(Pandoc))

import qualified Annotation.Gwernnet as Essay (gwernWith, scrapeWith, EssayUpdate(Scraped, SuppressAbstract))
import Annotation.PDF (crossrefByline)
import Annotation.Probe (AnnotationOutcome(..), ProbeResult(Found, NoMetadata, ProbeFailed))
import LinkMetadata (annotateLink, readGTXFast, rescrapeGTX)
import LinkMetadataTypes (metadataMap, Failure(Permanent, Temporary), MetadataFields(itemAbstract))
import Metadata.Date (tweetDate)
import Path (toPath)
import PathLiteral ()
import Query (extractAnnotationLinks, AnnotationLink(AnnotationLink))

import Config.FileExtension (fileExtensions)
import qualified Config.Misc as C (root)

script :: FilePath -> String -> IO ()
script name body = do
  writeFile name ("#!/bin/sh\n" ++ body ++ "\n")
  setFileMode name 0o700

probe :: T.Text -> T.Text -> IO AnnotationOutcome
probe path title = annotateLink M.empty (AnnotationLink (toPath path) title)

assert :: String -> Bool -> IO ()
assert label ok = unless ok (fail label)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["openreview", url] -> do
      result <- probe (T.pack url) ""
      case result of
        Available _ (_,_, "2020-01-01",_,_,_,body) -> do
          assert "lost OpenReview fields" (all (`T.isInfixOf` body) ["Short","First","Second","Third"])
          assert "kept OpenReview keywords" (not ("Keywords" `T.isInfixOf` body))
        _ -> fail ("failed OpenReview retry " ++ show result)
    ["retry",wiki] -> do
      assert "wrong subprocess wiki" (C.root == wiki)
      result <- probe "/stub.mp4" ""
      case result of
        Available _ ("Recovered title",_,_,_,_,_,_) -> pure ()
        _ -> fail ("failed retry " ++ show result)
    [] -> withSystemTempDirectory "metadata-probes" $ \home -> do
      let wiki = home ++ "/wiki/"
          db = "metadata/auto.gtx"
          exif = home ++ "/exiftool"
          ff = home ++ "/ffprobe"
      setEnv "HOME" home
      setEnv "PATH" home
      assert "expected an isolated wiki" (C.root == wiki)
      createDirectoryIfMissing True (wiki ++ "metadata")
      createDirectoryIfMissing True (wiki ++ "static/build")
      withCurrentDirectory wiki $ do
        writeFile db ""
        mapM_ (`writeFile` "") ["timeout.md","unavailable.md","manual.pdf","stub.pdf","stub.mp4","empty.mp4","bad.mp4","tip.mp4","late.mp4","race.mp4","changed.mp4","first.mp4"]
        script "static/build/date-guesser.py" "exit 0"
        script (home ++ "/python3") "exit 0"
        let curl = home ++ "/curl"
            store = "metadata/essays.gtx"
            original = "---\n/demo\nOld title\n\n2020\n2021\n[(\"note\",\"mine\")]\n\nExisting abstract.\n"
            refresh = rescrapeGTX (const True) store
            response cls text = "printf '%s' '<html><head><meta name=\"title\" content=\"Recovered\"></head><body><div class=\"" ++ cls ++ "\"><p>" ++ text ++ "</p></div></body></html>200'"
        TIO.writeFile store original
        forM_ ["exit 28", "printf server503", "printf redirect301", "printf missing404",
               "printf gone410", "printf '<html><body>incomplete200'", "printf '<body>error</body>200'"] $ \failure -> do
          script curl failure
          refresh
          TIO.readFile store >>= assert ("failed refresh changed existing bytes " ++ failure) . (== original)
        script curl "exit 28"
        probe "/timeout" "" >>= assert "retry download" . (== RetryLater)
        script curl "printf unavailable503"
        probe "/unavailable" "" >>= assert "retry HTTP 503" . (== RetryLater)
        TIO.readFile db >>= assert "temporary essay failure published a negative" . T.null
        let worker = home ++ "/openReviewAbstract.sh"
            forum = "https://openreview.net/forum?id="
        forM_ [("outage","exit 28"), ("layout","exit 2"), ("short","echo incomplete"),
               ("empty", "echo '{}'"), ("tex", "echo '{\"title\":\"Works\",\"authors\":[\"A\"],\"date\":\"2020-01-01\",\"abstract\":\"}\"}'")] $ \(key,cmd) -> do
          script worker cmd
          probe (forum <> key) "" >>= assert "OpenReview should retry" . (== RetryLater)
          TIO.readFile db >>= assert "poisoned OpenReview cache" . T.null
        script worker "printf '%s' '{\"title\":\"Works\",\"authors\":[\"A\"],\"date\":\"2020-01-01\",\"tldr\":\"Short\",\"abstract\":\"First\\nSecond\\nThird\",\"keywords\":[\"A\",\"B\"]}'"
        self <- getExecutablePath
        callProcess self ["openreview", T.unpack (forum <> "outage")]
        TIO.writeFile db ""
        let paper = "https://arxiv.org/abs/1706.03762"
            savedPaper = T.replace "/demo" paper original
        TIO.writeFile db savedPaper
        script curl "printf '%s' '<feed><entry><title>Broken</title><summary>Truncated</summary>'"
        probe paper "" >>= assert "retry incomplete Atom and HTML responses" . (== RetryLater)
        TIO.readFile db >>= assert "failed arXiv scrape modified existing GTX" . (== savedPaper)
        TIO.writeFile db ""
        let saved tags = Essay.gwernWith (\_ -> pure (ExitSuccess,
              "<head>" <> tags <> "</head><body><meta name='title' content='Ignore me'><div class='abstract'><p>Text.</p></div></body>")) M.empty
            titleTag = "<meta content='Essay' id='x' name='title'>"
            other = "<meta content='a, b' name='keywords'><meta content='2020' name='dc.date.issued'><meta property='og:image:alt' content='Alt'>"
        forM_ [titleTag, titleTag <> titleTag, "<meta name='title' content='Essay'>"] $ \tags -> do
          item <- saved (tags <> other) "/demo"
          case item of
            Right (_,("Essay","","2020","2020",[],["a","b"],_)) -> pure ()
            _ -> fail ("metadata attribute order " ++ show item)
        -- winter; summer; the evening of the day before in US Eastern time; pre-Snowflake; not a tweet
        forM_ [("https://x.com/stevenkaas/status/148884531917766656","2011-12-19"), ("https://x.com/kleptid/status/1284098635689611264","2020-07-17")
              ,("https://x.com/amanrsanger/status/1554218254805225472","2022-08-01"), ("https://x.com/a/status/1234567890",""), ("https://x.com/a","")] $ \(url,date) ->
          assert ("tweet date: " ++ T.unpack url) (tweetDate url == date)
        let people = ["Khalil B. Ramadi", "James C. McRae", "Giovanni Traverso"]
            everyone = "Khalil B. Ramadi, James C. McRae, Giovanni Traverso"
        forM_ [("", people, everyone), ("Khalil Ramadi", people, everyone), ("Khalil B. Ramadi, James C. McRae", people, everyone) -- truncated
              ,("Jane Doe", people, "Jane Doe"), ("Khalil Ramadi", [], "Khalil Ramadi"), ("Khalil Ramadi", concat (replicate 20 people), "Khalil Ramadi")
              ,("K. Ramadi, J. McRae, G. Traverso, Jane Doe", people, "K. Ramadi, J. McRae, G. Traverso, Jane Doe")] $ \(byline, listed, expected) ->
          assert ("Crossref byline: " ++ T.unpack byline) (crossrefByline byline listed == expected)
        -- every whitelisted file type but PDF (which has its own scraper) must be skipped, not fetched as an essay
        forM_ (filter (/= ".pdf") fileExtensions) $ \ext -> do
          result <- Essay.gwernWith (\_ -> fail ("fetched a file as an essay: " ++ T.unpack ext)) M.empty (toPath ("/doc/test" <> ext))
          assert ("file not skipped: " ++ T.unpack ext) (case result of { Left Permanent -> True; _ -> False })
        section <- Essay.gwernWith (\_ -> pure (ExitSuccess, titleTag <> other <>
          "<body><section id='part'><h2><a href='#part'>Part</a></h2><div class='abstract'><p>Local section.</p></div></section></body>")) M.empty "/demo#part"
        case section of
          Right (_,("Essay § Part",_,_,_,_,[],body)) -> assert "section abstract" ("Local section" `T.isInfixOf` body)
          _ -> fail ("section received page tags or lost title " ++ show section)
        forM_ ["", "<meta name='title'>", titleTag <> "<meta name='title' content='Conflict'>",
               titleTag <> "<meta name='keywords'>", titleTag <> "<meta property='og:image' content='a' content='b'>"] $ \tags -> do
          result <- saved tags "/demo"
          case result of
            Left Temporary -> pure ()
            _ -> fail ("bad metadata should be retried " ++ show result)
        script curl "printf '%s' '<html><meta name=\"title\"><body></body></html>200'"
        refresh
        TIO.readFile store >>= assert "malformed metadata replaced good record" . (== original)
        let private = "<div class=\"abstract-collapse scrape-abstract-not\">Hidden</div>"
            child = "<section id=\"child\">" <> private <> "</section>"
            savedBody content = Essay.scrapeWith (\_ -> pure $ Found
               ("<head>" <> titleTag <> "</head><body>" <> content <> "</body>")) M.empty
        forM_ ["<section id=\"child\"><div class=\"abstract-collapse scrape-abstract-not\">Hidden</div></section>",
               "<div class=\"abstract scrape-abstract-not\">unclosed",
               "<div class=\"abstract scrape-abstract-not\"><i>bad</div>",
               "<div class=\"not-an-abstract scrape-abstract-not\">Unrelated</div>"] $ \content -> do
          script curl ("printf '%s' '<html><head><meta name=\"title\" content=\"Fixture\"></head><body>" ++ content ++ "</body></html>200'")
          refresh
          TIO.readFile store >>= assert "unrelated or malformed abstract cleared parent" . (== original)
        let flat = "<h2 id='one'>One</h2><h2 id='two'>Two</h2>" <> private
        forM_ ["/demo","/demo#one"] $ savedBody flat >=> \case
          NoMetadata -> pure ()
          _ -> fail "a later heading suppressed another scope"
        savedBody flat "/demo#two" >>= \case
          Found Essay.SuppressAbstract -> pure ()
          _ -> fail "heading-local suppression was ignored"
        savedBody child "/demo#child" >>= \case
          Found Essay.SuppressAbstract -> pure ()
          _ -> fail "explicit suppression on requested child was ignored"
        savedBody ("<section id='parent'>" <> child <> "</section>") "/demo#parent" >>= \case
          NoMetadata -> pure ()
          _ -> fail "child suppression leaked into enclosing section"
        savedBody (private <> "<section id='child'><div class='abstract'><p>Visible</p></div></section>") "/demo#child" >>= \case
          Found (Essay.Scraped _ fields) | body <- itemAbstract fields -> assert "parent blocked child" ("Visible" `T.isInfixOf` body)
          _ -> fail "parent suppression leaked into child"
        let nested = "<div class='abstract'><blockquote><p>first</p><div class='warning'><div class='title'>warning</div><p>alternatives</p></div><p>last</p></blockquote></div>"
            toc = "<div class='columns TOC' role='navigation' id='TOC'><div class='inner'>item</div>tail</div>"
        savedBody (toc <> nested) "/demo" >>= \case
          Found (Essay.Scraped _ fields) | body <- itemAbstract fields -> do
            forM_ ["<p>first</p>", "<div class=\"warning\">", "alternatives", "<p>last</p>", ">item</div>tail"] $ \piece ->
              assert ("lost nested content " ++ show piece) (piece `T.isInfixOf` body)
            assert "outer blockquote" (not ("<blockquote>" `T.isInfixOf` body))
          _ -> fail "missing nested essay"
        forM_ ["<div class='TOC' id='TOC'>unfinished","<div class='TOC' id='TOC'><div class='inner'>item</div>"] $ \bad ->
          savedBody (nested <> bad) "/demo" >>= \case
            ProbeFailed _ -> pure ()
            _ -> fail "unbalanced TOC was accepted"
        let plain = "<meta name='description' content='&lt;b&gt; &amp; text'>"
            legacy = "<meta name='description-raw' content='&lt;em&gt;Rich&lt;/em&gt;'>"
        forM_ [(plain <> "<!--" <> legacy <> "-->", "&lt;b&gt; &amp; text"),(plain <> legacy,"<em>Rich</em>")] $ \(desc,want) ->
          saved (titleTag <> desc) "/demo" >>= \case
            Right (_,(_,_,_,_,_,_,body)) -> assert "plain vs legacy description" (want `T.isInfixOf` body)
            _ -> fail "missing description"
        let old = "---\n/demo\nTitle\nGwern\n2020\n2025-04-01\n[(\"note\",\"mine\")]\ncs\nExisting.\n"
            issued = "<meta name=\"dc.date.issued\" content=\"2020\">"
            revision day = "<meta name=\"dcterms.modified\" content=\"" ++ day ++ "\">"
        forM_ [("", "2025-04-01"), (issued, "2025-04-01"),
               (issued ++ revision "2025-02-31","2025-04-01"),
               ("<meta name=\"dc.date.issued\" content=\"2021\">","2025-04-01"),
               (issued ++ revision "2026-06-01","2026-06-01")] $ \(extra,expected) -> do
          TIO.writeFile store old
          script curl ("printf '%s' '<html><head><meta name=\"title\" content=\"New\">" ++ extra ++
                       "</head><body><div class=\"abstract\">New body</div></body></html>200'")
          refresh
          readGTXFast store >>= assert "preserve missing data on refresh" .
            (== [("/demo",("New","Gwern","2020",expected,[("note","mine")],["cs"],"<p>New body</p>\n"))])
          once <- TIO.readFile store
          refresh
          TIO.readFile store >>= assert "repeated refresh" . (== once)
        TIO.writeFile store (T.replace "2025-04-01" "" old)
        script curl (response "abstract" "Updated")
        refresh
        readGTXFast store >>= assert "no synthetic date on refresh" . all (\(_,(_,_,_,m,_,_,_)) -> T.null m)
        TIO.writeFile store original
        script curl (response "abstract" "Recovered body mentions scrape-abstract-not")
        refresh
        essayRows <- readGTXFast store
        case essayRows of
          [("/demo",("Recovered",_,_,_,[("note","mine")],_,body))] ->
            assert "recovered abstract" ("Recovered body" `T.isInfixOf` body)
          _ -> fail (show essayRows)
        script curl (response "abstract scrape-abstract-not" "Private")
        refresh
        readGTXFast store >>= assert "explicit opt-out must clear only the abstract" .
          (== [(u,(t,a,c,m,k,g,"")) | (u,(t,a,c,m,k,g,_)) <- essayRows])
        let second = T.replace "Old title" "Another title" original
            rejected label expected = do
              attempt <- try refresh :: IO (Either IOException ())
              assert (T.unpack label) (either (T.isInfixOf label . T.pack . show) (const False) attempt)
              TIO.readFile store >>= assert "duplicate refresh changed bytes" . (== expected)
        forM_ [original <> second, second <> original, original <> original] $ \dupes -> do
          TIO.writeFile store dupes
          rejected "Duplicate refresh target" dupes
        -- Simulate a concurrent second owner appearing after the unlocked lookup.
        TIO.writeFile store original
        script curl ("printf '%s' '" ++ T.unpack second ++ "' >> " ++ store ++ "\n" ++ response "abstract" "Changed")
        rejected "duplicated during scrape" (original <> second)
        script exif "exit 1"
        script ff "exit 1"
        mapM_ (\p -> probe p "" >>= assert ("failed probe " ++ T.unpack p) . (== RetryLater)) ["/stub.pdf","/stub.mp4"]
        script exif "echo broken"
        script ff "echo '{\"format\":{}}'"
        probe "/bad.mp4" "" >>= assert "malformed JSON" . (== RetryLater)
        TIO.readFile db >>= assert "failed probes wrote negative rows" . T.null
        let blank = ("","","","2026-01-01",[],[],"")
        existing <- annotateLink (metadataMap [("/manual.pdf", blank)]) (AnnotationLink "/manual.pdf" "")
        assert "curated blank record" (existing == Available "/manual.pdf" blank)
        -- A link to a file which does not exist must not get an entry, even if its tooltip could supply one.
        probe "/missing.pdf" "An informative tooltip" >>= assert "missing file" . (== RetryLater)
        TIO.readFile db >>= assert "missing file was recorded" . T.null
        known <- annotateLink (metadataMap [("/missing.pdf", blank)]) (AnnotationLink "/missing.pdf" "")
        assert "missing file's existing record" (known == Available "/missing.pdf" blank)
        probe "#skip" "" >>= assert "skipped link" . (== Skipped)
        -- exiftool is still broken. The next process needs only ffprobe.
        script ff "echo '{\"format\":{\"tags\":{\"title\":\"Recovered title\"}}}'"
        getExecutablePath >>= \program -> callProcess program ["retry",wiki]
        script exif "echo '[{}]'"
        script ff "echo '{\"format\":{}}'"
        probe "/empty.mp4" "" >>= assert "clean empty result" . (== NegativeRecorded "/empty.mp4")
        let tip = "An informative tooltip"
            titled (Available _ (title,_,_,_,_,_,_)) = not (T.null title)
            titled _ = False
        -- A later occurrence may rescue the same negative, including
        -- through a canonical alias. The earlier row is replaced in place.
        script ff "echo called >> probes\necho '{\"format\":{}}'"
        probe "/changed.mp4" "" >>= assert "expected a negative" . (== NegativeRecorded "/changed.mp4")
        content <- TIO.readFile db
        TIO.writeFile db (T.replace "/changed.mp4\n\n" "/changed.mp4\nUser edit\n" content)
        probe "/changed.mp4" tip >>= assert "intervening edit was overwritten" . (== RetryLater)
        probe "https://gwern.net/empty.mp4" tip >>= assert "negative not rescued" . titled
        probe "/empty.mp4" "" >>= assert "rescued title lost" . titled
        probe "/first.mp4" tip >>= assert "tooltip first" . titled
        probe "/first.mp4" "" >>= assert "empty link displaced title" . titled
        _ <- mapConcurrently (uncurry probe) (concat $ replicate 6
               [("/race.mp4",""),("https://gwern.net/race.mp4",tip)])
        probe "/race.mp4" "" >>= assert "racing tooltip was lost" . titled
        calls <- lines <$> readFile "probes"
        assert "probed a previously seen target again" (length calls == 3)
        script exif "exit 1"
        script ff "exit 1"
        probe "/late.mp4" "" >>= assert "failed tool" . (== RetryLater)
        probe "/late.mp4" tip >>= assert "later evidence ignored after tool failure" . titled
        -- Only links in the body are annotation requests. Keep distinct
        -- tooltips even when two links share their target.
        let image = Image nullAttr [Str "caption"] ("/ignored.png","Image title")
            link title = Link ("id",["class"],[]) [image] ("/tip.mp4",title)
            meta = Meta (M.singleton "title" (MetaInlines [link "Metadata"]))
            doc = Pandoc meta [Para [Str "text",image,Emph [link "An informative tooltip"],link ""]]
            links = extractAnnotationLinks doc
        assert "link extraction lost a tooltip, included a non-link or changed the order"
          (links == [AnnotationLink "/tip.mp4" "An informative tooltip", AnnotationLink "/tip.mp4" ""])
        rescued <- case links of
          first:_ -> annotateLink M.empty first
          [] -> fail "missing body link"
        case rescued of
          Available _ (title,_,_,_,_,_,_) | not (T.null title) -> pure ()
          _ -> fail ("tooltip failed to rescue annotation " ++ show rescued)
        rows <- readGTXFast db
        assert "only expected rows persisted" (map fst rows ==
          ["/stub.mp4","/empty.mp4","/changed.mp4","/first.mp4","/race.mp4","/late.mp4","/tip.mp4"])
        assert "intervening edit lost" (case lookup "/changed.mp4" rows of
          Just ("User edit",_,_,_,_,_,_) -> True
          _ -> False)
        assert "upgraded titles were not persisted" (all (\(_, (title,_,_,_,_,_,_)) -> not $ T.null title) rows)
        -- A PDF without an abstract is looked up by `metadata-finder.py`, which must not override the PDF's own title, nor be asked about a mere page of it:
        mapM_ (`writeFile` "") ["new.pdf","failed.pdf"]
        script exif "case \"$2\" in '$Title') echo Embedded title;; esac"
        script (home ++ "/python3") $ "case \"$1$4\" in *metadata-finder.py*failed.pdf) exit 1;; *metadata-finder.py*) echo called >> finder; " ++
          "echo '{\"title\":\"Other title\",\"authors\":\"Jane Doe, John Roe\",\"date\":\"1994-03\",\"doi\":\"\",\"abstract\":\"<p>Verbatim abstract.</p>\"}';; esac"
        found <- probe "/new.pdf" ""
        assert ("PDF draft: " ++ show found) (case found of { Available _ ("Embedded title","Jane Doe, John Roe","1994-03",_,[],[],"<p>Verbatim abstract.</p>") -> True; _ -> False })
        page <- probe "/new.pdf#page=3" ""
        assert ("PDF page: " ++ show page) (case page of { Available _ (_,_,_,_,_,_,"") -> True; _ -> False })
        failed <- probe "/failed.pdf" ""
        assert ("PDF without a draft: " ++ show failed) (case failed of { Available _ ("Embedded title",_,_,_,_,_,"") -> True; _ -> False })
        asked <- lines <$> readFile "finder"
        assert "asked the metadata finder again" (length asked == 1)
    _ -> fail "unexpected arguments"
