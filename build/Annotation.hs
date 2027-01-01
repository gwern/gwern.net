{-# LANGUAGE OverloadedStrings #-}
module Annotation (linkDispatcher, probeLink, resolveProbe, storedTarget, testGuessAuthorDate, tooltipToMetadata, ProbedLink) where

import Data.Char (digitToInt, isDigit)
import Data.List (findIndex, isPrefixOf, tails)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T (all, breakOnEnd, dropEnd, foldl', head, intercalate, isInfixOf, isPrefixOf, length, null, replace, splitOn, take,
                                 takeWhileEnd, Text)
import System.Exit (ExitCode(ExitFailure))

import Annotation.Arxiv (arxiv)
import Annotation.Biorxiv (biorxiv)
import Annotation.Gwernnet (gwern)
import Annotation.OpenReview (openreview)
import Annotation.PDF (pdfProbe)
import Annotation.Probe (fromScraper, ProbeError(ServiceUnavailable), ProbeResult(..))
import Annotation.Video (isMediaPath, mediaProbe)
import LinkMetadataTypes (Failure(..), Metadata, MetadataItem)
import Metadata.Author (authorsCanonicalize, authorsUnknownPrint, cleanAuthors, extractTwitterUsername, isAuthor, manualAuthorDB)
import Metadata.Date (guessDateFromString, isDate, tweetDate)
import Metadata.Format as MF (cleanTitleHTML, preferredSource)
import Metadata.Title (checkTitleForCache, fixMojibake, htmlDownloadAndParseTitleClean, normalizeTitle, tooltipToMetadata, wikipediaURLToTitle)
import Path (mapPath, pathText, toPath, Path)
import Query (AnnotationLink(AnnotationLink))
import Typography (typesetHtmlFieldPermanent)
import Utils (anyPrefixT, delete, logError, logInfo, outputText, runShell, setLike, showT, trim, tshow, Topic(System, Web))

import qualified Config.Misc as C (cd, currentYear, todayDayString, todayDayStringUnsafe)

-- 'new link' handler: if we have never seen a URL before (because it's not in the metadata database), we attempt to parse it or call out to external sources to get metadata on it, and hopefully a complete annotation.
--
-- No Haskell caller (the build calls `probeLink` & `resolveProbe` separately, to share probes): for scraping 1 URL by hand.
-- Example ghci invocation:
-- > md <- LinkMetadata.readLinkMetadata
-- > Annotation.linkDispatcher md (AnnotationLink "https://arxiv.org/abs/2512.03750" "") →
-- -- Right ("https://arxiv.org/abs/2512.03750",("Universally Converging Representations of Matter Across Scientific Foundation Models","Sathya Edamadaka, Soojung Yang, Ju Li, Rafael G\243mez-Bombarelli","2025-12-03","2025-12-28",[("doi","10.48550/arXiv.2512.03750")],[],"<p>Machine learning models of vastly different modalities and architectures are being trained to predict the behavior of molecules, materials, and proteins. However, it remains unclear whether they learn similar internal representations of matter. Understanding their <a href=\"https://en.wikipedia.org/wiki/Latent_variable\">latent</a> structure is essential for building scientific foundation models that generalize reliably beyond their training domains.</p>\n<p>Although representational convergence has been observed in language and vision, its counterpart in the sciences has not been systematically explored. Here, we show that representations learned by nearly sixty scientific models, spanning string-, graph-, 3D atomistic, and protein-based modalities, are highly aligned across a wide range of chemical systems. Models trained on different datasets have highly similar representations of small molecules, and machine learning interatomic potentials converge in representation space as they improve in performance, suggesting that foundation models learn a common underlying representation of physical reality.</p>\n<p>We then show two distinct regimes of scientific models: on inputs similar to those seen during training, high-performing models align closely and weak models diverge into local sub-optima in representation space; on vastly different structures from those seen during training, nearly all models collapse onto a low-information representation, indicating that today\8217s models remain limited by training data and inductive bias and do not yet encode truly universal structure.</p>\n<p>Our findings establish representational alignment as a quantitative benchmark for foundation-level generality in scientific models. More broadly, our work can track the emergence of universal representations of matter as models scale, and for selecting and distilling models whose learned representations transfer best across modalities, domains of matter, and scientific tasks.</p>"))
linkDispatcher :: Metadata -> AnnotationLink -> IO (Either Failure (Path, MetadataItem))
linkDispatcher md (AnnotationLink target tooltip) =
  probeLink md target >>= resolveProbe tooltip

-- One URL probe can serve links carrying different fallback evidence.
data ProbedLink = ProbedLink Path (ProbeResult (Path, MetadataItem))

probeLink :: Metadata -> Path -> IO ProbedLink
probeLink md target = ProbedLink (toPath key) <$> linkDispatcherURL md (toPath key)
  where key = MF.preferredSource (pathText target)

storedTarget :: ProbedLink -> Path
storedTarget (ProbedLink _ (Found (key,_))) = key
storedTarget (ProbedLink key _) = key

resolveProbe :: T.Text -> ProbedLink -> IO (Either Failure (Path, MetadataItem))
resolveProbe tooltip (ProbedLink l' mi) = do
    today <- C.todayDayString
    let defaultCreatedToToday d = if T.null d then today else d

    case mi of
      -- apply global per-field rewrites here
      Found (l'',(title,authorRaw,dateRaw,dc,kvs,tags,abstract)) ->
        do let author = fixMojibake authorRaw
           date <- if dateRaw /= "" then return dateRaw else guessDateFromString (title <> " : " <> pathText l'')
           title' <- checkTitleForCache (pathText l'') =<< reformatTitle l'' author date title -- every source is checked here, as any of them (eg. PDF metadata) may supply a misencoded title
           let guess@(path, (t,a,d,created,k,ts,abst)) = guessAuthorDateFromPath (l'',(title',author,date,defaultCreatedToToday dc,kvs,tags,abstract))
           -- log the author as `GTX` will store it, with aliases resolved ('stevenkaas' → 'Steven Kaas'), so a raw handle here is a real gap:
           logInfo "resolveProbe" "new annotation" [tshow (path, (t,authorsCanonicalize manualAuthorDB (cleanAuthors a),d,created,k,ts,abst))]
           authorsUnknownPrint (pathText path) author
           return $ Right guess
      ProbeFailed ServiceUnavailable -> return (Left Temporary)
      ProbeFailed reason -> do
        logError Web "resolveProbe" "metadata probe failed" [showT (pathText l') <> ": " <> tshow reason]
        -- A real tooltip can rescue a failed tool. Filename guesses alone
        -- must not suppress a retry on the next build.
        case tooltipToMetadata (pathText l') tooltip of
          ("","","") -> return (Left Temporary)
          fields -> fallback Temporary (pathText l') fields
      NoMetadata -> fallback Permanent (pathText l') (tooltipToMetadata (pathText l') tooltip)
 where
  fallback failure target (title,author,date') = do
    date <- if date' /= "" then return date' else guessDateFromString (title <> " : " <> target)
    title' <- reformatTitle (toPath target) author date title
    today <- C.todayDayString
    let guess@(_, (t,a,d,_,_,_,_)) = guessAuthorDateFromPath (toPath target,(title',author,date,today,[],[],""))
    authorsUnknownPrint target author
    pure $ if T.null (t <> a <> d) then Left failure else Right guess

-- NOTE: we cannot simply put this in `typesetHtmlField`/`MF.cleanTitleHTML` because while a space-separated hyphen in a *title* is almost always an em-dash, in an *abstract*, it often is meant to be an en-dash or a minus sign instead. So if we want to clean those up across all titles, we have to confine it to title fields only.
reformatTitle :: Path -> T.Text -> T.Text -> T.Text -> IO T.Text
reformatTitle path author date t = do
  t' <- processItalicizer path author date t
  return $ normalizeTitle . typesetHtmlFieldPermanent True . MF.cleanTitleHTML . normalizeTitle $ t' -- (again at the end, so that what is cached is always already in normal form)

linkDispatcherURL :: Metadata -> Path -> IO (ProbeResult (Path, MetadataItem))
linkDispatcherURL md l
  | anyPrefixT (pathText l) ["/metadata/annotation/backlink/", "/metadata/annotation/similar/", "/doc/www/", "/ref/", "/blog/", "irc://", "mailto:"] =
      return NoMetadata
  -- WP is now handled by annotations.js calling the Mobile WP API; we pretty up the title for tags.
  | "https://en.wikipedia.org/wiki/" `T.isPrefixOf` pathText l = return $ Found (mapPath (T.replace "https://en.m.wikipedia.org/" "https://en.wikipedia.org/") l,
                                                                       (wikipediaURLToTitle (pathText l), "", "", "", [], [], ""))
  | "arxiv.org/abs/" `T.isInfixOf` pathText l = fromScraper <$> arxiv md l
  | "https://openreview.net/forum?id=" `T.isPrefixOf` pathText l || "https://openreview.net/pdf?id=" `T.isPrefixOf` pathText l =
      openreview md l
  | anyPrefixT (pathText l) ["https://www.biorxiv.org/content/", "https://www.medrxiv.org/content/"] = fromScraper <$> biorxiv md l
  | "https://x.com/" `T.isPrefixOf` pathText l = fromScraper <$> twitter l
  -- locally-hosted PDF?
  | ".pdf" `T.isInfixOf` pathText l = let l' = MF.preferredSource (pathText l) in if T.head l' == '/' then pdfProbe md (toPath l') else return NoMetadata
  -- locally-hosted audio/video? (embedded title/author/date tags, if any; else falls back to the tooltip & filename guesses like any other file)
  | isMediaPath l = mediaProbe md l
  | otherwise = let l' = MF.preferredSource (pathText l) in if T.head l' == '/' then fromScraper <$> gwern md l
  -- And everything else is unhandled:
     else do title <- htmlDownloadAndParseTitleClean (pathText l)
             return $ case title of
                        Nothing -> ProbeFailed ServiceUnavailable -- eg. rate-limited, or the title cleaner's API was down: retry next build
                        Just "" -> NoMetadata
                        Just t  -> Found (l, (t, "", "", "", [], [], ""))

--- currently can only extract Twitter username & date (both from the URL) due to difficulty scraping/parsing Twitter
twitter :: Path -> IO (Either Failure (Path, MetadataItem))
twitter u = return $ Right (u, ("", extractTwitterUsername (pathText u), tweetDate (pathText u), "", [], [], ""))

-- The path/author/date (any of which may be empty) are passed as separate metadata, because a bare title is often ambiguous:
-- "Human Accomplishment" could be an essay, but by 'Charles Murray' in a 692-page PDF (`italicizer.py` looks up the page count), it must be a book.
processItalicizer :: Path -> T.Text -> T.Text -> T.Text -> IO T.Text
processItalicizer _ _ _ "" = return ""
processItalicizer path author date t =
      if "<em>" `T.isInfixOf` t || t `elem` whitelist then return t
      else do
              C.cd
              (status,_,mb) <- runShell "python3" (["static/build/italicizer.py"] ++ (if T.null metadata then [] else ["--metadata", metadata]) ++ [t])
              case status of
                ExitFailure err -> logError System "processItalicizer" "italicizer.py failed" [showT t, "exit " <> tshow err, showT (outputText mb)] >> return t
                _ -> let t' = trim $ outputText mb in
                  -- verify that no change happened other than adding italics:
                  if t' == "\"\"" || t' == ""
                  || delete "<em>" (delete "</em>" t') /= t then return t
                  else return t'
  where whitelist = setLike ["Guys and Dolls", "A critique of pure reason"] :: [T.Text]
        fields   = [k <> ": " <> v | (k,v) <- [("file", pathText path), ("author", T.take 200 author), ("date", date)], not (T.null v)]
        metadata = T.intercalate "; " fields

guessAuthorDateFromPath :: (Path, MetadataItem) -> (Path, MetadataItem)
guessAuthorDateFromPath x@(l, (title,author,dateRaw,dc,kvs,tags,abstract))
 | T.null title || T.null author = let (author',date') = guessAuthorDateFromString l
                                     in (l, (title
                                            , if T.null author  then author' else author
                                            , if T.null dateRaw then date'   else dateRaw
                                            , dc,kvs,tags,abstract))
 | otherwise = x

-- Best-effort attempt to conservatively guess the date & author from a file path. (Authors must be whitelisted in `Config.Metadata.Author`, and dates must be valid dates between 1900 & today.)
--
-- This tries to save manual toil in annotating files with the 'obvious' metadata (date & author), but does so conservatively, to avoid creating fake metadata which may never be detected, and may be hard to fix once it is.
--
-- Gwern.net file-paths follow a rough convention of 'YYYY-MM-DD-surname-description.ext'.
-- Variations include: 'YYYY-MM-surname.ext', 'YYYY-surname.ext', 'YYYY-MM-DD-YYYY-MM-DD-surname-description.ext' (in the case of two valid dates, the later should be selected, as a file cannot be created earlier than the end of the date-range it contains).
-- Examples of extracting the raw date & author:
--
-- - /doc/ai/scaling/hardware/2020-08-05-hippke-measuringhardwareoverhang-chessscaling19902020.png : ("2020-08-05", "hippke")
-- - /doc/darknet-market/2012-05-02-tony76postmortem.mht : ("2012-05-02", "")
-- - /doc/iq/environment/dual-n-back/2012-05-30-kundu-dnbrapm.xls : ("2012-05-30", "kundu")
-- - /doc/traffic/2012-01-2012-07-gwern-traffic-history.png : ("2012-07", "gwern")
-- - /doc/traffic/2015-07-03-2016-01-03-gwern-gwern.net-analytics.pdf : ("2016-01-03", "gwern")
-- - /doc/wikipedia/2023-10-01-gwern-tla-lettervsunusedtlaswiththatletterpercentageoverthealphabet.png : ("2023-10-01", "gwern")
-- - /doc/zeo/2011-01-18-gwern.png : ("2011-01-18", "gwern")
-- - /doc/ai/music/2019-11-08-gpt2-irish-spaceless-100medley.mp3 : ("2019-11-08", "gpt-2")
-- - /doc/genetics/selection/natural/human/2010-wrangham.pdf : ("2010", "wrangham")
-- - /doc/2012-01-2012-77-gwern-file.ext : ("", "gwern")
--
-- The raw date & author are then sanity-checked to drop suspicious guesses and return an empty string instead for that:
--
-- - Author names are typically ASCII alphanumerical characters, with occasional punctuation mixed in (the main exception is '_'). Author surnames are checked using `Metadata.Author.isAuthor :: String -> Bool`; this handles transformations as well, so lower-case names like 'gwern' will be valid (because it is canonicalized to 'Gwern', which is a known author). All exceptional cases should be handled by `Metadata.Author`, so if it is not a known author, we drop it and return an empty string.
-- - Dates should be sensible, defined as: not set in the future (ie. no later than `Config.Misc.todayDayStringUnsafe :: String`, which returns a string like "2025-03-13"), and not too far in the past (let's say, before "1900-01-01" is too old). Spurious precision is not added: a filename of '2010' is stored as '2010', to avoid a spuriously precise '2010-01-01', and '2010-01' as '2010-01', and so on. Finally, we check that dates are in fact valid with `Metadata.Date.isDate :: String -> Bool` (as a simple number regex can match invalid dates); all dates must be valid, because if they are not, that suggests we have misparsed a strange filename and are risking confabulating bogus dates (perhaps there's a typo, perhaps it's not a date at all), so file prefixes like '2012-13' or '2012-00' result in no date at all.
--
-- TODO (2025-03-13): once this has been used for a while and shaken out, run it on all existing annotations to look at what annotations they change, as a final check, and if it's good, commit the changes.
guessAuthorDateFromString :: Path -> (T.Text, T.Text)
guessAuthorDateFromString fp
  | T.head (pathText fp) /= '/' = ("","") -- only local files follow the naming schema
  | otherwise =
  let tokens         = T.splitOn "-" (baseName (T.takeWhileEnd (/= '/') (pathText fp))) -- tokenized once
      dateCandidates = allDateCandidates tokens
      validDates     = filter (\d -> isDate d && d >= "1900" && d <= C.todayDayStringUnsafe) dateCandidates
      chosenDate     = if null validDates || length validDates < length dateCandidates
                          then ""
                          else safeLast validDates
      chosenAuthor   = pickAuthor chosenDate tokens
  in (chosenAuthor, chosenDate)

-- A filename without its last extension, as `System.FilePath.takeBaseName` has it: 'a.tar.gz' → 'a.tar'; 'name' → 'name'; '.hidden' → ''.
baseName :: T.Text -> T.Text
baseName file = case T.breakOnEnd "." file of
                  ("", _)     -> file
                  (prefix, _) -> T.dropEnd 1 prefix

-------------------------------------------------------------------------------
-- Build date candidates by scanning tokens in slices of 1-3,
-- ensuring each piece is purely numeric & in valid ranges.
-- For example, "2020", "2020-08", "2020-08-05".
-------------------------------------------------------------------------------
allDateCandidates :: [T.Text] -> [T.Text]
allDateCandidates = concatMap buildDateStrings . tails

buildDateStrings :: [T.Text] -> [T.Text]
buildDateStrings (y:rest) =
  let d1 = [ y | isYearS y ]
      d2 = case rest of
             (m:_) | not (null d1) && isMonth m ->
               [ y <> "-" <> m ]
             _ -> []
      d3 = case rest of
             (m:d:_) | not (null d2) && isDay d ->
               [ y <> "-" <> m <> "-" <> d ]
             _ -> []
  in d1 ++ d2 ++ d3
buildDateStrings [] = []

isYearS :: T.Text -> Bool
isYearS s = T.length s == 4 && T.all isDigit s

isMonth :: T.Text -> Bool
isMonth s = twoDigits s && let n = twoDigitValue s in n >= 1 && n <= 12

isDay :: T.Text -> Bool
isDay s = twoDigits s && let d = twoDigitValue s in d >= 1 && d <= 31

twoDigits :: T.Text -> Bool
twoDigits s = T.length s == 2 && T.all isDigit s
twoDigitValue :: T.Text -> Int
twoDigitValue = T.foldl' (\n c -> n * 10 + digitToInt c) 0

safeLast :: [a] -> a
safeLast [] = error "Annotation.safeLast: called on empty list!"
safeLast xs = last xs

--------------------------------------------------------------------------------
-- If we have a chosen date like "2020-08-05" (3 tokens), we skip 3 tokens in the
-- original list, then pick the next as author. If "YYYY-MM", skip 2. If "YYYY", skip 1.
--------------------------------------------------------------------------------
pickAuthor :: T.Text -> [T.Text] -> T.Text
pickAuthor dateCandidate tokens =
  let needed = if T.null dateCandidate then [] else T.splitOn "-" dateCandidate -- eg. ["2020","08","05"]
      idx    = fromMaybe 0 (locateDateInTokens needed tokens)
   in
      case drop (idx + length needed) tokens of
        (t:_) ->
          let candidate = baseName t
          in if isAuthor candidate then candidate else ""
        [] -> ""

locateDateInTokens :: [T.Text] -> [T.Text] -> Maybe Int
locateDateInTokens [] _ = Nothing
locateDateInTokens _ [] = Nothing
locateDateInTokens needed tokens = findIndex (needed `isPrefixOf`) (take (length tokens - length needed + 1) (tails tokens))

testGuessAuthorDate :: [(Path, (T.Text,T.Text), (T.Text,T.Text))]
testGuessAuthorDate =
  let examples =
        [ ("/doc/ai/scaling/hardware/2020-08-05-hippke-measuringhardwareoverhang-chessscaling19902020.png", ("hippke", "2020-08-05"))
        , ("/doc/darknet-market/2012-05-02-tony76postmortem.mht", ("", "2012-05-02"))
        , ("/doc/iq/environment/dual-n-back/2012-05-30-kundu-dnbrapm.xls", ("kundu", "2012-05-30"))
        , ("/doc/traffic/2012-01-2012-07-gwern-traffic-history.png", ("gwern", "2012-07"))
        , ("/doc/traffic/2015-07-03-2016-01-03-gwern-gwern.net-analytics.pdf", ("gwern", "2016-01-03"))
        , ("/doc/wikipedia/2023-10-01-gwern-tla-lettervsunusedtlaswiththatletterpercentageoverthealphabet.png", ("gwern", "2023-10-01"))
        , ("/doc/zeo/2011-01-18-gwern.png", ("gwern", "2011-01-18"))
        , ("/doc/ai/music/2019-11-08-gpt2-irish-spaceless-100medley.mp3", ("gpt2", "2019-11-08"))
        , ("/doc/genetics/selection/natural/human/2010-wrangham.pdf", ("wrangham", "2010"))
        --  Single date exactly the lower bound: "1900-01-01" accepted, "john" unknown
        , ("/doc/1900-01-02-john.pdf", ("", "1900-01-02"))
          -- Single year exactly 1900 is valid, recognized author
        , ("/doc/1900-gwern.pdf", ("gwern", "1900"))
          -- Single year below lower bound => discard
        , ("/doc/1899-whoever.pdf", ("", ""))
          -- Year in the future => discard
        , ("/doc/" <> tshow (C.currentYear + 1) <> "-hippke.mht", ("", ""))
          -- Month out of range => discard
        , ("/doc/2023-13-huh.jpg", ("", "2023"))
          -- Day out of range => discard
        , ("/doc/2023-02-30-hippke.pdf", ("", ""))
          -- Partial date "YYYY-MM"
        , ("/doc/2012-02-hippke.txt", ("hippke", "2012-02"))
          -- Two partial dates => pick the later
        , ("/doc/traffic/2012-01-2012-07-gwern.png", ("gwern", "2012-07"))
          -- Two full dates => pick the later
        , ("/doc/2011-01-15-2011-02-02-gwern.txt", ("gwern", "2011-02-02"))
        , ("/doc/2011-01-15-2011-99-hippke.txt", ("", "2011"))
          -- No date, unknown author => empty
        , ("/doc/justaguy.png", ("", ""))
          -- No date, known author => author only
        , ("/doc/hippke.txt", ("hippke", ""))
        , ("/doc/rl/2022-12-25-gpt2-composition.mp3", ("gpt2", "2022-12-25"))
          -- Underscore in author => presumably fails isAuthor
        , ("/doc/genetics/2021-11-03-gpt_2-data.csv", ("", "2021-11-03"))
          -- Year only, near upper bound => keep if you allow 2025
        , ("/doc/psych/2025-wrangham.pdf", ("wrangham", "2025"))
          --  Exact future boundary => keep if inclusive
        , ("/doc/dnm/dnm2/2025-03-13-gwern.mht", ("gwern", "2025-03-13"))
          -- Leading/trailing hyphens => still find "2022-05-01" and "hippke"
        , ("/doc/silk-road/-2022-05-01-hippke-", ("hippke", "2022-05-01"))
          -- Extension-laden token => "hippke.final.draft" not recognized => keep date only
        , ("/doc/rl/chess/model-free/2018-09-23-hippke.final.draft.pdf", ("", "2018-09-23"))
        , ("https://example.com/doc/traffic/2012-01-2012-07-gwern.png", ("", ""))
        , ("/doc/ai/dataset/2019-02-24-skylion-myanimelist-animescrape.json.xz", ( "skylion", "2019-02-24"))
        ]
  in [ (toPath fp, expected, actual)
     | (fp, expected) <- examples
     , let actual = guessAuthorDateFromString (toPath fp)
     , actual /= expected
     ]
