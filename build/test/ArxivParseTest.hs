{-# LANGUAGE OverloadedStrings #-}
-- The scrapers' parsing, on saved responses (no network). Arxiv: the fields of an API `<entry>`, and of the entry
-- rebuilt from an abstract page's `citation_*` tags when the API fails. Each is compared with the previous
-- `String` implementation, kept here as the reference (it parsed the response twice, and rendered the rebuilt
-- entry to bytes only to parse it again).
module ArxivParseTest (main) where

import Control.Monad (forM_, unless)
import qualified Data.ByteString.Lazy as BL (fromStrict, pack, ByteString)
import qualified Data.Text as T (all, any, breakOn, isSuffixOf, null, pack, replace, take, unlines, unpack, Text)
import qualified Data.Text.Encoding as TE (encodeUtf8)
import System.Exit (ExitCode(ExitSuccess))

import qualified Data.ByteString.Lazy.UTF8 as U (toString)

import Text.HTML.TagSoup (isTagCloseName, isTagOpenName, parseTags, renderTags, Tag(TagClose, TagOpen, TagText))

import Annotation.Arxiv (arxivDownloadWith, arxivEntry, arxivEntryFromAbstractPage, arxivFields, EntryError(IncompleteEntry, NoEntry, WrongPaper))
import Annotation.Biorxiv (biorxivDOI, biorxivFields, checkedFields, jatsAbstract)
import Path (mapPath, toPath)
import PathLiteral ()
import Utils (outputText)

equal :: (Eq a, Show a) => String -> a -> a -> IO ()
equal label expected actual = unless (expected == actual) $ error ("FAIL: " ++ label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

type Fields = (T.Text, [T.Text], T.Text, T.Text, T.Text)

apiResponse :: [T.Text] -> T.Text -> T.Text -> T.Text -> T.Text
apiResponse authors title doi summary = T.unlines $
  [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
  , "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
  , "  <link href=\"http://arxiv.org/api/query?search_query%3D%26id_list%3D1706.03762\" rel=\"self\" type=\"application/atom+xml\"/>"
  , "  <title type=\"html\">ArXiv Query: search_query=&amp;id_list=1706.03762</title>"
  , "  <id>http://arxiv.org/api/abc</id>"
  , "  <updated>2026-12-13T00:00:00-05:00</updated>"
  , "  <entry>"
  , "    <id>http://arxiv.org/abs/1706.03762v7</id>"
  , "    <updated>2023-08-02T00:41:18Z</updated>"
  , "    <published>2017-06-12T17:57:34Z</published>"
  , "    <title>" <> title <> "</title>"
  , "    <summary>" <> summary <> "</summary>" ] ++
  concat [ ["    <author>", "      <name>" <> a <> "</name>", "      <arxiv:affiliation xmlns:arxiv=\"http://arxiv.org/schemas/atom\">Somewhere &amp; Co</arxiv:affiliation>", "    </author>"] | a <- authors ] ++
  [ "    <arxiv:doi xmlns:arxiv=\"http://arxiv.org/schemas/atom\">" <> doi <> "</arxiv:doi>" | not (T.null doi) ] ++
  [ "    <arxiv:comment xmlns:arxiv=\"http://arxiv.org/schemas/atom\">15 pages, 5 figures</arxiv:comment>"
  , "    <link href=\"http://arxiv.org/abs/1706.03762v7\" rel=\"alternate\" type=\"text/html\"/>"
  , "    <category term=\"cs.CL\" scheme=\"http://arxiv.org/schemas/atom\"/>"
  , "  </entry>"
  , "</feed>" ]

abstractPage :: [T.Text] -> T.Text -> T.Text -> T.Text -> T.Text -> T.Text
abstractPage authors title date doi abstract = T.unlines $
  [ "<!DOCTYPE html><html><head><title>[1706.03762] " <> title <> "</title>"
  , "<meta name=\"citation_title\" content=\"" <> title <> "\" />" ] ++
  [ "<meta name=\"citation_author\" content=\"" <> a <> "\" />" | a <- authors ] ++
  [ "<meta name=\"citation_date\" content=\"" <> date <> "\" />" | not (T.null date) ] ++
  [ "<meta name=\"citation_doi\" content=\"" <> doi <> "\" />" | not (T.null doi) ] ++
  [ "<meta name=\"citation_abstract\" content=\"" <> abstract <> "\" />"
  , "</head><body><h1>" <> title <> "</h1></body></html>" ]

main :: IO ()
main = do
  -- 1. the API response
  let titles    = ["Attention Is All You Need", "S$^2$-MLP: Spatial-Shift MLP Architecture for Vision", "Tom &amp; Jerry: a\n  wrapped title &lt;with&gt; entities", "Ünïcödé &#x3b1;-divergence", ""]
      summaries = ["  The dominant sequence transduction models are based on complex recurrent or\nconvolutional neural networks.\n\n  A second paragraph, with $x &lt; y$ &amp; a 50% gain.\n", "Short.", ""]
      bylines   = [["Ashish Vaswani", "Noam Shazeer"], ["Jiyang Gao", " Zijian", " Guo", "Zhen Li"], [" Lone"], ["A B", " C", " D", " E"], ["O'Brien &amp; Sons", "José Ñandú"], []]
      dois      = ["", "10.48550/arXiv.1706.03762", "10.1000/a&amp;b"]
      responses = [ apiResponse a t d s | t <- titles, s <- summaries, a <- bylines, d <- dois ]
  forM_ responses $ \response -> do
    let (t,as,d,j,s) = referenceAPI response
        expected = if null as || T.null t || T.null s then Left IncompleteEntry else Right (t,as,T.take 10 d,j,s)
    equal ("API fields, against the String reference, of:\n" ++ T.unpack response) expected (arxivFields <$> arxivEntry response)
  equal "API: plain fields"
        (Right ("Attention Is All You Need", ["Ashish Vaswani", "Noam Shazeer"], "2017-06-12", "10.48550/arXiv.1706.03762", "Short."))
        (arxivFields <$> arxivEntry (apiResponse ["Ashish Vaswani", "Noam Shazeer"] "Attention Is All You Need" "10.48550/arXiv.1706.03762" "Short."))
  equal "API: split author fragments are rejoined; entities are decoded"
        (Right ("Tom & Jerry: a\n  wrapped title <with> entities", ["Jiyang Gao", "Zijian Guo", "Zhen Li"], "2017-06-12", "", "Short."))
        (arxivFields <$> arxivEntry (apiResponse ["Jiyang Gao", " Zijian", " Guo", "Zhen Li"] "Tom &amp; Jerry: a\n  wrapped title &lt;with&gt; entities" "" "Short."))
  equal "API: an error page has no entry" (Left NoEntry) (arxivEntry "<html><body><h1>503 Service Unavailable</h1></body></html>")
  equal "API: a feed without an entry has none" (Left NoEntry) (arxivEntry "<feed><title>ArXiv Query</title><opensearch:totalResults>0</opensearch:totalResults></feed>")

  -- 2. the abstract page (fallback)
  let pages = [ abstractPage a t date d s | t <- ["Attention Is All You Need", "Tom &amp; Jerry &lt;3 &quot;Maths&quot;", ""]
                                          , a <- [["Vaswani, Ashish", "Shazeer, Noam"], ["Guo, Zijian (James)", "Plato", "van der Berg,  Jan"], ["O&#39;Brien, Ann"], []]
                                          , date <- ["2017/06/12", ""], d <- ["", "10.48550/arXiv.1706.03762"]
                                          , s <- ["The dominant models…\n  second line &amp; more, with x &lt; y.", "  padded  ", ""] ]
  forM_ pages $ \page ->
    equal ("abstract-page fields, against the String reference, of:\n" ++ T.unpack page) (referencePage page) (either (const Nothing) (Just . arxivFields) (arxivEntryFromAbstractPage page))
  equal "abstract page: surname-first authors are turned around; the date is hyphenated"
        (Right ("Attention Is All You Need", ["Ashish Vaswani", "Noam Shazeer"], "2017-06-12", "", "An abstract."))
        (arxivFields <$> arxivEntryFromAbstractPage (abstractPage ["Vaswani, Ashish", "Shazeer, Noam"] "Attention Is All You Need" "2017/06/12" "" "An abstract."))
  equal "abstract page: a missing mandatory field is a failure" (Left IncompleteEntry)
        (arxivFields <$> arxivEntryFromAbstractPage (abstractPage ["Vaswani, Ashish"] "Attention Is All You Need" "" "" "An abstract."))

  let atom = apiResponse ["A"] "Paper" "" "Summary"
      page = abstractPage ["B, A"] "Paper" "2017/06/12" "10.1000/published" "Summary"
      tag n v = "<meta name='citation_" <> n <> "' content='" <> v <> "'>"
      paper = "https://arxiv.org/abs/1706.03762v7#lab"
      offline a h = arxivDownloadWith (\url -> pure (ExitSuccess,if "id_list=1706.03762v7" `T.isSuffixOf` url then a else h)) (pure ()) paper
  forM_ [fst (T.breakOn "</entry>" atom), T.replace "</summary>" "" atom,
         T.replace "<title>Paper" "<title>X</title><title>Paper" atom,
         T.replace "2017-06-12T17:57:34Z" "2017-02-29" atom,
         T.replace "<name>A" "<name> " atom, apiResponse [] "Paper" "" "Summary",
         apiResponse ["A"] "Paper" "" "  ", atom <> atom] $ \broken -> do
    equal "reject malformed Atom" (Left IncompleteEntry) (arxivEntry broken)
    result <- offline broken page
    equal "a malformed API success must fall back" (arxivEntryFromAbstractPage page) result
  forM_ [page <> tag "title" "Other",page <> tag "doi" "10.1000/other",
         T.replace "2017/06/12" "not a date" page, T.replace "2017/06/12" "2021/02/29" page,
         page <> tag "author" " ", T.replace "Summary" " " page] $ \broken -> do
    result <- offline "<feed/>" broken
    equal "no publishable entry from either response" (Left IncompleteEntry) result
  equal "agreeing duplicates are not concatenated" (arxivEntryFromAbstractPage page)
        (arxivEntryFromAbstractPage (page <> tag "title" "Paper"))
  result <- offline (T.replace "1706.03762v7" "2106.00977" atom)
                    (T.replace "10.1000/published" "10.48550/arXiv.2106.00977" page)
  equal "wrong identity even with valid fields" (Left WrongPaper) result
  valid <- arxivDownloadWith (const $ pure (ExitSuccess,atom)) (fail "unexpected fallback") paper
  equal "valid response does not retry" (arxivEntry atom) valid

  -- 3. BioRxiv/medRxiv: the DOI of a URL, & the fields of a Crossref response
  forM_ [ ("https://www.biorxiv.org/content/10.64898/2026.11.30.770408v1.full", Just "10.64898/2026.11.30.770408")
        , ("https://www.medrxiv.org/content/10.1101/2020.05.18.20100685.full#23andme", Just "10.1101/2020.05.18.20100685")
        , ("https://www.biorxiv.org/content/early/2018/02/12/240614", Just "10.1101/240614")
        , ("https://www.biorxiv.org/content/10.1101/013896.full", Just "10.1101/013896")
        , ("https://www.biorxiv.org/content/10.1101/013896", Just "10.1101/013896")
        , ("https://www.biorxiv.org/content/10.1101/2021.11.26.470088v2.full.pdf", Nothing)
        , ("https://www.biorxiv.org/content/biorxiv/suppl/2020/01/01/123456.DC1/123456-1.xlsx", Nothing) ] $ \(url, doi) ->
    equal ("BioRxiv DOI of " ++ T.unpack url) doi (biorxivDOI (toPath url))
  let article = "https://www.biorxiv.org/content/10.1101/2024.01.02.123456"
      response = outputText (crossrefResponse "Abstract.")
      responseBytes = BL.fromStrict . TE.encodeUtf8
      alter from to = responseBytes (T.replace from to response)
  equal "PDF query is not a PDF" (Just "10.1101/2024.01.02.123456") (biorxivDOI (mapPath (<> "v1.full?ref=other.pdf") article))
  forM_ ["garbage","v2x","..","v",".full/extra"] $ \bad ->
    equal "invalid preprint suffix" Nothing (biorxivDOI (article <> bad))
  forM_ ["[]", "[[2023,2,29]]", "[[2024,13]]", "[[2024,1,2,3]]","[[2024],[2025]]"] $ \bad ->
    unless (either (const True) (const False) (biorxivFields $ alter "[[2026,12,1]]" bad)) (fail "bad date accepted")
  forM_ [("[[2024]]","2024"),("[[2024,2]]","2024-02"),("[[2024,2,29]]","2024-02-29")] $ \(parts,dt) ->
    equal "posting precision" (Right dt) (fmap (\(_,d,_,_) -> d) $ biorxivFields $ alter "[[2026,12,1]]" parts)
  forM_ [alter "[\"<i>De novo</i>\\n   variants\"]" "[]", alter "{\"name\":\"Million Veteran Program\"}" "{}",
         crossrefResponse ""] $ \bad ->
    unless (either (const True) (const False) (biorxivFields bad)) (fail "incomplete preprint accepted")
  let identified = alter "\"posted\"" "\"DOI\":\"10.1101/013896\",\"posted\""
  unless (either (const True) (const False) (checkedFields (Just "10.1101/123456") identified)) (fail "wrong paper accepted")
  unless (either (const False) (const True) (checkedFields (Just "10.1101/013896") identified)) (fail "correct paper rejected")
  equal "self closing figure" "<jats:p>Before</jats:p><jats:p>After</jats:p>"
    (jatsAbstract "<jats:p>Before</jats:p><jats:fig id=\"f1\"/><jats:p>After</jats:p>")
  equal "similarly named element" "A caption" (jatsAbstract "<jats:fig-caption>A caption</jats:fig-caption>")
  equal "BioRxiv: Crossref response"
        (Right ("<i>De novo</i> variants", "2026-12-01", "George A. Schaible, Gitta Szabó, Million Veteran Program"
               , "<jats:p>Of <jats:italic>Candidatus</jats:italic> Thiovulum (<jats:italic>p</jats:italic>=3×10<jats:sup>−25</jats:sup>) cells [formula].</jats:p> <jats:sec> <jats:p><jats:bold>Summary line</jats:bold>: It swims.</jats:p> </jats:sec>"))
        (biorxivFields $ crossrefResponse "<jats:title>A\\n <jats:sc>bstract</jats:sc>\\n </jats:title>\\n  <jats:p>\\n  Of\\n  <jats:italic>Candidatus</jats:italic>\\n  Thiovulum (\\n  <jats:italic>p</jats:italic>=3×10\\n  <jats:sup>−25</jats:sup>\\n  ) cells <jats:inline-formula> <jats:inline-graphic/> </jats:inline-formula>\\n .\\n </jats:p>\\n <jats:sec>\\n <jats:title>Summary line</jats:title>\\n <jats:p>It <jats:ext-link xlink:href=\\\"https://example.com\\\">swims</jats:ext-link>.</jats:p>\\n </jats:sec>\\n <jats:title>Graphical Abstract</jats:title> <jats:p> <jats:fig id=\\\"f\\\"> <jats:graphic/> </jats:fig> </jats:p>")
  forM_ ["", "Resource not found.", "error code: 1015", "{\"status\":\"ok\",\"message\":{}}"] $ \bad ->
    unless (either (const True) (const False) (biorxivFields (BL.fromStrict (TE.encodeUtf8 bad)))) $ error ("FAIL: BioRxiv: accepted the error response " ++ show bad)

  -- 4. the decoder which every scraper's subprocess output goes through: as the old `T.pack . U.toString` on valid UTF-8
  --    (including a multi-byte character & NUL); malformed bytes are replaced, never fatal
  forM_ ["", "plain", "naïve café — 日本語 🙂", "line 1\nline 2\r\n", "nul\0byte"] $ \text -> do
    let bytes = BL.fromStrict (TE.encodeUtf8 text)
    equal ("decoding round-trips " ++ show text) text (outputText bytes)
    equal ("decoding agrees with the String decoder on " ++ show text) (T.pack (U.toString bytes)) (outputText bytes)
  forM_ [[0xFF], [0x61, 0xC3], [0xE6, 0x97], [0x61, 0x80, 0x62], [0xC3, 0x28], [0xF0, 0x9F, 0x99]] $ \malformed -> do
    let decoded = outputText (BL.pack malformed)
    unless (T.any (== '\xFFFD') decoded && T.all (\c -> c == '\xFFFD' || c < '\x80') decoded) $
      error ("FAIL: malformed bytes " ++ show malformed ++ " decoded to " ++ show decoded)

crossrefResponse :: T.Text -> BL.ByteString
crossrefResponse abstract = BL.fromStrict $ TE.encodeUtf8 $
  "{\"status\":\"ok\",\"message\":{\"title\":[\"<i>De novo</i>\\n   variants\"],\"posted\":{\"date-parts\":[[2026,12,1]]}," <>
  "\"author\":[{\"given\":\"George A.\",\"family\":\"Schaible\",\"sequence\":\"first\"},{\"given\":\"Gitta\",\"family\":\"Szabó\"},{\"name\":\"Million Veteran Program\"}]," <>
  "\"abstract\":\"" <> abstract <> "\"}}"

-- The previous implementation, on `String` tags.
referenceAPI :: T.Text -> Fields
referenceAPI response = referenceFields $ fst $ element "entry" $ parseTags $ T.unpack response

referencePage :: T.Text -> Maybe Fields
referencePage page =
  let soup = parseTags (T.unpack page)
      meta n = [v | TagOpen "meta" attrs <- soup, lookup "name" attrs == Just ("citation_" ++ n), Just v <- [lookup "content" attrs]]
      value = concat . meta
      wrap n ts = TagOpen n [] : ts ++ [TagClose n]
      field n v = wrap n [TagText v]
      author s = case break (==',') s of
                   (surname, ',':given) -> dropWhile (==' ') given ++ " " ++ surname
                   _ -> s
      entry = wrap "entry" $ field "title" (value "title") ++ concatMap (wrap "author" . field "name" . author) (meta "author") ++
                             field "published" (replaceSlash $ value "date") ++ field "arxiv:doi" (value "doi") ++ field "summary" (value "abstract")
      replaceSlash = map (\c -> if c == '/' then '-' else c)
  in if any (null . value) ["title","author","date","abstract"] then Nothing
     else Just $ referenceFields $ fst $ element "entry" $ parseTags (renderTags entry) -- (rendered, & parsed again by the caller)

referenceFields :: [Tag String] -> Fields
referenceFields tags = (field "title", map T.pack (getAuthorNames tags), field "published", field "arxiv:doi", field "summary")
  where field name = T.pack $ findTxt $ fst $ element name tags

findTxt :: [Tag String] -> String
findTxt [] = ""
findTxt (t:ts) = case t of
                   TagText x -> x
                   _         -> findTxt ts

getAuthorNames :: [Tag String] -> [String]
getAuthorNames = mergeFragments . go
  where mergeFragments :: [String] -> [String]
        mergeFragments (a@(' ':_):b@(' ':_):rest) = (dropWhile (==' ') a ++ " " ++ dropWhile (==' ') b) : mergeFragments rest
        mergeFragments (a:rest) = a : mergeFragments rest
        mergeFragments []       = []
        go s = case element "author" s of
                 ([],[]) -> []
                 (a,[])  -> [getString "name" a]
                 (a,r)   ->  getString "name" a : go r
        getString :: String -> [Tag String] -> String
        getString n soup = let (i,_) = element n soup
                      in if null i then "" else findTxt i

element :: String -> [Tag String] -> ([Tag String], [Tag String])
element _  []     = ([],[])
element nm (t:ts) | isTagOpenName nm t = let (r,rs) = closeEl 0 ts
                                          in (t:r,rs)
                  | otherwise          = element nm ts
  where closeEl :: Int -> [Tag String] -> ([Tag String], [Tag String])
        closeEl _ [] = ([],[])
        closeEl i (x:xs) = go i (isTagCloseName nm x) x xs
        go i b x xs | b && i == 0        = ([x],xs)
                    | b && i >  0        = let (r,rs) = closeEl (i-1) xs
                                            in (x:r,rs)
                    | isTagOpenName nm x = let (r,rs) = closeEl (i+1) xs
                                            in (x:r,rs)
                    | otherwise          = let (r,rs) = closeEl i     xs
                                            in (x:r,rs)
