{-# LANGUAGE OverloadedStrings #-}
-- The scrapers' parsing, on saved responses (no network). Arxiv: the fields of an API `<entry>`, and of the entry
-- rebuilt from an abstract page's `citation_*` tags when the API fails. Each is compared with the previous
-- `String` implementation, kept here as the reference (it parsed the response twice, and rendered the rebuilt
-- entry to bytes only to parse it again).
module Main (main) where

import Control.Monad (forM_, unless)
import Data.List (intercalate)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.UTF8 as U (toString)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Text.HTML.TagSoup (Tag(..), isTagCloseName, isTagOpenName, parseTags, renderTags)

import Annotation.Arxiv (arxivEntry, arxivEntryFromAbstractPage, arxivFields)
import Annotation.Biorxiv (biorxivFields)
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
  forM_ responses $ \response ->
    equal ("API fields, against the String reference, of:\n" ++ T.unpack response) (referenceAPI response) (arxivFields (arxivEntry response))
  equal "API: plain fields"
        ("Attention Is All You Need", ["Ashish Vaswani", "Noam Shazeer"], "2017-06-12T17:57:34Z", "10.48550/arXiv.1706.03762", "Short.")
        (arxivFields (arxivEntry (apiResponse ["Ashish Vaswani", "Noam Shazeer"] "Attention Is All You Need" "10.48550/arXiv.1706.03762" "Short.")))
  equal "API: split author fragments are rejoined; entities are decoded"
        ("Tom & Jerry: a\n  wrapped title <with> entities", ["Jiyang Gao", "Zijian Guo", "Zhen Li"], "2017-06-12T17:57:34Z", "", "Short.")
        (arxivFields (arxivEntry (apiResponse ["Jiyang Gao", " Zijian", " Guo", "Zhen Li"] "Tom &amp; Jerry: a\n  wrapped title &lt;with&gt; entities" "" "Short.")))
  equal "API: an error page has no entry" [] (arxivEntry "<html><body><h1>503 Service Unavailable</h1></body></html>")
  equal "API: a feed without an entry has none" [] (arxivEntry "<feed><title>ArXiv Query</title><opensearch:totalResults>0</opensearch:totalResults></feed>")

  -- 2. the abstract page (fallback)
  let pages = [ abstractPage a t date d s | t <- ["Attention Is All You Need", "Tom &amp; Jerry &lt;3 &quot;Maths&quot;", ""]
                                          , a <- [["Vaswani, Ashish", "Shazeer, Noam"], ["Guo, Zijian (James)", "Plato", "van der Berg,  Jan"], ["O&#39;Brien, Ann"], []]
                                          , date <- ["2017/06/12", ""], d <- ["", "10.48550/arXiv.1706.03762"]
                                          , s <- ["The dominant models…\n  second line &amp; more, with x &lt; y.", "  padded  ", ""] ]
  forM_ pages $ \page ->
    equal ("abstract-page fields, against the String reference, of:\n" ++ T.unpack page) (referencePage page) (arxivFields <$> arxivEntryFromAbstractPage page)
  equal "abstract page: surname-first authors are turned around; the date is hyphenated"
        (Just ("Attention Is All You Need", ["Ashish Vaswani", "Noam Shazeer"], "2017-06-12", "", "An abstract."))
        (arxivFields <$> arxivEntryFromAbstractPage (abstractPage ["Vaswani, Ashish", "Shazeer, Noam"] "Attention Is All You Need" "2017/06/12" "" "An abstract."))
  equal "abstract page: a missing mandatory field is a failure" Nothing
        (arxivFields <$> arxivEntryFromAbstractPage (abstractPage ["Vaswani, Ashish"] "Attention Is All You Need" "" "" "An abstract."))

  -- 3. BioRxiv/medRxiv `<meta>` tags, against the previous `String` extraction
  let biorxivPages = [ biorxivPage t date d as citation dc | t <- ["A genome-wide study &amp; more", "Ünïcödé — title", ""], date <- ["2019-11-28", ""], d <- ["10.1101/2019.12.11.123456", ""]
                                                           , as <- [["Jane Q. Doe", "José Ñandú"], ["Solo Author", ""], []]
                                                           , citation <- ["<h3>ABSTRACT</h3>\n<p>The vast majority of mutations&hellip; \8220singletons\8221 &lt; 1%.</p>", ""]
                                                           , dc <- ["A plain description, with x &gt; y.", ""] ]
  forM_ biorxivPages $ \page ->
    equal ("BioRxiv fields, against the String reference, of:\n" ++ T.unpack page) (referenceBiorxiv page) (biorxivFields (filter (isTagOpenName "meta") (parseTags page)))
  equal "BioRxiv: plain fields; the citation abstract is preferred"
        ("A genome-wide study & more", "2019-11-28", "10.1101/2019.12.11.123456", "Jane Q. Doe, José Ñandú", "<p>Cited.</p>", "<p>Cited.</p>")
        (biorxivFields (filter (isTagOpenName "meta") (parseTags (biorxivPage "A genome-wide study &amp; more" "2019-11-28" "10.1101/2019.12.11.123456" ["Jane Q. Doe", "José Ñandú"] "<p>Cited.</p>" "Described."))))
  equal "BioRxiv: without a citation abstract, the description is used"
        ("T", "2019-11-28", "", "Solo Author", "", "Described.")
        (biorxivFields (filter (isTagOpenName "meta") (parseTags (biorxivPage "T" "2019-11-28" "" ["Solo Author", ""] "" "Described."))))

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

-- A BioRxiv page's head: every `<meta>` has ≥2 attributes (the extraction reads the 2nd, & for the citation abstract the 3rd).
biorxivPage :: T.Text -> T.Text -> T.Text -> [T.Text] -> T.Text -> T.Text -> T.Text
biorxivPage title date doi authors citation description = T.unlines $
  [ "<!DOCTYPE html><html><head>"
  , "<meta charset=\"utf-8\" content=\"text/html\" />"
  , "<meta name=\"DC.Title\" content=\"" <> title <> "\" />"
  , "<meta name=\"DC.Date\" content=\"" <> date <> "\" />"
  , "<meta name=\"citation_doi\" content=\"" <> doi <> "\" />" ] ++
  [ "<meta name=\"DC.Contributor\" content=\"" <> a <> "\" />" | a <- authors ] ++
  [ "<meta name=\"citation_abstract\" lang=\"en\" content=\"" <> T.replace "<" "&lt;" (T.replace ">" "&gt;" citation) <> "\" />" | not (T.null citation) ] ++
  [ "<meta name=\"DC.Description\" content=\"" <> description <> "\" />"
  , "<title>" <> title <> "</title></head><body><p>text</p></body></html>" ]

referenceBiorxiv :: T.Text -> (T.Text, T.Text, T.Text, T.Text, T.Text, T.Text)
referenceBiorxiv page =
  let metas = filter (isTagOpenName "meta") (parseTags (T.unpack page))
      title = T.pack $ concat $ parseMetadataTagsoup "DC.Title" metas
      date = T.pack $ concat $ parseMetadataTagsoup "DC.Date" metas
      doi = T.pack $ concat $ parseMetadataTagsoup "citation_doi" metas
      author = T.pack $ intercalate ", " $ filter (/="") $ parseMetadataTagsoup "DC.Contributor" metas
      abstractRaw = concat $ parseMetadataTagsoupSecond "citation_abstract" metas
      abstractRaw' = if not (null abstractRaw) then abstractRaw else concat $ parseMetadataTagsoup "DC.Description" metas
  in (title, date, doi, author, T.pack abstractRaw, T.pack abstractRaw')
  where
    parseMetadataTagsoup, parseMetadataTagsoupSecond :: String -> [Tag String] -> [String]
    parseMetadataTagsoup key = map (safeKeyList key)
    parseMetadataTagsoupSecond key = map (safeKeyList2 key)
    safeKeyList :: String -> Tag String -> String
    safeKeyList key' (TagOpen _ (a:b)) = if snd a == key' then snd $ head b else ""
    safeKeyList key' x = error $ "safeKeyList: " ++ show x ++ " : " ++ show key'
    safeKeyList2 key'' (TagOpen _ (a:b)) =  if snd a == key'' then snd $ b!!1 else ""
    safeKeyList2 key'' x = error $ "safeKeyList2: " ++ show x ++ " : " ++ show key''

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
