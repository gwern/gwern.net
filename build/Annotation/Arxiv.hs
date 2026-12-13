{-# LANGUAGE OverloadedStrings #-}
module Annotation.Arxiv (arxiv, processArxivAbstract) where

import Control.Concurrent (threadDelay)
import Data.List (intercalate)
import qualified Data.Text as T
import Data.FileStore.Utils (runShellCommand)
import qualified Data.ByteString.Lazy.UTF8 as U (fromString, toString, ByteString) -- TODO: why doesn't using U.toString fix the Unicode problems?
import Text.Show.Pretty (ppShow)
import System.Exit (ExitCode(ExitFailure, ExitSuccess))
import Text.Pandoc (readerExtensions, writerWrapText, writerHTMLMathMethod, HTMLMathMethod(MathJax),
                    defaultMathJaxURL, def, readLaTeX, writeHtml5String, WrapOption(WrapNone), runPure, pandocExtensions)
import Text.Pandoc.Walk (walk)
import Text.HTML.TagSoup (isTagCloseName, isTagOpenName, parseTags, renderTags, Tag(TagText, TagOpen, TagClose))
import System.IO.Unsafe (unsafePerformIO)

import LinkMetadataTypes (Failure(..), Metadata, MetadataItem, Path)
import Metadata.Format (checkURL, cleanAbstractsHTML, processDOI, trimTitle, processDOIArxiv)
import Metadata.Author (cleanAuthors)
import Utils (printRed, printGreen, replace, safeHtmlWriterOptions, replaceMany, sedMany, inlineMath2Text, delete, deleteMany)
import Paragraph (processParagraphizer)
import qualified Config.Misc as C -- (cd)

arxiv :: Metadata -> Path -> IO (Either Failure (Path, MetadataItem))
arxiv md url = do -- Arxiv direct PDF links are deprecated but sometimes sneak through or are deliberate section/page links
               let url' = T.replace "https://www.arxiv.org" "https://arxiv.org" $ T.replace "http://" "https://" url
               (status,bs, arxivid) <- arxivDownload url'
               case status of
                 ExitFailure _ -> printRed ("Error: curl API call failed on Arxiv ID: " ++ arxivid ++ "; Result: " ++ show bs) >> return (Left Temporary)
                 _ -> do printGreen "Processing Arxiv metadata…"
                         let (tags,_) = element "entry" $ parseTags $ U.toString bs
                         -- compile the title string because it may include math (usually a superscript, like "S$^2$-MLP: Spatial-Shift MLP Architecture for Vision" or "RL$^2$" etc.)
                         C.cd -- ensure we are in the right place to enable calling `latex2unicode.py`
                         let title = delete "<p>" $ delete "</p>" $ cleanAbstractsHTML $ processArxivAbstract $ trimTitle $ T.pack $ findTxt $ fst $ element "title" tags
                         let authors = cleanAuthors $ T.pack $ intercalate ", " $ getAuthorNames tags
                         let published = T.pack $ take 10 $ findTxt $ fst $ element "published" tags -- "2017-12-01T17:13:14Z" → "2017-12-01"
                         -- NOTE: Arxiv used to not provide its own DOIs; that changed in 2022: <https://blog.arxiv.org/2022/02/17/new-arxiv-articles-are-now-automatically-assigned-dois/>; so look for DOI and if not set, try to construct it automatically using their schema `10.48550/arXiv.2202.01037`
                         let doiTmp = T.pack $ findTxt $ fst $ element "arxiv:doi" tags
                         let doi = [("doi", if T.null doiTmp then processDOIArxiv url' else processDOI doiTmp)]
                         abst <- processParagraphizer md url' $ cleanAbstractsHTML $ cleanAbstractsHTML $ processArxivAbstract $ T.pack $ findTxt $ fst $ element "summary" tags
                         let ts = [] :: [T.Text] -- TODO: replace with ML call to infer tags
                         -- the API sometimes lags the website, and a valid Arxiv URL may not yet have obtainable abstracts, so it's a temporary failure:
                         if abst=="" || authors=="arXiv api core" || title=="Error" then
                           do printRed "Error: Arxiv parsing failed!"
                              printGreen ("Error details: failure on Arxiv URL "++ T.unpack url' ++"; Arxiv ID: " ++ arxivid ++ "; raw response: " ++ show bs ++ "; parsed data: " ++ show [T.pack (show tags), title, authors, published, doiTmp, T.pack (show doi), abst, T.pack (show ts)])
                              return (Left Temporary)
                           else return $ Right (url', (title,authors,published,"",doi,ts,abst))

arxivDownload :: Path -> IO (ExitCode, U.ByteString, String)
arxivDownload url = do
               checkURL url
               let arxivid = T.unpack $ T.takeWhile (/='#') $ if "/pdf/" `T.isInfixOf` url && ".pdf" `T.isSuffixOf` url
                                 then deleteMany ["https://arxiv.org/pdf/", ".pdf"] url
                                 else delete "https://arxiv.org/abs/" url
               -- <https://info.arxiv.org/help/api/user-manual.html#_query_interface>
               (a,c) <- fetch $ "https://export.arxiv.org/api/query?id_list=" ++ arxivid
               if a == ExitSuccess && not (null $ fst $ element "entry" $ parseTags $ U.toString c)
                 then return (a,c,arxivid)
                 else do
                   printRed ("Arxiv API failed; trying abstract page: " ++ arxivid ++ "; " ++ take 200 (U.toString c))
                   threadDelay 3000000
                   (b,page) <- fetch $ "https://export.arxiv.org/abs/" ++ arxivid
                   let soup = parseTags $ U.toString page
                       meta n = [v | TagOpen "meta" attrs <- soup,
                                     lookup "name" attrs == Just ("citation_" ++ n),
                                     Just v <- [lookup "content" attrs]]
                       value = concat . meta
                       wrap n ts = TagOpen n [] : ts ++ [TagClose n]
                       field n v = wrap n [TagText v]
                       author s = case break (==',') s of
                                    (surname, ',':given) -> dropWhile (==' ') given ++ " " ++ surname
                                    _ -> s
                       entry = wrap "entry" $
                           field "title" (value "title") ++
                           concatMap (wrap "author" . field "name" . author) (meta "author") ++
                           field "published" (replace "/" "-" $ value "date") ++
                           field "arxiv:doi" (value "doi") ++
                           field "summary" (value "abstract")
                   if b /= ExitSuccess then return (b,page,arxivid)
                     else if any (null . value) ["title","author","date","abstract"]
                       then return (ExitFailure 1,page,arxivid)
                       else return (b,U.fromString $ renderTags entry,arxivid)
  where
    fetch u = do
      (status,err,body) <- runShellCommand "./" Nothing "curl"
          ["--location","--silent","--show-error","--fail","--connect-timeout","10","--max-time","30",
           "--user-agent","gwern+arxivscraping@gwern.net",u]
      return (status, if status == ExitSuccess then body else err)

-- NOTE: we inline Tagsoup convenience code from Network.Api.Arxiv (<https://hackage.haskell.org/package/arxiv-0.0.1/docs/src/Network-Api-Arxiv.html>); because that library is unmaintained & silently corrupts data (<https://github.com/toschoo/Haskell-Libs/issues/1>), we keep the necessary code close at hand so at least we can easily patch it when errors come up
-- Get the content of a 'TagText'
findTxt :: [Tag String] -> String
findTxt [] = ""
findTxt (t:ts) = case t of
                   TagText x -> x
                   _         -> findTxt ts
-- The Arxiv API mangles bylines with parenthesized nicknames: "Zijian (James) Guo" is returned as 2 separate
-- `<author>` entries, " Zijian" & " Guo" (the nickname is dropped), which would yield 2 bogus single-word 'authors'.
-- The fragments are recognizable by their leading whitespace (real names have none), so we rejoin adjacent ones:
-- > mergeFragments ["Jiyang Gao"," Zijian"," Guo","Zhen Li"] → ["Jiyang Gao","Zijian Guo","Zhen Li"]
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

-- Arxiv makes multi-paragraph abstracts hard because the 'HTML' is actually LaTeX, so we need to special Pandoc preprocessing (for paragraph breaks, among other issues):
processArxivAbstract :: T.Text -> T.Text
processArxivAbstract a = let cleaned = runPure $ do
                                     -- if we don't escape dollar signs, it breaks abstracts with dollar amounts like "a $700 GPU"; crude heuristic, if only 1 '$', then it's not being used for LaTeX math (eg. in <https://arxiv.org/abs/2108.05818#tencent>)
                                     -- TODO: the heuristic misses abstracts with ≥2 dollar amounts ("a $700 GPU and a $1,000 CPU"): Pandoc pairs the two '$' and the prose between them ("700 GPU and a ") becomes inline math, which `inlineMath2Text` sends to `latex2unicode.py`; that now repeats non-math input verbatim (whitespace included), so the prose comes out typeset as a math span with both '$' gone. Deciding which '$' are currency needs care, as real math can start with a digit (`$10 \times 5$`).
                                    let dollarSignsN = T.length $ T.filter (=='$') a
                                    let tex = sedMany C.arxivAbstractRegexps $
                                              replaceMany C.arxivAbstractFixedRewrites
                                                          $ (if dollarSignsN == 1 then replaceMany [("$", "\\$")] else id) a

                                    pandoc <- readLaTeX def{ readerExtensions = pandocExtensions } tex
                                      -- NOTE: an Arxiv API abstract can have any of '%', '\%', or '$\%$' in it. All of these are dangerous and potentially breaking downstream LaTeX parsers.

                                    writeHtml5String safeHtmlWriterOptions{writerWrapText=WrapNone, writerHTMLMathMethod = MathJax defaultMathJaxURL} $ walk (unsafePerformIO . inlineMath2Text) pandoc
              in case cleaned of
                 Left e -> error $ " : " ++ ppShow e ++ " : " ++ T.unpack a
                 Right output -> cleanAbstractsHTML $ replaceMany C.cleanArxivAbstracts output
