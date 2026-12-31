{-# LANGUAGE OverloadedStrings #-}
-- lintMarkdown PAGE.md ...  (also run by sync.sh and newsletter-lint)
-- One site-dialect parse per file. Keep YAML policy in Page, domain policy in
-- sync's backlink check, and HTML/highlighting checks on the actual site output.
module Command.LintMarkdown (main) where

import Control.Monad (unless, when)
import Data.Char (isAlphaNum, isDigit)
import Data.Either (lefts)
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (mapMaybe)
import qualified Data.Text as T (all, any, drop, isInfixOf, isPrefixOf, isSuffixOf, length, lines, null, splitOn, stripPrefix, take, takeWhile, toLower, Text)
import qualified Data.Text.IO as TIO (putStrLn, readFile)
import Numeric.Natural (Natural)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)
import System.IO (hPrint, stderr)
import System.IO.Error (tryIOError)

import Text.Pandoc (def, enableExtension, getLog, nullMeta, readerExtensions, readMarkdown, runPure, writePlain, Block(CodeBlock), Extension(Ext_smart),
                    Inline(Image, Link, Note, Quoted, Str), Pandoc(..), QuoteType(DoubleQuote))
import Text.Pandoc.Logging (LogMessage(DuplicateNoteReference, NoteDefinedButNotUsed))
import Text.Pandoc.Walk (query)

import Boundary (fileT, parseURIReferenceT, tshow, uriHostT, uriPathT)
import LinkAttributes (linkAttributeWarnings)
import Metadata.Corrupt (corruptLines)
import Metadata.URLEscape (undecodable)
import URLParts (splitFragment)
import Utils (markdownExtensions)

main :: IO ()
main = do
    args <- getArgs
    let (inspect, files) = case args of
          "--link-attributes":rest -> (\(Pandoc _ blocks) -> query linkAttributeWarnings blocks, rest)
          _ -> (lint, args)
    when (null files) $ die "Usage: lintMarkdown [--link-attributes] PAGE.md ..."
    -- A bad input must not hide later files in the same sync batch.
    results <- mapM (tryIOError . check inspect) files
    let failures = lefts results
    mapM_ (hPrint stderr) failures
    unless (null failures) exitFailure

check :: (Pandoc -> [T.Text]) -> FilePath -> IO ()
check inspect file = do
    source <- TIO.readFile file
    let options = def {readerExtensions = enableExtension Ext_smart markdownExtensions}
    case runPure ((,) <$> readMarkdown options source <*> getLog) of
      Left err -> ioError (userError (file ++ ": " ++ show err))
      Right (doc, logged) -> mapM_ (TIO.putStrLn . ((fileT file <> ": ") <>)) (corrupt source ++ concatMap lostNote logged ++ inspect doc)
  where -- the source, not the parse: these are damage wherever they are, & Pandoc drops some
        corrupt source = ["line " <> tshow n <> ": corrupt characters " <> tshow bad <> " (control, bidirectional control, byte-order mark or U+FFFD: a bad paste or decoding?)"
                         | (n, bad) <- corruptLines source]

-- Pandoc drops an unreferenced note from the parse (so no check of the AST or the HTML can see that it is missing), & says so only in its log.
lostNote :: LogMessage -> [T.Text]
lostNote (NoteDefinedButNotUsed key _)     = ["dead footnote [^" <> key <> "]: defined but never referenced, so readers never see it"]
lostNote (DuplicateNoteReference key _) = ["duplicate footnote [^" <> key <> "]: defined more than once, so only one is shown"]
lostNote _ = []

lint :: Pandoc -> [T.Text]
lint (Pandoc _ blocks) =
    concat (zipWith code [1..] (query codeBlocks blocks)) ++
    concat (zipWith note [1..] (query notes blocks)) ++
    nubOrd (query inline blocks) ++
    query quotes blocks
  where
    codeBlocks (CodeBlock _ body) = [body]
    codeBlocks _ = []
    notes (Note body) = [body]
    notes _ = []
    inline (Link _ _ (url, _)) = destination url
    inline (Image _ _ (url, _)) = destination url
    -- The previous plain-text grep also matched code examples. A working
    -- redirect lives in an attribute, not a word visible to the reader.
    inline (Str word) = ["markup in prose: " <> marker
                        | marker <- ["redirect-from-id", "{,smallcaps}", "[.smallcaps}", "(!Wikipedia"],
                          marker `T.isInfixOf` word] ++
                        -- the converse of `lostNote`: a reference with no definition, or a definition which did not parse ('[^x] :')
                        ["broken footnote in prose: " <> word | "[^" `T.isInfixOf` word]
    inline _ = []

-- Straight double quotes nested in double quotes: "I said "foo" twice" parses as the quote "I said " (whose space Pandoc
-- trims), a bare 'foo', and a second quote; displayed as '“I said”foo” twice”'. The source looks fine, and it is no misspelling.
quotes :: [Inline] -> [T.Text]
quotes inlines = ["double quote closes against the next word (nested \"\"? use '' inside), before: " <> word
                 | (Quoted DoubleQuote _, Str word) <- zip inlines (drop 1 inlines), T.any isAlphaNum (T.take 1 word),
                   T.takeWhile isAlphaNum word `notElem` ["s", "es", "d", "ed", "ing"]] -- an inflected quotation: '"Z"es'

-- Report the first long line in each block, without dumping the block.
code :: Natural -> T.Text -> [T.Text]
code n body = take 1 ["code block " <> tshow n <> ", line " <> tshow i <> " (" <> tshow size <> " characters)"
                     | (i, line) <- zip [1::Natural ..] (T.lines body), let size = T.length line, size >= 110]

-- Keep the plain writer's final newline in the historical 2,400 character limit.
note :: Natural -> [Block] -> [T.Text]
note n body = case runPure (writePlain def (Pandoc nullMeta body)) of
    Left err -> [label <> " could not be rendered: " <> tshow err]
    Right text -> [label <> " (" <> tshow size <> " characters)" | let size = T.length text, size > 2400]
  where label = "footnote " <> tshow n

destination :: T.Text -> [T.Text]
destination url
    | T.null url = ["empty link destination"]
    | any (`T.isPrefixOf` url) ["/doc/genetic/", "wiki/", "/wiki/", "image/", "/image/", "images/", "/images/", "www.", "~/", "/home/gwern/"] =
        ["check link path " <> url]
    | T.isPrefixOf "//" url = ["supply a scheme for " <> url]
    | undecodable url = ["link has a stray '%' or non-UTF-8 escape, which throws an exception in the reader's browser (fix it, or localize the file): " <> url]
    | pdf && any badPage parts || "#page=page" `T.isPrefixOf` fragment =
        ["check PDF fragment " <> url]
    | local && any digits (mapMaybe (`T.stripPrefix` fragment) ["#fn", "#fnref"]) =
        ["use a stable ID for footnote link " <> url]
    | (host == Just "www.pnas.org" && "/content/" `T.isPrefixOf` path && ".abstract" `T.isSuffixOf` path) ||
      (host `elem` [Just "ncbi.nlm.nih.gov", Just "www.ncbi.nlm.nih.gov"] && "/pubmed/" `T.isPrefixOf` path) =
        ["check legacy paper URL " <> url]
    | preprint && not (any specific parts) =
        ["prefer the preprint landing page for " <> url]
    | otherwise = []
  where
    (base, fragment) = splitFragment url
    uri = parseURIReferenceT base
    host = T.toLower <$> (uri >>= uriHostT)
    path = maybe base uriPathT uri
    local = T.null base || "/" `T.isPrefixOf` base || host `elem` [Just "gwern.net", Just "www.gwern.net"]
    digits s = not (T.null s) && T.all isDigit s
    pdf = ".pdf" `T.isSuffixOf` T.toLower path || (host == Just "arxiv.org" && "/pdf/" `T.isPrefixOf` path)
    parts = T.splitOn "&" (T.drop 1 fragment)
    badPage s = case T.stripPrefix "page=" s of
      Just n -> not (digits n) || T.all (== '0') n
      Nothing -> s == "page"
    -- PDFs also have named destinations (eg. #figure.caption.2&org=nvidia).
    -- An attribution such as #org=openai by itself does not target a passage.
    specific s = maybe (not (T.null s) && not ("=" `T.isInfixOf` s)) digits (T.stripPrefix "page=" s)
    preprint = (host `elem` [Just "arxiv.org", Just "www.arxiv.org"] && "/pdf/" `T.isPrefixOf` path) ||
               (host `elem` [Just "biorxiv.org", Just "www.biorxiv.org"] && "/content/" `T.isPrefixOf` path && ".pdf" `T.isSuffixOf` path)
