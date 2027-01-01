{-# LANGUAGE LambdaCase, OverloadedStrings #-}
module Paragraph (htmlComments, paragraphized, processParagraphizer, unwrapInlineLists, warnParagraphizeGTX) where

import Control.Concurrent (forkIO)
import Control.Monad (unless, void)
import qualified Data.Map as M (member)
import qualified Data.Text as T (append, breakOn, breakOnAll, compareLength, drop, intercalate, isInfixOf, replace, Text)
import System.Exit (ExitCode(ExitFailure))

import Text.Pandoc (def, readerExtensions, readMarkdown, runPure, writeHtml5String, Block(OrderedList, Para, Plain), Inline(Space, Str),
                    ListNumberDelim(OneParen, TwoParens), Pandoc)
import Text.Pandoc.Walk (query, walk)

import Count (naturalLimit)
import GTX (readGTXFast)
import LinkMetadataTypes (hasAbstract, lintOverridden, visibleAbstract, Metadata)
import Metadata.Format (cleanAbstractsHTML)
import Metadata.LinkKey (toKey)
import Path (pathText)
import Query (extractURLs)
import Utils (anyInfixT, delete, errorT, isLocal, logError, logWarning, markdownExtensions, outputText, runShell, runShellEnv, safeHtmlWriterOptions, showT,
              toMarkdownFromHTML, trim, tshow, tshowPretty, visibleText, Topic(Prose, System))

import qualified Config.Misc as CD (cd)
import qualified Config.Paragraph as C (minLength)

-- For a single long paragraph, call paragraphizer.py using its configured LLM.
-- Convert HTML to Markdown before the call, then parse the returned Markdown.
processParagraphizer :: Metadata -> T.Text -> IO T.Text
processParagraphizer _ "" = return ""
processParagraphizer md a =
      if tooShort a || paragraphized a then return a
      else do let a' = delete "<p>" $ delete "</p>" $ visibleAbstract a -- the LLM & Pandoc would drop or garble comments
              let a'' = trim $ T.replace "\160" " " $ toMarkdownFromHTML a'
              CD.cd
              (status,_,mb) <- runShell "python3" ["static/build/paragraphizer.py", a'']
              case status of
                ExitFailure err -> logError System "processParagraphizer" "paragraphizer.py failed" [showT a, "exit " <> tshow err, showT (outputText mb)] >> return a
                _ -> do let a''' = trim $ outputText mb
                        if a''' == "" then return a else
                         do let clean = runPure $ do
                                  pandoc <- unwrapInlineLists <$> readMarkdown def{readerExtensions=markdownExtensions} a'''
                                  html <- writeHtml5String safeHtmlWriterOptions pandoc
                                  return (html, pandoc)
                            case clean of
                              Left e -> errorT $ tshowPretty e <> " : " <> a <> " : " <> a'' <> " : " <> a'''
                              Right (output,document) -> do checkURLs md document
                                                            return (T.intercalate "\n" (cleanAbstractsHTML output : htmlComments a))

-- Too short to be worth splitting. (Shared with the lint, which must not flag what the paragraphizer would refuse to split, eg. short excerpts.)
tooShort :: T.Text -> Bool
tooShort a = T.compareLength (visibleText a) (naturalLimit C.minLength) == LT

-- All the HTML comments in an abstract (eg. TODOs), to restore after a rewrite which drops them.
htmlComments :: T.Text -> [T.Text]
htmlComments t = case T.breakOn "<!--" t of
  (_, "")   -> []
  (_, rest) -> let (comment, after) = T.breakOn "-->" rest in (comment `T.append` "-->") : htmlComments (T.drop 3 after)

-- A paragraph which happens to begin with an inline enumeration, "(1) foo, (2) bar, and (3) baz", is parsed by Pandoc
-- (`fancy_lists`) as an ordered list of 1 item, "foo, (2) bar, and (3) baz". The paragraphizer creates such paragraphs by
-- breaking lines before "(1)". Turn those back into paragraphs, but keep real lists, with every marker on its own line.
-- (Not fixed by disabling `fancy_lists`, which would lose those. '1.' lists are always intentional, so are left alone.)
unwrapInlineLists :: Pandoc -> Pandoc
unwrapInlineLists = walk (concatMap unwrap)
  where
    unwrap :: Block -> [Block]
    unwrap (OrderedList (start, _, delim) items)
      | delim `elem` [OneParen, TwoParens] && (length items == 1 || any (\(n, item) -> lastMarker n item /= n) numbered) = concatMap paragraph numbered
      where numbered = number start items
    unwrap block = [block]
    marker :: Int -> T.Text
    marker n = "(" <> tshow n <> ")"
    -- Pandoc discards the original numbers, so an item which swallowed "(2)" is followed by item 3, not 2:
    number :: Int -> [[Block]] -> [(Int, [Block])]
    number _ []           = []
    number n (item:items) = (n, item) : number (1 + lastMarker n item) items
    lastMarker :: Int -> [Block] -> Int
    lastMarker n item | or (query (\case { Str t -> [marker (n+1) `T.isInfixOf` t]; _ -> [] }) item) = lastMarker (n+1) item
                      | otherwise = n
    paragraph :: (Int, [Block]) -> [Block]
    paragraph (n, Para  inlines : rest) = Para (Str (marker n) : Space : inlines) : rest
    paragraph (n, Plain inlines : rest) = Para (Str (marker n) : Space : inlines) : rest
    paragraph (n, blocks)               = Para [Str (marker n)] : blocks

-- Open unfamiliar external URLs generated by the paragraphizer for manual checking.
checkURLs :: Metadata -> Pandoc -> IO ()
checkURLs md p = let urls = filter (\u -> not (isLocal u || M.member (toKey u) md)) $ extractURLs p in
                   mapM_ (\u -> forkIO $ void $ runShellEnv (Just [("DISPLAY", ":0")]) "chromium" [u]) urls

-- Is an annotation (HTML or Markdown) already If the input has more than one <p>, or if there is one or more double-newlines, that means this input is already multiple-paragraphs
-- and we will skip trying to break it up further. Comments do not count: a hidden '<p>' is not a paragraph.
paragraphized :: T.Text -> Bool
paragraphized abstract = lintOverridden "paragraphs" abstract ||
                  paragraphsMarkdown a || blockElements a || length (paragraphsHtml a) > 1
 where
   a = visibleAbstract abstract
   -- double newlines are only in Markdown strings, and split paragraphs:
   paragraphsMarkdown :: T.Text -> Bool
   paragraphsMarkdown b = "\n\n" `T.isInfixOf` b
   blockElements :: T.Text -> Bool
   -- full-blown lists or blockquotes also imply it's fully-formatted
   blockElements b = anyInfixT b ["<ul>", "<ul ", "<ol>", "<ol ", "<blockquote>", "<pre>", "<pre ", "<figure>", "<table>", "<div class=", "<br>"]
   -- annotations are wrapped in a '<p>...</p>' pair, unless they start with another block element; if there are two or more '<p>', then, there are at least two paragraphs (because it must be '<p>...</p> ... <p>...</p>') and it counts as being paragraphized.
   paragraphsHtml :: T.Text -> [(T.Text,T.Text)]
   paragraphsHtml = T.breakOnAll "<p>"


-- read a GTX database and look for annotations that need to be paragraphized.
warnParagraphizeGTX :: FilePath -> IO ()
warnParagraphizeGTX path = do CD.cd
                              gtx <- readGTXFast path
                              let unparagraphized = filter (\(_,(_,_,_,_,_,_,abst)) -> hasAbstract abst && not (tooShort abst || paragraphized abst)) gtx
                              unless (null unparagraphized) $ logWarning Prose "warnParagraphizeGTX" "annotations which need paragraph breaks (or, if there is no good place for one, a comment `<!-- NOTE: lint override: paragraphs, REASON -->`)" (map (showT . pathText . fst) unparagraphized)
