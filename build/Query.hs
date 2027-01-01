{- Query.hs: utility module for extracting links from Pandoc documents.
Author: Gwern Branwen
Date: 2021-12-14
When:  Time-stamp: "2025-01-09 12:36:43 gwern"
License: CC-0
-}

{-# LANGUAGE OverloadedStrings #-}
module Query (extractAnnotationLinks, extractImages, extractLinkIDsWith, extractLinks, extractURL, extractURLs, extractURLsAndAnchorTooltips,
              parseMarkdownOrHTML, AnnotationLink(annotationTarget, AnnotationLink)) where

import Data.Maybe (fromMaybe)
import qualified Data.Text as T (drop, head, init, last, Text)

import Text.Pandoc (def, nullMeta, pandocExtensions, queryWith, readerExtensions, readHtml, readMarkdown, runPure, Inline(Image, Link), Pandoc(..))

import Inflation (isInflationURL)
import Interwiki (convertInterwikiLinks)
import Path (parsePath, Path)
import Utils (inlinesToText, markdownExtensions)

parseMarkdownOrHTML :: Bool -> T.Text -> Pandoc
parseMarkdownOrHTML mdp txt = let parsedEither = if mdp then runPure $ readMarkdown def{readerExtensions=markdownExtensions} txt
                                         else runPure $ readHtml def{readerExtensions = pandocExtensions } txt
                   in case parsedEither of
                              Left e    -> error $ "Query.parseMarkdownOrHTML: Failed to parse document: " ++ show mdp ++ show txt ++ show e
                              Right doc -> doc

-- | Parse one Text string as a Pandoc Markdown (True) or HTML (False) document and return its URLs (as Strings). Note: this can return duplicates.
extractLinks :: Bool -> T.Text -> [T.Text]
extractLinks = extractLinksWith (const True)

-- | takes a filter function (to ignore & take all links, just `(const True)` it); boolean option: True: Markdown; False: must be HTML
extractLinksWith :: (Inline -> Bool) -> Bool -> T.Text -> [T.Text]
extractLinksWith rule md txt = extractURLsWith rule $ parseMarkdownOrHTML md txt

extractURLsWith :: (Inline -> Bool) -> Pandoc -> [T.Text]
extractURLsWith rule = queryWith (map (\(url,_,_) -> url) . extractURLWith rule) . convertInterwikiLinks

-- | Read 1 Pandoc AST and return its URLs as Strings
extractURLs :: Pandoc -> [T.Text]
extractURLs = extractURLsWith (const True)

extractURLWith :: (Inline -> Bool) -> Inline -> [(T.Text,T.Text,T.Text)]
extractURLWith _ x@(Link _ _ ("", _)) = error $ "Query.extractURLWith: invalid link: " ++ show x
extractURLWith rule x@(Link _ anchorText (url, tooltip))
    | url == "" || isInflationURL url = []
    | rule x = [(url, inlinesToText anchorText, tooltip)]
    | otherwise = []
extractURLWith _ _ = []

-- Note: does not count images; for that, see `extractImages`
extractLinkIDsWith :: (Inline -> Bool) -> T.Text  -> Pandoc -> [(T.Text, T.Text)]
extractLinkIDsWith rule _ pndc = queryWith extractIDs $ convertInterwikiLinks pndc
  where extractIDs :: Inline -> [(T.Text, T.Text)]
        extractIDs x@(Link (ident,_,_) _ (url,_)) = if rule x then [(url, ident)] else []
        extractIDs _ = []

-- extractLinkIDsWith :: (Inline -> Bool) -> T.Text  -> Pandoc -> [(T.Text, -- URL
--                                                                  T.Text) -- identifier (possibly overridden locally in this specific Pandoc AST; we do not attempt to generate IDs from metadata or URL here because that would require a 'Metadata' access)
--                                                                ]
-- extractLinkIDsWith rule _filename pndc = queryWith extractLinkIDs $ convertInterwikiLinks pndc
--   where extractLinkIDs :: Inline -> [(T.Text, T.Text)]
--         extractLinkIDs x@(Link ("",_,_)    _ (url,_)) = if not $ rule x then [] else [(url, "")]
--         extractLinkIDs x@(Link (ident,_,_) _ (url,_)) = if not $ rule x then [] else [(url, ident)]
--                                                                      -- [((T.takeWhile (/='#') $ _filename) `T.append` "#" `T.append` ident)] else []
--         extractLinkIDs _ = []

extractURL :: Inline -> [(T.Text, -- URL
                           T.Text, -- anchor text/visible content (compiled to text)
                           T.Text)] -- tooltip/title
extractURL = extractURLWith (const True)

-- | Read 1 Pandoc AST and return its URLs/anchor-text pairs;
-- if a URL has both a title and an anchor text, we return 2 pairs because both might be valid (eg.
-- `[GPT-3](https://arxiv.org/abs/2005.14165#openai "Language Models are Few-Shot Learners")`—we would like to do
-- similar-links on both the short noun 'GPT-3' and the paper title, but we can't if we arbitrarily
-- return one but not the other).
--
-- Special links: this will convert interwiki links to the full URLs, but it will leave alone any local links (it will not prefix 'https://gwern.net') or any inflation-adjusted links (currently, links starting with '$' or '₿').
extractURLsAndAnchorTooltips :: Pandoc -> [(T.Text,[T.Text])]
extractURLsAndAnchorTooltips = queryWith extractURLSquashed . convertInterwikiLinks
 where
   extractURLSquashed :: Inline -> [(T.Text,[T.Text])]
   extractURLSquashed (Link _ il (u,""))     = [(u, [cleanURL $ inlinesToText il])]
   extractURLSquashed (Link _ il (u,tooltip)) = [(u, cleanURL (inlinesToText il) : [tooltip])]
   extractURLSquashed _ = []

   -- NOTE: apparently due to nested Spans (from the smallcaps) and the RawInline issue (yet again), some link suggestions look like ">ADHD<". Very undesirable replacement targets. So we special-case clean those:
   cleanURL :: T.Text -> T.Text
   cleanURL "" = ""
   cleanURL u = if T.head u == '>' && T.last u == '<' then T.init $ T.drop 1 u else u

-- Extract 'Image' Inline elements from a Pandoc. Note, this does not extract solely <figure> images, which are Images inside their own Paragraph Block:
--
-- > $ echo -e 'baz\n\n![foo](/foo.jpg)\n\nquux' | pandoc -w native
-- > → [Para [Str "baz"]
-- >   ,Para [Image ("",[],[]) [Str "foo"] ("/foo.jpg","fig:")]
-- >   ,Para [Str "quux"]]
--
-- (That would be harder to match, and I don't use inline non-block Images much, so I can usually assume that every 'Image' is a <figure>.)
--
-- > extractImages (Pandoc nullMeta [Para [Str "baz"] ,Para [Image ("",[],[]) [Str "foo"] ("/foo.jpg","fig:")] ,Para [Str "quux"]])
-- → [Image ("",[],[]) [Str "foo"] ("/foo.jpg","fig:")]
extractImages :: Pandoc -> [Inline] -- [Image]
extractImages = queryWith extractImages'
 where extractImages' :: Inline -> [Inline]
       extractImages' x@Image{} = [x]
       extractImages' _ = []

-- TODO: image backlinks: an `extractImages` which operates like `extractLinkIDsWith`, for use in generateBacklinks so images count as links (anchored on the Figure, not the Image). See the design at `LinkMetadata.addID`.

-- Annotation uses only the destination and title of each body link.
-- Preserve the order, duplicates and original spelling for the dispatcher.
data AnnotationLink = AnnotationLink
  { annotationTarget :: Path
  , annotationTooltip :: T.Text
  } deriving (Eq, Show)

extractAnnotationLinks :: Pandoc -> [AnnotationLink]
extractAnnotationLinks (Pandoc _ blocks) = queryWith collect (Pandoc nullMeta blocks)
  where
    collect x@(Link _ _ (target, tooltip)) = [AnnotationLink url tooltip]
      where url = fromMaybe (error ("Query.extractAnnotationLinks: a link without a target: " ++ show x)) (parsePath target)
    collect _ = []
