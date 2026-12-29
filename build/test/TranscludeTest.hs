{-# LANGUAGE OverloadedStrings #-}
module TranscludeTest (main) where

import Control.Monad (unless)
import Data.Functor.Identity (runIdentity)
import qualified Data.Map.Strict as M (fromList, lookup)
import qualified Data.Text as T (unlines, Text)

import Text.Pandoc.Definition (nullMeta, Block(Div, Figure), Pandoc(Pandoc))
import Text.Pandoc.Walk (query)

import EssaySource (parseBody)
import Transclude (defaultOptions, transclude, Extent(Depth, Everything), Options(extent, failOnCycle, maxBytes),
                   Site(annotationOf, fragmentOf, frameOf, pageOf, Site, textOf))
import Utils (toPandoc)

parse :: [T.Text] -> Pandoc
parse = either error (\(Pandoc _ blocks) -> Pandoc nullMeta blocks) . parseBody . T.unlines

blocksOf :: Pandoc -> [Block]
blocksOf (Pandoc _ blocks) = blocks

site :: Applicative m => Site m
site = Site { pageOf       = from $ map (fmap parse) pages
            , annotationOf = from [("/sub", blocksOf $ toPandoc annotation)]
            , fragmentOf   = from [("/metadata/annotation/backlink/x.html", blocksOf $ parse ["- fragment"])]
            , textOf       = from [("/static/build/a.hs", "main = x\n")]
            , frameOf      = from [("https://example.com/", "/doc/www/example.com/a.html")] }
  where from pairs url = pure $ M.lookup url $ M.fromList pairs

annotation :: T.Text
annotation = "<p><a href='/sub' class='link-annotated'>Sub</a></p> <p><span class='author'>Smith</span></p> <p><span class='date'>2020-01-02</span></p>\
             \<blockquote><p>Abstract.</p><div class='aux-links-append'><p><a class='include' href='/metadata/annotation/backlink/x.html'>Backlinks</a></p></div></blockquote>"

pages :: [(T.Text, [T.Text])]
pages =
  [ ("/sub",   ["# A", "", "a^[note] [b](#b) [deep](#deep)", "", "## Deep {#deep}", "", "deep", "", "# B", "", "b", "", "<div id=\"box\">", "boxed", "</div>", "",
                "before [span]{#mid} after"])
  , ("/outer", ["# Outer", "", "[x](/sub#deep){.include-strict}"])
  , ("/loop",  ["# Loop", "", "[x](/loop2#loop2){.include-strict}"])
  , ("/loop2", ["# Loop2", "", "[x](/loop#loop){.include-strict}"])
  , ("/aux",   ["text", "", "# Link Bibliography {#link-bibliography-section}", "", "- x"])
  , ("/host",  ["# Self {#self}", "", "own", "", "[x](#self){.include}", "", "::: {#poem}", "a", "", "[x](#poem){.include .include-unwrap}", ":::"]) ]

type Result = Either [[T.Text]] (Pandoc, [T.Text])

run :: Options -> [T.Text] -> Result
run options = runIdentity . transclude options site "/host" . parse

-- Expanding the first page must equal the second, with exactly these messages.
check :: Options -> String -> [T.Text] -> [T.Text] -> [T.Text] -> IO ()
check options name source expected messages =
  equal name (run options source) $ Right (parse expected, messages)

equal :: String -> Result -> Result -> IO ()
equal name got want = unless (got == want) $ fail $ name ++ ": got " ++ show got ++ "; wanted " ++ show want

main :: IO ()
main = do
  let include url = "[x](" <> url <> "){.include-strict}"
      strict = check defaultOptions
      lazy = check defaultOptions { extent = Depth 1 }
      left source reason = strict (show reason) [source] [source] [reason]
      deep = ["## Deep {#deep}", "", "deep"]
      box = ["<div id=\"box\">", "boxed", "</div>"]

  -- Where & how to insert:
  strict "section, with footnote & qualified link; demoted" ["# Host", "", include "/sub#a", "", "# Next"]
    ["# Host", "", "## A {#a}", "", "a^[note] [b](/sub#b) [deep](#deep)", "", "### Deep {#deep}", "", "deep", "", "# Next"] ["expanded /sub#a"]
  strict "contents only" ["# Host", "", "[x](/sub#a){.include-strict .include-content-no-header}", "", "# Next"]
    ["# Host", "", "a^[note] [b](/sub#b) [deep](#deep)", "", "## Deep {#deep}", "", "deep", "", "# Next"] ["expanded /sub#a"]
  strict "a section followed by text is closed by a div" ["# Host", "", include "/sub#deep", "", "after"]
    (["# Host", "", "<div class=\"include-wrapper-block\">", ""] ++ deep ++ ["", "</div>", "", "after"]) ["expanded /sub#deep"]
  strict "but not if by a comment & another section" [include "/sub#deep", "", "<!-- x -->", "", include "/sub#b"]
    (deep ++ ["", "<!-- x -->", "", "# B", "", "b", ""] ++ box ++ ["", "before [span]{#mid} after"]) ["expanded /sub#deep", "expanded /sub#b"]
  strict "a section moves out of a list, splitting it" ["- one", "", "  more", "", "- " <> include "/sub#deep", "", "- three", "", "  more"]
    (["- one", "", "  more", "", "<div class=\"include-wrapper-block\">", ""] ++ deep ++ ["", "</div>", "", "- three", "", "  more"]) ["expanded /sub#deep"]
  strict "a block stays in a list" ["- " <> include "/sub#box"] ["- <div id=\"box\">", "  boxed", "  </div>"] ["expanded /sub#box"]
  strict "a paragraph is split, keeping only text with links" ["drop **" <> include "/sub#box" <> "** and [y](/y)"] (box ++ ["", "and [y](/y)"]) ["expanded /sub#box"]
  strict "inline content" ["see " <> include "/sub#mid" <> ", ok"] ["see [span]{#mid}, ok"] ["expanded /sub#mid"]
  strict "the include-link's own ID" ["[x](/sub#deep){.include-strict #mine}"] (["<div id=\"mine\" class=\"include-wrapper-block\">", ""] ++ deep ++ ["", "</div>"]) ["expanded /sub#deep"]
  strict "or the content already has it" ["[x](/sub#box){.include-strict #box}"] box ["expanded /sub#box"]
  strict "the host's IDs win, even if later" [include "/sub#box", "", "# Later {#box}"] ["<div>", "boxed", "</div>", "", "# Later {#box}"]
    ["expanded /sub#box", "dropped duplicate ID #box from /sub#box"]
  strict "collapse" ["[x](/sub#box){.include-strict .collapse}"] ["<div class=\"collapse\">", "<div id=\"box\">", "boxed", "</div>", "</div>"] ["expanded /sub#box"]

  -- What to insert:
  strict "bounded range" [include "/sub#deep:b"] deep ["expanded /sub#deep:b"]
  strict "open range" [include "/sub#box:"] (box ++ ["", "before [span]{#mid} after"]) ["expanded /sub#box:"]
  strict "range in the wrong order" [include "/sub#b:deep"] [include "/sub#b:deep"] ["left /sub#b:deep: nothing to include"]
  strict "nested" [include "/outer#:"] ["# Outer", "", "## Deep {#deep}", "", "deep"] ["expanded /outer#:", "expanded /sub#deep"]
  strict "unwrap" ["[x](/sub#box){.include-strict .include-unwrap}"] ["boxed"] ["expanded /sub#box"]
  strict "block context" ["[x](/sub#mid){.include-strict .include-block-context}"] ["before [span]{#mid} after"] ["expanded /sub#mid"]
  strict "omit by selector" ["[x](/sub#b){.include-strict data-include-selector-not=\"div#box, h1 > .none\"}"] ["# B", "", "b", "", "before [span]{#mid} after"] ["expanded /sub#b"]
  strict "select" ["[x](/sub){.include-strict data-include-selector=\"div\"}"] box ["expanded /sub"]
  strict "a page without its auxiliary sections" [include "/aux"] ["text"] ["expanded /aux"]
  lazy "code" ["[x](/static/build/a.hs){.include}"] ["~~~{.hs}", "main = x", "~~~"] ["expanded /static/build/a.hs"]
  lazy "annotation" ["[x](/sub){.link-annotated .include-annotation-core}"]
    ["> ::: {.data-field .annotation-abstract}", "> Abstract.", ">", "> ::: {.aux-links-append}", "> [Backlinks](/metadata/annotation/backlink/x.html){.include}", "> :::", "> :::"]
    ["expanded /sub (annotation)", "left /metadata/annotation/backlink/x.html: deeper than 1"]
  let count f result = either (const (-1)) (length . query f . fst) result :: Int
      annotated = run defaultOptions { extent = Everything } ["[x](/sub){.include .link-annotated}"]
      image = run defaultOptions { extent = Depth 1 } ["[x](/a.png){.include .width-full}"]
      frame = run defaultOptions { extent = Depth 1 } ["[x](https://example.com/){.include}"]
  unless (count (\b -> [() | Div (_,["annotation"],_) _ <- [b]]) annotated == 1) $ fail $ "annotation by default: " ++ show annotated
  unless (fmap snd annotated == Right ["expanded /sub (annotation)", "expanded /metadata/annotation/backlink/x.html"]) $ fail $ "backlinks: " ++ show annotated
  unless (count (\b -> [() | Figure{} <- [b]]) image == 1) $ fail $ "image: " ++ show image
  unless (fmap snd frame == Right ["expanded https://example.com/"]) $ fail $ "frame: " ++ show frame

  -- How much to insert:
  left "[x](/sub#a){.include}" "left /sub#a: lazy"
  let twice = ["[x](/outer#outer){.include}"]
      once = ["# Outer", "", include "/sub#deep"]
  check defaultOptions { extent = Depth 0 } "depth 0" twice twice ["left /outer#outer: deeper than 0"]
  check defaultOptions { extent = Depth 1 } "depth 1" twice once ["expanded /outer#outer", "left /sub#deep: deeper than 1"]
  check defaultOptions { extent = Depth 2 } "depth 2" twice ["# Outer", "", "## Deep {#deep}", "", "deep"] ["expanded /outer#outer", "expanded /sub#deep"]
  case run defaultOptions { extent = Everything, maxBytes = Just 100 } [include "/sub", "", include "/sub#deep"] of
    Right (_, [tooBig, "expanded /sub#deep"]) | tooBig /= "expanded /sub" -> return ()
    other -> fail $ "size limit: " ++ show other

  -- Cycles:
  let cycle' = ["/loop#loop", "/loop2#loop2", "/loop#loop"]
  equal "cycle fails" (run defaultOptions { failOnCycle = True } [include "/loop#loop"]) $ Left [cycle']
  equal "cycle is cut" ((,) (Pandoc nullMeta []) . snd <$> run defaultOptions [include "/loop#loop"]) $
    Right (Pandoc nullMeta [], ["expanded /loop#loop", "expanded /loop2#loop2", "left /loop#loop: cycle: /loop#loop → /loop2#loop2 → /loop#loop"])
  equal "immediate cycle" (run defaultOptions { extent = Everything, failOnCycle = True } ["# Self {#self}", "", "own", "", "[x](#self){.include}"]) $ Left [["/host#self", "/host#self"]]
  -- The page's own link is left exactly as it was:
  let selfLoop = ["::: {#poem}", "a", "", "[x](#poem){.include .include-unwrap}", ":::"]
  check defaultOptions { extent = Everything } "self-include" selfLoop selfLoop ["left /host#poem: cycle: /host#poem → /host#poem"]
  equal "no cycle" (Right (Pandoc nullMeta [], [])) (run defaultOptions { failOnCycle = True } [])

  left (include "/none#a") "left /none#a: no such page"
  left (include "/sub#none") "left /sub#none: no such ID, #none"
  left (include "https://example.org/") "left https://example.org/: an external page which is neither archived nor live"
  left (include "https://en.wikipedia.org/wiki/X") "left https://en.wikipedia.org/wiki/X: needs a live API or JS transform"
  left "[x](/sub#a){.include-strict .include-new}" "left /sub#a: unknown option include-new"
  left "[x](/sub#a){.include-strict include-selector-not=\"p:first-child\"}" "left /sub#a: unsupported selector in p:first-child"
