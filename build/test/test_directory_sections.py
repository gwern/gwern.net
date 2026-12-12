#!/usr/bin/env python3
"""Run the actual directory section/reference producers without writing a site.

Compile the executable module alongside a temporary named fixture module, so no
duplicate implementation or test-only exported copy of the producer is needed.
Quiet on success; compiler warnings and failures remain visible.
"""

from pathlib import Path
import subprocess
import sys
import tempfile


ROOT = Path(__file__).resolve().parents[2]
FIXTURE = r'''{-# LANGUAGE OverloadedStrings #-}
module DirectorySectionFixture where
import qualified Main as Directory
import Control.Monad (unless)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.List (sort)
import Text.Pandoc
import Text.Pandoc.Walk (query)
import Text.HTML.TagSoup (Tag(..), parseTags)
import GenerateDirectory.Section
import LinkID (generateID)
import LinkMetadataTypes (MetadataItem, Path)
import Utils (safeHtmlWriterOptions)

assert :: String -> Bool -> IO ()
assert label condition = unless condition $ error ("DirectorySectionFixture: " ++ label)
item :: T.Text -> T.Text -> T.Text -> [(T.Text,T.Text)] -> [T.Text] -> MetadataItem
item title author date kvs tags = (title,author,date,date,kvs,tags,"") :: MetadataItem
law, wiki :: Path
law = "/doc/law/2026-11-28-gpt62astra-nyc-isreversegraffitiinsubwayslegal.md.txt"
wiki = "/doc/wikipedia/2026-11-29-gpt62astra-benlerner-thehofmannwobble-lakoffrockridgefondationreport.md.txt"
lawItem, wikiItem :: MetadataItem
lawItem = item "Can Cleaning Subway Walls Be Vandalism? Yes"
  "GPT-6.2 Astra, Claude-5.2-fable, Gemini-4 Neon, GPT-6.2 Sol, Claude-5.5-opus, Gwern" "2026-11-28" [] []
wikiItem = item "Ben Lerner, George Lakoff, and Wikipedia Framing"
  "GPT-6.2 Astra, GPT-6.2 Sol, Claude-5.2-Fable, Claude-5.5-opus, Gemini-4 Neon, Gwern" "2026-11-29" [] []
headers :: Block -> [T.Text]
headers (Header _ (ident,_,_) _) = [ident]
headers _ = []
targets :: Inline -> [T.Text]
targets (Link _ _ (url,_)) = [url]
targets _ = []

main :: IO ()
main = do
  let later = "https://example.com/later"
      existing = item "Existing suffixed ID" "Later Author" "2026" [("id","astra-et-al-2026-2")] []
      items = [(law,lawItem),(wiki,wikiItem),(later,existing)]
      metadata = M.fromList items
      sections = allocateSectionIDs metadata items
      expected = ["astra-et-al-2026-section", "astra-et-al-2026-3-section", "astra-et-al-2026-2-section"]
      archives = M.fromList [(url, Right Nothing) | (url, _) <- items]
      blocks = Directory.generateSections' sections archives 2 items
      references = Directory.generateReferenceToPreviousSection sections ("Fixture", reverse items)
  assert "actual Astra entries reproduce the global-ID collision"
    (generateID metadata law (second lawItem) (third lawItem) == "astra-et-al-2026" &&
     generateID metadata wiki (second wikiItem) (third wikiItem) == "astra-et-al-2026")
  assert "first ID survives and a later natural suffix is reserved" (map (sectionIDFor sections . fst) items == expected)
  assert "actual header producer uses assigned section IDs" (concatMap headers blocks == expected)
  assert "Sort By Magic references follow their own entry, even in another order"
    (filter (T.isPrefixOf "#") (query targets references) == map ("#" <>) (reverse expected))
  let markdown = either (error . show) id $ runPure $ writeMarkdown def{writerExtensions=pandocExtensions} (Pandoc nullMeta blocks)
      reparsed = either (error . show) id $ runPure $ readMarkdown def{readerExtensions=pandocExtensions} markdown
  assert "generated Markdown retains all section assignments" (query headers reparsed == expected)
  Right template <- compileTemplate "directory-fixture" "<nav id=\"TOC\">$toc$</nav>\n$body$"
  let html = either (error . show) id $ runPure $ writeHtml5String safeHtmlWriterOptions
        {writerTemplate=Just template, writerTableOfContents=True, writerSectionDivs=True} reparsed
      tags = parseTags html
      sectionIDs = [ident | TagOpen "section" attrs <- tags, Just ident <- [lookup "id" attrs]]
      toc = takeWhile (/= TagClose "nav") $ dropWhile (/= TagOpen "nav" [("id","TOC")]) tags
      tocTargets = [url | TagOpen "a" attrs <- toc, Just url <- [lookup "href" attrs]]
  assert "rendered section wrappers are unique and unchanged by Markdown roundtrip" (sectionIDs == expected)
  assert "rendered TOC targets each generated section exactly once"
    (sort tocTargets == sort (map ("#" <>) expected))
  let fixed = allocateSectionIDs (M.singleton later (item "Collision" "Author" "2026" [("id","link-bibliography")] []))
        [(later,item "Collision" "Author" "2026" [("id","link-bibliography")] [])]
  assert "fixed bibliography heading remains reserved" (sectionIDFor fixed later == "link-bibliography-2-section")
  -- The real Baker duplicate is an empty tagged base URL that resolves to the
  -- same full annotation as the separately tagged fragment URL.
  let base = "https://openai.com/research/emergent-tool-use"
      full = base <> "#surprisingbehaviors"
      tag = "reinforcement-learning/scaling"
      empty = ("","","","2020-06-07",[],[tag],"")
      baker = item "Emergent Tool Use from Multi-Agent Interaction § Surprising behavior"
        "Bowen Baker, Ingmar Kanitscheider, Todor Markov, Yi Wu, Glenn Powell, Bob McGrew, Igor Mordatch"
        "2019-09-17" [("id","baker-et-al-2019-1")] [tag]
      bakerMetadata = M.fromList [(base,empty),(full,baker)]
  tagged <- Directory.listTagged (const $ pure ("","")) False bakerMetadata ("doc/" ++ T.unpack tag)
  assert "actual fallback lookup reproduces two entries for the same resolved URL"
    (map (\(url,_,_) -> url) tagged == [full,full])
  let unique = uniqueDirectoryEntries tagged
      bakerItems = [(url,metadataItem) | (url,metadataItem,_) <- unique]
      bakerSections = allocateSectionIDs bakerMetadata bakerItems
      bakerBlocks = Directory.generateSections' bakerSections (M.singleton full $ Right Nothing) 2 bakerItems
  assert "resolved annotation appears once with its existing ID"
    (length unique == 1 && concatMap headers bakerBlocks == ["baker-et-al-2019-1-section"])
  assert "stable URL deduplication retains the first bibliography value"
    (uniqueDirectoryEntries [(full,baker,"first" :: String),(full,baker,"second")] == [(full,baker,"first")])
  assert "later nonempty bibliography fills only an empty first value"
    (uniqueDirectoryEntries [(full,baker,""),(full,lawItem,"second"),(full,wikiItem,"third")] == [(full,baker,"second")])
  where
    second (_,a,_,_,_,_,_) = a
    third (_,_,d,_,_,_,_) = d
'''


def main():
    with tempfile.TemporaryDirectory() as directory:
        fixture = Path(directory) / 'DirectorySectionFixture.hs'
        fixture.write_text(FIXTURE)
        # The real transclusion producer records sizes for local documents.
        for name in ['doc/law/2026-11-28-gpt62astra-nyc-isreversegraffitiinsubwayslegal.md.txt',
                     'doc/wikipedia/2026-11-29-gpt62astra-benlerner-thehofmannwobble-lakoffrockridgefondationreport.md.txt']:
            document = Path(directory) / name
            document.parent.mkdir(parents=True, exist_ok=True)
            document.write_text('Fixture document.\n')
        result = subprocess.run(
            ['ghc', '-ignore-dot-ghci', '-v0', '-Wall', '-Werror', '-package', 'random', '-i' + str(ROOT / 'build'),
             str(ROOT / 'build/app/generateDirectory.hs'), str(fixture),
             '-e', 'DirectorySectionFixture.main'], cwd=directory,
            check=False, text=True, capture_output=True)
    if result.returncode:
        sys.stderr.write(result.stdout + result.stderr)
        return result.returncode
    if result.stderr:
        sys.stderr.write(result.stderr)
    if result.stdout:
        sys.stdout.write(result.stdout)
    return 0


if __name__ == '__main__':
    sys.exit(main())
