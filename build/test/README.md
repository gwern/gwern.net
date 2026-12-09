# Backend/content regression checks

## HTML recurrence prevention

`MetadataFormatTest.hs` exercises the real cleanup pipeline and the HTML text
scanner. Native `title`/`alt` values survive the complete fixed-point cleanup;
inline markup rules preserve their order while running only in prose; trial and
URL autolinks leave existing anchors, attributes, and literal contexts alone.
The tests include the original nested ClinicalTrials link and malformed math
replacement outputs, native attribute boundary cases, and idempotence.

`HTMLParagraphBoundaryTest.hs` guards the removal of the unconditional
`<br><br>` to `</p><p>` replacement. Double breaks remain breaks in bare
fragments, titles, links, code, poems, and ordinary paragraphs.

`FigureCaptionClosureTest.hs` runs seven real annotation bodies through the
source-preserving caption closer and production typesetting. The repair only
closes a direct caption at its figure boundary when the entire remaining
structure is unambiguous; it refuses crossed wrappers, nested figures, or a
later extra closer. Fixtures cover the two original failures and five further
records from the December 7 live GTX snapshot.

`test_html_text_typography.py` guards the rendered `prose`, `fraction`, and
`separator` passes, including all 24 former source-wide typography replacements.
It verifies protected attributes/code/raw text/foreign content, repeated passes,
quiet file updates, and rejects future raw prose-to-HTML substitutions in sync.
`TidyLintTest.py` checks both the actual Tidy options and its diagnostic filter:
missing attribute quotes and structural errors must remain visible.

All these checks run in slow sync and are silent on success. Run directly from
the static repository:

```bash
set -e
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/MetadataFormatTest.hs -e main
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/HTMLParagraphBoundaryTest.hs -e main
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/FigureCaptionClosureTest.hs -e main
python3 build/test/test_html_text_typography.py --quiet-success
python3 build/test/TidyLintTest.py --quiet-success
python3 build/test/quiet-sync.py
```

After rebuilding the Haskell tools, use `hakyll build --annotation-rebuild`
from the wiki root to regenerate cached snippets, then run the normal sync.
The rendered prose pass also covers cached output without editing GTX source.

## Existing checks

These checks run in the slow `sync.sh` functionality checks, alongside its
existing standalone Haskell typechecks. `Test.testAll` also runs `TestHost`.
Each check is quiet on success and prints diagnostics on failure; the focused
commands exit nonzero, while `sync.sh` reports them through its usual `wrap`.

Haskell expression checks use `-ignore-dot-ghci -v0`: local/user GHCi startup
settings such as `:set +s +t` must not add timings or inferred types to sync
logs. The suites print no success banners. Neither output stream is discarded
or filtered, so warnings and failures (including assertions on stdout) still
reach `wrap`. Standalone typechecks discover existing `.hs` files without
requiring the removed `GenerateDirectoryTest.hs` fixture.

`quiet-sync.py` executes the actual check commands and `wrap` against controlled
compiler outcomes, checking silent success and visible diagnostics. It runs in
slow sync and needs only Python 3 and Bash. To run it independently:

```bash
set -e
python3 build/test/quiet-sync.py --verbose
```

Run them independently without building or deploying the site:

```bash
set -e
cd ~/wiki/static/build
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -i. TestHost.hs -e TestHost.testHost
python3 test/range-lints.py --verbose
python3 test/content-fixtures.py ../.. --verbose
```

The Python checks require only Python 3's standard library, plus Bash and grep
for the range lints. The content root (`../..` above) must contain the website's
Markdown, which is maintained outside this code repository. Missing required
files fail the content check rather than silently skipping it.

- **`TestHost.hs`** calls the real `Utils.host`, forcing its result while
  capturing stderr. It checks malformed range warnings, quiet valid ranges and
  fragments, host extraction, Unicode, and the nonfatal missing-slash warning
  for `https://rauno.me`. Checking only the return value would miss the original
  bug: both valid relative URLs and silently rejected URLs return empty text.
  The named module can also be compiled independently by `sync.sh`.
- **`range-lints.py`** reads the production regex, both lint commands, and
  `wrap` from the build scripts, then executes those definitions against
  temporary fixtures. It never sources or executes the complete build script.
  Cases cover all four legacy range forms, current colon syntax, escaped
  hashes, prose headings, external/deceptive hosts, both metadata extensions,
  and the former `/index#newest#statistics` exception. Definition extraction
  fails explicitly if the production commands move or change shape.
- **`content-fixtures.py`** checks that the three range demonstrations remain
  present and use current syntax; that the master Lorem includes cover the
  sibling header, block and list suites; and that other local Lorem include
  links contain no obsolete double hashes. It also checks the mobile-only Help
  instruction's close-all → toolbar gear → disable-popovers route and icons.
  Full-page suite includes and prose paraphrases are accepted. Intentional
  fixture restructuring or UI changes should update these contracts too.

The content check validates source inputs and editorial instructions. It does
not execute JavaScript, verify computed styling, or prove the popovers work.
Browser testing of the rendered Lorem pages and mobile Help remains necessary
for frontend changes.

## Miscellaneous metadata editing

`MetadataEditTest.hs` checks the production lossless GTX edit implementation,
including case-insensitive Boolean input with canonical `True`/`False` storage,
batch updates, key replacement, missing-image stubs, malformed input,
metadata precedence and byte preservation of unrelated records. Run it without
site content or network access:

```bash
set -e
runghc -ibuild build/test/MetadataEditTest.hs
```

After compiling `changeMetadata`, exercise its CLI against temporary GTX files:

```bash
set -e
python3 build/test/test_change_metadata_cli.py /path/to/changeMetadata
```


## Figure captions

`FigureCaptionTest.hs` exercises the production typography transform through
Pandoc's HTML and Markdown readers and HTML writer. Its fixtures are the three
original figures in the `half.gtx` entry for
<https://arxiv.org/abs/2301.10309#google>, retrieved on 2026-12-03. Figures 2 and 3
must separate the italic summary from the explanation; Figure 1 stays unchanged.
The tests also cover real paragraphs, preserved alt text and short captions,
manual breaks, panel labels, italicized work titles, external sentence
punctuation, and repeated transformations. The slow sync checks run this suite.

From the `static` repository, run without a Cabal build directory:

```bash
set -e
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/FigureCaptionTest.hs -e 'main'
```

The transform edits native Pandoc `Figure` captions, including HTML annotations
and Markdown images. It splits only an initial bold label and italic sentence
summary followed by an explanation. Existing manual line breaks remain intact.
Raw HTML figure wrappers embedded in Markdown can remain separate raw nodes;
this rewrite does not join those boundaries.

After installing the rebuilt `hakyll` executable, regenerate existing snippets:

```bash
set -e
cd ~/wiki
hakyll build --annotation-rebuild
```

Ordinary builds only generate missing annotation snippets, so changing the
transform alone will not update cached captions. Run the normal site build/sync
after regeneration. No GTX edits are needed.


## Persisted image inversion

`ImageDimensionsTest.hs` checks image sizing separately: valid narrow strips
keep a positive display height and their exact source aspect ratio; invalid or
missing image dimensions fail with the image path and ImageMagick output.
It exercises both HTML images and Pandoc links, including lazy serialization,
using temporary local fixtures and a fake `identify` executable. No network or
ImageMagick installation is needed. The real `img/icon/yud.svg` also checks
fractional viewBoxes and exact SVG aspect ratios. Run it from the static repository:

```bash
set -e
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/ImageDimensionsTest.hs -e 'main'
```

`ImageHTMLTest.hs` tests both the HTML serializer and production GTX inversion
lookups. It covers canonical `True`/`False` and case-insensitive reading, false judgments
blocking runtime classification, explicit per-use class precedence, replacement
of automatic classes, canonical local URLs, external query identity, inline
images, popup image links, raw annotation HTML, and repeated transformations.
Unknown images remain available for runtime classification. No image files,
ImageMagick processes, or API requests are needed. The slow sync checks run it.

```bash
set -e
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/ImageHTMLTest.hs -e 'main'
```

After recording judgments and rebuilding the tools, regenerate annotation
fragments (`hakyll build --annotation-rebuild`) and rebuild the pages so their
rendered images and image links receive the stored classes. Existing manual
`invert`/`invert-not` classes remain authoritative. Old scraped thumbnails may
contain `invert-not` from the former color heuristic; those classes have no
provenance and require review or a fresh scrape rather than blind replacement.

## Annotation HTML regression repairs

Three quiet suites guard annotation-generation defects found by Tidy:

- `TestIdentUniquefy.hs` checks repeated citations, reserved suffixes, Unicode
  IDs, and collisions with block/inline/table/raw-HTML anchors. It preserves
  link targets and non-ID content and checks idempotence over 1,024 small
  sequences. Both `Test.testAll` and slow sync run it. Annotation IDs are made
  unique after the final ID-producing transforms; ordinary page citations
  retain their editorial duplicate-ID checks.
- `TeXLogotypeTest.hs` checks the real c82/LessWrong title-corruption pattern:
  formatting TeX/LaTeX must not insert HTML into quoted attributes. Typography
  now styles native text nodes, while title/alt/path values and code remain
  intact. The suite also covers punctuation and repeated formatting.
- `AnnotationBlockTest.hs` checks that a poem beginning with `<pre>` and other
  block HTML are never wrapped in `<p>`. The wrapper classifies tags without
  rewriting source bytes; inline-only abstracts still receive a paragraph.

Run from the static repository without a Cabal build directory:

```bash
set -e
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/TestIdentUniquefy.hs -e testIdentUniquefy
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/TeXLogotypeTest.hs -e main
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/AnnotationBlockTest.hs -e main
```

The companion GTX patch repairs malformed source HTML. These code changes do
not attempt to guess the intended structure of crossed tags, missing closers,
or raw markup inside quoted attributes. After applying code and GTX repairs,
install the rebuilt executable and run `hakyll build --annotation-rebuild` from
`~/wiki`, followed by the usual build/sync to refresh cached annotation files.

## Redirect pattern generation

`redirect-patterns.py` evaluates `mkPattern` in the real `app/redirectGuesser.hs`
with GHC, then loads those patterns into a temporary loopback-only nginx map.
It checks literal periods, backslashes, quotes, other PCRE metacharacters,
case-sensitive percent encodings, and the existing PDF suffix/query behavior.
Both malformed configuration and unintended near-match redirects fail the test.
It does not run the application's filesystem scan or change any redirect map.

```bash
python3 test/redirect-patterns.py
```

The test requires the project's GHC packages and nginx on PATH; `--nginx` can
select another executable. It is silent on success and runs in the slow sync
checks independently of the existing full-map redirect regression.
