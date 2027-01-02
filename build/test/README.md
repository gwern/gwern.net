# Backend/content regression checks

`build/test/run-tests.sh --dev` builds & runs everything. The Haskell suites
are linked into 2 executables, `tests` and `tests-threaded`, which act as the
suite whose name they are called by. To add a suite, write `test/FooTest.hs`
and list it in `test/tests.hs` and gwernnet.cabal. To run 1 compiled suite,
use `cabal run tests -- title-controls-tests` in `build/`; to run 1 without
Cabal, use the `ghc … -e main` commands below.

## When others are editing the same checkout

`build/test-isolated.py FILE…` runs the same suite on HEAD plus only the
named files, in a clone, so another session's unfinished edits can neither
break the result nor hide a failure. For a file which both of you have
edited, save your own hunks as a patch & pass `--patch FILE`. Check that the
list of changes which it prints is yours. Commit the same changes, not the
working-tree files, if any of them is shared.

`test-all` then also reads the wiki's metadata, pages & tags as last
committed. For code which goes with metadata or a tag which is not committed
yet, add `--live-wiki`.

`build/test-isolated.py --date '+1 year'` runs the tests as if at a
later date, to find tests & code which will break by themselves.
This needs [`faketime`](https://github.com/wolfcw/libfaketime) (`sudo apt-get install faketime`), which lies
to a program about the clock but not about when files were written.
`run-tests.sh` therefore skips the 3 Python tests which compare the two.

Cron runs this monthly, the whole suite at today's date weekly, &
`test-isolated.py -- --quiet --no-python` twice a day: `--quiet` prints
nothing on success.

## Exit statuses of Haskell commands

`logError` prints & carries on, so a command exits with 0 even if it logged
errors: `checkMetadata` & `ghci … -e testAll` do. A caller which needs to
know must search the output for `Error (`, or for a test, use
`Test.exitIfRed`. 2 cron jobs & the wiki's pre-commit hook once relied on
the exit status.

That the hook now refuses a GTX commit when `checkMetadata` only logged an
error is an experiment (2027-01-01), & possibly too dangerous to keep: 1 bad
annotation in the working tree blocks every session's GTX commits. To undo
it, set `BLOCK_LOGGED_ERRORS = False` in `gtx-precommit.py`.

## Before a commit or a build

The wiki's `.git/hooks/pre-commit` (untracked) runs `spellcheck-staged.py`, which only warns, then
`gtx-precommit.py`, which refuses the commit if a staged GTX file fails `checkMetadata`, `checkMetadata --reference-ids`, `lintGTX`,
the quotation-mark check, or the PDF anchor check (`pdf_fragments.py --sources`). `GTX_OK=1` skips it.
The quotation marks are checked in the staged files; the other checks read the working tree.
`git commit-tree` runs no hooks, so a script which uses it (as `git commit` with a private index
rehashes the whole wiki) must run `gtx-precommit.py` itself first, with `GIT_INDEX_FILE` set. sync.sh repeats the anchor check before building,
after `prune-annotations.py` has deleted the fragments of files which no longer exist.

## ShellCheck

Run `python3 -B build/test/test_shellcheck.py` from the static checkout.
The normal `build/test/run-tests.sh` suite runs this too. Any diagnostic,
including informational and style findings, fails the test. ShellCheck 0.9.0
was used to verify the baseline.

The test reads working copies of tracked `.sh` files and scripts with shell
shebangs, including extensionless tools, retired scripts and nginx helpers.
Stage new scripts to include them. It skips symlinks. The repository
`.shellcheckrc` resolves helpers relative to each script. Pass all the
scripts together when checking manually so ShellCheck can see calls across
files. Keep necessary exceptions on individual commands or callbacks with
a reason.

ShellCheck cannot see the bugs which matter most in shell (failure handling:
see the style guide, "When Not to Use Bash"), so shell is also kept small.
`python3 -B build/test/test_shell_budget.py` fails when a tracked shell
script exceeds 100 lines of code or a shell function exceeds 40 (blank lines
and comments are not counted). Scripts and functions which were already
larger are listed in the test with their size as a ceiling: they may shrink
but not grow, and an entry which no longer needs its exemption must be
deleted. `--list` prints everything currently over the limit. `bash.sh` and
`sync.sh` are exempt as whole files, but their functions are not. A change
which would break a ceiling is the cue to move that logic to Python or
Haskell, not to raise the number.

The tools which were promoted out of shell have their own offline tests,
which use generated media, stand-in encoders on `PATH` and a temporary
`HOME`: `test_compress.py` (what `compress{JPG,PNG,GIF,PDF}` must never
replace), `test_compress_jpg.py` (scheduling and the GPS preflight),
`test_compression_cache.py` (completion records), `test_compress_video.py`,
`test_combine.py`, `test_embed_cli.py`, `test_link_archive_driver.py`,
`test_video_poster.py`, `test_gwmv.py`, `test_mp4_check_faststart.py`,
`test_upload.py`, `test_pdf_append.py`, `test_mvuri.py`, `test_edit_metadata.py`,
`test_convert_to_jpg.py`, `test_doc_preview.py`, `test_memoriam.py` and
`test_gwsed.py`, `test_tag_split.py`, `test_site_live.py`, `test_prose_lints.py` (`nginx/redirect/test-flatten-redirects.py` is run by
`nginx-check.sh`). An exported shell function in
the caller's environment (`export -f`, as `bash.sh` does for
`cloudflare-expire`) shadows a `PATH` stub of the same name, so a test
which stubs tools must drop the `BASH_FUNC_*` variables from the
environment it passes on.

For offline behavior checks, run these from the same directory.

```bash
python3 -B build/test/test_pdf_helpers.py
python3 -B build/test/test_shell_arguments.py
python3 -B build/test/test_shell_workers.py
python3 -B build/test/test_link_archive_driver.py
python3 -B build/test/test_tweet_archive.py
python3 -B build/test/test_sync_status.py
python3 -B build/test/quiet-sync.py
```

The full sync reports test failures after upload. The standalone test and
the developer suite return a failing exit status directly.

## Emacs Markdown and GTX editing

Run the ERT suite from the static repository with Emacs 29.3, the local
Markdown mode checkout in `~/src/markdown-mode/` and the usual Emacs packages
(including `visual-fill-column`). The absolute test path matters because
`markdown.el` changes the default directory. The tests use temporary buffers
and simulated prompts and do not require a live Emacs server or API access.

```bash
emacs -Q --batch \
  --eval "(progn (require 'package) (package-initialize))" \
  -l "$PWD/build/markdown.el" -l "$PWD/build/test/markdown-test.el" \
  -f ert-run-tests-batch-and-exit
```

### Preview and review formatting

Use `M-x fmt-preview` for a read-only unified diff of automatic edits
to the active region or accessible buffer. In Lisp, `(fmt-preview)`
returns the diff string, or `"No changes.\n"` when unchanged. It uses
the same rule tables as `fmt` and skips questions, PDF helpers, spelling,
inflation, link suggestions and LanguageTool. No JVM is started.
The diff uses local GNU `diff` and a private temporary file, deleted on
return or error. The preview contains the selected text, so keep it
private when reviewing unpublished material.

`M-x fmt` runs the actual questions and helpers on a working copy.
Earlier decisions affect later matches. Review the resulting diff with
Space and Delete to scroll. Press `a` to apply, `r` to retry from the
original text or `q` to discard. There is no final prompt if nothing
changed. Retry runs the helpers again. Discarding protects the source
text but cannot undo external effects such as dictionary additions.

An accepted proposal replaces only the original bounds in one undo
group. If the source changed while you were deciding, the proposal is
refused. Annotation compilation uses the same review and stops on
discard. A Lisp caller can use `(fmt t)` for review or `(fmt)` to keep
the earlier prompts without a final confirmation. In particular,
`(fmt)` is **not** a batch preview.

### Formatting rules

`fmt` runs its rule tables in order on the accessible text. A replacement
can create a later match, so check each rule against the current buffer.
The first three tables contain fixed replacements, literal queries and
regexp queries. In the mixed tables, `auto` searches with a case-sensitive
regexp and inserts literal text, `query` asks about literal text and
`query-regexp` supports capture groups. Only supply a fourth argument for
a literal required by **every** match. The four-asterisk rule uses this
to avoid backtracking over long lines with no such punctuation.

When changing a pass, exercise a selection that grows at its right edge,
a scratch abstract and a file-backed buffer. Compare the sequence of
questions as well as the final text with scripted yes, no and mixed
answers. Leave custom replacement searches to Emacs. For local timings,
stub external PDF cleanup, spelling, inflation, link suggestions and
grammar checks (both `gwern-langtool--worker` and `gwern-langtool-correct`),
and include a long single line in the fixtures.

Start LanguageTool on demand. Whole days and entire Emacs sessions often
pass without a call to `fmt`, and keeping the JVM warm cost about 366 MiB
of resident memory in the December 2026 GUI tests. Starting it at login,
at Emacs startup or on an idle timer would pay that cost even on days
when the grammar checker is never used.

The Emacs `langtool` package also waits until first use. Loading it pulls
in `compile` and `comint`. Manual commands are available through autoloads.
The first `fmt` loads the optional package and starts a local Java worker
during the earlier passes. Without the package, the other passes still run.
Calls within 30 minutes reuse the worker. The timer runs from the end of
formatting, including an early quit. Typing or using unrelated commands
does not keep it alive. Set `gwern-langtool-idle-seconds` to change this
interval or use `M-x gwern-langtool-stop` to free the memory immediately.

The formatter sends just the final accessible text over a private pipe,
waits for the complete reply and opens langtool's correction UI before
annotation rendering can continue. The worker uses no network listener
or temporary document file. Manual `M-x langtool-check` keeps the
package's own behavior.

Keep `LanguageToolWorker.java` beside `markdown.el`. Run
`M-x gwern-langtool-compile` once with the local JDK (tested on Java 21)
to cache the helper in `~/.emacs.d/gwern-langtool/`. The cache holds the
class and a SHA-256 fingerprint of the source, command-line jar, bytecode
and Java executable path. Missing, stale or damaged cache files select
Java's source launcher. Recompile after changing the helper or replacing
Java or LanguageTool. This uses the local LanguageTool 6.6 libraries and
keeps the 2 GiB heap limit. Changes to the language or disabled rules and
categories restart the worker on the next request. A quit during a check
or a request timeout (300 seconds by default) discards the process.
Diagnostics go to the buffer named ` *fmt LanguageTool errors*`.

Run the suite above with `GWERN_TEST_LANGUAGETOOL=1` before `emacs` to
include the local Java integration test. It checks reuse, recovery, rule
changes, Unicode offsets, and markup. On a LanguageTool upgrade compare
rule IDs, positions, messages and replacements with the CLI using
`-b --line-by-line` and the shared `languagetool-disabled.txt`. Check a
selection with errors on either side and accept a suggestion after an
emoji and a tag. Matches that span removed markup may be reviewed but
must never offer to replace the markup. For timing, measure through the
completed check and record first use separately from subsequent checks.

`getLinkSuggestions` loads the generated link database on demand. On a
cache miss it temporarily allows at least 128 MB between collections
and byte-compiles the search loops in memory when loaded from source.
ASCII anchors use `downcase` only if it agrees with the canonical case
map on every ASCII character. Check the fallback with a custom case
table, Unicode equivalents, flexible spaces and a replaced database.

For selections over 4,096 characters the command indexes six-character
substrings. Both ends of a long anchor must be present. A second string
holds the original text during the command. After an edit, compare both
sides of the proposed replacement with that snapshot. If both agree,
fold only the replacement and add every window crossing it. If either
differs or the bounds are unavailable, fold and index the whole selection
again. Stale index entries only cause extra searches because matches
are checked against current text. Check word boundaries outside the
selection, overlapping matches and URLs anywhere in the accessible
buffer. Accept a link that creates a later anchor, then compare prompt
positions and final text.

Time first use in a fresh Emacs and repeat use in the same process.
Use the same generated rules for both versions. Script `q` for each
anchor, then cycle through `q`, `y`, `n` on a fresh copy of the text.
Include a large file such as `style-guide-design.md` both cold and warm.

### Check the generated link suggestions

From the wiki root, run this after rebuilding the installed
`~/.cabal/bin/linkSuggester` and generating a candidate in a scratch
directory with its own `metadata/`. The generator also writes
`metadata/linkSuggestions-deleted.hs` relative to its working directory.
Omit the filename to check the local nightly output.

```bash
python3 static/build/check-link-suggestions.py path/to/linkSuggestions.el
python3 -B static/build/test/test_link_suggestions.py
```

The checker reads one private snapshot with Python and a fresh batch
Emacs 29. It never evaluates the assignment. Each line holds a pair of
JSON string literals in Lisp parentheses. UTF-8 keeps Unicode literal
and both readers understand the escaped quotes, backslashes and
controls. Haskell `show` used decimal escapes. For example, Emacs read
`Winter\8217s` as `Winter8217s` and lost the apostrophe. The checker
falls back to Haskell `Read` for those legacy escapes. The old database
had 5,575 affected anchors in 43,237 rules. The migration re-rendered
the exact ordered pairs with the new writer and checked every code point.

Pass `--reference pairs.json` with an independent JSON array of
`[anchor, URL]` pairs captured **before** serialization to catch lost
text and reordered rules even when both readers agree. Exit 0 means
agreement, 1 means differences and 2 means an invalid or incomplete
check, including an empty database or a different rule count.
Output gives counts and up to five one-based rule numbers. Checking
old files requires `runghc` with `text`. The regression tests also need
`aeson` for the real Haskell writer.

### GTX editing

For exact lookups and field-level comparisons, see the
[read-only GTX commands](../gtx-review.md). The backend suite runs
`test_gtx_review.py` against both compiled executables.

When visiting a GTX file, Emacs 29's SGML parent mode checks for XML.
A leading `---` rules out the normal XML declaration. A literal search
can rule out the doctype regexp. Pass ambiguous inputs and other Emacs
versions through the stock detector. Desktop restore also skips enabling
jit-spell a second time in GTX buffers where the mode hook already did
so. Compare restored modes, text, cursor, mark and encoding, then time
switching to the buffer and typing the first character.

GTX display and idle parenthesis matching use the same boundaries as
`GTX.hs`. Only an exact `---` line starts a new record. Within a record,
HTML attributes and comments can span lines. After an Emacs upgrade, rerun
the out-of-order test because the code temporarily binds the internal
`syntax-propertize--done` variable. A jump to the end must leave earlier
records available for parsing.

For performance checks, use a private home, display, server socket and
copies of the desktop and its files. Restore a view near the end of a large
GTX file. Compare cursor and mark, highlighting, idle matching and the
first edit. Measure through the first redraw. Emacs reports initialization
time before desktop restoration, and an idle scan can stall the first edit
even when the window appears quickly.

Test an actual key through the command loop as well as a timed call to
`self-insert-command`. On a private Xvfb display, make the frame visible,
select the restored GTX buffer and let it idle. Send an `x` key event on
that display and force redisplay late in `post-command-hook`. Time the
command and redraw separately. Check that the inserted character is
visible and fontified, then discard the private copy.

Two separate scans matter in Emacs 29.3.

- Redisplay checks for long lines. `buffer-line-statistics` measures bytes,
  which give an upper bound on characters. GTX mode skips the repeated
  check only for buffers known to have short lines. Test an existing long
  line, pasting many short lines and deleting a newline while narrowed.
- `jit-lock--antiblink-post-command` checks for an open string or comment
  on successive commands on one line. Calling the insertion function
  directly skips that hook. After an Emacs upgrade, check that the hook
  still sees multiline comments within a record and never parses the
  preceding records.

Measure sustained typing in the same window as well. Send a series of
key events and report the first separately from the rest. On Emacs 29.3,
narrowing for JIT Lock can invalidate the mode line’s line count. A
diagnostic run replacing only `%l` with a literal can isolate that cost.
Use the real position field for timing comparisons.

In GTX buffers of at least a million characters, the standard position
fields cache line counts at the start of visited 16,384-character blocks.
Check the displayed line against `line-number-at-pos`, including in two
windows and after edits before a cached block. The cache can show the
exact number where Emacs normally shows `??` for long lines. Narrowing,
custom formats and explicit line-number limits use the native formatter.

## Native metadata ingestion and directory identifiers

`test_download_title.py` exercises the real shell entry point with offline
HTTP fixtures: final-response headers, compression, failures, cleanup, BOM and
charset precedence, Japanese encodings, title RCDATA, and exactly one HTML5
entity decode. The decoder deliberately rejects undeclared non-UTF-8 input
instead of guessing. `TitleControlsTest.hs` verifies that bad downloaded or
cleaned titles are reported with their URL and code points, then rejected
without aborting the site build. Valid titles remain byte-identical and quiet.

`test_native_metadata.py` renders the complete template through its production
field expressions. It checks literal angle-bracket descriptions, plain and
Unicode-styled titles, author text, and attribute escaping for thumbnail paths,
thumbnail classes, and keywords. Rich visible metadata remains separate.

`test_directory_sections.py` calls the actual directory producers. Resolved
duplicate URLs appear once; distinct entries receive unique section IDs shared
by their headings and Sort By Magic links. First IDs and reserved natural
suffixes are retained across own-work and ordinary sections.

These focused checks run in slow sync and are silent on success. From static:

```bash
set -e
python3 build/test/test_download_title.py --quiet-success
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/TitleControlsTest.hs -e main
python3 build/test/test_native_metadata.py
python3 build/test/test_directory_sections.py
```

## Local archives

**Archive destinations.** Check the key, request and saved reference separately.
A LessWrong comment fragment can become part of the request path. A PDF archive
can use a page number where the original abstract used a topic tag. In
`metadata/archive.hs`, keep the selected suffix on the saved reference, without
a leading slash. Leave the key and filename unchanged when correcting only the
archive destination. Refresh affected annotations too, as fast sync can reuse
their HTML. `ArchiveScheduleTest.hs` covers request naming, exact host matches
and preview links with queries and fragments.

**PDF fragments.** Before upload, both fast and full syncs check rendered links.
To check a few built files without replacing the full scan cache, run this from
the wiki root in Bash.

```bash
(
  cache=$(mktemp -d) || exit 1
  trap 'rm -rf -- "$cache"' EXIT
  printf '%s\n' _site/face _site/everything | XDG_CACHE_HOME="$cache" checkMetadata --pdf-fragments
)
```

The checker uses GNU grep, Python lxml and pikepdf. It checks physical page
bounds, PDF name trees, legacy destination dictionaries and explicit selectors
lost during archiving. Remote URLs receive syntax checks only. Unknown bare
fragments are advisory because some are metadata. The build does not compare
text between editions.

The last successful scan records page counts and named targets in
`$XDG_CACHE_HOME/gwernnet/pdf-fragments-v1.json` (default `~/.cache`). A file identity
change invalidates its measurements. `compressPDF` also receives the fragment on new
captures and checks any previously resolved names before replacing the PDF. The
offline `test_pdf_fragments.py` exercises real PDFs, an archive and a mock OCR conversion
which preserves page count but strips destinations.

For links *inside* PDFs, `compressPDF` sets the Print flag on ordinary link annotations in a
temporary PDF/A input. Ghostscript can otherwise discard them while reporting success.
Hidden links or non-printing custom appearances select ordinary PDF output.
Before replacement, compare the link targets and clickable areas on every page.
`test_compress.py` covers missing and retargeted links, including duplicate URLs,
swapped rectangles, named destinations, and harmless rounding and reordering.

`test_link_archive_check.py` checks `linkArchiveCheck.py` offline. Fixtures cover the
breakage classes of the 2026-12 `/doc/www/` audit: error pages and bot walls saved
with HTTP 200, redirects to a site root, client-side crashes, and empty pages, while
ordinary pages, a publication named "404 Media", and URL rewrites done for archiving
pass. Render judgments run on synthetic browser metrics: navigation bars are not
overlays, but cookie bars, large layers, and veils are. Script removal is per-file:
a snapshot is rewritten only when it is broken with its scripts and fine without.
Internet Archive candidates are the newest capture, then one from mid-lifetime.

`test_link_archive_driver.py` runs the real `linkArchive.py` in a sandbox with stub
`curl`, `wget`, `docker`, `compressPDF`, browser, and checker, and a recorded
`time.sleep`. It verifies the attempt sequence (live, one patient retry, Internet
Archive copies) with its pauses and capture settings, the exit codes (including
failed `curl` requests and bad arguments), that a 403 from `curl` does not prevent a
browser capture, that an Internet Archive copy is saved under the original URL's
path, PDF downloads (whose compression may fail), that only the path reaches stdout,
and that rejected or killed captures leave no archive, staged, or scratch files.

`test_tweet_archive.py` renders invented tweets with `tweetArchive.py`, without the network. It verifies the Nitter-like
markup which `content.js` parses, escaping, what media is inlined or saved beside the page, thread order, and that a tweet is only reported as permanently
gone if X's own server agrees.

All run in slow sync and are silent on success. From static:

```bash
set -e
python3 build/test/test_tweet_archive.py
python3 build/test/test_link_archive_check.py
python3 build/test/test_link_archive_driver.py
```

## Regular-page HTML

`FallbackLinkIDTest.hs` exercises actual annotation and ID generation. Only
new fallback IDs receive unique suffixes; authored IDs, metadata overrides,
and readable citation duplicates retain their existing behavior. Reservations
include later links, raw HTML, headings, images, tables, and other block IDs.
The test also checks idempotence and preservation of every non-ID AST field.
`test_fallback_link_id_pipeline.py` exercises the actual page-transform tail
and heading rewrite. Provenance travels through those passes in memory; final
allocation considers only surviving links, so a removed heading link cannot
take the base ID from the first surviving occurrence. Temporary identifiers
never reach the returned document.

`RawInlineBlockTest.hs` runs raw inline media figures through the Markdown,
typography, and paragraph-wrapping path. Complete direct block fragments become
block siblings without changing their HTML bytes. Surrounding prose stays in
paragraphs; inline formatting, partial/crossed tags, and explicit paragraph
boundaries are left alone.

`test_template_html.py` renders the complete template using its shared template
syntax and the production metadata conversion expression. It checks native
thumbnail attributes and keeps no-script navbar CSS in the document head.
`test_html_text_typography.py` also executes the actual MathJax output rewrites:
labelled math receives its semantic role, multiline labels survive, existing
roles remain untouched, and the font rule still operates on individual lines.

These tests are quiet on success and run in slow sync. From the static checkout:

```bash
set -e
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/FallbackLinkIDTest.hs -e main
python3 build/test/test_fallback_link_id_pipeline.py --quiet-success
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/RawInlineBlockTest.hs -e main
python3 build/test/test_template_html.py --quiet-success
python3 build/test/test_html_text_typography.py --quiet-success
```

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

`sync.sh` runs `html_text_typography.py all --lint` on rendered pages, indexes,
and annotation fragments, including during `--fast`. The command normalizes Pandoc
void tags, adds prose, fraction and separator markup, applies spacing, and checks
the result with one HTML parse. It writes only changed files. For a read-only
check, run
`python3 build/html_text_typography.py lint /path/to/file.html` from the static
repository. Warnings go to stdout and include the file and line number.
For a deliberately spaced comma in a verbatim sample, `word ,<!-- sic -->`
suppresses just that warning.

`test_html_text_typography.py` compares the combined result and warnings with
the individual passes. It checks that all 24 original prose replacements
respect protected markup, including attributes, code and foreign content.
When adding a prose rule, check `PROSE_MARKERS` and `GENERATED` too.
New wrappers can change spacing across a link boundary, as in
`<a>20th</a>,`. Include a case with a later warning so offset errors are visible.
`DateRangeBoundaryTest.hs` checks the upstream date formatter against decimals,
URLs, identifiers, and journal pagination alongside genuine years.

`TidyLintTest.py` checks both the actual Tidy options and its diagnostic filter:
missing attribute quotes and structural errors must remain visible.

The regression tests run in slow sync and are silent on success. To run them
from the static repository, use the following commands.

```bash
set -e
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/MetadataFormatTest.hs -e main
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/HTMLParagraphBoundaryTest.hs -e main
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/FigureCaptionClosureTest.hs -e main
python3 build/test/test_html_text_typography.py --quiet-success
ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/DateRangeBoundaryTest.hs -e main
python3 build/test/TidyLintTest.py --quiet-success
python3 build/test/quiet-sync.py
```

After rebuilding the Haskell tools, use `hakyll build --annotation-rebuild`
from the wiki root to regenerate cached snippets, then run the normal sync.
The rendered prose pass also covers cached output without editing GTX source.

## Reference IDs before generation

From the wiki root, `checkMetadata --reference-ids` checks a single snapshot
using the same store precedence, author cleanup, date inference and ID
validation as the published index. It never installs a mapping or edits GTX.
Conflicts report the winning record's URL line and how its ID was assigned.
Run it after editing or merging records, including cached tooltip stubs.

Sync runs this check after the regular metadata cleanup, including on fast
runs. A failure stops generation and upload in phase `reference_ids`. See
`reference-ids.log` in the run directory. Hakyll checks its own snapshot
again before replacing the index.

If bibliography generation fails, sync stops in phase `bibliographies`
before upload. Inspect `bibliographies.log` in the same run directory.
A rendering error leaves that bibliography's prior HTML and stamp intact.
Other pages may have finished already. Missing sources and ambiguous owners
remain diagnostics and never authorize overwriting another owner's file.

## Did the site sync finish?

Read the last run locally. This works from any directory and never starts
a build or contacts the server. The link points to the most recently
started run which was not skipped. Resolve it once to keep reading the same run.

```bash
runs="${XDG_CACHE_HOME:-$HOME/.cache}/gwernnet/sync"
run=$(realpath -e -- "$runs/latest") && jq . "$run/status.json"
```

Check `deployment` and `result` separately. For example, an uploaded site
with a failed backend suite needs investigation of that suite. Retrying
the upload would leave the test failure unexplained.

| Field | Meaning |
| --- | --- |
| `deployment` | `not_started`, `uploading`, `incomplete` or `uploaded`. All three rsync commands, including the background static transfer, must succeed for `uploaded`. An incomplete transfer may have changed remote files. |
| `result` | `running`, `success`, `tests_failed`, `failed`, `interrupted` or `skipped` (another sync in this wiki or Hakyll already running). A failed live access check can give `failed` with `uploaded`. |
| `phase`, `exit_code` | Last stage and actual shell status. A failure in a reported test remains advisory and can leave exit code 0. Check `result` for automation. |
| `tests` | Exit codes and states for `checkMetadata`, the backend runner and the Lorem/Help content fixtures. Fast runs skip the latter two. `not_run` means no result yet. The backend summary counts completed suites and names failing suites. Build or dispatch failures can leave that list empty. |
| `started_at`, `updated_at`, `finished_at`, `duration_seconds` | UTC timestamps and elapsed time at the last update. `finished_at` stays null until the shell exits. |

Each run has a private directory. `sync.sh` replaces its JSON atomically
at stage changes and on exit. After a crash or SIGKILL a stale record can
still say `running`. Check the recorded PID and start time with
`ps -p "$(jq -r .pid "$run/status.json")" -o lstart,comm`. If the process
is gone, treat the outcome as unknown beyond the last recorded stage.
A warning at startup means the cache could not be initialized or the link
could not be updated. Check the timestamps before relying on `latest`.

```bash
# Inspect past runs, oldest first, and nonzero rows from the selected run.
jq -r '[.started_at,.deployment,.result,.phase,.duration_seconds,.run] | @tsv' "$runs"/20*/status.json
if [[ -f $run/results.tsv ]]; then awk -F '\t' '$2 != 0' "$run/results.tsv"; fi
find "$run" -name '*.log'
```

`lints.log` holds everything the lints printed (all `wrap` findings, without
colors), each under a `## ICON Warning (FILE:LINE): MESSAGE` line, where the icon is that of
its topic (eg. `grep '^## 💔'` lists the markup ones). A sync ends by printing how
many lints of each topic had findings.

`results.tsv` lists suite name, exit code and elapsed seconds. A failed
backend build or test leaves the runner's `gwernnet-tests.*` directory
with its detailed logs inside the run. The top-level logs hold failures
from the reported tests and selected commands such as Hakyll, nginx
validation, file transfers and access checks. Successful command logs are
discarded. Ordinary lint suggestions still go to the terminal. Keep the
records private as diagnostics may contain unpublished paths or content.
Old completed runs can be removed with the rest of the local cache.

Run `python3 -B build/test/test_sync_status.py -v` from the static checkout.
It uses the production status helper, transfer ordering, reporter and test
runner in a temporary wiki with fake transfers and fixtures.

## Installing local commands

The commands are linked into 4 executables: `hakyll`, & `gw-tools`,
`gw-threaded` and `gw-batch`, which act as the command whose name they are
called by (`app/Dispatch.hs`). Each `gw-*` prints its commands with `--list`,
and the installer hard-links those names to it. From a build directory, name
the command first: `cabal run gw-tools -- lintGTX`. A replaced executable is
kept in `~/.cache/gwernnet/previous-tools/`.

`build-tools.sh` installs the local executables from Cabal's completed
`all:exes` plan, using `jq` to read `cache/plan.json`. A separate
`cabal list-bin` after a long build could resolve a newer package file
and return a missing or stale executable. The installer compares the
planned targets with `gwernnet.cabal` and retries the build once on a
mismatch. It checks each executable and rechecks the manifest before
replacing any commands. It strips the installed copies, but not Cabal's
own, and leaves a command which did not change alone, so `gwa` keeps its
cache. If the targets keep changing, rerun the installer after edits settle. The build lock coordinates installers.
Leave an active build's Cabal directory to that process.

Run `python3 -B build/test/test_build_tools.py` from the static checkout
to exercise stable builds, added targets, repeated edits, stripping,
hard links and unchanged commands with fake `cabal` and `strip` executables and a
temporary home.

## Markdown checks

Run `lintMarkdown PAGE.md ...` to check drafts locally after building the
commands. The same executable replaces the full sync's Pandoc-to-plain
pipeline. It reads each file independently with the site's Markdown extensions.
An unreadable or unparseable file fails the command after the batch. Findings
are advisory. Sync puts verbose length advice in `lintMarkdown.log` in its
private run directory and prints the other findings.

`python3 -B build/test/test_lint_markdown.py` exercises the installed command,
or pass the compiled executable as its first argument. The tests extract the
production batch and backlink checks and use temporary files. No deployment
or external link checks run.

Metadata requirements belong to `Page.validateYAMLMetadata`. Sync already
checks domains on backlinks and validates highlighting, classes and syntax on
the final HTML. A collapse may have just a heading, and citations may repeat.
Broad prose, unit and dollar-sign searches match too many intentional uses to
include in full sync.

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
compiler outcomes, checking silent success and visible diagnostics. Its
deliberate failures and their logs stay inside the temporary fixture.
This keeps simulated failures out of real sync records and the system
temporary directory after the test. Run the check independently with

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

`redirectGuesser --review < missing-paths` emits one JSON object per request.
Review the source rules and competing targets before editing a map. A normalized
match is heuristic. Both modes discard redirects to the same request and
return paths through literal map entries or other proposals in the batch.
Review JSON records discarded targets in `rejected` with a `self` or `cycle` reason.
Default output omits requests with only rejected candidates. Genuine misses
still get empty placeholders. Arbitrary regex chains need human review.
`test_redirect_review.py` exercises both modes against disposable maps and files.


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

## Source previews and blog-title truncation

`test_source_preview.py` runs `source-code-markdown.py --publish` (sync.sh's
source previews) with Pandoc and the production template. Source text must stay inside one code
block even when it contains tilde/backtick fences or raw HTML. Markdown/text
tildes are preserved, unmapped extensions such as Lean/GTX still produce code
blocks, native paths are escaped, and failed conversions preserve the previous
preview. Tests cover tabs, line endings, line-limit boundaries, repeated runs,
output permissions, several files per run, the `parallel` call used by sync.sh,
the 600KB cap, reuse of pages rendered during the Hakyll run (`--render-to`,
`--rendered`) only while their input is unchanged, and Pandoc/replacement failures.

`test_blog_title.py` compiles `BlogTitleFixture.hs` against the real `Blog`
module and checks `generateBlogLink`, including the Markdown-to-HTML roundtrip.
Long labels are shortened by visible text while retaining complete formatting;
entities count as their decoded characters and embedded title links lose their
anchor wrappers inside the outer blog link. Short valid titles without embedded
links are unchanged.
Ambiguous angle-bracket text is escaped instead of silently disappearing.

Both tests run during slow sync and are silent on success. From static:

```bash
set -e
python3 build/test/test_source_preview.py
python3 build/test/test_blog_title.py
```

The source-preview test needs the normal Pandoc CLI; the blog test needs GHC
and the normal project Haskell packages. Neither depends on Cabal's
`dist-newstyle` package database or makes network requests. Existing CRLF and
syntax-highlighter final-newline normalization remain; this is a rendered
preview, not a byte-for-byte file download. Invalid UTF-8 is reported rather
than silently discarded, and its previous preview is retained.

## Backlink graph

Run `python3 build/test/test_backlinks_cli_build.py` to compile the current
backlink executable and run its lifecycle checks. To use an existing build, run
`python3 build/test/test_generate_backlinks_cli.py /path/to/generateBacklinks`. The test builds miniature sites in temporary
directories. Run `ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/BacklinkGraphTest.hs -e main`
to check graph import and forward-link queries.

Use `doc/example.html` for an HTML fixture that links to another page.
When rendering the backlink, `generateBacklinks` links back to the source
document, so `LinkIcon` checks the source URL. It assigns the archive icon
to `/doc/example.html` and the code icon to `/static/example.html`.
A root-level `example.html` produces `/example.html`, which has no matching
icon rule and stops the build. Markdown sources normally produce extensionless URLs.

Run `generateBacklinks --check` to report all invalid stored keys and pending retirements without rebuilding.
For an existing site, pass the normal **complete** list of Markdown and HTML
source filenames on stdin to `generateBacklinks --full` once. This checks all Markdown
pages (including generated indexes) and surviving previously indexed sources.
Supply intended HTML sources explicitly, particularly on initial setup or cache
recovery. Archived HTML is never discovered automatically. A listed missing
file or two files sharing a public route stops publication. To deliberately drop
all file contributions while retaining GTX, use `generateBacklinks --full --empty </dev/null`.
Subsequent default
runs replace listed files (including deleted filenames) and read all GTX
annotations. The private `.backlinks/` directory is outside the published
`metadata/**` tree. Its file-edge cache distinguishes citations in a page from
citations in its own annotation. Without that initial full snapshot, the legacy
database cannot distinguish those contributions for unlisted local files.
Replay the same stdin list when retrying a legacy partial build.
Ambiguous truncated fragment paths are reported and skipped while unrelated
backlinks still refresh. Their existing current and legacy files are recorded
in `.backlinks/protected-fragments` and preserved even if all owners disappear
later. A sole remaining owner can regenerate its output; automatic cleanup
still preserves historically ambiguous filenames.

## Link bibliographies

After installing the updated generator, run `generateLinkBibliography --rebuild`
from the wiki root once. This reconsiders existing fragments even if their
Markdown or annotation has an older timestamp. Subsequent normal runs keep
the timestamp shortcut.

`LinkBibliographyTest.hs` checks the generated HTML for neighboring essays,
relative self-links, and file fragments. It also checks retirement below the
minimum link count, empty abstracts, and preservation of output when a source
is unavailable. Long keys retain the current truncated filename mapping. If multiple records
share one filename, the generator reports the ambiguity and preserves that
file. A new filename/browser decoding protocol is not included.

## Thumbnail URL fragments

`test_thumbnail_anchors.py` exercises the private Hakyll metadata validator and
thumbnail dimension contexts, plus the real Gwern.net annotation scraper.
It generates PNG fixtures and uses ImageMagick for dimension reads; only curl
is replaced with an offline fixture. The original `#openai` URL and inversion
metadata key must survive rendering while filesystem access strips the fragment
before decoding once. Encoded literal hashes, percent signs, Unicode, spaces,
and `+` are covered, as are missing files and invalid image extensions.

Run `python3 build/test/test_thumbnail_anchors.py`. It is silent on success,
requires the normal GHC packages and ImageMagick, and runs in slow sync.
The low-level dimension reader still accepts literal filesystem names; it must
not strip hashes from paths already decoded by a caller.

## Path types

`site-path-tests` compares what each helper makes of ~55 awkward URLs with the
table `fixtures/site-paths.tsv` ('-' is no result, '!' an error). After an
intended change, write the table anew from the `static/` directory & review
its diff:

```bash
site-path-tests --print > build/test/fixtures/site-paths.tsv
```

`test_path_types.py` checks that the mistakes which `RepoFile`, `ArchiveRef`,
`LinkKey` & `Path` exist to prevent do not compile. (In tests, `import PathLiteral ()`
allows a literal URL as a `Path`.)

## Running the site generator off the live tree

To benchmark, profile or compare `hakyll build` output without touching the live
site, the network or paid APIs:

- **Scratch root**: a directory whose entries are symlinks to `~/wiki/*`, except
  real copies of `metadata/` (including `annotation/`; large read-only files like
  `embeddings.bin` may stay symlinks) and `blog/`, plus empty `_site/` and
  `_cache/`. Run with `HOME` set to a directory whose `wiki` entry is the scratch
  root, because the tools `cd` to `$HOME/wiki`. A build writes blog pages,
  annotation fragments, `metadata/annotation/id/*`, `archive.hs` and `auto.gtx`.
- **Guard stubs first in `PATH`**: `curl`, `wget`, `linkArchive.py` and browsers
  log and exit 1; a `python3` wrapper refuses `italicizer.py`, `date-guesser.py`,
  `paragraphizer.py`, `latex2unicode.py`, `tagguesser.py`, `title-cleaner.py`,
  `invertornot.py` and `download_title.py`. Unset `DISPLAY`. Page compilation
  really does call `date-guesser.py`/`italicizer.py` (paid) for un-annotated
  Wikipedia links.
- **Invocation**: production is `hakyll build +RTS -N14 -RTS` on an empty
  `_cache`/`_site`; `hakyll build 'review/*.md'` compiles only matching pages.
  Hakyll's own log lines are buffered when piped; only the stderr phase lines
  carry usable timestamps.
- **Profiling**: `cabal build exe:hakyll --enable-profiling
  --profiling-detail=toplevel-functions --builddir=<scratch>` (~15 minutes).
- **Same-state A/B**: every build mutates `metadata/` and `blog/`, so save both
  with `cp -a` and restore them between runs; build both binaries from committed
  sources (the working tree includes other uncommitted edits). Expect a
  wall-clock `refMappingFileVersion` stamp to differ in a few pages. Compare
  with `find -printf '%y %p %l'` plus `diff -rq --no-dereference`. A saved
  `_site` is ~4 GB: delete it afterwards.

## LinkLive popup checks

Whether a URL works as a live-link popup is best checked in a real browser: a
localhost page iframing the URL with the popup attributes
(`sandbox="allow-same-origin" referrerpolicy="same-origin"`, no scripts),
screenshotted with `chromium --headless=new --screenshot` (the Snap Chromium
cannot write `/tmp`; use `~/snap/chromium/common/`). A frame-blocked or failed
page renders as a flat #dddddd page with a sad-document icon, detectable by
pixel statistics.

- Always pass a normal Chrome `--user-agent`: the default `HeadlessChrome` UA
  made ~30% of real pages look blocked (Cloudflare, Akamai).
- curl is no evidence for Cloudflare sites, which challenge it by TLS
  fingerprint; a challenge seen in the browser is.
- Stanford hosts (171.64.x.x) refuse connections from the build machine: treat
  connection failures as inconclusive.
- The Internet Archive rate-limits (HTTP 429) after ~10 quick fetches: sleep ~5s
  between requests and minutes after a 429; check `id_` URLs and the page text,
  as snapshots can be login pages.
