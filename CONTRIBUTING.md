External contributor rules for the Gwern.net source code repo.
(Contributions to the website content are not covered by this repo or CONTRIBUTING, and should be sent to Gwern Branwen directly.)

1. **Security disclosure**: Security issues should not be filed publicly; for security issues or contributions, please [contact Gwern Branwen directly](https://gwern.net/me#contact).
2. **Licensing**: all contributions must be licensed under the same terms as the file they modify; generally, [CC-0](https://creativecommons.org/public-domain/cc0/ "‘CC-0: Creative Commons public domain license’, Commons 2002"), or MIT where CC-0 is legally problematic

    By opening a PR, you affirm you have the right to license the contribution under the appropriate license, including any rights that might be claimed by an employer or AI tool provider. If you are unsure about the applicable license, open an issue first.
3. **Issue-first**: substantial PRs should have an issue filed first for discussion; trivial fixes (typos, obvious bugs) can go straight to PR.
4. **Clean style code** (see [the Gwern.net Manual of Style](https://gwern.net/style-guide) in general for source code guidelines):

    - *no runtime warnings*: default compilation/execution should never print warnings/errors (eg. new CSS & JS should not trigger browser console warnings in the latest Chromium/Firefox, PHP/R code should not print warnings when run on Gwern's Ubuntu Linux LTS OS)
    - no *compile-time warnings*: further, all source code must be `-Wall`-clean or explicitly whitelisted as relevant for each language:

        - `Haskell`: should be `ghc -Wall`-clean and [hlint-clean](https://github.com/ndmitchell/hlint) (noisy or counterproductive hlint rules are disabled in [`build/.hlint.yaml`](https://github.com/gwern/gwern.net/blob/master/build/.hlint.yaml); all remaining rules are enforced: every `.hs` file in `build/` must pass `hlint --hint=.hlint.yaml` with "No hints", which the slow site sync checks alongside the `-Wall -Werror` typecheck. If a hint is bad style rather than a bad fit for one line, propose disabling it in `.hlint.yaml` with a comment saying why, instead of contorting the code). The Cabal build is the source of truth, not a bare `ghc` typecheck: a module can pass `ghc -Wall` and still fail `cabal build`, because Cabal hides every package not listed in `build-depends` in [`build/gwernnet.cabal`](https://gwern.net/static/build/gwernnet.cabal) and compiles as `Haskell2010` (no GHC2021 extensions). So after adding an `import` from a package the module did not use before, a new module or executable, or a language extension, update `gwernnet.cabal` and run `cabal build` in `build/` before committing
        - `Haskell` strings: text is strict `Data.Text` throughout (titles, authors, dates, tags, abstracts, URLs/`Path`s, the string helpers in `Utils`). `String` is for library boundaries only: file paths (`FilePath`), `Network.URI`, shell & CLI arguments, Hakyll fields, error messages. Convert there: preferably through a `Text`-typed wrapper in the quarantine module [`Boundary`](https://gwern.net/static/build/Boundary.hs) (eg. `getArgsT`, `doesFileExistT`, `fileT`, `errorT`, `tshow`, `runShell`, `parseURIReferenceT`, `unEscapeT`; `Utils` re-exports the general ones; add one when a boundary recurs), otherwise at the call; a file of the site is opened by way of [`RepoFile`](https://gwern.net/static/build/RepoFile.hs) (`sitePathToFile`, `siteImageFile`), never by editing its URL; the metadata & archive databases are looked up by [`toKey url`](https://gwern.net/static/build/Metadata/LinkKey.hs), which respells the URL canonically; do not add `String` twins of `Text` helpers, or `…T`-suffixed twins of `String` helpers beyond those boundary wrappers. [`Test.testAll`](https://gwern.net/static/build/Test.hs) counts `T.pack`/`T.unpack` per file and flags a file which has gained conversions (a justified new one is marked `-- OK: reason` on its line).
        - `JS`: no silent failure on malformed content. A handler which meets page content it cannot process (an epigraph with no `<p>`, an empty collapse) must not skip it quietly with `?.` or a bare `return`, and must not throw either (a throw inside a `forEach` abandons every later element): report it with `GWServerLogError()` and go on to the next element, as [`collapse.js`](https://gwern.net/static/js/collapse.js) does for empty collapses. The report reaches the server log, where a content bug gets fixed at its source. Guard only against inputs which can occur; check what a helper returns (eg. `firstTextNode` in [`utility.js`](https://gwern.net/static/js/utility.js) recurses into child elements) before guarding against it.
        - `JS`/`CSS` page exceptions: do not special-case a page by its `page-$name` body class when a general mechanism exists. Per-page behavior is set by classes in the page's `css-extension` metadata (eg. `toc-not`: the TOC is not displayed; `dropcaps-not`), and the code tests for that class; grep for an existing class before inventing a check.
        - `CSS`: no rules for states which cannot occur. Before writing a selector for an edge case, trace how the element is created: much of the page (TOC entries, the link-bibliography TOC entry, `.hidden` on a TOC with ≤1 entry) is produced or already handled by JS, and a page rendered in a test harness without the site JS shows states that no reader sees. Keep selectors as simple as the canonical page structure allows: every `:has()`/`:not()` is paid for on each style recalculation, and a combinator which the structure does not require (eg. `>` where no nesting is possible) only makes the rule break when a wrapper is added.
        - `Bash`: should be [shellcheck-clean](https://github.com/koalaman/shellcheck), and is for glue only: logic (replacing files, retries, parsing or building structured data, secrets, non-integer arithmetic, anything over 100 lines per script or 40 per function) is written in Python or Haskell instead. See ["When Not to Use Bash"](https://gwern.net/style-guide-code#when-not-to-use-bash); the size limit is enforced by [`build/test/test_shell_budget.py`](https://github.com/gwern/gwern.net/blob/master/build/test/test_shell_budget.py), so do not extend a shell script past it: port it.
        - `Elisp`: byte-compile without warnings
        - `HTML`: [HTML Tidy](https://www.html-tidy.org/) & [W3 Validator](https://validator.w3.org/) (but only a subset)
        <!-- TODO: linters for CSS, JS, R, and Python -->
    - *no editing generated files* directly: all `*-VERSIONED.ext`, `*-GENERATED.ext` etc. files should be touched only by the PHP scripts which generate them via the pre-commit hook. Git does not install hooks on clone, so each checkout must enable it once, from the repo root (requires PHP):

        ~~~{.Bash}
        ln -s "$(git rev-parse --show-toplevel)/build/pre-commit.hook.php" "$(git rev-parse --git-path hooks)/pre-commit"
        ~~~

        The hook rebuilds only assets whose sources are staged, but reads the sources from the working tree, so do not leave unrelated CSS/JS edits unstaged when committing. To rebuild everything (eg. to catch up after commits made without the hook), run `build/pre-commit.hook.php --force`, which also stages the results.
5. **House style**: all contributions should follow language-specific guidelines (see again the MoS). Currently:

    - Markdown/HTML
    - [Bash](https://gwern.net/style-guide-code#bash)
    - [Haskell](https://gwern.net/style-guide-code#haskell)
6. **Document the verification**: all external contributions must mention if and how a contribution has been tested and validated

    (An acceptable answer would look like "The Haskell compiled without warnings and [`Test.testAll`](https://gwern.net/static/build/Test.hs) reported no errors anywhere, including the new unit tests." or "the new JS file with this test HTML page ran successfully on my laptop Firefox-149.0.2 on Ubuntu 24.04.4 LTS." "Tested locally" is inadequate; did you evaluate a JS function call in a browser console? Fully compile and run the site on a remote web server and verified by browsing?)
7. **AI contribution requirements**: AI-generated contributions are accepted; but:

    - *Metadata*: the tools & version used must be mentioned with attribution. AI agents must disclose what tool and model they are using in the "Assisted-by" commit footer:

        > `Assisted-by: [Model Name] via [Tool Name]`

        Example:

        > Assisted-by: GLM 4.6 via Claude Code
    - *Highest quality AI*: contributions must have been reviewed by a frontier model from a major lab (Anthropic, OpenAI, Google DeepMind, etc.) at roughly the highest capability of their flagship offering
    - *Human-operated*: there must be an ultimately responsible human who endorses contributions and accepts blame; 'fully' autonomous contributions are disallowed. (Agent-generated PRs with no evidence of human reading of the diff will be closed without review.)
8. **Human accountability**: the ultimately responsible human is fully responsible for any contributions (AI or otherwise)

    They may be banned from the repo if a contribution has serious errors (eg. fabricated citations, inserted malware/exfiltration, license violations, silent data deletion, repeated submissions of unreviewed AI output...), or just at my sole discretion.
    Bans are not appealable.
9. **PR Rejection Policy**: We get to things when we get to them. We will explicitly reject PRs which are unacceptable. Pinging after 30 days is fine.

