#!/usr/bin/env bash

# Author: Gwern Branwen
# Date: 2016-10-01
# When:  Time-stamp: "2026-12-05 20:46:09 gwern"
# License: CC-0
#
# sync-gwern.net.sh: shell script which automates a full build and sync of Gwern.net. A full build is intricate, and requires several passes like generating link-bibliographies/tag-directories, running two kinds of syntax-highlighting, stripping cruft etc.
#
# This script automates all of that: it cleans up, compiles a hakyll binary for faster compilation,
# generates a sitemap XML file, optimizes the MathJax use, checks for many kinds of errors, uploads,
# and cleans up.

# key dependencies: GHC, Hakyll, curl, tidy (HTML5 version), git, urlencode
# ('gridsite-clients' package), linkchecker, fdupes, ImageMagick, exiftool, mathjax-node-page (eg.
# `git clone https://github.com/pkra/mathjax-node-page/ ~/src/mathjax-node-page && cd ~/src/mathjax-node-page && npm install`), parallel, xargs, php-cli, php-xml, libreoffice, gifsicle, tidy, libxml2-utils, nginx, libnginx-mod-http-lua, lua-filesystem,
# wget, python3 (python3-pil, python3-websockets, python3-bs4, python3-openai), php-gd, poppler-utils, ocrmypdf (with tesseract-ocr,
# ghostscript, pngquant, jbig2), docker (with a SingleFile image tagged `singlefile`: see `linkArchive.sh`)…
# optional: aspell (pre-commit spellcheck), evince (PDF viewing), par2 (`deconstruct_singlefile.php --add-fec-data`)

cd ~/wiki/ || exit 1
# shellcheck source=bash.sh
. ./static/build/bash.sh # import a bunch of Bash utilities for output formatting, checks, file IO etc: red/bold, wrap, gf/gfc/gfv/ge/gec/gev, png2JPGQualityCheck, gwmv...

# See build/test/README.md for per-run records and the meaning of each result.
# shellcheck source=sync-status.sh
. ./static/build/sync-status.sh
if ! sync_start "$@"; then
    SYNC_DIR=''
    printf 'Warning: cannot create the sync record. Continuing without it.\n' >&2
fi

DEPENDENCIES=(
  bc cabal flock curl shuf dos2unix du elinks exiftool fdupes ffmpeg file find firefox
  ghc ghci runghc hlint gifsicle git identify inotifywait jpegtran jq libreoffice
  linkchecker locate mogrify ocrmypdf pandoc parallel pdftk pdftotext img2pdf php ping
  nginx openssl optipng perl rm rsync sed tidy urlencode x-www-browser xargs xmllint
  anchor-checker.php chromium node pngnq docker
  should_image_have_outline.php mp3val wget python3
  ffprobe mid3v2 mkvpropedit mkvextract # `media-metadata.py`: audio/video title/author/date tags, read back by Annotation.Video
  tesseract gs pngquant jbig2 # `compressPDF` hides the `ocrmypdf` errors about these
) # libraries & other non-commands are checked by `checkDependency` below
declare -A ERROR_OUTPUTS
DEPENDENCIES_MISSING=()

for DEP in "${DEPENDENCIES[@]}"; do
    if ! command -v "$DEP" &> /dev/null; then
        DEPENDENCIES_MISSING+=("$DEP")
        # Attempt to run the missing command to capture its error output.
        error_msg=$({ "$DEP" 2>&1; } 2>/dev/null)
        ERROR_OUTPUTS["$DEP"]="$error_msg"
    fi
done

# Check dependencies which `command -v` cannot see: `checkDependency NAME COMMAND…` records NAME as missing if COMMAND fails.
checkDependency () {
    local name="$1" error_msg; shift
    if ! error_msg=$("$@" 2>&1); then
        DEPENDENCIES_MISSING+=("$name")
        ERROR_OUTPUTS["$name"]="$error_msg"
    fi
}
for MODULE in PIL websockets bs4 openai; do
    checkDependency "Python module '$MODULE'" python3 -c "import $MODULE"
done
for EXTENSION in gd dom; do
    checkDependency "PHP extension '$EXTENSION'" php -r "exit(extension_loaded('$EXTENSION') ? 0 : 1);"
done
# nginx's Lua module uses the Lua 5.1 ABI; there may be no standalone Lua 5.1 interpreter to ask, so look for the library itself:
luaFileSystemExists () { compgen -G '/usr/lib/*/lua/5.1/lfs.so' || compgen -G '/usr/local/lib/lua/5.1/lfs.so'; }
checkDependency "lua-filesystem (Lua 5.1 'lfs')" luaFileSystemExists
checkDependency "$HOME/src/mathjax-node-page/bin/mjpage" test -x ~/src/mathjax-node-page/bin/mjpage
checkDependency "Docker image 'singlefile' (or the Docker daemon is unavailable)" docker image inspect --format '{{.Id}}' singlefile

if [ ${#DEPENDENCIES_MISSING[@]} -ne 0 ]; then
    red "Error: missing dependencies!"
    for dep in "${DEPENDENCIES_MISSING[@]}"; do
         echo "Missing: $dep"
         # Print whatever error output was produced when attempting to run the command.
         echo "${ERROR_OUTPUTS[$dep]}"
         echo
    done
    exit 1
fi

# The Snap Chromium is chatty when handing URLs to an existing session ('Opening in existing browser session.', zygote 'Broken pipe'
# errors, ibus symlink complaints), all harmless; shadow it so the tabs opened for manual checks don't spam the sync log:
chromium () { command chromium "$@" &> /dev/null; }

# cleanup:
rm --recursive --force -- ./_cache/ ./_site/ &
## delete Emacs temporary files which tend to break the build in unpredictable ways:
find ./static/build/ -type f -name "flycheck_*.hs" -delete 2>/dev/null &
find ./ -type f -name "#*\.md#" -delete 2>/dev/null &

MIN_GB="6"
if [ "$(df --block-size=G ~/ | awk 'NR==2 {print $4}' | sed 's/G//')" -lt "$MIN_GB" ]; then
    red "Error: Less than $MIN_GB gigabytes of free space in home directory; one cannot reliably compile Gwern.net with so little space, so exiting." >&2
    exit 2
fi

if  [ -n "$(pgrep hakyll)" ]
then
    sync_stage skipped
    red "or Hakyll already running?"
else
    set -e

    # lower priority of everything we run (some of it is expensive):
    renice --priority 19 --pid "$$" &>/dev/null
    ionice --class 3     --pid "$$" &>/dev/null

    ## Parallelization: WARNING: post-2022-03 Hakyll uses parallelism which catastrophically slows down at >= # of physical cores; see <https://groups.google.com/g/hakyll/c/5_evK9wCb7M/m/3oQYlX9PAAAJ>
    N=14
    SLOW="true"
    SKIP_DIRECTORIES=""
    TODAY=$(date '+%F')

    for ARG in "$@"; do
        case "$ARG" in
            --fast) SLOW="" ;;
            --skip-directories) SKIP_DIRECTORIES="true" ;;
            *[!0-9]*) ;; # skip non-numbers
            *) N="$ARG" ;;
        esac
    done
    sync_stage preparation
    # Drain interactive edits before the build consumes generated HTML.
    # The cleanup loops below already run in the background and need ordered, synchronous edits.
    export GWSED_SYNC=1
    gwsed --wait || exit 1
    # Keep literal rules in order, flushing before any other kind of edit.
    # Each subshell has its own array. Only the batch touches files.
    rewrites=()
    s() { rewrites+=("$@"); }
    flush_rewrites() {
        local rc=0
        gwsed --batch "${rewrites[@]}" || rc=$?
        rewrites=()
        return "$rc"
    }
    export SLOW SKIP_DIRECTORIES N

    # stopwatch utility: if a command takes >30s, print out the total time and command
    # This is different from the `wrap`/'λ' logging version because it doesn't require a string label, so you can simply run `el foo`.
    ELAPSED_MIN=${ELAPSED_MIN:-30}
    el() {
        local -ir _el_start=$SECONDS
        local -i _el_status=0

        "$@" || _el_status=$?

        local -ir _el_seconds=$((SECONDS - _el_start))
        if (( _el_seconds >= ELAPSED_MIN )); then
            printf '[%ds]  $' "$_el_seconds" >&2
            printf ' %q' "$@" >&2
            printf '\n' >&2
        fi

        return "$_el_status"
    }

    if [ "$SLOW" ]; then (cd ~/wiki/ && git status) || true; fi # quickly summarize pending changes
    bold "Pulling infrastructure updates…"
    # pull from Said Achmiz's repo, with his edits overriding mine in any conflict (`-Xtheirs`) & auto-merging with the default patch text (`--no-edit`), to make sure we have the latest JS/CSS. (This is a bit tricky because the use of versioning in the includes means we get a lot of merge conflicts, for some reason.)
    (cd ./static/ && git status && timeout 5m git pull --strategy-option=theirs --no-edit --verbose 'https://gwern.obormot.net/static/.git/' master) || true


    if [ "$SLOW" ]; then
        bold "Executing string rewrite cleanups…" # automatically clean up some Gwern.net bad URL patterns, typos, inconsistencies, house-styles:
        ( set +e
          ## domain/URL rewrites:
          # gwsed previously expanded the /web/ HTTP upgrade to this entire host via gwhttp.
          s 'https://mobile.x.com' 'https://x.com'; s 'https://www.x.com' 'https://x.com'; s 'https://twitter.com/' 'https://x.com/'; s 'https://en.reddit.com/' 'https://www.reddit.com/'; s 'https://www.greaterwrong.com/posts/' 'https://www.lesswrong.com/posts/'; s 'http://web.archive.org' 'https://web.archive.org'; s 'https://youtu.be/' 'https://www.youtube.com/watch?v='; s 'http://arxiv.org' 'https://arxiv.org'; s 'https://deepmind.com' 'https://www.deepmind.com'; s 'http://en.wikipedia.org' 'https://en.wikipedia.org'; s 'v1.full' '.full'; s 'v2.full' '.full'; s 'v3.full' '.full'; s 'v4.full' '.full'; s 'v5.full' '.full'; s 'v6.full' '.full'; s 'v7.full' '.full'; s 'v8.full' '.full'; s 'v9.full' '.full'; s '.full-text' '.full'; s '.full.full' '.full'; s '.full-text' '.full'; s '.full-text.full' '.full'; s '.full.full.full' '.full'; s '.full.full' '.full'; s '.gov/labs/pmc/articles/P' '.gov/pmc/articles/P';  s 'rjlipton.wpcomstaging.com' 'rjlipton.wordpress.com'; s 'www.super-memory.com' 'super-memory.com'; s 'https://www.bldgblog.com' 'https://bldgblog.com'; s 'https://www.clinicaltrials.gov' 'https://clinicaltrials.gov'; s 'https://arxiv.org/abs//' 'https://arxiv.org/abs/'; s 'http://paulgraham.com' 'https://paulgraham.com'; s 'http://www.paulgraham.com' 'https://paulgraham.com'; s "https://www.paulgraham.com" "https://paulgraham.com"; s 'https://www.arxiv.org/' 'https://arxiv.org/'; s 'https:/gwern.net' 'https://gwern.net';
          ## NOTE: domains which are bad or unfixable are handled by a later lint. This is only for safe rewrites.

          ## link cruft rewrites:
          s '&hl=en&oi=ao' ''; s '&hl=en' ''; s '?hl=en&' '?'; s '?hl=en' ''; s '?usp=sharing' ''; s '?via%3Dihub' ''; s '.html?pagewanted=all' '.html'; s '&feature=youtu.be' ''; s '?app=desktop&' '?'; s ':443/' '/'; s ':80/' '/'; s '?s=r' ''; s '?s=61' ''; s '?sd=pf' ''; s '?ref=The+Browser-newsletter' ''; s '?ref=thebrowser.com' ''; s '?ignored=irrelevant' ''; s '](/docs/' '](/doc/'; s 'href="/docs/' 'href="/doc/'; s '.pdf#pdf' '.pdf'; s '#fromrss' ''; s '&amp;hl=en' ''; s '?rss=1' ''; s '/doc/statistics/decision-theory' '/doc/statistics/decision'; s '?ref=quillette.com' ''; s '?login=false' ''; s '?open=false#' '#'; s 'https://amp.theguardian.com/' 'https://theguardian.com/'; s '?wprov=sfti1' '';
          flush_rewrites 2>&3 || echo 'gwsed: literal cleanup failed.' >&3
          # tracking parameters with unique values ('?gclid=…', '?utm_source=…'), which no literal rule can match:
          # (`Metadata.URLCruft` also does this to compiled links & GTX keys; here, clean the sources.)
          mapfile -t rewrites < <(rg --no-config --no-ignore --only-matching --no-filename --no-line-number -g '*.{md,gtx}' \
                                     -g '!/doc/www/' -g '!/_site/' -g '!/_cache/' -g '!**/changeMetadata-backup-*/**' \
                                     -e 'https?://[^\s"'"'"'<>()\[\]{}\\|`?]+\?[^\s"'"'"'<>()\[\]{}\\|`]+' . 2>&3 |
                                  sort --unique | runghc -i./static/build ./static/build/strip-tracking.hs 2>&3)
          (( ${#rewrites[@]} == 0 )) || flush_rewrites 2>&3 || echo 'gwsed: tracking-parameter cleanup failed.' >&3
          stringReplace '&oi=ao' '' ./static/build/Config/Metadata/Author.hs; stringReplace '&hl=en' '' ./static/build/Config/Metadata/Author.hs; stringReplace '&oi=sra' '' ./static/build/Config/Metadata/Author.hs; stringReplace '?hl=en&' '?' ./static/build/Config/Metadata/Author.hs

          ## names, abbreviations, spelling errors & Americanization: the rules live in `Config.Metadata.Sitewide.sitewideRewrites`,
          ## which the annotation cleaner (`Config.Metadata.Format.htmlRewriteFixed`) shares, so they are defined exactly once.
          # Apply this contiguous block in order, searching the corpus only once.
          gwsed --sitewide 2>&3 || echo "gwsed: site-wide cleanup failed. Check the shared rewrite rules and inputs." >&3

          ## abbreviation consistency: (ie./eg./cf. are in the shared list above)
          s ' etc ' ' etc. '; s ' etc)' ' etc.)'; s ' etc,' ' etc.,'; s ' etc]' ' etc.]'; s " etc’" " etc.’"; s ' etc---' ' etc.---'; s ' etc|' ' etc.|'; s ' etc?' ' etc.?'; s ' etc;' ' etc.;'; s ' etc:' ' etc.:'; s ' etc"' ' etc."'; s ' etc[' ' etc.['; s " etc'" " etc.'"; s ' etc!' ' etc.!'; s 'etc</p>' 'etc.</p>'; s 'etc</td>' 'etc.</td>'; s ' etc—' ' etc.—'; s ' etc”' ' etc.”'; s 'etc</a>' 'etc.</a>'
          s ' Feb ' ' February '; s ' Aug ' ' August '; s ', Jr.' ' Junior'; s ' Jr.' ' Junior'; s ', Junior' ' Junior';
          s '<sup>Th</sup>' '<sup>th</sup>';
          s '(vs. ' '(versus '; s ' vs. ' ' versus '; s ' Vs. ' ' Versus '; s 'best-of-<em>N</em>' 'best-of-<em>n</em>';
          s ' yrs' ' years';
          flush_rewrites 2>&3 || echo 'gwsed: literal cleanup failed.' >&3

          # Markup-producing prose rules run on rendered text below; raw GTX edits
          # would also insert tags into native title/alt values and code examples.
          # These direct GTX edits bypass gwsed. Use the same directory
          # lock, scoped to each pass so the next gwsed can acquire it.
          ( flock 7 || exit 1
            stringReplace '<sup>St</sup>' '<sup>st</sup>' ./metadata/*.gtx &&
            stringReplace '<sup>Nd</sup>' '<sup>nd</sup>' ./metadata/*.gtx &&
            stringReplace '<sup>Rd</sup>' '<sup>rd</sup>' ./metadata/*.gtx
          ) 7< ./metadata 2>&3 || echo 'GTX ordinal cleanup failed.' >&3


          ## citation consistency:
          s ']^[' '] ^['; s 'et. al.' 'et al'; s 'et al. (' 'et al ('; s ' et al. 1'  ' et al 1'; s ' et al. 2'  ' et al 2'; s 'et al., ' 'et al '; s ' et. al ' ' et al ';
          s 'pg 1' 'pg1'; s 'pg 2' 'pg2'; s 'pg 3' 'pg3'; s 'pg 4' 'pg4'; s 'pg 5' 'pg5'; s 'pg 6' 'pg6'; s 'pg 7' 'pg7'; s 'pg 8' 'pg8'; s 'pg 9' 'pg9';
          flush_rewrites 2>&3 || echo 'gwsed: literal cleanup failed.' >&3
          # Match both patterns in one pass per file. Keep GNU grep's locale-sensitive
          # ranges for accented names. Only sed actual hits, preserving clean mtimes.
          ( set -o pipefail
            flock 7 || exit 1
            # The child Bash receives two patterns followed by the selected files.
            # shellcheck disable=SC2016
            rg --files --no-config --hidden --no-ignore --threads 8 -0 -g '*.md' -g '*.gtx' \
                -g '!**/metadata/changeMetadata-backup-*/**' . |
                xargs -0r bash -c 'grep -ElZ -e "$1" -e "$2" -- "${@:3}" || [[ $? == 1 ]]' bash \
                    '[A-Z][a-z]+ et al \([1-2][0-9]{3}[a-z]?\)' \
                    '[A-Z][a-z]+ and [A-Z][a-z]+ \([1-2][0-9]{3}[a-z]?\)' |
                xargs -0r sed -i \
                    -e 's/\([A-Z][a-z]\+\) et al (\([1-2][0-9][0-9][0-9][a-z]\?\))/\1 et al \2/g' \
                    -e 's/\([A-Z][a-z]\+\) and \([A-Z][a-z]\+\) (\([1-2][0-9][0-9][0-9][a-z]\?\))/\1 \& \2 \3/g' --
          ) 7< ./metadata 2>&3 || echo 'Citation cleanup failed.' >&3

          ## anchor errors:
          s '#allen#allen' '#allen'; s '#deepmind#deepmind' '#deepmind'; s '&org=deepmind&org=deepmind' '&org=deepmind'; s '#nvidia#nvidia' '#nvidia'; s '#openai#openai' '#openai'; s '#google#google' '#google'; s '#uber#uber' '#uber';

          ## HTML/Markdown formatting:
          s 'backlinks-not' 'backlink-not'; s ',</a>' '</a>,'; s ':</a> ' '</a>: '; s ';</a>' '</a>;'; s ' <<a href' ' <a href'; s '<em ' '<em>'; s '# External links' '# External Links'; s '# See also' '# See Also'; s '"abstract-collapse abstract"' '"abstract abstract-collapse"'; s 'class="link-auto"' ''; s '𝑂(' '𝒪('; s '</strong> and <strong>' '</strong> & <strong>'; s '<Sub>' '<sub>'; s '<Sup>' '<sup>';
          s 'class="invertible"' 'class="invert"'; s '”&gt;' '">'; s ' id="cb1"' ''; s ' id="cb2"' ''; s ' id="cb3"' ''; s ' id="cb4"' '';
          s '.svg-530px.jpg' '.svg'; s '<A Href' '<a href'; s "</a>’s" "’s</a>"; s '-530px.jpg' ''; s '-768px.png' ''; s '-768px.jpg' ''; s '—-' '—'; s 'collapse-summary' 'abstract-collapse'; s 'collapse-abstract' 'abstract-collapse';
          s 'href="ttp' 'href="http'; s '\xmlpi{\\}' ''; s '°C' '℃'; s ' degrees Celsius' '℃'; s '° C' '℃'; s '°F' '℉'; s '° F' '℉'; s '℉ahrenheit' '℉'; s '℃elsius' '℃'; s ' ℃' '℃'; s ' ℉' '℉'; s 'marginnnote' 'margin-note'; s ' <br></li>' '</li>';
          s ' <br> </li>' '</li>'; s '<psna ' '<span '; s '……' '…'; s '</strong>::' '</strong>:'; s '](//' '](/'; s '{.full-width' '{.width-full'; s '<div class="admonition">' '<div class="admonition note">'; s '](/home/gwern/wiki/' '](/'; s '](wiki/' '](/';
          s '<a href="/home/gwern/wiki/' '<a href="/'; s '.png.png' '.png'; s '.jpg.jpg' '.jpg'; s ".’</p>" "’.</p>";
          s 'Cite-Author' 'cite-author'; s 'cite-author-Plural' 'cite-author-plural'; s 'Cite-Date' 'cite-date'; s 'Cite-Joiner' 'cite-joiner'; s 'class="Cite' 'class="cite'; s 'Logotype-Tex' 'logotype-tex'; s 'Date-Range' 'date-range'; s 'Inflation-Adjusted' 'inflation-adjusted'; s 'Logotype-Latex-A' 'logotype-latex-a'; s 'Logotype-Latex-E' 'logotype-latex-e'; s 'SUbsup' 'subsup';
          # Keep the literal curly quotation marks, replacing the space with a hair space.
          # shellcheck disable=SC1112
          s '’ ”' '’ ”'
          s ' ”' ' “';
          s '[("doi","")]' ''; s '>/a>' '</a>'; s 'href="W!"' 'href="!W"'; s 'class="Logotype-Tex"' 'class="logotype-tex"'; s 'Class="Logotype-Tex"' 'class="logotype-tex"'; s '<span Class="' '<span class="';
          s 'thumbnailText: ' 'thumbnail-text: '; s '_n_=' '_n_ = ';
          s '< a href' '<a href'; s 'modifed: 20' 'modified: 20'; s 'linklive-not' 'link-live-not'; s 'pdf#pg=' 'pdf#page='; s 'PDF#pg=' 'PDF#page='; s '<hr></hr>' '<hr>'; s 'confidence: highly-likely' 'confidence: highly likely'; s 'drop-caps-de-zs' 'dropcaps-de-zs'; s 'drop-caps-kanzlei' 'dropcaps-kanzlei'; s '฿' '₿'; s 'mL/kg/day' 'mL⧸kg⧸day'; s 'μg/day' 'μg⧸day'; s 'kg/day' 'kg⧸day'; s 'mg/day' 'mg⧸day'; s 'g/day' 'g⧸day'; s 'kcal/day' 'kcal⧸day'; s 'tokens/sec' 'tokens⧸sec'; s 'kg/m<sup>2</sup>' 'kg⧸m<sup>2</sup>'; s 'ng/mL' 'ng⧸mL'; s ' g/L' ' g⧸L'; s ' mg/L' ' mg⧸L';s ' mg/L' ' mg⧸L'; s 'μg/L' 'μg⧸L'; s ' g/d' ' g⧸d'; s 'kV/m' 'kV⧸m'; s 'μg/mL' 'μg⧸mL'; s 'muons/second' 'muons⧸second'; s 'mmol/L' 'mmol⧸L'; s 'mmol/l' 'mmol⧸L'; s 'kJ/min' 'kJ⧸min';  s 'kcal/kg' 'kcal⧸kg';  s ' g/kg' ' g⧸kg';  s 'L/kg' 'L⧸kg';  s 'kcal/hour' 'kcal⧸hour';  s 'kJ/kg' 'kJ⧸kg';  s 'L/day' 'L⧸day'; s 'nmol/kg' 'nmol⧸kg'; s 'ml/kgBW/min' 'ml⧸kgBW⧸min'; s 'ml/kg/min' 'ml⧸kg⧸min'; s 'g/kg' 'g⧸kg'; s 'water/kg' 'water⧸kg'; s 'kg/h' 'kg⧸h'; s 'mg/USD' 'mg⧸USD'; s 'performance/Watt' 'performance⧸Watt'; s 'bits/character' 'bits⧸character'; s 'GB/s' 'GB⧸s'; s 'Gb/s' 'GB⧸s';
          s 'src="doc/' 'src="/doc/'; s 'href="doc/' 'href="/doc/';
          s 'link-icon-not' 'icon-not'; s '<!--<p>' '<!-- <p>'; s '</p>-->' '</p> -->';
          s '](W!' '](!W'; s '<em>𝛽</em>' '<em>β</em>'; s 'class="table-simple' 'class="table-small';
          s ' > > ' ' >> '; s '</pan>' '</span>'; s 'display:none;' 'display: none;'; s '</spam>' '</span>'; s '\U0001D4AA' '𝒪̃';
          s 'class="Editorial"' 'class="editorial"'; s '<a herf=' '<a href='; s '<a ref=' '<a href='; s '<a hrfe=' '<a href='; s '<a rhef=' '<a href='; s '<a href"$' '<a href="$'; s '<a hrref=' '<a href='; s '<a hre=' '<a href='; s '<a hef=' '<a href='; s '1-5 stars' '1–5 stars'; s '_p_<.' '_p_ < 0.'; s '<div clss=' '<div class='; s '<a hre=f"' '<a href="';

          ## TODO: duplicate HTML classes from Pandoc reported as issue #8705 & fixed; fix should be in >pandoc 3.1.1 (2023-03-05), so can remove these two rewrites once I upgrade past that:
          s 'class="odd odd' 'class="odd'; s 'class="even even' 'class="even';
          s '  ' ' '; s '​ ' ' ';
          flush_rewrites 2>&3 || echo 'gwsed: literal cleanup failed.' >&3

          # update all LW comment links from comment ID anchors to explicit '?commentId=' queries, for more reliable linking
          gf 'https://www.lesswrong.com/' ./metadata/backlinks.hs \
            | cut --delimiter='"' --field=2 \
            | sort --unique \
            | gfv -e '?commentId=' -e '#comments' \
            | ge '#[A-Za-z0-9]{17}$' | while read -r URL; do
              NEW_URL="${URL/\#/?commentId=}"
              gwsed "$URL" "$NEW_URL"
          done

        ) 3>&2 &> /dev/null &
    flock ./metadata sed -i -e 's/ data-link-?[Tt]ags="[a-z0-9 \/-]\+">/>/' ./metadata/*.gtx;
    fi

    sync_stage tools
    bold "Compiling…"
    cd ./static/build
    everyNDays 7 && cabal update &

    # Rebuild local executables in place. A cabal install per edit leaves a new
    # copy of the whole site toolchain in the shared, content-addressed store.
    sync_logged build-tools el bash ./build-tools.sh
    cabal clean # also keep any in-tree dist-newstyle out of the static upload
    ## fail early on a broken GTX database (unparseable record, invalid ID or DOI) instead of ~20 minutes into the build:
    sync_stage metadata
    (cd ../../ && sync_logged lintGTX lintGTX) || (red "lintGTX: a GTX metadata database is broken; fix it before building."; exit 4)
    ## NOTE: the generateSimilarLinks & linkSuggester runs are done at midnight by a cron job because
    ## they are too slow to run during a regular site build & don't need to be super-up-to-date
    ## anyway
    cd ../../

    # Run *after* recompiling 'checkMetadata' to ensure that we have the latest config (ie. blacklists, overrides, new rules etc.) for the lints.
    # Takes <30s, so every sync runs it (even `--fast`), & waits for it: it also cleans auto.gtx, which the steps below read.
    bold "Checking metadata…"
    λ(){ checkMetadata; }
    wrap λ "GTX metadata errors (checkMetadata)" --report sync_test_result metadata
    sync_stage generation

  if [ "$SLOW" ]; then
    # duplicates a later check but if we have a fatal link error, we'd rather find out now rather than 30 minutes later while generating annotations:
    λ(){ gf -e 'href=""' -e 'href="!W"></a>' -e "href='!W'></a>" -- ./metadata/*.gtx || true; }
    wrap λ "Malformed empty link in annotations?"

    # another early fatal check: if there is a Markdown file 'foo.md' and also a subdirectory 'foo/' in the same directory, then this will result in, later, a fatal error when one tries to compile 'foo.md' → 'foo' (the HTML file) but 'foo' (the directory) already exists.
    # Check if any files collide with directories of the same name (without the .md extension).
    # Usage: find_colliding_files [path]
    function find_colliding_files() { # GPT-3 written:
      set -euo pipefail
      path="${1:-.}"
      find "$path" -depth -type f -name "*.md" -exec sh -c '
        for file do
          path="$(dirname "$file")/$(basename "$file" ".md")"
          if [ -e "$path" ] && [ ! -L "$path" ]; then
            if [ -d "$path" ]; then
              printf "Fatal error: Directory exists with the same name as file %s\n" "$file" >&2
              exit 3
            else
              printf "Fatal error: File exists with the same name as file %s\n" "$file" >&2
              exit 4
            fi
          fi
        done' sh {} +
    }
    find_colliding_files ./

    # We update the linkSuggestions.el in a cron job because too expensive, and vastly slows down build.

    # Update the directory listing index pages: there are a number of directories we want to avoid,
    # like the various mirrors or JS projects, or directories just of data like CSVs, or dumps of
    # docs, so we'll blacklist those:
    mapfile -t DIRECTORY_TAGS < <(find doc/ fiction/ haskell/ newsletter/ nootropic/ note/ review/ sicp/ zeo/ -type d \
                      | gfv -e 'doc/www' -e 'doc/rotten.com' -e 'doc/genetics/selection/www.mountimprobable.com' \
                                        -e 'doc/biology/2000-iapac-norvir' -e 'doc/gwern.net-gitstats' -e 'doc/reinforcement-learning/armstrong-controlproblem' \
                                        -e 'doc/statistics/order/beanmachine-multistage' -e 'doc/personal/2011-gwern-yourmorals.org/' \
                                        -e 'confidential/' -e 'private/' -e 'secret/' -e 'newest/' | \
                                         sort_by_lastmodified)

    if [ -z "$SKIP_DIRECTORIES" ]; then
        bold "Updating similar-links…"
        sync_logged similar el generateSimilarLinks +RTS -N"$N" -RTS

        bold "Writing missing annotations to support link-bibliography/tag-directory updates…"
        # We add new annotations daily, but all the code in link-bib/tag-directory deal with only the current annotations which have been written out to disk as HTML snippets; thus, since that is done in the main compilation phase, the default would be that annotations would be omitted the first day and only appear the next time. This is annoying and manually working around it is even more tedious, so we provide a 'one-shot' missing-annotation mode and call that phase immediately before the lb/tag phase:
        sync_logged annotations el hakyll build +RTS -N"$N" -RTS --annotation-missing-one-shot
        # rm --recursive --force -- ./_cache/ ./_site/ & # faster than 'hakyll build clean'
        bold "Updating link bibliographies…"
        el generateLinkBibliography +RTS -N"$N" -RTS || true

        # we want to generate all directories first before running Hakyll in case a new tag was created
        bold "Building directory indexes…"
        # NOTE: at most 'directoryParallelism' (10) directories are in flight whatever -N is; -N only sets how many run at once.
        # (Was -N2 since 2026-04 OOMs, from a 20GB startup since cut to ~1GB, & a global lock which serialized all seriation.)
        sync_logged directories el generateDirectory +RTS -N8 -A64m -RTS "${DIRECTORY_TAGS[@]}"

        # ensure that the list of test-cases has been updated so we can look at <https://gwern.net/lorem-link#live-link-testcases> immediately after the current sync (rather than afterwards, delaying it to after the next sync)
        λ() { ghci -istatic/build/ ./static/build/LinkLive.hs \
                   -e 'do { l <- linkLivePrioritize; putStrLn (Text.Show.Pretty.ppShow l); }' | \
                  gfv -e ' secs,' -e 'it :: ()' -e '[]'; }
        wrap λ "Need link live whitelist/blacklisting?" &
    else
        # we don't rebuild *all* tag-directories, but we will build any empty ones (ie. newly-created ones), because otherwise they will kill a fast sync (and I'd often forget at night that it has to be a full sync after creating a tag during the day):
        mapfile -d '' -t DIRECTORIES_EMPTY < <(find ./doc/ -type f -name "index.md" -size 0 -print0)
        if (( ${#DIRECTORIES_EMPTY[@]} )); then generateDirectory "${DIRECTORIES_EMPTY[@]}"; fi
    fi
  fi

    bold "Check & update VCS…"
    (ping -q -c 5 google.com &> /dev/null && cd ./static/ && git status; git pull; git push --verbose &) || true

    # Cleanup pre:
    cd ~/wiki/ # go to site root
    bold "Building site…"

    # Make sure all videos have  3×3 filmstrip 'poster' preview images:
    for VIDEO in $(find . -type f \( -name "*.mp4" -o -name "*.webm" -o -name "*.avi" \) | gfv "doc/www/" | sort); do
        # We skip posters for videos in /doc/www/* archives from split archives because nothing sets a poster on them, so just a waste of space
        POSTER="$VIDEO-poster.jpg"
        if [ ! -f "$POSTER" ]; then
            green "Generating filmstrip poster for $VIDEO…"
            # Problem: embedded videos (e.g. https://gwern.net/lorem-multimedia#video ) all look like generic small black rectangles.
            # User has no idea what it is until they click to begin download the (possibly huge) video file.
            # This also causes layout shift as the `<video>` element expands to the proper size of the video.
            #
            # We would like user to see, on load, preview of video displayed as still image.
            # Even if uninformative, this solves the layout shift problem.
            #
            # Solution: the `poster="foo.jpg"` attribute of the HTML <video> element.
            # Its value is URL of image file, to be shown as preview (and used for layout sizing of video element),
            # prior to the user clicking to download and play video.
            #
            # Original approach: extract a single frame (e.g. frame 5). Problem: a single frame is often uninformative—
            # it might be black, a transition, or otherwise unrepresentative. Videos are temporally extended but
            # a single thumbnail discards the entire temporal dimension.
            #
            # Improved approach: generate a 3×3 filmstrip grid sampling 9 frames evenly across the video duration.
            # This restores temporal information to the thumbnail—user can see the video's progression at a glance.
            # Output dimensions match the original video dimensions (each cell is 1/3 size, tiled 3×3 = original).
            # A 2px black grid separates cells for visual clarity.
            #
            # For very short videos (<0.5s), we fall back to single-frame extraction since there's insufficient
            # temporal content to sample meaningfully.
            #
            # Note: because posters can be large (e.g. /face loads >1MB of posters), and because `<img>` lazy-loading
            # doesn't apply to posters (due to poorly-conceived standards <https://github.com/whatwg/html/issues/6636>
            # which short-sightedly implemented `poster=` as a hack without thinking about how this is reinventing
            # `<img>` badly), we don't actually use `poster=` per se. We instead use a data attribute `data-video-poster`
            # to store it, and hand-implement lazy-loading with IntersectionObservers.

            DURATION=$(ffprobe -v error -show_entries format=duration -of default=noprint_wrappers=1:nokey=1 "$VIDEO" 2>/dev/null)

            if [ -n "$DURATION" ] && [ "$(echo "$DURATION > 0.5" | bc)" -eq 1 ]; then
                SAMPLE_FPS=$(echo "scale=6; 10 / $DURATION" | bc)
                ffmpeg -y -i "$VIDEO" \
                    -vf "fps=$SAMPLE_FPS,scale=iw*sar:ih,setsar=1,scale=iw/3:ih/3,tile=3x3:nb_frames=9:padding=2:color=black" \
                    -frames:v 1 "$POSTER" 2>/dev/null;
            else
                ffmpeg -y -i "$VIDEO" \
                    -vf "select=eq(n\\,0),scale=iw*sar:ih,setsar=1" \
                    -vframes 1 "$POSTER" 2>/dev/null;
            fi

            COMPRESS_NEW=1 compressJPG "$POSTER";
        fi
    done &

    # Make sure all videos have 5×5 filmstrip 'large poster' hover images, which provide more frames & detailed metadata.
    #
    # Problem: the 3×3 poster provides a preview and fixes layout shift, but on hover users may want
    # more detail before committing to all the time watching & downloading a (potentially large) video file.
    #
    # Solution: generate a larger 5×5 filmstrip (25 frames vs 9) with video file textual metadata overlay.
    # This "$VIDEO-poster-large.jpg" is loaded on hover via JS, giving users:
    # - Better temporal coverage of video content (25 samples vs 9)
    # - Larger thumbnails for detail visibility (350px cells vs original⧸3)
    # - Metadata bar showing: filepath, duration, dimensions, file size, codec, bitrate, audio presence
    #
    # Unlike the regular poster, the large poster doesn't need to match original video dimensions
    # (no layout shift concern on hover), so we use a fixed ~1750px width for comfortable viewing.
    # High-FPS (≥48) is noted; standard frame-rates are omitted as unremarkable.
    #
    # For very short videos (<1s), we fall back to a single enlarged frame since there's
    # insufficient temporal content for meaningful sampling.
    #
    # TODO: turn into regular annotations and use video LLMs to transcribe & summarize video content using full Gwern.net context.
    # As a medium-term hack, the frontend JS will special-case knowledge of "$VIDEO-poster-large.jpg", but the right thing long-term
    # would be to make videos annotated (ie. `.video-annotated` etc) and then on hover simply pops up the annotation, which happens
    # to transclude a filmstrip, as well as everything else like ffmpeg-sourced metadata, summary, transcription of audio etc.
    generate_large_poster() {
        local DURATION WIDTH HEIGHT CODEC BITRATE FPS
        set -e
        local -r VIDEO="$1"
        local -r POSTER="${VIDEO}-poster-large.jpg"

        [[ -f "$POSTER" ]] && return 0

        # Extract all metadata in one jq call
        local PROBE
        PROBE=$(ffprobe -v error -show_format -show_streams -select_streams v:0 -of json "$VIDEO" 2>/dev/null)

        read -r DURATION WIDTH HEIGHT CODEC BITRATE FPS < <(echo "$PROBE" | jq -r '
            [.format.duration // "",
             .streams[0].width // "",
             .streams[0].height // "",
             .streams[0].codec_name // "",
             .format.bit_rate // "",
             .streams[0].r_frame_rate // ""] | @tsv')

        local HAS_AUDIO
        HAS_AUDIO=$(ffprobe -v error -select_streams a -show_entries stream=codec_type -of csv=p=0 "$VIDEO" 2>/dev/null | head -1)

        local FILESIZE
        FILESIZE=$(stat --printf="%s" "$VIDEO" 2>/dev/null || stat -f%z "$VIDEO" 2>/dev/null)

        # Format duration
        local DUR_FMT="?"
        if [[ -n "$DURATION" ]]; then
            local SECS=${DURATION%.*}
            (( SECS >= 60 )) && DUR_FMT="$((SECS / 60)):$(printf '%02d' $((SECS % 60)))" || DUR_FMT="${SECS}s"
        fi

        # Format file size
        local SIZE_FMT="?"
        if [[ -n "$FILESIZE" ]]; then
            if (( FILESIZE >= 1073741824 )); then
                printf -v SIZE_FMT "%.0fGB" "$(bc <<< "scale=1; $FILESIZE/1073741824")"
            elif (( FILESIZE >= 1048576 )); then
                printf -v SIZE_FMT "%.0fMB" "$(bc <<< "scale=1; $FILESIZE/1048576")"
            else
                printf -v SIZE_FMT "%.0fKB" "$(bc <<< "scale=0; $FILESIZE/1024")"
            fi
        fi

        # Format bitrate (if available)
        local BITRATE_FMT=""
        if [[ -n "$BITRATE" ]]; then
            printf -v BITRATE_FMT "%.1fMbps" "$(bc <<< "scale=1; $BITRATE/1000000")"
        fi

        # Format FPS (only if ≥48)
        local FPS_FMT=""
        if [[ -n "$FPS" && "$FPS" != "0/0" ]]; then
            local FPS_NUM
            FPS_NUM=$(awk -F'/' '{print ($2>0 ? int($1/$2) : $1)}' <<< "$FPS") || return 1
            (( FPS_NUM >= 48 )) && FPS_FMT="${FPS_NUM}fps"
        fi

        # Prettify codec name
        local CODEC_FMT="$CODEC"
        case "$CODEC" in
            h264|avc1) CODEC_FMT="H.264" ;;
            hevc|h265) CODEC_FMT="H.265" ;;
            vp[89]|av1) CODEC_FMT="${CODEC^^}" ;;
        esac

        # Build metadata string
        local FILEPATH="/${VIDEO#./}"
        (( ${#FILEPATH} > 80 )) && FILEPATH="...${FILEPATH: -77}"

        local AUDIO_FMT
        [[ -n "$HAS_AUDIO" ]] && AUDIO_FMT="sound" || AUDIO_FMT="no sound"

        local META_LINE="${FILEPATH}  |  ${DUR_FMT}  |  ${AUDIO_FMT}  |  ${WIDTH}×${HEIGHT}  |  ${SIZE_FMT}  |  ${CODEC_FMT}"
        [[ -n "$BITRATE_FMT" ]] && META_LINE+="  |  ${BITRATE_FMT}"
        [[ -n "$FPS_FMT" ]] && META_LINE+="  |  ${FPS_FMT}"

        # Cell dimensions (5×5 grid ≈ 1750px wide)
        local -ir CELL_WIDTH=350
        local CELL_HEIGHT
        if [[ -n "$WIDTH" && -n "$HEIGHT" && "$HEIGHT" -gt 0 ]]; then
            CELL_HEIGHT=$(( CELL_WIDTH * HEIGHT / WIDTH ))
        else
            CELL_HEIGHT=197  # default 16:9
        fi

        local TMPSTRIP SAMPLE_FPS=""
        if [[ -n "$DURATION" ]] && (( $(bc <<< "$DURATION > 1") )); then
            SAMPLE_FPS=$(bc <<< "scale=6; 26 / $DURATION") || return 1
        fi
        TMPSTRIP=$(mktemp --suffix=.jpg) || return 1
        if [[ -n "$SAMPLE_FPS" ]]; then
            ffmpeg -y -i "$VIDEO" \
                -vf "fps=$SAMPLE_FPS,scale=iw*sar:ih,setsar=1,scale=${CELL_WIDTH}:${CELL_HEIGHT},tile=5x5:nb_frames=25:padding=3:color=black" \
                -frames:v 1 "$TMPSTRIP" 2>/dev/null
        else
            ffmpeg -y -i "$VIDEO" \
                -vf "select=eq(n\\,0),scale=iw*sar:ih,setsar=1,scale=$((CELL_WIDTH * 5)):$((CELL_HEIGHT * 5))" \
                -vframes 1 "$TMPSTRIP" 2>/dev/null
        fi

        convert "$TMPSTRIP" \
            -gravity North \
            -background '#000000' \
            -splice 0x60 \
            -font IBM-Plex-Mono-Bold \
            -pointsize 24 \
            -fill white \
            -annotate +0+13 "$META_LINE" \
            "$POSTER"
        COMPRESS_NEW=1 compressJPG "$POSTER"
        rm --force "$TMPSTRIP"
    }
    for VIDEO in $(find . -type f \( -name "*.mp4" -o -name "*.webm" -o -name "*.avi" \) | gfv "doc/www/" | sort); do
        generate_large_poster "$VIDEO" &
    done

    # for use in popups, as an optimization, we provide 256px-width thumbnails of all Gwern.net locally-hosted essay/annotation JPGs/PNGs.
    # (More exotic image formats like AVIF/WebP/JPEG XL/etc are banned, and we exclude mirrors like Rotten.com or the WWW local archives as they are not browsed via popups; and we do not attempt to generate thumbnails for hotlinked images, because hotlinked images are banned and supposed to be localized.)
    # They live at /metadata/thumbnail/256px/urlencoded($IMAGE_URL):
    # eg. '/doc/ai/nn/gan/stylegan/anime/2021-01-19-gwern-stylegan2ext-danbooru2019-3x10montage-3.png' → '/metadata/thumbnail/256px/%2Fdoc%2Fai%2Fnn%2Fgan%2Fstylegan%2Fanime%2F2021-01-19-gwern-stylegan2ext-danbooru2019-3x10montage-3.png' (and must be requested double-URL-encoded).
    # Because we guarantee they will exist, we do not bother with inlining the thumbnail path into <img>/<figure> (whether by rewriting the href, adding a data-attribute, using a poster/responsive attribute, etc); the frontend JS can simply assume that one exists and try to fetch it when it needs a small version of an image, and fall back.
    # NOTE: GridSite's `urlencode` is not 8-bit-safe: it turns *every* non-ASCII byte into '%FF'. So we percent-encode bytes ourselves.
    # `urlencodeLines [KEEP]`: encode each line of stdin, leaving any characters in KEEP (eg. '/') unescaped.
    urlencodeLines() { KEEP="${1:-}" perl -pe 's{([^A-Za-z0-9._~\n-])}{index($ENV{KEEP}, $1) >= 0 ? $1 : sprintf("%%%02X", ord $1)}ge'; }
    export -f urlencodeLines
    generate_thumbnail() {
        local -r image="$1"
        local -r relative_path="${image#./}"
        local encoded_path
        encoded_path="$(urlencodeLines <<< "/$relative_path")"
        # filesystems cap filenames at 255 bytes, and each CJK character costs 9 once escaped. (Video posters are not popup thumbnails, so skip those quietly.)
        if [ "${#encoded_path}" -gt 255 ]; then
            [[ "$relative_path" == *-poster?(-large).jpg ]] || red "Cannot thumbnail (escaped filename is ${#encoded_path} > 255 bytes; rename it?): $relative_path"
            return 0
        fi
        local thumbnail_path="metadata/thumbnail/256px/${encoded_path}"
        if [ ! -f "$thumbnail_path" ]; then
            mkdir -p "$(dirname "$thumbnail_path")"
            convert "$image" -resize 256x "$thumbnail_path" && # set width to 256px but height may vary
                echo "Generated 256px-wide thumbnail: $thumbnail_path for: $relative_path"
        fi
    }
    export -f generate_thumbnail
    find ./doc/ ./static/ -type f \( -iname "*.jpg" -o -iname "*.png" \) | \
        gfv -e '/doc/www/' -e '/doc/rotten.com/' | \
        parallel --jobs "$N" generate_thumbnail &

    sync_stage hakyll
    time sync_logged hakyll hakyll build +RTS -N"$N" -RTS || (red "Hakyll errored out!"; exit 5)

    if [ "$SLOW" ]; then

        bold "Updating annotation-of-the-day…"
        ghci -istatic/build/ ./static/build/XOfTheDay.hs ./static/build/LinkMetadata.hs \
             -e 'do {md <- LinkMetadata.readLinkMetadata; aotd md; }' | \
            gfv -e ' secs,' -e 'it :: ()' -e '[]' &

        bold "Updating quote-of-the-day…"
        ghci -istatic/build/ ./static/build/XOfTheDay.hs -e 'qotd' | \
            gfv -e ' secs,' -e 'it :: ()' -e '[]' &

        bold "Updating site-of-the-day…"
        ghci -istatic/build/ ./static/build/XOfTheDay.hs -e 'sotd' | \
            gfv -e ' secs,' -e 'it :: ()' -e '[]' &
    fi

    bold "Results size:"
    du -chs ./_cache/ ./_site/
    echo "Raw file count: $(find ./_site/ -type f | wc --lines)"
    echo "Total (including hardlinks) file count: $(find ./_site/ -type f -or -type l | wc --lines)"

    # cleanup post:
    # rm -- ./static/build/hakyll ./static/build/*.o ./static/build/*.hi ./static/build/generateDirectory ./static/build/generateLinkBibliography ./static/build/generateBacklinks ./static/build/link-extractor &>/dev/null || true
    rm --recursive -- ./_cache/ &>/dev/null || true

    ## WARNING: this is a crazy hack to insert a sun horizontal rule 'in between' the first 3 sections
    ## on /index (Newest/Popular/Notable), then the Newest: Blog section, and then and the rest (starting with Statistics); the CSS for
    ## making the rule a block dividing the two halves just doesn't work in any other way, but
    ## Pandoc Markdown doesn't let you write stuff 'in between' sections, either. So… a hack.
    sed -i -e 's/section id=\"newest-blog\"/hr class="horizontal-rule-nth-1"> <section id="newest-blog"/' ./_site/index
    sed -i -e 's/section id=\"statistics\"/hr class="horizontal-rule-nth-1"> <section id="statistics"/' ./_site/index

    bold "Building sitemap.xml…"
    ## generate a sitemap file for search engines:
    ## NOTE: we generate the sitemap *before* generating syntax-highlighted .html files of everything to avoid having to exclude those (which would be tricky because how do we know if any given 'foo.html' a standalone HTML file or merely a syntax-highlighted snippet?)
    (echo "<?xml version=\"1.0\" encoding=\"UTF-8\"?> <urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">"
     ## very static files which rarely change: PDFs, images, site infrastructure:
     find -L _site/doc/ _site/static/ -not -name "*.md" -type f | gfv -e 'doc/www/' -e 'metadata/' -e '.git' -e '404' -e '/static/template/default.html' -e 'lorem' -e 'private/' | gev -e 'static/.*\..*\.html$' -e 'doc/.*\..*\.html$' -e '.hi$' -e '.o$' | \
         urlencodeLines '/' | \
         sed -e 's/_site\/\(.*\)/\<url\>\<loc\>https:\/\/gwern\.net\/\1<\/loc><changefreq>never<\/changefreq><\/url>/';
     ## Everything else changes once in a while:
     find -L _site/ -not -name "*.md" -type f | gfv -e 'static/' -e 'doc/' -e 'fulltext' -e 'lorem' -e 'metadata/' -e '.md.html' -e 'private/' | \
         gev -e '/.*/index' -e '.md$' | \
         urlencodeLines '/' | \
         sed -e 's/_site\/\(.*\)/\<url\>\<loc\>https:\/\/gwern\.net\/\1<\/loc><changefreq>monthly<\/changefreq><\/url>/';
     echo "</urlset>";) >> ./_site/sitemap.xml

    bold "Documenting all Unicode points used for font subsetting purposes…"
    rm --force -- ./metadata/unicode-all.txt &>/dev/null || true
    ## NOTE: we only look at literals; we do not attempt to decode HTML, so any escaped-only will be skipped. This is OK because nothing bad happens if we have false negatives on very rare characters (which exist only encoded), since probably it would have to use the fallback Unicode font and look ugly regardless.
    { find . -mindepth 1 \( -name '.*' -o -name '_*' \) -prune -o -type f -name '*.md' -exec cat {} +
      find ./metadata/annotation/ -mindepth 1 \( -name '.*' -o -name '_*' \) -prune -o -type f -name '*.html' -exec cat {} +
    } | LC_ALL=C grep --perl-regexp --only-matching \
          '[\xC2-\xDF][\x80-\xBF]|[\xE0-\xEF][\x80-\xBF]{2}|[\xF0-\xF4][\x80-\xBF]{3}' \
      | LC_ALL=C awk '!seen[$0]++' \
      | LC_ALL=C sort > ./metadata/unicode-all.txt
    λ(){ UNICODE_N=$(wc --lines < ./metadata/unicode-all.txt);
         [ "$UNICODE_N" -le 2100 ] && echo "$UNICODE_N"; }
    wrap λ "Many Unicode characters stopped being used?"

    bold "Generating HTML previews of document types (like MS Word)…"
    # For some document types, Pandoc doesn't support them, or syntax-highlighting wouldn't be too useful for preview popups. So we use LibreOffice to convert them to HTML.
    # <https://en.wikipedia.org/wiki/LibreOffice#Supported_file_formats>
    convert_to_html() {
        local -r EMBED_IMAGES="$1"; shift
        (( $# )) || return 0
        if [[ -f "$1" ]]; then
            convert_file "$EMBED_IMAGES" "$1"
        else
            local ext
            local -a patterns=()
            for ext in "$@"; do patterns+=(-name "*.$ext" -o); done
            # Expand the positional parameters in the worker shell.
            # shellcheck disable=SC2016
            find ./doc/ -type f \( "${patterns[@]}" -false \) -print0 \
              | xargs -0 -r -n 1 -P "$(nproc)" bash -c 'convert_file "$0" "$1"' "$EMBED_IMAGES"
        fi
    }
    convert_file() {
      (
        local -r EMBED_IMAGES="$1" FILE="$2"
        local OUTDIR WORKDIR PROFILE_URI CONVERSION_DIR GENERATED_HTML ARTIFACT DESTINATION
        local CONVERSION_OPTION="html"
        [[ -f "_site/${FILE}.html" ]] && exit 0
        OUTDIR="$(dirname -- "_site/${FILE}.html")"
        mkdir --parents -- "$OUTDIR" || exit 1
        OUTDIR="$(cd -- "$OUTDIR" && pwd -P)" || exit 1
        WORKDIR="$(mktemp --directory --tmpdir="$OUTDIR" .libreoffice.XXXXXX)" || exit 1
        trap 'rm --recursive --force -- "$WORKDIR"' EXIT
        PROFILE_URI=$(python3 -c 'from pathlib import Path; import sys; print(Path(sys.argv[1]).as_uri())' "$WORKDIR/profile") || exit 1
        CONVERSION_DIR="$WORKDIR/output"
        mkdir --parents -- "$CONVERSION_DIR" || exit 1
        if [[ "$EMBED_IMAGES" == "true" ]]; then
            CONVERSION_OPTION="html:HTML:EmbedImages"
        fi

        # Isolate both the profile and output: concurrent same-stem inputs must not
        # share LibreOffice's extension-stripped output filename or reuse stale HTML.
        GENERATED_HTML="$CONVERSION_DIR/$(basename -- "${FILE%.*}").html"
        if ! timeout 5m libreoffice --headless --norestore --nologo --nofirststartwizard \
                --convert-to "$CONVERSION_OPTION" \
                "-env:UserInstallation=$PROFILE_URI" \
                --outdir "$CONVERSION_DIR" "$FILE" > "$WORKDIR/conversion.log" 2>&1 ||
           [[ ! -s "$GENERATED_HTML" ]]; then
            printf 'LibreOffice conversion failed or produced no HTML: %s\n' "$FILE" >&2
            cat -- "$WORKDIR/conversion.log" >&2
            exit 1
        fi

        # Non-embedded spreadsheet images retain their relative filenames. Reuse
        # identical sidecars, but refuse to overwrite unrelated existing artifacts.
        shopt -s nullglob dotglob
        for ARTIFACT in "$CONVERSION_DIR"/*; do
            [[ "$ARTIFACT" == "$GENERATED_HTML" ]] && continue
            DESTINATION="$OUTDIR/$(basename -- "$ARTIFACT")"
            if [[ -e "$DESTINATION" || -L "$DESTINATION" ]]; then
                if [[ -f "$ARTIFACT" && -f "$DESTINATION" ]] && cmp --silent -- "$ARTIFACT" "$DESTINATION"; then
                    continue
                fi
                printf 'LibreOffice sidecar collision: %s (%s)\n' "$DESTINATION" "$FILE" >&2
                exit 1
            fi
        done
        for ARTIFACT in "$CONVERSION_DIR"/*; do
            [[ "$ARTIFACT" == "$GENERATED_HTML" ]] && continue
            DESTINATION="$OUTDIR/$(basename -- "$ARTIFACT")"
            # Some GNU coreutils versions (eg. 9.4) make `mv --no-clobber` exit 1 & print 'not replacing' when the
            # destination already exists, where others skip silently. So a failed `mv` is only fatal if nothing
            # was published; an existing destination is judged by the comparison below (identical = fine).
            if ! MV_ERROR="$(mv --no-clobber --no-target-directory -- "$ARTIFACT" "$DESTINATION" 2>&1)" &&
               [[ ! -e "$DESTINATION" && ! -L "$DESTINATION" ]]; then
                [[ -n "$MV_ERROR" ]] && printf '%s\n' "$MV_ERROR" >&2
                printf 'LibreOffice sidecar publication failed: %s\n' "$DESTINATION" >&2
                exit 1
            fi
            # Another conversion may have published this name after the preflight.
            if [[ -e "$ARTIFACT" || -L "$ARTIFACT" ]] &&
               ! { [[ -f "$ARTIFACT" && -f "$DESTINATION" ]] && cmp --silent -- "$ARTIFACT" "$DESTINATION"; }; then
                printf 'LibreOffice sidecar collision: %s (%s)\n' "$DESTINATION" "$FILE" >&2
                exit 1
            fi
        done
        if ! mv --no-clobber --no-target-directory -- "$GENERATED_HTML" "_site/${FILE}.html" || [[ -e "$GENERATED_HTML" ]]; then
            printf 'LibreOffice HTML publication failed: %s\n' "$FILE" >&2
            exit 1
        fi
      )
    }
    export -f convert_file

    # Convert documents with embedded images
    # HACK: LibreOffice for some reason fails if you specify the 'HTML:EmbedImages' on a spreadsheet file, even though that obviously can't be a problem (it works fine on other documents, and spreadsheets don't have images to embed, so why is it a fatal error‽), and also LibreOffice lies about the error, exiting with success, so you can't simply try a second time with the `EmbedImages` removed...
    ELAPSED_MIN=300 el convert_to_html "true" "doc" "docx" # document; routinely takes >30s, so only report if unusually slow
    # Convert spreadsheets without embedded images
    # Note: Specifying 'HTML:EmbedImages' for spreadsheets leads to failures despite being unnecessary.
    ELAPSED_MIN=300 el convert_to_html "false" "csv" "ods" "xls" "xlsx" & # spreadsheet; && mv ./2010-nordhaus-nordhaus2007twocenturiesofproductivitygrowthincomputing-appendix_html*.png ./_site/doc/cs/hardware/
    # NOTE: special-case: *very* complex multi-sheet spreadsheet with many images; HACK: LibreOffice also appears to ignore the embed option anyway, so we copy the images manually
    # convert_to_html "false" "./doc/cs/hardware/2010-nordhaus-nordhaus2007twocenturiesofproductivitygrowthincomputing-appendix.xlsx"

    wait
    set -e

    ## generate standalone syntax-highlighted source-code previews for popup usage:
    ### We skip full conversion of .json/.jsonl because they are too large & Pandoc will choke; and we truncate at 2000 lines because such
    ### long source files are not readable as popups and their complexity makes browsers choke while rendering them.
    ### (We include plain text files in this in order to get truncated versions of them.)
    ###
    #### NOTE: for each new extension, add a `find` name, and an entry in `content.js`/`LinkMetadata.is{Doc,Code}Viewable`
    # Clean the generated copies before producing the public source preview.
    sync_stage rendering
    sync_logged prepare python3 ./static/build/site_access.py prepare
    bold "Generating syntax-highlighted versions of source code files…"
    syntaxHighlight () {
        local LENGTH=2000 FILE FILEORIGINAL FILENAME EXTENSION LANGUAGE OUTPUT DIAGNOSTIC
        local -A extensionToLanguage=( ["R"]="R" ["c"]="C" ["py"]="Python" ["css"]="CSS" ["hs"]="Haskell" ["js"]="Javascript" ["patch"]="Diff" ["diff"]="Diff" ["sh"]="Bash" ["bash"]="Bash" ["html"]="HTML" ["conf"]="Bash" ["php"]="PHP" ["opml"]="Xml" ["xml"]="Xml" ["md"]="Markdown"
                                         # NOTE: we do 'text' to get a 'syntax-highlighted' version which has wrapped columns etc.
                                         # NOTE: CSV is unsupported by Pandoc skylighting, so we convert to HTML instead
                                         ["txt"]="default" ["jsonl"]="JSON" ["json"]="JSON" )
        for FILE in "$@"; do
            if ! iconv -f utf-8 -t utf-8 "$FILE" >/dev/null 2>&1; then
                red "Non-UTF-8 or unreadable input: $FILE ($(file -bi -- "$FILE"))" >&2
                return 1
            fi
            FILEORIGINAL="${FILE/_site/}"
            FILENAME=$(basename -- "$FILE")
            EXTENSION="${FILENAME##*.}"
            LANGUAGE=${extensionToLanguage[$EXTENSION]:-}
            # Highlight .md.txt as Markdown without treating it as an essay or changing its URL.
            if [[ "$FILENAME" == *.md.txt ]]; then
                LANGUAGE="${extensionToLanguage[md]}"
            fi
            OUTPUT=$(mktemp --tmpdir="$(dirname -- "$FILE")" .source-preview.XXXXXX) || return 1
            # Choose a fence from the actual preview text; never interpret source as Markdown/HTML.
            # Publish only a complete successful pipeline, preserving an existing preview on failure.
            if ! (set -o pipefail
                  python3 ./static/build/source-code-markdown.py "$FILE" "$LANGUAGE" "$LENGTH" "$FILEORIGINAL" |
                    pandoc --from=markdown+smart --preserve-tabs --write=html5 --standalone \
                           --template=./static/template/pandoc/sourcecode.html5 \
                           --metadata title="${FILE//_site\//}" |
                    ## delete annoying self-link links: Pandoc/skylighting doesn't make this configurable
                    sed -e 's/<span id="cb[0-9]\+-[0-9]\+"><a href="#cb[0-9]\+-[0-9]\+" aria-hidden="true" tabindex="-1"><\/a>/<span>/' -e 's/id="mathjax-styles" type="text\/css"/id="mathjax-styles"/'
                 ) > "$OUTPUT" 2> >(while IFS= read -r DIAGNOSTIC || [[ -n "$DIAGNOSTIC" ]]; do
                     printf '[%s] %s\n' "$FILE" "$DIAGNOSTIC" >&2
                 done); then
                rm --force -- "$OUTPUT"
                red "Source-code preview failed: $FILE" >&2
                return 1
            fi
            # mktemp starts at 0600. Keep existing permissions, or publish readable new web output.
            if ! {
                if [[ -e "$FILE.html" ]]; then
                    chmod --reference="$FILE.html" -- "$OUTPUT"
                else
                    chmod 644 -- "$OUTPUT"
                fi
            } || ! mv --force --no-target-directory -- "$OUTPUT" "$FILE.html"; then
                rm --force -- "$OUTPUT"
                return 1
            fi
        done
    }
    export -f syntaxHighlight
    set +e
    ## NOTE: run .html first to avoid duplicate files like 'foo.js.html.html'
    find _site/static/ -type f,l -name "*.html" | \
        gfv `# test fixtures are deliberately-malformed inputs (eg. Shift-JIS HTML), not source code to read` \
            -e 'static/build/test/fixtures/' | el parallel --jobs "$N" syntaxHighlight
    find _site/metadata/ -maxdepth 1 -type f,l -name "*.html" | gfv -e 'metadata/annotation/id/' | el parallel --jobs "$N" syntaxHighlight
    find _site/ -type f,l \
         -name "*.R" -or -name "*.c" -or -name "*.css" -or -name "*.hs" -or -name "*.js" -or -name "*.patch" -or -name "*.diff" -or -name "*.py" -or -name "*.sh" -or -name "*.bash" -or -name "*.php" -or -name "*.conf" -or -name "*.opml" -or -name "*.md" -or -name "*.txt" -or -name "*.json" -or -name "*.jsonl" -or -name "*.gtx" -or -name "*.xml" -or -name "*.lean" | \
        gfv \
                 `# Pandoc fails on embedded Unicode/regexps in JQuery` \
                 -e 'mountimprobable.com/assets/app.js' -e 'jquery.min.js' -e 'index.md' \
                 -e 'metadata/backlinks.hs' -e 'metadata/embeddings.bin' -e 'metadata/archive.hs' -e 'doc/www/' -e 'sitemap.xml' \
                 -e 'static/build/test/fixtures/' | el parallel --jobs "$N" syntaxHighlight

    # essays only:
    ## eg. './2012-election.md \n...\n ./doc/cs/cryptography/1955-nash.md \n...\n ./newsletter/2022/09.md \n...\n ./review/mcnamara.md \n...\n ./wikipedia-and-knol.md \n...\n ./zeo/zma.md'
    PAGES="$(find . -type f -name "*.md" | gfv -e '_site/' -e '#' -e 'static/' -e '/index' | sort --unique)"
    # Keep the line stream for pipelines and one argument per path for commands.
    mapfile -t PAGE_FILES < <(printf '%s' "$PAGES")
    # essays+tags+annotations+similars+backlinks, excluding Github-only files like '/static/{README,CONTRIBUTING}.md'
    # eg. "_site/2012-election _site/2014-spirulina _site/3-grenades ... _site/doc/ai/text-style-transfer/index ... _site/doc/anime/2010-sarrazin ... _site/fiction/erl-king ... _site/lorem-admonition ... _site/newsletter/2013/12 ... _site/note/attention ... _site/review/umineko ... _site/zeo/zma"
    PAGES_ALL="$(find ./ -type f -name "*.md" | gfv -e '_site' -e '#' -e 'static/' | sed -e 's/\.md$//' -e 's/\.\/\(.*\)/_site\/\1/'; find _site/metadata/annotation/ -type f -name '*.html' | gfv '/metadata/annotation/id/')"

    ## Pandoc/Skylighting by default adds empty self-links to line-numbered code blocks to make them clickable (as opposed to just setting a span ID, which it also does). These links *would* be hidden except that self links get marked up with up/down arrows, so arrows decorate the code-blocks. We have no use for them and Pandoc/skylighting has no option or way to disable them, so we strip them.
    bold "Stripping self-links from syntax-highlighted HTML…"
    cleanCodeblockSelflinks () {
        if [[ $(gf -e 'class="sourceCode' "$@") ]]; then
            sed -i -e 's/<a href="\#cb[0-9]\+-[0-9]\+" aria-hidden="true" tabindex="-1"><\/a>//g' -e 's/<a href="\#cb[0-9]\+-[0-9]\+" aria-hidden="true" tabindex="-1" \/>//g' -- "$@";
        fi
    }
    export -f cleanCodeblockSelflinks
    echo "$PAGES_ALL" | el parallel --jobs "$N" --max-args=50 cleanCodeblockSelflinks || true

    # reformat the JSON ID database to be more readable
    for JSON in ./metadata/annotation/id/*.json; do
        TMP=$(mktemp /tmp/XXXXXXX.json)
        jq . "$JSON" >> "$TMP" && mv "$TMP" "$JSON"
    done &

    ## use https://github.com/pkra/mathjax-node-page/ to statically compile the MathJax rendering of the MathML to display math instantly on page load
    ## background: https://joashc.github.io/posts/2015-09-14-prerender-mathjax.html installation: `git clone https://github.com/pkra/mathjax-node-page/ ~/src/mathjax-node-page && cd ~/src/mathjax-node-page && npm install`
    bold "Compiling LaTeX JS+HTML into static CSS+HTML…"
    staticCompileMathJax () {
      (
        set -o pipefail
        if (( $# != 1 )); then
            printf 'MathJax compilation requires exactly one file.\n' >&2
            exit 1
        fi
        local FILE="$1" TARGET
        TARGET=$(mktemp --tmpdir="$(dirname -- "$FILE")" .mathjax.XXXXXX) || exit 1
        trap 'rm --force -- "$TARGET"' EXIT
        if ! ~/src/mathjax-node-page/bin/mjpage --output CommonHTML --fontURL '/static/font/mathjax' < "$FILE" |
            # MathJax's generated font CSS must not block display while its font loads.
            # Labelled CommonHTML spans need a semantic math role for aria-label.
            sed -e 's/^\@font-face {/\@font-face {font-display: swap; /' \
                -e 's/<style type="text\/css">\.mjx-chtml/<style id="mathjax-styles" type="text\/css">.mjx-chtml/' | \
            sed --null-data -e 's/<span class="mjx-math" aria-label="\([^"]*\)">/<span class="mjx-math" role="math" aria-label="\1">/g' > "$TARGET"; then
            printf 'MathJax compilation failed: %s\n' "$FILE" >&2
            exit 1
        fi
        if [[ ! -s "$TARGET" ]]; then
            printf 'MathJax compilation produced empty output: %s\n' "$FILE" >&2
            exit 1
        fi
        if ! chmod --reference="$FILE" -- "$TARGET" || ! mv --force --no-target-directory -- "$TARGET" "$FILE"; then
            printf 'MathJax output publication failed: %s\n' "$FILE" >&2
            exit 1
        fi
      )
    }
    export -f staticCompileMathJax
    (find ./ -path ./_site -prune -type f -o -name "*.md" | gfv -e 'doc/www/' -e '#' -e 'static/' | sed -e 's/\.md$//' -e 's/\.\/\(.*\)/_site\/\1/';
     find _site/metadata/annotation/ -name '*.html') | xargs --max-procs=0 --max-args=1000 grep --fixed-strings --files-with-matches -e '<span class="math inline"' -e '<span class="math display"' | \
        el parallel --jobs "$N" --max-args=1 staticCompileMathJax

    # Normalize Pandoc void tags, apply prose typography, wrap fractions (1⁄2) and inline bullets (•),
    # then space links/citations and lint the result. Parse each rendered file once,
    # including indexes and annotation fragments even on --fast.
    bold "Formatting and checking rendered typography…"
    typography () { python3 ./static/build/html_text_typography.py all --lint "$@"; }
    export -f typography
    printf '%s\n' "$PAGES_ALL" | el parallel --jobs "$N" --max-args=500 typography

    gwsed "<hr />" "<hr>" &>/dev/null &
    gwsed "<hr><hr>" "<hr>" &>/dev/null &

    # 1. turn "As per Foo et al 2020, we can see." → "<p>As per Foo et al 2020, we can see.</p>" (&nbsp;); likewise for 'Foo 2020' or 'Foo & Bar 2020'
    # 2. add non-breaking character to punctuation after links to avoid issues with links like '[Foo](/bar);' where ';' gets broken onto the next line (this doesn't happen in regular text, but only after links, so I guess browsers have that builtin but only for regular text handling?), (U+2060 WORD JOINER (HTML &#8288; • &NoBreak; • WJ))
    # 3. add hair space ( U+200A   HAIR SPACE (HTML &#8202; • &hairsp;)) in slash-separated links or quotes, to avoid overlap of '/' with curly-quote
                               # -e 's/\([a-zA-Z‘’-]\)[   ]et[   ]al[   ]\([1-2][0-9][0-9a-z]\+\)/\1 <span class="etal"><span class="etalMarker">et al<\/span> <span class="etalYear">\2<\/span><\/span>/g' \
                           # -e 's/\([A-Z][a-zA-Z]\+\)[   ]\&[   ]\([A-Z][a-zA-Z]\+\)[   ]\([1-2][0-9][0-9a-z]\+\)/\1 \& \2 <span class="etalYear">\3<\/span>/g' \
    # bold "Adding non-breaking spaces…" ## TODO: rewrite <https://github.com/gwern/gwern.net/issues/55>
    # nonbreakSpace () { sed -i -e 's/\([a-zA-Z]\) et al \([1-2]\)/\1 et al \2/g' \
    #                           -e 's/\([A-Z][a-zA-Z]\+\) \([1-2]\)/\1 \2/g' \
    #                           `# "Foo & Quux 2020" Markdown → "Foo &amp; Quux 2020" HTML` \
    #                           -e 's/\([A-Z][a-zA-Z]\+\)[  ]\&amp\;[  ]\([A-Z][a-zA-Z]\+\)[  ]\([1-2][1-2][1-2][1-2]\)/\1 \&amp\;_\2 \3/g' \
    #                           `# "Foo & Quux 2020" Markdown → "Foo &amp; Quux&emsp14;2020" HTML` \
    #                           -e 's/\([A-Z][a-zA-Z]\+\) \&amp\; \([A-Z][a-zA-Z]\+\)\&emsp14\;\([1-2][1-2][1-2][1-2]\)/\1 \&amp\;_\2\&emsp14\;\3/g' \
    #                           -e 's/<\/a>;/<\/a>\⁠;/g' -e 's/<\/a>,/<\/a>\⁠,/g' -e 's/<\/a>\./<\/a>\⁠./g' -e 's/<\/a>\//<\/a>\⁠\/ /g' \
    #                           -e 's/\/<wbr><a /\/ <a /g' -e 's/\/<wbr>"/\/ "/g' \
    #                           -e 's/\([a-z]\)…\([0-9]\)/\1⁠…⁠\2/g' -e 's/\([a-z]\)…<sub>\([0-9]\)/\1⁠…⁠<sub>\2/g' -e 's/\([a-z]\)<sub>…\([0-9]\)/\1⁠<sub>…⁠\2/g' -e 's/\([a-z]\)<sub>…<\/sub>\([0-9]\)/\1⁠<sub>…⁠<\/sub>\2/g' \
    #                           -e 's/\([a-z]\)⋯\([0-9]\)/\1⁠⋯⁠\2/g' -e 's/\([a-z]\)⋯<sub>\([0-9]\)/\1⁠⋯⁠<sub>\2/g' \
    #                           -e 's/\([a-z]\)⋱<sub>\([0-9]\)/\1⁠⋱⁠<sub>\2/g' -e 's/\([a-z]\)<sub>⋱\([0-9]\)/\1<sub>⁠⋱⁠\2/g' \
    #                           -e 's/ \+/ /g' -e 's/​​\+/​/g' -e 's/​ ​​ ​\+/​ /g' -e 's/​ ​\+/ /g' -e 's/​ ​ ​ \+/ /g' -e 's/​ ​ ​ \+/ /g' -e 's/  / /g' -e 's/​ ​​ \+​/ /g' \
    #                           `# add HAIR SPACE to parenthetical links to avoid biting of the open-parenthesis (eg. '( <a href="https://tvtropes.org...">TvTropes</a>)'); note that formatting can be *outside* the <a> as well as *inside*: ` \
    #                           -e 's/ (<a / ( <a /g' -e 's/ (<strong><a / ( <strong><a /g' -e 's/ (<em><a / ( <em><a /g' -e 's/ (<span class="smallcaps"><a / ( <span class="smallcaps"><a /g' \
    #                           `# and similarly, '[foo](http)/[bar](http)' bites the '/':` \
    #                           -e 's/<\/a>\/<a /<\/a> \/ <a /g' \
    #                           -e 's/““/“ “/g' -e 's/””/” ”/g' \
    #                           `# Big O notation: '𝒪(n)' in some browsers like my Chromium will touch the O/parenthesis (particularly noticeable in /Problem-14's abstract), so add a THIN SPACE (HAIR SPACE is not enough for the highly-tilted italic):` \
    #                           -e 's/𝒪(/𝒪 (/g' \
    #                         "$@"; }; export -f nonbreakSpace;
    # find ./ -path ./_site -prune -type f -o -name "*.md" | gfv -e '#' | sed -e 's/\.md$//' -e 's/\.\/\(.*\)/_site\/\1/' | el parallel --jobs "$N" --max-args=500 nonbreakSpace || true
    # find ./_site/metadata/annotation/ -type f -name "*.html" | el parallel --jobs "$N" --max-args=500 nonbreakSpace || true

    bold "Stripping compile-time-only classes unnecessary at runtime…"
cleanClasses () {
        # Strip compile-time-only HTML class names that have no runtime effect
        # (used by Hakyll/the link-rewriter as build-system scaffolding, but
        # waste bytes once shipped to readers).
        #
        # WHY THIS USED TO BE 174 SECONDS:
        #
        # The previous form ran 7 separate '\(.*\)target \?' substitutions, with
        # '.*' greedy, against every HTML file in the corpus. Two compounding
        # costs:
        #
        #   1. 'sed --in-place' rewrites and renames every file it's given,
        #      whether or not the file actually contains any target class.
        #      The vast majority of pages do not (these classes are sparse
        #      build-system metadata), so most of the I/O was pure waste.
        #
        #   2. '\(.*\)archive-not' on a line lacking 'archive-not' still costs
        #      O(line_length) per pattern per matching 'class="': '.*' eats to
        #      end-of-line, then backtracks character-by-character looking for
        #      the literal. For pages with long lines or many class attributes,
        #      multiplied by 7 patterns, this dominates wall time. (It's also
        #      subtly buggy — '.*' can cross '>' and span into the next class
        #      attribute on the same line.)
        #
        # The rewrite below addresses both: (a) a grep pre-filter skips files
        # entirely if none of the target strings occur, and (b) each
        # substitution uses '[^"]*' (bounded to one attribute, no end-of-line
        # backtracking) with one target literal per pattern.
        #
        # ONE PATTERN PER TARGET, not a fused alternation: with leftmost-longest
        # semantics, '(class="[^"]*) (archive-not|id-not|...)' on an attribute
        # containing multiple targets matches greedily through the earlier
        # ones to maximize match length, stripping only the rightmost target
        # in a single pass. Splitting per-target sidesteps the ambiguity —
        # each pattern is unambiguous about what it removes, and 'g' correctly
        # handles repeats of the same class across the file.

        local hits
        hits=$(grep --files-with-matches --extended-regexp --no-messages \
            '(archive-not|id-not|link-annotated-not|link-auto|link-live-not|link-modified-recently-not)' \
            "$@") || return 0
        [ -z "$hits" ] && return 0

        # shellcheck disable=SC2086  # deliberate word-splitting of $hits
        sed --in-place --regexp-extended \
            `# Mid- and end-of-attribute occurrences: a target preceded by a` \
            `# space inside class="...". '[^"]*' keeps us inside one attribute;` \
            `# '\b' prevents 'archive-not' from partial-matching some longer` \
            `# hypothetical class name like 'archive-not-really'.` \
            -e 's/(class="[^"]*) archive-not\b/\1/g' \
            -e 's/(class="[^"]*) id-not\b/\1/g' \
            -e 's/(class="[^"]*) link-annotated-not\b/\1/g' \
            -e 's/(class="[^"]*) link-auto\b/\1/g' \
            -e 's/(class="[^"]*) link-live-not\b/\1/g' \
            -e 's/(class="[^"]*) link-modified-recently-not\b/\1/g' \
            `# Start-of-attribute occurrences: target is the first class listed,` \
            `# so it has no leading space — the patterns above cannot fire. We` \
            `# use a fused alternation here because there is at most one such` \
            `# leading target per attribute, so the leftmost-longest issue does` \
            `# not apply. Trailing space is optional to handle the lone case` \
            `# (class="archive-not"), which collapses to class="".` \
            -e 's/class="(archive-not|id-not|link-annotated-not|link-auto|link-live-not|link-modified-recently-not) ?/class="/g' \
            `# Garbage-collect any class attribute that was emptied entirely by` \
            `# the steps above (e.g. <a class="archive-not"> -> <a class="">` \
            `# -> <a>), including the leading space so we don't leave "<a >".` \
            -e 's/ class=""//g' \
            $hits
    }; export -f cleanClasses
    echo "$PAGES" | sed -e 's/\.md$//' -e 's/\.\/\(.*\)/_site\/\1/' | el parallel --jobs "$N" --max-args=500 cleanClasses || true
    # TODO: rewriting in place doesn't work because of the symbolic links. need to copy ./metadata/ instead of symlinking?
    find ./_site/metadata/ -type f -name "*.html" | el parallel --jobs "$N" --max-args=500 cleanClasses || true

    # HACK: clean up classes mangled by title-casing in the sources. (The cause was `Typography.titlecase'` capitalizing inside HTML tags; it now preserves tags, so this should only matter for old text.)
    (s 'cite-author-Plural' 'cite-author-plural' ; s 'Date-Range' 'date-range' ; s 'Inflation-Adjusted' 'inflation-adjusted' ; s 'Logotype-Latex-A' 'logotype-latex-a' ; s 'Logotype-Latex-E' 'logotype-latex-e' ; s 'SUbsup' 'subsup'; s 'Cite-Joiner' 'cite-joiner'; s '<span class="Poem"' '<span class="poem"'; s '<div class="Poem"' '<div class="poem"'; s '<span class="SMallcaps">' '<span class="smallcaps">'; flush_rewrites ) > /dev/null;
    wait;

  if [ "$SLOW" ]; then
    # Testing compilation results:
    set +e

    λ(){
         echo "$PAGES_ALL" | xargs grep --fixed-strings -l --color=always -e '<span class="math inline">' -e '<span class="math display">' -e '<span class="mjpage">' | \
                                     gfv -e '/coin-flip' -e '_site/conscientiousness' -e '/lorem' -e '/order-statistic' -e 'conference-size' \
                                -e 'doc%2Fmath%2Fhumor%2F2001-borwein.pdf' -e 'performance-pay-nobel.html' -e 'w28340%2Fw28340.pdf';
       }
    wrap λ "Warning: unauthorized LaTeX users somewhere"

    λ(){ VISIBLE_N=$(wc --lines < ./_site/sitemap.xml); [ "$VISIBLE_N" -le 20000 ] && echo "$VISIBLE_N" && exit 6; }
    wrap λ "Sanity-check number-of-public-site-files in sitemap.xml failed"

    λ(){ gf '%FF' ./_site/sitemap.xml | head; }
    wrap λ "Mangled non-ASCII URLs in sitemap.xml (byte-unsafe URL-encoder?)"

    ## the frontend assumes every local image has a thumbnail (names too long to exist were already reported by `generate_thumbnail`):
    λ(){ LC_ALL=C comm -23 <(find ./doc/ ./static/ -type f \( -iname "*.jpg" -o -iname "*.png" \) | gfv -e '/doc/www/' -e '/doc/rotten.com/' | \
                        sed -e 's/^\.//' | urlencodeLines | awk 'length($0) <= 255' | LC_ALL=C sort) \
                  <(find ./metadata/thumbnail/256px/ -type f -size +0 -printf '%f\n' | LC_ALL=C sort); }
    wrap λ "Images without a 256px thumbnail at the name the frontend requests"

    λ(){ COMPILED_N="$(find -L ./_site/ -type f | wc --lines)"
         [ "$COMPILED_N" -le 115000 ] && echo "File count: $COMPILED_N" && exit 7;
         COMPILED_BYTES="$(du --summarize --total --dereference --bytes ./_site/ | tail --lines=1 | cut --field=1)"
         [ "$COMPILED_BYTES" -le 100000000000 ] && echo "Total filesize: $COMPILED_BYTES" && exit 8; }
    wrap λ "Sanity-check: number of files & file-size too small?"

    λ(){ SUGGESTIONS_N=$(wc --lines < ./metadata/linkSuggestions.el); [ "$SUGGESTIONS_N" -le 6000 ] && echo "$SUGGESTIONS_N"; }
    wrap λ "Link-suggestion database broken?"
    λ(){ BACKLINKS_N=$(wc --lines < ./metadata/backlinks.hs);         [ "$BACKLINKS_N"   -le 180000 ] && echo "$BACKLINKS_N"; }
    wrap λ "Backlinks database broken?"

    λ(){ ANNOTATION_FILES_N=$(find ./metadata/annotation/ -maxdepth 1 -type f | wc --lines);
         [ "$ANNOTATION_FILES_N"   -le 19000 ] && echo "$ANNOTATION_FILES_N"; }
    wrap λ "Annotation files are missing?"
    λ(){ BACKLINKS_FILES_N=$(find ./metadata/annotation/backlink/ -type f | wc --lines);
         [ "$BACKLINKS_FILES_N"    -le 28500 ] && echo "$BACKLINKS_FILES_N"; }
    wrap λ "Backlinks files are missing?"
    λ(){ SIMILARLINKS_FILES_N=$(find ./metadata/annotation/similar/ -type f | wc --lines);
         [ "$SIMILARLINKS_FILES_N" -le 11000 ] && echo "$SIMILARLINKS_FILES_N"; }
    wrap λ "Similar-links files are missing?"

    ## Range transcludes use #start:end, #start:, #:end, or #:. Warn on obsolete double hashes in local URLs, not prose headings or external fragments.
    LEGACY_RANGE_RE="(^|[[:space:]\"'(])(https://gwern[.]net)?/([^/#[:space:]\"'<>)]([^#[:space:]\"'<>)]*)?)?#[^[:space:]\"'<>)]*#"
    λ(){ ge -- "$LEGACY_RANGE_RE" metadata/*.gtx metadata/*.hs; }
    wrap λ "Obsolete double-hash range links in metadata (use #start:end)?"

    λ(){ ge -- '^http.*/[[:graph:]]+[0-9]–[0-9]' ./metadata/*.gtx ./metadata/*.hs || true;
         gf -- '–' ./metadata/*.hs || true; }
    wrap λ "En-dashes in URLs?"

    # eg. 'forum.evageeks.org/index.phpprofile.php?…': a bulk rewrite once glued 'index.php' onto the following path segment.
    λ(){ find . -name '*.md' -not -path './_site/*' -not -path './doc/www/*' -print0 | xargs -0 cat -- ./metadata/*.gtx | \
             grep -E -o 'https?://[^ )"<>]*\.(php|aspx?|cgi|html?|jsp)[a-z]+\.(php|aspx?|cgi|html?|jsp)\b[^ )"<>]*' | sort -u; }
    wrap λ "URLs with 2 file extensions glued together (a mangled path, like 'index.phpprofile.php')?"

    λ(){ gf -e 'http' ./metadata/*.hs ./metadata/*.gtx | gfv -e 'https://en.wikipedia.org/wiki/' -e '10/arc-1-gestation/1' -e 'the-elves-leave-middle-earth-' -e '2011/05/from-the-bookcase-no-2' -e 'd-a-rovinskiis-collection-of-russian-lubki-18th' -e 'commons.wikimedia.org/wiki/File:Flag_of_the_NSDAP_' | gf -e "%E2%80%93" -e "%E2%80%94" -e "%E2%88%92"; }
    wrap λ "*Escaped* En/em/minus dashes in URLs?"

    λ(){ gf -e "\\\\" ./static/css/*.css; }
    wrap λ "Warning: stray backslashes in CSS‽ (Dangerous interaction with minification!)"

    λ(){ echo "$PAGES_ALL" | find ./ -type f -name "*.md" | grep --fixed-strings -v -e '_site/' -e 'static/' -e 'Modafinil' -e 'Blackmail' | sed -e 's/\.md$//' -e 's/\.\/\(.*\)/_site\/\1/' | xargs grep --fixed-strings --with-filename --color=always -e '!Wikipedia' -e '!W'")" -e '!W \"' -e ']( http' -e ']( /' -e '](#fn' -e '!Margin' -e '<span></span>' -e '<span />' -e '<span/>' -e 'http://gwern.net' -e 'http://www.gwern.net' -e 'https://www.gwern.net' -e 'https//www' -e 'http//www'  -e 'hhttp://' -e 'hhttps://' -e ' _n_s' -e '/journal/vaop/ncurrent/' -e '://bit.ly/' -e 'remote/check_cookie.html' -e 'https://www.biorxiv.org/node/' -e '/article/info:doi/10.1371/' -e 'https://PaperCode.cc' -e '?mod=' -e 'www.researchgate.net' -e '.pdf&amp;rep=rep1&amp;type=pdf' -e '.pdf&rep=rep1&type=pdf' -e ".pdf#subsection" -e ".pdf#Appendix" -e 'linkinghub.elsevier.com' -e 'https://www.youtube.com/watch?t=' | \
         ge -e 'https://web.archive.org/web/.*gwern\.net.*' -e 'Blackmail';
       }
    wrap λ "Stray or bad URL links in Markdown-sourced HTML."

    ## Whitelist of HTML classes & data-attributes which are authorized for use. Any new classes/attributes should be added here.
    λ(){
        # parse all HTML files, print out classes to a unique newline-delimited list, and return classes not in the whitelist, for detailed examination as either bugs or new classes to whitelist:
        declare -a html_classes_whitelist=(
            "see-also-append" "archive-not" "archive-local" "author" "full-authors-list" "aux-links"
            "backlink-not" "backlinks" "backlinks-append" "aux-links-append" "aux-links-transclude-file" "bash"
            "Bash" "book-review-author" "book-review-date" "book-review-rating" "book-review-title" "cite-author"
            "cite-author-plural" "cite-date" "date" "display" "email" "external-page-embed"
            "id-not" "inflation-adjusted" "logotype-tex" "logotype-latex" "logotype-latex-a" "logotype-latex-e"
            "link-annotated" "link-annotated-not" "link-annotated-partial" "link-live" "link-page" "link-page-not" "link-tag" "link-tags"
            "image-annotated" "image-annotated-not" "image-annotated-partial" "image-modified-recently" "link-modified-recently" "page-created-recently"
            "cite" "cite-joiner" "collapse" "collapse-small" "columns" "directory-indexes-downwards" "directory-indexes-upwards"
            "epigraph" "even" "figures" "float-right" "float-left" "logo" "footer-logo" "footnote-ref" "full-width"
            "haskell" "header" "heading" "horizontal-rule-nth-1" "horizontal-rule-nth-2" "horizontal-rule-nth-3" "horizontal-ruler-symbol" "icon-not" "icon-special"
            "icon-single-white-star-on-black-circle" "icon-manicule-left" "icon-manicule-right"
            "icon-book-open-solid" "icon-gear-solid" "icon-magnifying-glass" "icon-message-slash-solid" "icon-moon-solid" "icon-sun-solid" "icon-eye-slash-solid"
            "inline" "invert" "invert-auto" "invert-not" "colors-invert"
            "javascript" "content-transform-not" "link-live-not"
            "math" "odd" "page-thumbnail" "pascal" "python" "Elisp" "reader-mode-selector-inline"
            "smallcaps" "smallcaps-not" "sourceCode" "subsup" "table-small" "table-sort-not" "width-full"
            "TOC" "uri" "at" "bu" "c1" "c2"
            "c3" "c4" "c5" "c6" "c7" "c8"
            "c9" "c10" "cf" "co" "dv" "fu"
            "kw" "op" "s1" "st" "reader-mode" "reader-mode-style-not" "reader-mode-not" "reader-mode-disable-when-here" "reader-mode-disable-when-clicked"
            "print-mode-not"
            "scrape-abstract-not" "abstract" "abstract-small" "abstract-collapse" "abstract-collapse-only" "admonition" "admonition-title"
            "book-review-meta" "book-review-review" "tip" "xml" "yaml" "YAML" "warning" "al" "an"
            "bn" "cn" "cv" "do" "dt" "er"
            "error" "ex" "fl" "im" "in" "ot"
            "pp" "re" "sc" "ss" "va" # NOTE: no "citation": it would mean Pandoc citation syntax is enabled again & is parsing '@handles' (see `Utils.markdownExtensions`)
            "directory-indexes" "directory-indexes-sideways" "display-pop-not" "footnote-back" "footnotes" "image-focus-not"
            "include" "include-strict" "include-lazy" "include-annotation" "include-even-when-collapsed" "include-spinner-not"
            "include-unwrap" "include-block-context" "include-omit-metadata" "include-content"
            "include-content-no-header" "include-block-context-expanded" "include-annotation-core" "include-annotation-partial" "include-content-core" "margin-note" "markdownBody"
            "mjpage" "mjpage__block" "mjx-base" "mjx-box" "MJXc-display" "mjx-cell"
            "mjx-char" "mjx-charbox" "mjx-chtml" "MJXc-space1" "MJXc-space2" "MJXc-space3"
            "MJXc-stacked" "MJXc-TeX-ams-R" "MJXc-TeX-cal-R" "MJXc-TeX-main-R" "MJXc-TeX-math-I" "MJXc-TeX-size1-R"
            "MJXc-TeX-size2-R" "MJXc-TeX-size3-R" "MJXc-TeX-size4-R" "mjx-delim-h" "mjx-delim-v" "mjx-denominator"
            "mjx-itable" "mjx-line" "mjx-math" "mjx-mfrac" "mjx-mi" "mjx-mn"
            "mjx-mo" "mjx-mrow" "mjx-mspace" "mjx-msqrt" "mjx-mstyle" "mjx-msubsup"
            "mjx-msup" "mjx-mtext" "mjx-munderover" "mjx-numerator" "mjx-op" "mjx-over"
            "mjx-row" "mjx-stack" "mjx-sub" "mjx-sup" "mjx-surd" "mjx-texatom"
            "mjx-TeXmathchoice" "mjx-under" "mjx-vsize" "tabular-nums" "new" "outline-not" "outline"
            "warning" "markdown-body" "similars" "similars-append" "similar-links-search" "text-center" "text-right"
            "abstract-tag-directory" "page-description-annotation" "link-bibliography" "link-bibliography-append" "expand-on-hover" "tag-index-link-bibliography-block"
            "doc-index-tag-short" "decorate-not" "quote-of-the-day" "interview"
            "dropcap-dropcat" "desktop-not" "mobile-not" "adsense" "years-since" "date-range"
            "^page-[a-z0-9-]+"
            "test-april-fools-2024" "test-april-fools-2025" "test-april-fools-2026" "test-christmas" "test-easter"
            "test-halloween" "triptych" "logo-image" "dropcap-cheshire" "dropcap-de-zs" "dropcap-gene-wolfe"
            "dropcap-goudy" "dropcap-kanzlei" "dropcap-ninit" "dropcap-not" "dropcaps-cheshire"
            "dropcaps-de-zs" "dropcaps-dropcat" "dropcaps-gene-wolfe" "dropcaps-goudy" "dropcaps-kanzlei"
            "dropcaps-yinit" "dropcap-yinit" "dropcaps-not"
            "display-entry" "disable-the-not-chosen" "display-random-1" "display-random-2" "display-random-3" "display-random-4" "display-random-5" "display-random-6" "display-random-7" "display-random-8" "display-random-9" "display-random-10"
            "level1" "level2" "level3" "level4" "level5" "level6" "level7"
            "footnotes-end-of-document" "note" "bibtex" "Bibtex" "c" "C" "ch" "cpp" "Cpp" "cs" "CS"
            "css" "CSS" "d" "D" "diff" "Diff" "Haskell" "html" "HTML" "JavaScript"
            "json" "JSON" "markdown" "Markdown" "Python" "r" "R" "RNN" "scheme" "Scheme" "vs" "wa" "XML"
            "completion-status" "collapsible" "me" "new-essays" "new-links" "site" "accesskey"
            "dark-mode-selector-inline" "extracts-mode-selector-inline" "help-mode-selector-inline" "search-mode-selector-inline" "toolbar-mode-selector-inline"
            "link-bibliography-context" "extract-not" "fraction" "separator-inline" "dark-mode-invert" "dark-mode-enable-when-here" "dark-mode" "light-mode-re-enable-when-here"
            "prefetch" "prefetch-not" "poem" "poem-html" "redirect-from-id" "toc-not" "index" "editorial" "wrap-not" "display-not"
            "noscript-container" "filesize" "filesize-bytes" "filesize-percentage" "filesize-not"
            "line-numbered" "line-numbered-reverse" "poem-interlude" "clear-floats"
            "default" # `~~~{.default}`: code block without syntax highlighting
        )
        html_dataattributes_whitelist=("data-amount-current" "data-amount-original" "data-href-mobile" "data-image-height" "data-image-width" "data-include-selector-not" "data-include-template" "data-inflation" "data-link-content-type" "data-link-icon" "data-link-icon-color" "data-link-icon-type" "data-progress-percentage" "data-redirect-from-id" "data-target-id" "data-url-archive" "data-url-iframe" "data-url-original" "data-year-current" "data-year-original" "data-icon-x-position" "data-aspect-ratio" "data-demo-type" "data-doi" "data-id-ref")
        html_classes_regexpattern=$(IFS='|'; echo "${html_classes_whitelist[*]}|${html_dataattributes_whitelist[*]}") # NOTE: must be joined by '|', not a space, or the 2 entries at the seam never match
        html_classes=$(echo "$PAGES_ALL" | xargs --max-procs=0 --max-args=500 ./static/build/htmlAttributesExtract.py | tr ' ' '\n' | sort --unique)

        echo "$html_classes" | gev --line-regexp "$html_classes_regexpattern" --

        # Check for whitelisted classes *not* present, suggesting a typo or stale entry in the whitelist:
        for class in "${html_classes_whitelist[@]}"; do
            if ! gev --line-regexp --quiet "$class" <<< "$html_classes"; then
                echo "'""$class""' is not in HTML classes"
            fi
        done

        # Check for collisions: detect if any class/data-attribute appears multiple times in extracted HTML
        # eg. like '.link-live turning into 'data-link-live' (for class → data) or 'data-filesize-bytes' turning into '.data-filesize-bytes', (data → class).
        # TODO: this is wrong and incomplete
        # collision_check=$(echo "$PAGES_ALL" | xargs --max-procs=0 --max-args=500 ./static/build/htmlAttributesExtract.py | \
        #                       while IFS= read -r line; do
        #                           # Split each line into individual classes/attributes
        #                           echo "$line" | tr ' ' '\n'
        #                       done | sort | uniq --count | sort --reverse --numeric | awk '$1 > 1 {print $1 " occurrences: " $2}')

        # if [ -n "$collision_check" ]; then
        #     red "⚠ Potential collisions detected:"
        #     echo "$collision_check"
        # fi

        # Check for HTML IDs that match whitelisted classes/data-attributes (likely typos where
        # someone wrote id="foo" instead of class="foo"):
        html_ids=$(echo "$PAGES_ALL" | gfv -e '/lorem' | xargs --max-procs=0 --max-args=500 ./static/build/htmlAttributesExtract.py | \
                       grep '^id:' | sed 's/^id://' | sort --unique | gev -e '^link-bibliography$' -e '^similars$' -e '^TOC$' )

        # Build a plain-string-only pattern (exclude regex entries like "^page-[a-z0-9-]+")
        id_collision_whitelist=()
        for entry in "${html_classes_whitelist[@]}" "${html_dataattributes_whitelist[@]}"; do
            # Skip entries containing regex metacharacters
            if [[ ! "$entry" =~ [\^\$\[\]\*\+\?] ]]; then
                id_collision_whitelist+=("$entry")
            fi
        done

        if [ -n "$html_ids" ]; then
            id_collision_pattern=$(IFS='|'; echo "${id_collision_whitelist[*]}")
            suspicious_ids=$(echo "$html_ids" | ge --line-regexp "$id_collision_pattern" || true)
            if [ -n "$suspicious_ids" ]; then
                red "⚠ HTML IDs matching whitelisted classes/data-attributes (possible typos - should be class/data-attr instead of id?):"
                echo "$suspicious_ids"
            fi
        fi
    }
    wrap λ "Mysterious HTML classes in compiled HTML? (Add to whitelist or fix.)"

    # The class check above cannot see this, because its HTML parser lowercases attribute names; nor can Tidy, because HTML attribute names are case-insensitive.
    λ(){ echo "$PAGES_ALL" | xargs --max-procs=0 --max-args=500 grep --extended-regexp --only-matching --with-filename -e '<[a-z]+ ([^>]* )?(Class|Title|Href|Id|Style|Data-[A-Za-z-]+)="[^"]*"' | cut --characters=1-300; }
    wrap λ "Capitalized HTML attributes in compiled HTML: title-casing mangled a tag? (See 'Typography.titlecase''.)"

    λ(){ echo "$PAGES_ALL" | gfv 'hafu' | xargs grep --fixed-strings --with-filename --invert-match -e ' tell what Asahina-san' -e 'contributor to the Global Fund to Fight AIDS' -e 'collective name of the project' -e 'model resides in the' -e '{.cite-' | \
             gec -e "[)}]'s " -e '<a([[:space:]][^>]*)?>\?' -e '</a>s';
       }
    wrap λ "Punctuation like possessives should go *inside* the link (unless it is an apostrophe in which case it should go outside due to Pandoc bug #8381)."
    ## NOTE: 8381 <https://github.com/jgm/pandoc/issues/8381> is a WONTFIX by jgm, so no solution but to manually check for it. Fortunately, it is rare.

    # λ(){ echo "$PAGES_ALL" | xargs --max-args=100 elinks -dump |

    # check YAML metadata properties; properties should either have 1 or none, usually.
    # Upstream Pandoc will only warn on duplicate YAML keys (<https://github.com/jgm/pandoc/issues/10312>)
    # but we want to check more than that.
    count       () { ge --count "$@"; }
    moreThanOne () { gev -e ':1$' -e ':0$'; }
    λ(){ count '^title:'           "${PAGE_FILES[@]}" | moreThanOne
         count '^description:'     "${PAGE_FILES[@]}" | moreThanOne
         count '^author:'          "${PAGE_FILES[@]}" | moreThanOne
         count '^created:'         "${PAGE_FILES[@]}" | moreThanOne
         count '^modified:'        "${PAGE_FILES[@]}" | moreThanOne
         count '^status:'          "${PAGE_FILES[@]}" | moreThanOne
         count '^thumbnail:'       "${PAGE_FILES[@]}" | moreThanOne
         count '^thumbnail-text:'  "${PAGE_FILES[@]}" | moreThanOne
         count '^thumbnail-css:'   "${PAGE_FILES[@]}" | moreThanOne
         count '^confidence:'      "${PAGE_FILES[@]}" | moreThanOne
         count '^importance:'      "${PAGE_FILES[@]}" | moreThanOne
         count '^css-extension:'   "${PAGE_FILES[@]}" | moreThanOne
       }
    wrap λ "Essays with redundant or duplicate metadata fields (must have no more than one of any!)"

    λ(){ echo "$PAGES_ALL" | xargs grep --with-filename 'thumbnail: /doc/.*/.*\.svg$'; }
    wrap λ "SVGs don't work as page thumbnails in Twitter (and perhaps many other websites), so replace with a PNG."

    λ(){ ge 'https?://.*https?://' ./metadata/archive.hs | `# two URLs in one, not merely a URL which mentions 'http' (eg. 'github.com/httpwg/http-core')` \
             gfv -e 'web.archive.org' -e 'ndhadeliver.natlib.govt.nz/webarchive/' -e 'https-everywhere' -e 'check_cookie.html' -e 'translate.goog' -e 'archive.md' -e 'webarchive.loc.gov' -e 'https://http.cat/' -e '//)' -e 'https://esolangs.org/wiki////' -e 'https://ansiwave.net/blog/sqlite-over-http.html' -e 'addons.mozilla.org/en-US/firefox/addon/' -e 'httparchive.org/' -e 'github.com/phiresky/' -e 'github.com/psanford/' -e 'stackoverflow.com/questions/' -e 'https://www.latent.space/p/sim-ai#%C2%A7websim-httpswebsimai';
         ge 'https://web.archive.org/web/[0-9]+/https?://web.archive.org/http' ./metadata/archive.hs ./metadata/backlinks.hs ./metadata/sites.hs;
         gf -e '#org=' ./metadata/archive.hs ./metadata/backlinks.hs ./metadata/sites.hs | ge -e 'page=[0-9]+'; # check for unnecessary 'org=' uses like 'https://arxiv.org/abs/2507.20534#org=moonshot', which should just be '#moonshot'
         ge -e "http[[:alnum:]]+\\\\" -- ./metadata/archive.hs ./metadata/backlinks.hs ./metadata/sites.hs; }
    wrap λ "Bad URL links in archive database (and perhaps site-wide?)."

    λ(){ echo "$PAGES_ALL" | xargs grep --fixed-strings --with-filename --color=always -e '<div>' -e '<div class="horizontal-rule-nth-1" />' -e '<div class="horizontal-rule-nth-2" />' -e '<div class="horizontal-rule-nth-3" />' -e ':::' | gfv -e 'I got around this by adding in the Hakyll template an additional'; }
    wrap λ "Stray <div>?"

    λ(){ echo "$PAGES_ALL" | xargs --max-args=500 grep --fixed-strings --with-filename --color=always -e 'invertible-not' -e 'invertible-auto' -e '.invertible' -e '.invertibleNot' -e '.invertible-Not' -e '{.Smallcaps}' -e '{.sallcaps}' -e '{.mallcaps}' -e '{.small}' -e '{.invertible-not}' -e 'no-image-focus' -e 'no-outline' -e 'idNot' -e 'backlinksNot' -e 'abstractNot' -e 'displayPopNot' -e 'small-table' -e '{.full-width' -e 'collapseSummary' -e 'collapse-summary' -e 'tex-logotype' -e ' abstract-not' -e 'localArchive' -e 'backlinks-not' -e '{.}' -e "bookReview-title" -e "bookReview-author" -e "bookReview-date" -e "bookReview-rating" -e 'class="epigraphs"' -e 'data-embedding-distance' -e 'data-embeddingdistance' -e 'data-linktags' -e 'link-auto-first' -e 'link-auto-skipped' -e 'local-archive-link' -e 'drop-caps-de-kanzlei' -e '.backlink-not)' -e 'link-annotated link-annotated-partial' -e 'link-annotated-partial link-annotated' -e '{.margin-note}' -e '{. ' -e 'interview}' -e 'cssExtension' -e 'thumbnailText' -e 'thumbnailCSS' -e '!Margin' -e '{.include-annotation' -e ' .backlink-not ' -e '<div id="abstract">' -e '<div id="abstract-small">' -e '<div class="display-random">' -e '<div style="text-center' -e '<div style="poem'; }
    wrap λ "Misspelled/outdated classes in HTML."

    λ(){
        ghci -istatic/build/ static/build/LinkMetadata.hs -e 'do { md <- readLinkMetadata; putStrLn $ unlines $ map (\(f,(t,auts,_,_,_,_,_)) -> T.unpack f ++ " : " ++ T.unpack t ++ " : " ++ T.unpack auts) $ M.toList md; }' | \
             `## blacklist of fraudsters or bad papers:` \
             gf \
                  `### authors:` \
                  -e 'Francesca Gino' -e 'Dan Ariely' -e 'Michael LaCour' -e 'David Rosenhan' -e 'Diederik Stapel' -e 'Didier Raoult' -e 'Brian Wansink' -e 'Marc Hauser' -e 'Robert Rosenthal' -e 'J. Hendrik Schön' -e 'Matthew Walker' -e 'Guéguen' -e 'Gueguen' -e 'Stephan Lewandowsky' -e 'Sander van der Linden' -e 'Bharat B. Aggarwal' -e 'Bharat Aggarwal' -e 'Changhwan Yoon' -e 'Sam Yoon' -e 'Juan Manuel Corchado' -e 'Adrien Matray' -e 'Ping Dong' -e 'Sylvain Lesné' -e 'Aidan Toner-Rodgers' -e 'Auré' -e 'Michela Giorcelli' \
                  `### papers:` \
                  -e "A Fine is a Price" -e 'Artificial Intelligence, Scientific Discovery, and Product Innovation' | \
             ## whitelist of papers to not warn about, because not dangerous or have appropriate warnings/caveats:
             gfv -e '/doc/economics/experience-curve/2020-kc.pdf' -e '/doc/food/2002-wansink.pdf' -e 'https://www.ncbi.nlm.nih.gov/pmc/articles/PMC2244801/' -e 'https://journals.plos.org/plosone/article?id=10.1371/journal.pone.0069258' -e '/doc/statistics/bias/2012-levelt.pdf' -e 'https://en.wikipedia.org/wiki/' -e 'https://guzey.com/books/why-we-sleep/' -e 'https://statmodeling.stat.columbia.edu/2019/11/' -e '/doc/psychiatry/schizophrenia/rosenhan/2020-01-25-andrewscull-howafraudulentexperimentsetpsychiatrybackdecades.html' -e 'https://osf.io/preprints/psyarxiv/m6s28/' -e '/doc/statistics/bias/1968-rosenthal-pygmalionintheclassroom.pdf' -e '/doc/statistics/bias/1976-rosenthal-experimenterexpectancyeffects.pdf' -e '/doc/statistics/bias/2023-amabile.pdf' -e 'https://www.ncbi.nlm.nih.gov/pmc/articles/PMC7615113/' -e 'https://www.nytimes.com/2013/04/28/magazine/diederik-stapels-audacious-academic-fraud.html' -e '/doc/psychology/novelty/2017-huang.pdf' -e '/doc/psychology/cognitive-bias/2020-ruggeri.pdf' -e 'https://www.buzzfeednews.com/article/stephaniemlee/brian-wansink-cornell-p-hacking' -e 'https://economics.mit.edu/news/assuring-accurate-research-record' -e '/doc/economics/2024-giorcelli.pdf';
       }
    wrap λ "Dishonest or serial fabricators detected as authors? (If a fraudulent publication should be annotated anyway, add a warning to the annotation & whitelist it.)" &

     λ(){ find ./ -type f -name "*.md" | gfv '/variable' | gfv -e '_site/' -e 'static/' | sed -e 's/\.md$//' -e 's/\.\/\(.*\)/_site\/\1/' | parallel --jobs "$N" --max-args=500 gf --with-filename --color=always -e '{#' | \
              gfv -e '<code' -e '<span id="cb'; } # skip code samples which document the '{#id}' syntax (inline '<code>' & the per-line '<span id="cbN-M">' of highlighted blocks)
     wrap λ "Bad link ID overrides in Markdown."

    λ(){ find ./ -type f -name "*.md" | gfv -e '_site/' -e 'static/' | sed -e 's/\.md$//' -e 's/\.\/\(.*\)/_site\/\1/'  | parallel --jobs "$N" --max-args=500 ge --with-filename --color=always -e 'pdf#page[0-9]' -e 'pdf#pg[0-9]'; }
    wrap λ "Incorrect PDF page links in Markdown."

    λ(){ echo "$PAGES_ALL" | xargs grep --extended-regexp -- "$LEGACY_RANGE_RE"; }
    wrap λ "Broken HTML: obsolete double-hash local links (use #start:end)?"

    λ(){ find ./ -type f -name "*.md" -type f -exec grep --basic-regexp -e '^css-extension: ' {} \; | \
       gfv -e 'css-extension: dropcaps-cheshire' -e 'css-extension: dropcaps-cheshire reader-mode' -e 'css-extension: dropcaps-de-zs' -e 'css-extension: dropcaps-goudy' -e 'css-extension: dropcaps-goudy reader-mode' -e 'css-extension: dropcaps-kanzlei' -e 'css-extension: "dropcaps-kanzlei reader-mode"' -e 'css-extension: dropcaps-yinit' -e 'css-extension: dropcaps-dropcat' -e 'css-extension: dropcaps-gene-wolfe' -e 'css-extension: dropcaps-not' -e 'css-extension: "dropcaps-not'; }
    wrap λ "Incorrect dropcaps in Markdown."

    # PAGES_ALL includes compiled indexes and already excludes the Markdown documentation under static/
    # Skip annotations and mirrors. Keep the existing exceptions, including lorem-code’s deliberate error spans.
    λ(){ printf '%s\n' "$PAGES_ALL" | gfv -e '_site/metadata/annotation/' -e '_site/doc/www/' | \
             gfv --line-regexp -e '_site/lorem-code' -e '_site/ab-test' | \
             parallel --jobs "$N" --max-args=500 "grep --color=always -F --with-filename -- '<span class=\"er\">'"; }
    wrap λ "Broken code in Markdown."

    λ(){ find ./ -type f -name "*.md" | gfv -e '/lorem-inline' -e '/subscript' | parallel --jobs "$N" --max-args=500 "gf --with-filename -e '<span class=\"supsub\">' -e 'class=\"subsup\"><sup>' --"; }
    wrap λ "Incorrect use of 'supsub' name (should be 'subsup')."

    λ(){ find ./ -type f -name "*.md" | gfv -e '/lorem-inline' -e '/subscript' | parallel --jobs "$N" --max-args=500 "gf --with-filename -e 'class=\"subsup\"><sup>'"; }
    wrap λ "Incorrect ordering of '<sup>' (the superscript '<sup>' must come second, or else risk Pandoc misinterpreting as footnote while translating HTML↔Markdown)."

    # NOTE: we avoid `gec` use to force no highlighting, because terminal escape codes trigger bracket-matching:"
    λ(){ ge --only-matching '^\[\^.*\]: ' -- "${PAGE_FILES[@]}" | sort | uniq --count | sort --numeric-sort | gev -e '^ + 1 ./'; }
    wrap λ "Check for duplicate footnote IDs in Markdown."

    λ(){ echo "$PAGES" | xargs --delimiter='\n' --max-args=200 ./static/build/duplicate-id-checker.py; }
    wrap λ "Explicit ID ('{#id}' or 'id=\"…\"') written more than once on a page: renumber or rename it (see /style-guide#link-ids)."

    λ(){ ge -e '<div class="admonition .*\?">[^$]' -e 'class="admonition"' -e '"admonition warn"' -e '<div class="epigrah">' -e 'class="epigraph>' -e '<span><div>' -e '<span class="admonition' -- "${PAGE_FILES[@]}"; }
    wrap λ "Broken admonition paragraph or epigraph in Markdown."

    λ(){  gf -i -e '<div class="admonition-warning">' -e '<div class="admonition-note">' -e '<div class="admonition-error">' -e '**Warn' -e '**Note' -e '**Error' -- "${PAGE_FILES[@]}" \
              | gf -v -e 1996-animerica-conscience.md; }
    wrap λ "Remember to use formal admonitions instead of just bolding."

    λ(){ ge -e '^   - '  -e '~~~[[:alnum:]]' "${PAGE_FILES[@]}"; }
    wrap λ "Markdown formatting problem: use of 3-space indented sub-list items instead of 4-space?"

    ## Source-level checks for raw-HTML/Markdown interactions which otherwise surface only as HTML Tidy warnings on the compiled page, at the very end of a sync:
    multiline_page_lint () { echo "$PAGES_ALL" | xargs --max-args=500 grep --perl-regexp --null-data --only-matching --with-filename --color=always -e "$1" | tr '\0' '\n'; }
    λ(){ multiline_page_lint '\n[ >]*[^ >\n][^\n]*\n[ >]*-{3,}[- ]*\n(?:[ >]*[^ >\n][^\n]*\n)*?[ >]*</div>'; }
    wrap λ "Markdown table runs straight into '</div>': without a blank line before it, the tag is parsed as a table row & the div is never closed (Tidy: 'missing </div>')."
    λ(){ multiline_page_lint '<[a-z]+ [^>\n]*(href|src)="[^"\n]*&(?!amp;|#x?[0-9A-Fa-f]+;|[A-Za-z]+[0-9]*;)' | gfv -e './tla.md'; }
    wrap λ "Unescaped '&' in a raw-HTML URL attribute; write '&amp;' (Pandoc escapes Markdown links, but passes raw HTML through as-is)."
    λ(){ multiline_page_lint '<[a-z]+ [^>\n]*["'"'"'][?;,.:!]+/?>'; }
    wrap λ "Stray punctuation at the end of a raw-HTML tag (typo? Tidy: 'attribute \"?\" lacks value')."
    λ(){ multiline_page_lint '(?<![A-Za-z0-9_\\])_[^_\n("]{0,300}<em>[^_\n]{0,200}</em>[^_\n("]{0,300}_(?![A-Za-z0-9_])'; }
    wrap λ "Nested emphasis: '<em>' inside '_..._' (for a title within a title, quote the outer one instead)."
    λ(){ echo "$PAGES_ALL" | xargs --max-args=500 grep --extended-regexp --with-filename --only-matching --color=always -e '(^|[^0-9,.$€£/=#:_-])[12][0-9]{3}/(second|minute|hour|day|week|month|year)s?\b'; }
    wrap λ "4-digit quantity without a thousands-separator before a rate ('2012/day'): reads as a year & is auto-annotated as a date ('2012 was 14 years ago'); write '2,012/day'."
    λ(){ multiline_page_lint '<(audio|video)\b[^\n]*</\1>[^\n]{0,40}\]\{\.'; }
    wrap λ "<audio>/<video> inside a '[...]{.class}' span: valid HTML5, but HTML Tidy 5.6 misparses it ('missing </audio>'); move the player outside the span."

    λ() { ge -e '^[0-9]\. \*[^\*]' -e '^- \*[^\*][a-Z]' -e '^- \[.*\]\{\.smallcaps\}' -- "${PAGE_FILES[@]}" | gfv -e '/newsletter/20' -e '/lorem-inline'; }
    wrap λ "Remember to use bold as the top level of emphasis in lists rather than italics (second-level) or smallcaps (third-level)."

    # NOTE: skip 'a eu-' (always a /j/ sound: 'a eulogy', 'a euphemism') & 'a is' (the letter/variable 'a').
    λ(){ ge -e ' a (a|i[^s]|is[^ ]|e[^u])' "${PAGE_FILES[@]}" | gfv -e 'static/build/' -e '/gpt-3' -e '/gpt-2-preference-learning' -e 'sicp/' | gec -e ' a (a|i[^s]|is[^ ]|e[^u])'; }
    wrap λ "Grammar: 'a' → 'an'?"

    λ(){ ge -e '[Aa]rch[ae]olog' -e '[Aa]rchaelog' -- "${PAGE_FILES[@]}" ./metadata/me.gtx ./metadata/full.gtx ./metadata/half.gtx | gfv -e 'Archeology Program' | gec -e '[Aa]rch[ae]olog' -e '[Aa]rchaelog'; }
    wrap λ "Spelling: use 'archaeology', not 'archeology'/'archaelogy' (except in proper names)."

    λ(){ (echo "$PAGES"; printf './metadata/%s.gtx\n' me full half) | xargs --delimiter='\n' --max-procs=8 --max-args=60 python3 ./static/build/dash-checker.py lint | \
             gfv -e './style-guide.md' -e './culture-is-not-about-aesthetics.md' -e '/summer-of-code.md' -e '/1997-utena.md' -e '/2014-mccaleb.md' -e './sand.md' -e './silk-road.md' -e '{id=' -e 'yellow⟦–⟧brown' -e 'random⟦–⟧perfect' -e 'small⟦–⟧medium' -e 'title="sodium'; }
    wrap λ "Misused hyphen/en-dash/em-dash? (For a thorough LLM check, see 'dash-checker.py'.)" &

     λ(){ gec -e '[A-Za-z]\.\. ' -e '^> <div class="abstract">$' -e '^> <div class="abstract-small">$' -e ' is is ' \
              -e '[12][0-9][0-9][0-9]–[01][0-9]–[0-3][0-9]' -e '[12][0-9][0-9][0-9]–[01][0-9]-[0-3][0-9]' -e '[12][0-9][0-9][0-9]-[01][0-9]–[0-3][0-9][^0-9]' \
              -e '[12][0-9][0-9][0-9]—[01][0-9]—[0-3][0-9]' -e '[12][0-9][0-9][0-9]—[01][0-9]-[0-3][0-9]' -e '[12][0-9][0-9][0-9]-[01][0-9]—[0-3][0-9]' \
              -e '[12][0-9][0-9][0-9]—[12][0-9][0-9][0-9]' -e '[\[( ~#"][12][0-9][0-9][0-9]-[12][0-9][0-9][0-9]' \
              -e ' -\$[1-9][0-9]+' -e ' -\$[1-9][0-9][0-9]' -e ' -\$[1-9][0-9][0-9]+' -e ' \$[0-9][0-9][0-9][0-9]' -e ' \$[0-9][0-9][0-9][0-9][0-9]' -e ' \$[1-9][0-9][0-9][0-9]' -e '[^=]\$[1-9][0-9][0-9][0-9][^)>kmg"]' -e '\$[0-9][0-9][0-9][0-9][0-9]' -e '\[\$[12][0-9][0-9][0-9]' \
              -e '<div class="epigraph"$' -e 'Borge[^arsu]' \
              -- "${PAGE_FILES[@]}" | \
              gfv '/utext'; }
     wrap λ "Markdown: miscellaneous regexp errors."

     λ(){ gfc -e '– ' -e  ' –' -e '</>' -e "</div></span>" -e '&gt; &gt;' -e ' > > ' -- "${PAGE_FILES[@]}" | gfv -e '┃ | ┃ – ┃'; }
     wrap λ "Markdown: miscellaneous fixed-string errors."

     λ(){ ge -e '(^|[^\\])\[\[[^]\\]*\]\]\{\.editorial\}' -- "${PAGE_FILES[@]}" | gfv -e 'style-guide.md:' -e 'poetry-html.md:';
          grep --perl-regexp '(?<!\\\])\]\{\.editorial\}' -- "${PAGE_FILES[@]}" | \
              gfv -e 'style-guide.md:' -e 'newsletter/2025/12.md:' -e 'poetry-html.md:' -e 'screwfly.md:' -e 'this-last-pain-graveyard.md:'; }
     wrap λ "Markdown: malformed span.editorial; write [\[commentary\]]{.editorial} (escaped brackets inside the span; see /style-guide#editorial)."

     λ(){ gec -e '[a-zA-Z]→[a-zA-Z]' -e '[a-zA-Z]←[a-zA-Z]' -e '[a-zA-Z]↔[a-zA-Z]' -- "${PAGE_FILES[@]}"; }
     wrap λ "Markdown Unicode: Add spaces to arrows: more legible"

     λ(){ gf -e '= ~' -- "${PAGE_FILES[@]}" | gfv ' mods = ~ '; }
     wrap λ "Markdown: Unicodify: instead of writing 'x = ~y', Unicode as '≈'."

      λ(){ gec -e '[[:alnum:]]≠[[:alnum:]]' -- "${PAGE_FILES[@]}" | gfv 'lorem-inline.md'; }
     wrap λ "Markdown: Unicodify: != renders better with spaces around it"

     λ(){ gfc -e '?!' -e '!?' -e '<->' -e '~>' -- "${PAGE_FILES[@]}" | gfv '/subscript.md'; }
     wrap λ "Unicodify: misc"

     # λ(){ gf -e '' -- "${PAGE_FILES[@]}"; }
     # wrap λ "Markdown: miscellaneous fixed-string errors."

    # Reuse the plain-text pass for Pandoc node checks. Each file gets its own
    # parse (including notes and references), even within a batch. Lorem pages
    # deliberately demonstrate leaked markup. Keep verbose style advice in the
    # private sync record, or show everything if logging is unavailable.
    lint_markdown_pages () {
        printf '%s\n' "$PAGES" | gfv '/lorem' | parallel --jobs "$N" --max-args=20 lintMarkdown | \
            awk -v report="${SYNC_DIR:+$SYNC_DIR/lintMarkdown.log}" '
                report && /: (code block|footnote) [0-9]+[ ,]/ { print > report; count++; next }
                { print }
                END { if (count) print count " long code blocks or footnotes. See " report }'
    }
    wrap lint_markdown_pages "Markdown links, code and footnotes, and markup leaking into plain text"

    λ(){ find -L . -type f -size 0  -printf 'Empty file: %p %s\n' | gfv -e '.git/FETCH_HEAD' -e './.git/modules/static/logs/refs/remotes/'; }
    wrap λ "Empty files somewhere."

    λ(){ check_dirs() {
             local dir
             local -a stray
             for dir in "$@"; do
                 if [[ -d $dir ]]; then
                     mapfile -d '' -t stray < <(find "$dir" -mindepth 1 -maxdepth 1 -type f ! -name "index.md" ! -name "abstract.md" -print0)
                     if (( ${#stray[@]} )); then
                         echo "Directory $dir contains files other than 'index.md' or 'abstract.md':"
                         printf '%s\n' "${stray[@]}"
                     fi
                 else
                     echo "$dir is not a valid directory!"
                 fi
             done
         }
         check_dirs "./doc/www/" "./doc/newest/" "./doc/newsletter/"; }
    wrap λ "Stray files in ./doc/ subdirectories that should not contain any files besides the 'index.md' or 'abstract.md' tag-directory files."

    λ(){ find ./_site/ -type f -not -name "*.*" -exec grep --quiet --binary-files=without-match . {} \; -print0 | parallel --null --max-args=500 "gf --color=always --with-filename -- '————–'"; }
    wrap λ "Broken tables in HTML."

    λ(){ find ./ -type f -name "*.md" | gfv -e '_site' -e 'static/' -e '/index' -e '/lorem-block' -e '/non-biblical-sentences' -e '/fiction/perished-paradise-graveyard' | sed -e 's/\.md$//' -e 's/\.\/\(.*\)/_site\/\1/' | xargs --max-procs=0 --max-args=10 ./static/build/collapse-checker.py;
         find ./metadata/annotation/ -maxdepth 1 -name "*.html"  -type f | xargs --max-procs=0 --max-args=500 ./static/build/collapse-checker.py | \
             gfv -e '1681442477994311681' -e 'inside-the-mind-of-a-sava'; }
    wrap λ "Overuse of '.collapse' class in compiled HTML?"

    λ(){ find ./ -type f -name "*.md" | gfv '_site' | sed -e 's/\.md$//' -e 's/\.\/\(.*\)/_site\/\1/' | \
             xargs --max-args=500 grep --fixed-strings --with-filename --color=always \
                   -e '](/​image/​' -e '](/​images/​' -e '](/images/' -e '<p>[[' -e ' _</span><a ' -e ' _<a ' -e '{.marginnote}' -e '^[]' -e "‘’" -e '``' -e 'href="\\%' -e '**' -e '<a href="!W"' -e "’S " -e '<span id="#' -e ' abd ' -e '<p><span class="abstract-collapse-only">' -e '{=HTML}' -e ' 1_e_' -e '>><' -e '</>' -e '](!W “' -e '```{' -e '.- ' -e '<div class="cite' -e 'id="reader-mode-disable-when-here' -e '&gt; &gt;' -e ' [https://' -e ' [http://' | \
                   gfv -e '/design-graveyard' --; }
    wrap λ "Miscellaneous fixed-string errors in compiled HTML."

    λ(){ find ./ -type f -name "*.md" | gfv '_site' | sed -e 's/\.md$//' -e 's/\.\/\(.*\)/_site\/\1/'  | parallel --jobs "$N" --max-args=500 ge --with-filename --color=always -e 'href="/[a-z0-9-]#fn[0-9]+"' -e 'href="#fn[0-9]+"' -e '"></a>' -e '</p>[^ <"]' -e '[0-9][0-9]−[0-9][0-9]' -e '[^0-9]⁄.' -e '.⁄[^0-9]' -e '<div class="collapse"$' | gfv -e 'tabindex="-1"></a>'; }
    wrap λ "Miscellaneous regexp errors in compiled HTML."

    λ(){ ge -e '^"~/' -e '\$";$' -e '$" "doc' -e '\|' -e '\.\*\.\*' -e '\.\*";' -e '"";$' -e '.\*\$ doc' -e '\$" "";' -e '""' -e '^;$' ./static/nginx/redirect/*.conf | gfv -e 'default "";'; }
    wrap λ "Warning: empty result or caret/tilde-less Nginx redirect rule (dangerous because it matches anywhere in URL)."

    λ(){ python3 ./static/nginx/redirect/remove-duplicates.py ./static/nginx/redirect/move.conf ./static/nginx/redirect/broken.conf; }
    wrap λ "Warning: duplicate/overlapping/dead nginx redirect rules?"

    λ(){ ghci -istatic/build/ ./static/build/Paragraph.hs -e 'warnParagraphizeGTX "metadata/full.gtx"' | gfv -e ' secs,' -e ' bytes' -e 'it :: ()'; }
    wrap λ "Annotations that need to be rewritten into paragraphs." &

    λ(){ gwa | gf -- '[]' | gfv -e '/newsletter/' | sort; } # we exclude future newsletter issues as deliberately untagged to avoid appearing at the top of the newsletter tag # | gev --perl-regexp '\e\[36ma\e\[0m: '
    wrap λ "Untagged annotations." &

    λ(){ gwa | gev -e '</a></p> ?</li> ?<li> ?<p><a' | ge -e '<div class="aux-links-append see-also-append collapse">.*<p><strong>See Also</strong>:</p>.*<div class="columns"> ?<ul> ?<li>'; }
    wrap λ "Annotations with single-entry See-Alsos which are collapsed, which is pointless (as it is not any more compact); remove the '.collapse' class." &

    λ(){ gwa | gf -- '[("doi"'; }
    wrap λ "Broken annotations leaking into each other in GTX?" &

    λ(){ runghc --ghc-arg="-package random" -istatic/build/ ./static/build/link-prioritize.hs 20; }
    wrap λ "Links needing annotations by priority:" &

    λ(){ gec -e '[a-zA-Z]- ' -e 'PsycInfo Database Record' -e 'https://www.gwern.net' -e '/home/gwern/' -e 'https://goo.gl' -- ./metadata/*.gtx | \
         gfv -e 'https://web.archive.org/web/'; }
    wrap λ "Check possible typo in GTX metadata database." &


    λ(){ gf -e ' ?' ./metadata/full.gtx; }
    wrap λ "Problem with question-marks (perhaps the crossref/Emacs copy-paste problem?)." &

    λ(){ gfv -e 'N,N-DMT' -e 'E,Z-nepetalactone' -e 'Z,E-nepetalactone' -e 'N,N-Dimethyltryptamine' -e 'N,N-dimethyltryptamine' -e 'h,s,v' -e ',VGG<sub>' -e 'data-link-icon-type="text,' -e 'data-link-icon-type=\"text,' -e '(R,S)' -e 'R,R-formoterol' -e '(18)F-FDG' -e '<em>N,N</em>' -e '3,n-butylphthalide' -e '3,n-butylhexahydrophthalide' -e 'AUC0-5h,para' -e '0-1h,para' -e '"text,tri' -e '"text,quad' -e '"text,sans"' -e '<sub>T,c</sub>' -e '<sub>T,t</sub>' -e '<sub>C,t</sub>' -e '<em>L<sub>ρ,n</sub></em>' -- ./metadata/me.gtx ./metadata/full.gtx ./metadata/half.gtx | \
             gec -e ',[A-Za-z]'; }
    wrap λ "Look for run-together commas (but exclude chemical names where that's correct)." &

    λ(){ gev '^- - http' ./metadata/*.gtx | ge '[a-zA-Z0-9>]-$'; }
    wrap λ "Look for GTX line breaking at a hyphen." &

    λ(){ ge -e '[.,:;-<]</a>' -e '\]</a>' -- ./metadata/*.gtx | gfv -e 'i.i.d.' -e 'sativum</em> L.</a>' -e 'this cloning process.</a>' -e '#' -e '[review]</a>' | gec -e '[.,:;-<]</a>'; }
    wrap λ "Look for punctuation inside links; unless it's a full sentence or a quote or a section link, generally prefer to put punctuation outside." &

    λ(){ gfc -e '**' -e ' _' -e '_ ' -e '!!' -e '*' -- ./metadata/me.gtx ./metadata/full.gtx ./metadata/half.gtx | gfv -e '_search_algorithm' -e 'Bad_Apple' -e 'Bad Apple' -e 'Sagittarius_A'; } # need to exclude 'A* search'
    wrap λ "Look for italics errors." &

    λ(){ gf -e 'amp#' -- ./metadata/*.gtx; }
    wrap λ "Unicode/HTML entity encoding error?" &

    # A misspelled 'href' (eg. '<a hre=') is not an error to Pandoc or Tidy: it silently compiles to an unlinked '<span data-hre=…>'.
    λ(){ grep --perl-regexp --line-number --only-matching -e '<a (?![^>]*\bhref=)[^>]{0,90}' -- ./metadata/*.gtx; }
    wrap λ "Links in GTX metadata database without an 'href' (misspelled?)." &

    λ(){ gfc -e 'en.m.wikipedia.org' -- ./metadata/me.gtx ./metadata/full.gtx; }
    wrap λ "Check possible syntax errors in full.gtx GTX metadata database (fixed-string matches)." &

    λ(){ gec -e '^- - /docs/.*' -e '^  -  ' -e "\. '$" -e '([a-z][a-z]|[A-Z][A-Z])\.[0-9]+ [A-Z]' \
            -e 'href="[a-ce-gi-ln-zA-Z]' -e '>\.\.[a-zA-Z]' -e '\]\([0-9]' \
            -e '[⁰ⁱ⁴⁵⁶⁷⁸⁹⁻⁼⁽⁾ⁿ₀₁₂₃₄₅₆₇₈₉₊₋₌₍₎ₐₑₒₓₔₕₖₗₘₙₚₛₜ]' -e '<p>Table [0-9]' -e '<p>Figure [0-9]' \
            -e '</[a-z][a-z]+\?' -e 'via.*ihub' -e " '$" -e "‘‘[^’]*’’" -e "’’ [a-z]" -e '</[0-9]+' \
            -e ' - 20[0-9][0-9]:[0-9][0-9]:[0-9][0-9]' -e '#googl$' -e "#googl$'" -e 'gwtag' -e ' <p><strong>[A-Z][A-Z][A-Z]+</strong>' \
            -e '&org=[^"<> ]*&org=' -e '[0-9]⁄[0-9]\.[0-9]' -e '[0-9]\.[0-9]⁄[0-9]' -e '\[[Kk]eywords\?: ' \
            -e ' 19[0-9][0-9]–[1-9][0-9]–[0-9][0-9]' -e ' 20[0-9][0-9]–[1-9][0-9]–[0-9][0-9]' -e "''.*''" \
            `# match both single & double-quotation versions of erroneous inflation-adjusters like "<a href='$2022'>148,749</a>":` \
            -e '<a href=.\$[12][0-9][0-9][0-9].>[0-9a-zA-Z,.-]' -e '<ul>[ a-zA-Z][ a-zA-Z]' \
            -e '<a href="\$[12][0-9][0-9][0-9]">\$<su[bp]>.*</a>' \
            -e '[12][0-9][0-9][0-9]–[01][0-9]–[0-3][0-9]' -e '[12][0-9][0-9][0-9]–[01][0-9]-[0-3][0-9]' -e '[12][0-9][0-9][0-9]-[01][0-9]–[0-3][0-9]([^0-9]|$)' \
            -e '[12][0-9][0-9][0-9]—[01][0-9]—[0-3][0-9]' -e '[12][0-9][0-9][0-9]—[01][0-9]-[0-3][0-9]' -e '[12][0-9][0-9][0-9]-[01][0-9]—[0-3][0-9]' \
            -e '[12][0-9][0-9][0-9]—[12][0-9][0-9][0-9]' -e '[\[ ~"][12][0-9][0-9][0-9]-[12][0-9][0-9][0-9]' -e '(^|[^_])\([12][0-9][0-9][0-9]-[12][0-9][0-9][0-9]' \
            -e ' -\$[1-9][0-9]+' -e ' -\$[1-9][0-9][0-9]' -e ' -\$[1-9][0-9][0-9]+' -e ' \$[0-9][0-9][0-9][0-9]' -e ' \$[0-9][0-9][0-9][0-9][0-9]' -e ' \$[1-9][0-9][0-9][0-9]' -e '[^=]\$[1-9][0-9][0-9][0-9][^)>kmg"]' -e '\$[0-9][0-9][0-9][0-9][0-9]' -e '\[\$[12][0-9][0-9][0-9]' \
            -e '[12][0-9][0-9][0-9]-[012][0-9]-[12][0-9][0-9][0-9]-[012][0-9]' -e '[0-9][0-9]−[0-9][0-9]' \
            -e '<p>\.\.[A-Z]' -e '^p>' -e '^hr>' -e '^ol>' -e '^ul>' -e '^li>' -e '^figure>' -e '^code>' -e '^blockquote>' -e '^div>' \
            -e '^div class=.*>' -e '\. [A-Z]</p>' -e '[a-z]+\?s ' -- ./metadata/*.gtx | \
             gfv -e "X’ tag" -e 'ldest Possible Food: 20' -e 'ldest possible food: 20' -e 'Psycho-Pass: Sinners of the System';
         ge -e ' I[0-9][0-9][0-9]' -e '</span> <[A-Z]' -- ./metadata/*.gtx | gfv ' I432'; }
    wrap λ "Check possible syntax errors in GTX metadata database (regexp matches)." &

    λ(){ gfc -e ']{' -e 'id="cb1"' -e '<dd>' -e '<dl>' \
            -e '&lgt;/a>' -e '</a&gt;' -e '&lgt;/p>' -e '/p&gt;' -e '<i><i' -e '</e>' -e '>>' \
            -e '<abstract' -e '<em<' -e '< em>' -e '<em.' -e '<center' -e '<p/>' -e '</o>' -e '< sub>' -e '< /i>' \
            -e '</i></i>' -e '<i><i>' -e 'font-style:italic' -e '<p><p>' -e '</p></p>' -e 'fnref' \
            -e '<figure class="invertible">' -e '</a<' -e 'href="%5Bhttps' -e '<jats:inline-graphic' \
            -e '<figure-inline' -e '<small></small>' -e '<inline-formula' -e '<inline-graphic' -e '<ahref=' \
            -e '](/' -e '<abstract abstract-type="' -e '- pdftk' -e 'thumb|' -e ' <span>' -e "''''" -e '<em>𝒪' \
            -e '<cdoe' -e '</dov>' -e '</poem>' -e '</sup.>' -e '<related-article' -e '< a' -e '<p><hr' -e '<p><ul' -e '<p><ol' -e '</ul></p>' -e '</ol></p>' -e '</figure></p>' -- ./metadata/*.gtx | gfv -e 'righto.com/2025/01/'; }
    wrap λ "#1: Check possible syntax errors in GTX metadata database (fixed-string matches)."
    λ(){ gfc -e '<sec ' -e '<list' -e '</list>' -e '<wb<em>r</em>' -e '<abb<em>' -e '<ext-link' -e '<title>' -e '</title>' \
            -e ' {{' -e '<<' -e '[Formula: see text]' -e '<p><img' -e '<p> <img' -e '- - /./' -e '[Keyword' -e '[KEYWORD' \
            -e '[Key word' -e '<strong>[Keywords:' -e 'href="$"' -e '<em>Figure' \
            -e '<strongfigure' -e ' ,' -e ' ,' -e 'href="Wikipedia"' -e 'href="W"' -e 'href="(' -e '>/em>' -e '<figure>[' \
            -e '<figcaption></figcaption>' -e '&Ouml;' -e '&uuml;' -e '&amp;gt;' -e '&amp;lt;' -e '&amp;ge;' -e '&amp;le;' \
            -e '<ul class="columns"' -e '<ol class="columns"' -e ',/div>' -e '](https://' -e ' the the ' \
            -e 'Ꜳ' -e 'ꜳ'  -e 'ꬱ' -e 'Ꜵ' -e 'ꜵ' -e 'Ꜷ' -e 'ꜷ' -e 'Ꜹ' -e 'ꜹ' -e 'Ꜻ' -e 'ꜻ' -e 'Ꜽ' -e 'ꜽ' -- ./metadata/*.gtx | gfv -e 'Jamais Vu'; }
    wrap λ "#2: Check possible syntax errors in GTX metadata database (fixed-string matches)." &
    λ(){ gfc -e '🙰' -e 'ꭁ' -e 'ﬀ' -e 'ﬃ' -e 'ﬄ' -e 'ﬁ' -e 'ﬂ' -e 'ﬅ' -e 'ﬆ ' -e 'ᵫ' -e 'ꭣ' -e ']9h' -e ']9/' \
            -e ']https' -e 'STRONG>' -e ']($' -e '](₿' -e 'M age ' \
            -e '<h1' -e '</h1>' -e '<h2' -e '</h2>' -e '<h3' -e '</h3>' -e '<h4' -e '</h4>' -e '<h5' -e '</h5>' \
            -e '</strong>::' -e ' bya ' -e '?gi=' -e ' ]' -e 'gwsed' -e 'full.full' -e ',,' \
            -e '"!"' -e '</sub<' -e 'xref>' -e '<xref' -e '<e>' -e '\\$' -e 'title="http' -e '%3Csup%3E' -e 'sup%3E' -e ' et la ' \
            -e '<strong>Abstract' -e ' ]' -e "</a>’s" -e 'title="&#39; ' -e 'collapseAbstract' -e 'utm_' \
            -e ' JEL' -e '(JEL' -e 'top-k' -e '</p> </p>' -e '</sip>' -e '<sip>' -e " ' " -e '>/>a' -e '</a></a>' -e '(, ' \
            -e '&lt;figcaption' -e '{.' -e " ’’" -e 'lt;/td&gt;' -e "‘’" -e "’‘" -e '<li></li>' -e '</em<em>' -e '𝑂' \
            -e '</a.>' -e 'class=”collapse”' -e "‘’" -e '<bold>' -e '</bold>' -e '<jats:bold>' \
            -e  '</jats:bold>' -e 'Ã©' -e '</a>s' -e '/&gt;'  -e '&lt;figcaption'  -e 'aria-hidden=">' -e '&gt;</a>' -e '<A Href' \
            -e '</strong>:,' -e '<em>et al</em>' -e '<span class="latex">LaTeX</span>' -e '>LaTeX</a>' -e '>TeX</a>' -e '<em><em>' \
            -e '</em></em>' -e '<strong><strong>' -e '</strong></strong>' -e 'doi:' -e "\\\\\\" -e 'href"http' \
            -e '… .' -e '... .'  -e '### Competing' -e '<strong></strong>' -e '<span style="font-weight: 400;">' \
            -e '</p> </figcaption>' -e '</p></figcaption>' -e '<figcaption aria-hidden="true"><p>' -e '<figcaption aria-hidden="true"> <p>' \
            -e '<figcaption><p>' -e '<figcaption> <p>' -e 'Your input seems to be incomplete.' -e 'tercile' -e 'tertile' -e '\\x01' \
            -e '</strong>:. ' -e 'http://https://' -e '#"' -e "#'" -e '<strong>Highlights</strong>: ' -e 'jats:styled-content' \
            -e 'inline-formula' -e 'inline-graphic' -e '<sec' -e '”(' -e "’(" -e 'href="#page=' \
            -e '%7E' -e '<p>. ' -e '<p>, ' -e '<p>; ' -e '= ~' -e 'data-cites="' \
            -e '=“”' -e '““{' -e '““}' -e '““[' -e '““]' -e 'Ã' -e 'â€' -e 'ï¿½' -e '�' -e 'Â£' -e 'Â®' -e "’S " -e '<span id="#' -e 'href=/' -e 'href=http' \
            -e '<n/em>' -e '!=' -e '%3Cem%3E' -e '%3C/em%3E' -e '%3Cstrong%3E' -e '%3C/strong%3E' \
            -e ' r-squared' -e ' R-squared' -e '&gt ' -e '&lt ' -e '&lte ' -e '&gte ' -e 'Error occurred. Exception: ' \
            -e '"editorial"[' -e ' data-;' -e ' data-$' -e ' data-1' -e ' data-2' -e 'ttle="' -e ' href"https' -- ./metadata/*.gtx | \
             gfv -e 'popular_shelves' -e "Le corps dans les étoiles: l’homme zodiacal" -e 'persistentId=' -e '<code>' -e 'class="sc"' -e 'class="dv"' -e 'tabindex="-1"' \
                 -e 'interwiki link syntax' -e 'Proof Search' -e '/static/build/' -e '𝐺𝑎𝑖𝑛𝑎𝑥' -e '_GVVZC-Bd' \
                 `# canonical URLs which do use '%7E':` -e 'cims.nyu.edu/' -e 'www.cs.cmu.edu/' -e 'www-cs-faculty.stanford.edu/';
         `# unexpanded regexp backreferences; but Haskell escapes non-ASCII characters in the key-value field, like '[("id","m\252ller-2022")]':` \
         gf -e '\1' -e '\2' -e '\3' -- ./metadata/*.gtx | gfv -e '[("';
         `# closing quote/apostrophe after a space, excluding elisions like "the ’60s" or "’em":` \
         gec -e '<div>.' -e " ’([^0-9a-zA-Z]|$)" -e '#\.["<]' -e '\(\((http|[12][0-9][0-9][0-9])' -- ./metadata/*.gtx | gfv -e "‘Wolfe’s ‘Delage";
         `# spacing & punctuation style. (If these hit a title in auto.gtx, fix the cause by adding a rule to 'Config.Metadata.Title.titleRewrites', which also cleans all existing titles:)` \
         gec -e '…\.' -e '[0-9] %' -e ' : ' -e ' \?([^/]|$)' -e ' \. ' -e ' , ' -e ' ; ' -e " et al\.([^’]|$)" -e '– ' -e ' –' -- ./metadata/*.gtx | \
             gfv -e '𝚜𝚘𝚛𝚝' -e 'Chess annotation symbols' -e 'xcorr.net' -e 'llama' -e "deepdream’" -e 'Butt dial' -e 'dynamic evaluation</a>' -e 'class="dv"' -e '版本号' -e 'ℝ' -e 'ℙ' -e 'question mark';
         gf -e ' TeX' -e ' LaTeX' -e '>><' -e '</>' -e '<stronge>' -- ./metadata/*.gtx | gfv -e 'logotype-';
       }
    wrap λ "#3: Check possible syntax errors in GTX metadata database (fixed-string matches)." &

    λ(){ ge -e 'class="?editorial"?>[^[<[:space:]]' -- ./metadata/me.gtx ./metadata/full.gtx ./metadata/half.gtx | gfv -e 'Literature review by ChatGPT'; }
    wrap λ "Annotations: span/div.editorial content must begin with a square bracket." &

    λ(){ gf -e '<strong>Keywords</strong>' -- ./metadata/me.gtx ./metadata/full.gtx ./metadata/half.gtx | gfv -e '<!--'; }
    wrap λ "Annotations: [Keywords: …] lines should be commented out (<!-- <p>[<strong>Keywords</strong>: …]</p> -->)." &

    λ(){ python3 ./static/build/gtx-tag-checker.py ./metadata/*.gtx; }
    wrap λ "Malformed HTML in GTX metadata databases: unknown, unclosed, or misnested elements." &

    λ(){ grep -A4 --no-filename -E -e '^https://(www\.cell\.com|([a-z]+\.)?royalsocietypublishing\.org)/' -- ./metadata/full.gtx ./metadata/half.gtx | grep -B4 -e "^$(date '+%Y-%m')-[0-9][0-9]\$" | grep -E -e '^https://(www\.cell\.com|([a-z]+\.)?royalsocietypublishing\.org)/'; } # only new annotations, as the remaining old ones have no PMC copy
    wrap λ "New annotations of 'cell.com' or the Royal Society, which block fetches: is there a PubMed Central copy to link instead? (see </style-guide>)" &

    λ(){ python3 ./static/build/gtx-quote-checker.py ./metadata/me.gtx ./metadata/full.gtx ./metadata/half.gtx; }
    # The message names the four Unicode quotation marks being checked.
    # shellcheck disable=SC1111
    wrap λ "Annotations: straight quotes, or unbalanced curly quotes (odd parity: missing/backwards “ or ”; nested quotes should be ‘’)." &

    λ(){ ge -e ' [0-9]/[0-9]+ ' -- ./metadata/*.gtx | gfv -e 'Toll-like' -e 'Adam' -e '0/1' -e 'My Little Pony Seasons' -e '9/11' -e 'TRFK 31/8' -e 'TRFK 303/577' -e 'TRFK 6/8'; }
    wrap λ "Possible uses of FRACTION SLASH ⁄ or EN DASH –?" &

    λ(){ gf -e 'http://dl.dropbox' -e '.wiley.com/doi/abs/'  \
                 -e 'www.tandfonline.com/doi/abs/' -e 'jstor.org' -e 'springer.com' -e 'springerlink.com' \
                 -e 'www.mendeley.com' -e 'academia.edu' -e 'researchgate.net' -e 'pdf.yt' \
                 -e 'photobucket' -e 'imgur.com' -e 'hathitrust.org' -e 'emilkirkegaard.dk' -e 'arthurjensen.net' \
                 -e 'humanvarieties.org' -e 'libgen.io/' -e 'gen.lib.rus.ec/' -e 'sci-hub.bz/' -e '](http://www.scilogs.com/' \
                 -e 'sci-hub.cc/' -e "papers.nber.org/" -e '](!wikipedia' -e '](!wikipedia)'"'s" -e 'https://wwww.' -e 'http://wwww.' \
                 -e 'http://33bits.org' -e 'https://gwern.net' -e 'https://gwern.net' -e 'web.archive.org/web/2' \
                 -e 'webarchive.org.uk/wayback/' -e 'webcitation.org' -e 'plus.google.com' -e 'www.deepdotweb.com' -e 'raikoth.net' \
                 -e 'drive.google.com/' -e 'ssrn.com' -e 'ardenm.us' -e 'gnxp.nofe.me' -e 'psycnet.apa.org' \
                 -e 'wellcomelibrary.org/item/' -e 'dlcs.io/pdf/' -e 'secure.wikimedia.org' \
                 -e 'https://biorxiv.org' \
                 -e 'fbclid=' -e '?gid=' -e 'x.com/#!' -e 'pay.reddit.com' -e 'europepmc.org' -e 'drugcite.com' \
                 -e 'guardian.co.uk' -e 'mlp.wikia.com' -e '฿' -e '!Wikipedia ""' -e 'temcauley.staff.shef.ac.uk' \
                 -e 'yahoo.com' -e 'bloomberg.com' -e '.wsj.com' -e 'extremelongevity.net' -e 'blog.openai.com' \
                 -e 'https://ww.gwern.net' -e 'https://w.gwern.net' -e 'www.heretical.com' -e 'books.google.ca' \
                 -e 'lesserwrong.com' -e 'au.news.yahoo.com' -e 'northjersey.com' -e 'tribune.com.pk' -e 'idsnews.com' \
                 -e 'catsensebook.com' -e 'whec.com' -e 'www.mercurynews.com' -e 'meetup.com' \
                 -e 'dlcs.io/' -e 'centerforcollegeaffordability.org' -e 'quora.com' -e 'times-news.com' -e 'www.cebp.nl' \
                 -e '#filmtv' -e 'nybooks.com' -e '<div id="columns">' -e 'annualreviews.org' \
                 -e 'dspace.mit.edu' -e 'shirky.com' -e '](http://www.nzherald.co.nz)' -e 'https://www.arxiv.org' \
                  -e 'goodreads.com/review/show' -e 'myanimelist.net/reviews.php?id='  \
                 -e 'cloudfront.net' -e 'https://www.amazon.com/s?ie=UTF8&field-isbn=&page=1&rh=i:stripbooks' -e 'http://ltimmelduchamp.com' \
                 -e 'thiswaifudoesnotexist.net)' -e 'thiswaifudoesnotexist.net"' -e 'www.wikilivres.ca' -e 'worldtracker.org' \
                 -e 'meaningness.wordpress.com' -e 'ibooksonline.com' -e 'tinypic.com' -e 'isteve.com' -e 'j-bradford-delong.net'\
                 -e 'cdn.discordapp.com' -e 'http://https://' -e '#"' -e "#'" -e '.comwww.' -e 'httpss://' -- ./metadata/backlinks.hs;
         # NOTE: we do not need to ban bad domains which are handled by link rewrites like www.reddit.com or medium.com.
       ge 'https://arxiv.org/abs/[0-9]{4}\.[0-9]+v[0-9]' -- ./metadata/backlinks.hs | sort --unique; }
    wrap λ "Bad or banned blacklisted domains found? They should be removed or rehosted." &

    λ(){ gf -e '""' -- ./metadata/*.gtx | gfv -e ' alt=""' -e 'controls=""' -e 'loop=""' -e '[("doi","")]'; }
    wrap λ "Doubled double-quotes in GTX, usually an error." &

    λ(){ gf -e "'''" -- ./metadata/me.gtx ./metadata/full.gtx ./metadata/half.gtx; }
    wrap λ "Triple quotes in GTX, should be curly quotes for readability/safety." &

    λ(){ gev '^- - ' -- ./metadata/*.gtx | gf -e ' -- '; }
    wrap λ "Markdown hyphen problems in GTX metadata database" &

    λ(){ ge -e '^    - _' "${PAGE_FILES[@]}" | gfv -e '_Additional Poems_' -e '_Aim for the Top!_' -e '_[Cognitive Surplus](!W)_' \
                                              -e '_Fontemon_' -e '_Forbes_' -e '_[Four Major Plays of Chikamatsu](!W)_' \
                                              -e '_[Neon Genesis Evangelion: Angelic Days](!W)_' -e '_Rebuild_' -e '_[Star Maker](!W)_' \
                                              -e '_[The Battles of Coxinga](!W)_' -e '_[The End of Evangelion](!W)_' -e '_The Fountain_' \
                                              -e '_[The Love Suicides at Sonezaki](!W)_' -e '_[The Pleasures of Japanese Literature](!W)_' \
                                              -e '_The Simple Men_'  -e '_Renaming of the Birds_' -e '_[The Love Suicides at Amijima](!W)_' \
                                              -e '_[The Uprooted Pine](!W)_' -e '_[Travelers of a Hundred Ages](!W)_' \
                                              -e '_[Seeds in the Heart: Japanese Literature from Earliest Times to the Late Sixteenth Century](!W)_' \
                                              -e '_[Neon Genesis Evangelion (manga)](!W)_' -e '_[Dendrocnide moroides](!W)_';
          }
    wrap λ "Markdown files: incorrect list nesting using italics for second-level list instead of smallcaps?" &

    λ(){ grep --color --with-filename --perl-regexp -e "[\x00-\x08\x0B\x0C\x0E-\x1F\x7F]" "${PAGE_FILES[@]}";
         # Check that bidirectional scripts (Hebrew, Arabic) are not displayed; can cause Firefox Mac rendering bugs page-wide
         grep --color -P -e '[\x{0590}-\x{05FF}]|[\x{0600}-\x{06FF}]' "${PAGE_FILES[@]}" | gfv -e 'dnm-arrest.md' -e 'unsongbook.com' -e 'א, ג, ה, ז, ט' -e 'Tajwid'; }
    wrap λ "Markdown files: garbage or control characters detected?" &

    λ(){  find metadata/ -type f -name "*.html" -exec grep --with-filename --perl-regexp "[\x00-\x08\x0B\x0C\x0E-\x1F\x7F]" {} \;; }
    wrap λ "Metadata HTML files: garbage or control characters detected?" &

    λ(){ gec -e '^- - https://en\.wikipedia\.org/wiki/' -- ./metadata/me.gtx ./metadata/full.gtx; }
    wrap λ "Wikipedia annotations in GTX metadata database, but will be ignored by popups! Override with non-WP URL?" &

    λ(){ gec -e '^- - /[12][0-9][0-9]-[a-z]\.pdf$' -- ./metadata/*.gtx; }
    wrap λ "Wrong filepaths in GTX metadata database—missing prefix?" &

    λ(){ gec -e ' [0-9]*[02456789]th' -e ' [0-9]*[3]rd' -e ' [0-9]*[2]nd' -e ' [0-9]*[1]st' -- ./metadata/*.gtx | \
             gfv -e '%' -e '<figure>' -e 'alt="Figure ' -e http -e '- - /' -e "- - ! '" -e 'src=' -e "- - '#"; }
    wrap λ "Missing superscript abbreviations in GTX metadata database" &

    λ(){ gec -e 'up>T[Hh]<' -e 'up>R[Dd]<' -e 'up>N[Dd]<' -e 'up>S[Tt]<' -- ./metadata/*.gtx; }
    wrap λ "Superscript abbreviations are weirdly capitalized?" &

    λ(){ gf -e ' <sup>' -e ' <sub>' -e ' </sup>' -e ' </sub>' -- ./metadata/*.gtx | gfv -e ' <sup>242m</sup>Am' -e ' <sup>60</sup>Co' -e ' <sup>2</sup> This is because of the principle' -e ' <sup>3</sup> There are some who' -e ' <sup>4</sup> Such as setting' -e ' <sup>5</sup> Such as buying gifts' -e '  <sup>31</sup>P-Magnetic' -e ' <sup>242m</sup>Am' -e ' <sup>31</sup>P' -e ' <sup>60</sup>Co' -e ' <sup>31</sup>P-MRS' -e ' <sup>4</sup>He' -e '<sup>7</sup>Be' -e '<sup>3</sup>H' -e '<sup>10</sup>C<sup>✱</sup>' -e '<sup>9</sup>B' -e '<sup>4</sup><a href="!W" title="Helium">He</a>' -e '<sup>7</sup><a href="!W" title="Lithium">Li</a>' ; }
    wrap λ "Superscripts/subscripts have spaces in front?" &

    λ(){ gec -e '<p><img ' -e '<img src="http' -e '<img src="[^h/].*"' ./metadata/*.gtx; }
    wrap λ "Check <figure> vs <img> usage, image hotlinking, non-absolute relative image paths in GTX metadata database" &

    λ(){ grep --perl-regexp --null-data --only-matching --color=always '</[a-z]+>\n\n<[a-z]+>' ./metadata/*.gtx | tr '\0' '\n'; } # `--null-data` ends each match with a NUL, which Bash would drop with a warning, running all the matches together
    wrap λ "Spurious blank lines in GTX?"

    λ(){ grep --perl-regexp --null --color --only-matching -e '\!\[.*\]\(.*\)\n\!\[.*\]\(.*\)' -- "${PAGE_FILES[@]}"; }
    wrap λ "look for images used without newline in between them; in some situations, this leads to odd distortions of aspect ratio/zooming or something (first discovered in /correlation in blockquotes)" &

    λ(){ gfc -e ' significant' -- ./metadata/me.gtx ./metadata/full.gtx | \
             gfv `# not statistical claims: a title, & ‘affects greatly’ (Bahrick 1984); these must not overlap the colorized match:` -e " economic value yet?’" -e 'ly affect learning and memory'; }
    wrap λ "Misleading language in full.gtx" &

    λ(){ gfc -e '/doc/www/' -- ./metadata/me.gtx ./metadata/full.gtx; }
    wrap λ "Generated local archive links showing up in manual annotations." &

    λ(){ gfc -e 'backlink/' -e 'metadata/annotation/' -e '?gi=' -- ./metadata/backlinks.hs; }
    wrap λ "Bad paths in backlinks databases: metadata paths are being annotated when they should not be!" &

    λ(){ find _site/ -type f -name "index" | gf -e '{#'; }
    wrap λ "Broken anchors in directory indexes." &

    λ(){
        local name
        for name in *; do
            case $name in
                404.md) continue ;; # legitimate root page
                *.pdf*|*.jpg*|*.png*|[014-9]*) printf '%s\n' "$name" ;;
            esac
        done
    }
    wrap λ "Files in root wiki directory which should be in docs/ (perhaps a move gone awry)?" &

    # (annotation fragments are named after URLs & truncated to fit filesystem limits, so can end in '.htm' by chance)
    λ(){ find ./ -type f \( -name '*gwner*' -or -name '*\.htm' -or -iname '*.yml' \) -not -path '*/metadata/annotation/*'; }
    wrap λ "Malformed filenames: dangerous strings in them, or a forbidden variant extension ('.htm' → '.html', '.yml' → '.yaml')?" &

    # Foreign-script filenames are OK if a Latin transliteration/description precedes or follows the original script (see /style-guide#files);
    # directories must still be ASCII. Scratch uploads in /doc/www/misc/ are sanitized by `upload`; older ones keep their names because their URLs have been shared.
    foreignFilenamesOK () { grep --invert-match --perl-regexp -e '^[!-~]*/(?=[^/.]*[a-z]{3})[-\p{L}\p{M}\p{N}_.~%#]+$' | gfv -e '/doc/www/misc/'; }
    λ(){ find ./ -type f -wholename '*[^-a-zA-Z0-9_./~%#]*' | foreignFilenamesOK | gfv -e '.par2'; }
    wrap λ "Malformed filenames: dangerous characters in them?" &

    λ(){ find . -type f | grep --perl-regexp -e "[^\x21-\x7E]" | foreignFilenamesOK; }
    wrap λ "Malformed filenames: dangerous non-ASCII/Unicode characters in them?" &

    λ(){ find ./ -type f -name "[12][0-9][0-9]-*" -or -name "[12][0-9][0-9][0-9][0-9]-*"; }
    wrap λ "Malformed filenames: year prefixes which have one too many or few digits?" &

    λ(){
        # Function to find file sequences like 'prefix-9.ext', 'prefix-10.ext'
        # suggesting they might need zero-padding (e.g., to prefix-09.ext).
        # It specifically checks for the existence of the *unpadded* single-digit file.
        check_unpadded_files() {
            # 1. Find all files matching the pattern '*-10.*'
            # 2. Filter out specific directory patterns using grep -v
            # 3. Process each remaining candidate file line by line
            find . -type f -name '*-10.*' | \
                gfv -e './doc/www/' -e './metadata/' -e './static/' -e './_site/' -e './_cache/' | \
                while IFS= read -r file_minus_10; do
                    # 4. Construct the potential corresponding unpadded filename ('*-9.*')
                    #    - Get the part before '-10.' -> base (e.g., ./path/to/foo)
                    #    - Get the extension after the last '.' -> ext (e.g., jpg)
                    #    - Combine them as 'base-9.ext'
                    local ext="${file_minus_10##*.}"
                    local base="${file_minus_10%-10.*}"
                    local file_minus_9="${base}-9.${ext}"

                    # 5. Check if the corresponding unpadded file ('*-9.*') exists
                    if [ -e "$file_minus_9" ]; then
                        # 6. If it exists, print a message and list all files matching the base pattern '*'
                        red "→ Potential padding needed for files matching: ${base}-*"
                        # Use ls -d to prevent listing directory contents if a directory matches
                        ls -d "${base}-"*
                    fi
                done
        }
        check_unpadded_files;
    }
    wrap λ "Malformed filenames: there are ≥10 files with the same prefix, but the first 9 may not be appropriately zero-padded to 'PREFIX-0n.EXT'."

    λ(){
        set +e;
        local -a others
        mapfile -d '' -t others < <(find metadata/annotation/ -name "*.html" -print0)
        for PAGE in "${PAGE_FILES[@]}" "${others[@]}" index ./404; do
            HTML="./_site/${PAGE%.md}"
            if [ ! -f "$HTML" ]; then red "Tidy validation pass: file ($PAGE → $HTML) not readable?"; fi
            # we do not reformat HTML files with Tidy, because it has caused too many subtle bugs in the long run.
            # however, we still want to use Tidy to lint and look for HTML validation problems.
            # Empty elements are valid HTML and can carry layout, anchors, or JS hooks.
            # In particular, MathJax's empty mjx-line/mjx-vsize spans draw fraction bars
            # and reserve vertical space. Disable this cleanup, not structural diagnostics.
            # Likewise, valid Unicode IRIs need no URI-escaping repair; illegal URI
            # characters (eg. spaces) are still diagnosed with fix-uri disabled.
            TIDY=$(tidy -quiet -errors --fix-style-tags no --drop-empty-elements no --fix-uri no --doctype html5 "$HTML" 2>&1 | \
                       gfv \
                                  -e '<link> proprietary attribute ' \
                                  -e 'Warning: <img> proprietary attribute "loading"' \
                                  -e 'Warning: <svg> proprietary attribute "alt"' \
                                  -e 'Warning: <source> proprietary attribute "alt"' \
                                  -e 'Warning: missing <!DOCTYPE> declaration' \
                                  -e 'Warning: inserting implicit <body>' \
                                  -e "Warning: inserting missing 'title' element" \
                                  -e 'Warning: <img> proprietary attribute "decoding"' \
                                  -e 'Warning: <script> proprietary attribute "fetchpriority"' \
                                  -e 'Warning: <img> lacks "alt" attribute' \
                                  -e 'fix-style-tags: yes to move' \
                       || true)
            if [[ -n $TIDY ]]; then echo -e "\n\e[31m$PAGE\e[0m:\n$TIDY"
               # A normal build writes an annotation fragment only if it is missing, so a fragment keeps a bug fixed since
               # (in the code or its GTX source) until the monthly expiry, & this lint keeps reporting it. So expire an invalid
               # fragment's *source* copy now: the next build regenerates it with current code & data (the built copy in
               # _site/, already validated & uploaded, stays live meanwhile, so popups do not break); if the bug is live, it
               # is reported again next time. (Only plain & link-bibliography fragments: those are rewritten when missing.)
               case "$PAGE" in
                   metadata/annotation/link-bibliography/*.html|metadata/annotation/*.html)
                       [[ "$PAGE" == metadata/annotation/*/* && "$PAGE" != metadata/annotation/link-bibliography/* ]] || rm -f -- "./$PAGE" ;;
               esac
            fi
        done

        set -e;
    }
    wrap λ "Markdown→HTML pages don't validate as HTML5" &

    ## anchor-checker.php doesn't work on HTML fragments, like the metadata annotations, and those rarely ever have within-fragment anchor links anyway, so skip those:
    λ() { echo "$PAGES_ALL" | xargs --max-procs=0 --max-args=50 ./static/build/anchor-checker.php; } #  | gfv -e '/lorem'
    wrap λ "Anchors linked but not defined inside page?" &

    λ(){ find . -not -name "*#*" -xtype l -printf 'Broken symbolic link: %p\n'; }
    wrap λ "Broken symbolic links" &

    bold "Waiting on tests…"
    wait;

    ## Is the remote server up?
    ping -q -c 5 gwern.net  &>/dev/null

    # Testing complete.
  fi

    ## The generated CSS/JS is normally rebuilt by the static/ pre-commit hook, which may not be installed or may have been bypassed. `?v=` mtimes are ignored.
    ## Rebuild in a scratch copy & compare (fonts, icons & inlined images are not rebuilt, so are not checked):
    λ(){ ( TMP="$(mktemp --directory)" && trap 'rm --recursive --force -- "$TMP"' EXIT || exit 1
           mkdir "$TMP/build" && cp ./static/build/*.php "$TMP/build/" && cp --recursive ./static/css ./static/js ./static/template "$TMP/" || exit 1
           for SCRIPT in build_mode_css build_unified_assets; do php "$TMP/build/$SCRIPT.php" > /dev/null || echo "$SCRIPT.php failed"; done
           for DIR in css js; do diff --recursive --brief "./static/$DIR" "$TMP/$DIR"; done
           for CSS in head style; do
               cmp <(sed -e 's/?v=[0-9]*//g' "./static/css/$CSS-VERSIONED.css") <(sed -e 's/?v=[0-9]*//g' "$TMP/css/$CSS-GENERATED.css"); done ); }
    wrap λ "Generated CSS/JS is stale? (Run 'static/build/pre-commit.hook.php --force' & commit.)"

    # Sync:
    set -e
    sync_stage validation
    sync_logged check-build python3 ./static/build/site_access.py check-build
    ## silent on success (test tallies & `nginx -t` chatter are noise); on failure, print the full log & abort the sync:
    if ! NGINX_CHECK_LOG="$(sync_logged nginx bash ./static/build/nginx-check.sh 2>&1)"; then
        printf '%s\n' "$NGINX_CHECK_LOG"
        red "Nginx redirect/configuration checks failed; not syncing."
        exit 1
    fi
    ## make sure nginx user can list all directories (x) and read all files (r). Must finish before any rsync scans the tree:
    find ./ -type d -exec chmod a+x -- {} + || red "Warning: could not make all directories traversable."
    chmod --recursive a+r ./* || red "Warning: could not make all files readable."
    ## `--chmod='a+rX'`: `a+r` alone uploads a 0700 directory as 0744, which nginx cannot enter (403s, including every SSI include).
    ## sync to Hetzner server: (`--size-only` because Hakyll rebuilds mean that timestamps will always be different, forcing a slower rsync)
    ## If any links are symbolic links (such as to make the build smaller/faster), we make rsync follow the symbolic link (as if it were a hard link) and copy the file using `--copy-links`.
    ## NOTE: we skip time/size syncs because sometimes the infrastructure changes values but not file size, and it's confusing when JS/CSS doesn't get updated; since the infrastructure is so small (compared to eg. doc/*), just force a hash-based sync every time to reduce risk:
    sync_stage upload uploading
    bold "Syncing static/…"
    REMOTE="gwern@176.9.41.242:/home/gwern/gwern.net/"
    sync_logged rsync-static el rsync --perms --exclude=".*" --exclude "*.elc" --exclude '#*' --chmod='a+rX' --recursive --checksum --copy-links --verbose --itemize-changes --stats ./static/ "$REMOTE"/static &
    STATIC_RSYNC_PID=$!
    ## Likewise, force checks of the Markdown pages but skip symlinks (ie. non-generated files):
    bold "Syncing pages…"
    sync_logged rsync-pages el rsync --perms --exclude=".*" --chmod='a+rX' --recursive --checksum --quiet --info=skip0 ./_site/ "$REMOTE"
    ## Randomize sync type—usually, fast, but occasionally do a regular slow hash-based rsync which deletes old files:
    bold "Syncing everything else…"
    SPEED=(--size-only)
    if [ "$SLOW" ] && everyNDays 14; then SPEED=(--delete --checksum); fi
    ## note we use `--copy-links` here, which pulls in all the symlinked static documents:
    sync_logged rsync-other el rsync --perms --exclude=".*" --chmod='a+rX' --recursive "${SPEED[@]}" --copy-links --verbose --itemize-changes --stats ./_site/ "$REMOTE"
    wait "$STATIC_RSYNC_PID"
    sync_stage cache_expiry uploaded
    wait
    set +e

    bold "Expiring ≤100 updated files…"
    # expire CloudFlare cache to avoid hassle of manual expiration: (if more than 100, we've probably done some major systemic change & better to flush whole cache or otherwise investigate manually)
    # NOTE: 'bot-fighting' CloudFlare settings must be largely disabled, otherwise CF will simply CAPTCHA or block outright the various curl/linkchecker tests as 'bots'.
    EXPIRE="$(find . -type f -mtime -1 -not -wholename "*/\.*/*" -not -wholename "*/_*/*" | gfv -e '/doc/www' -e '/static/build/' -e '/static/template/' -e '/static/include/' -e '/metadata/annotation/backlink/' -e '/metadata/annotation/similar/' -e '.gtx' -e 'static/nginx/redirect/' -e 'static/nginx' -e '.hs' | xargs ls -t 2>/dev/null | sed -e 's/\.md$//' -e 's/^\.\/\(.*\)$/https:\/\/gwern\.net\/\1/' | head -50) https://gwern.net/sitemap.xml https://gwern.net/lorem https://gwern.net/ https://gwern.net/index https://gwern.net/metadata/today-quote.html https://gwern.net/metadata/today-annotation.html https://gwern.net/metadata/today-site.html"
    for URL in $EXPIRE; do
        echo -n "Expiring: $URL "
        ( cloudflare-expire-urls "$URL" > /dev/null; ) & # defined in /static/build/bash.sh
    done
    echo

    # Security failures must stop even --fast syncs. Unlike wrap, preserve failures.
    sync_stage live_access
    sync_logged check-live python3 ./static/build/site_access.py check-live || exit 1

    # Direct uploads can outlive local cleanup. Report drift without logging
    # filenames or performing any additional deletion on the server.
    report_misc_drift() (
        set -o pipefail
        rsync --dry-run --recursive --delete --exclude='.*' --out-format='%i' \
            ./doc/www/misc/ "${REMOTE}doc/www/misc/" |
            awk '/^[*]deleting/ {n++} END {if (n) print "Warning: server-only entries in /doc/www/misc/ = " n}'
    )
    if [ -d ./doc/www/misc/ ]; then
        sync_stage misc_drift
        sync_logged misc-drift report_misc_drift || { red "Failed to check server-only misc uploads"; exit 1; }
    fi

 if [ "$SLOW" ]; then

   sync_stage post_upload
   # continue building author database
   (ghci -istatic/build/ ./static/build/Metadata/Author.hs ./static/build/LinkMetadata.hs -e 'do { md <- LinkMetadata.readLinkMetadata; authorBrowseTopN md 4; }' > /dev/null &)

   # test a random page modified in the past month for W3 validation & dead-link/anchor errors (HTML tidy misses some, it seems, and the W3 validator is difficult to install locally):
   CHECKED_URLS_FILE="./metadata/urls-linkchecker-checked.txt"
   # Filter URLs: Exclude URLs present in the checked list:
   FILTERED_PAGES=$(echo "$PAGES" | gfv -e '/fulltext' -e '/lorem' -e '/secret/' -e '/confidential/' -e '/private/' | sed -e 's/\.md$//' -e 's/^\.\/\(.*\)$/https:\/\/gwern\.net\/\1/' \
                        | while IFS= read -r URL; do
                        if ! grep --fixed-strings --line-regexp --quiet "$URL" "$CHECKED_URLS_FILE"; then
                            echo "$URL"
                        fi
                    done; )

   CHECK_RANDOM_PAGE=$(echo "$FILTERED_PAGES" | shuf | head -1)
   echo "$CHECK_RANDOM_PAGE" >> "$CHECKED_URLS_FILE" # update checked-list
   CHECK_RANDOM_PAGE_ENCODED=$(echo "$CHECK_RANDOM_PAGE" | xargs urlencode)

   FILTERED_ANNOTATIONS=$(find metadata/annotation/ -maxdepth 1 -name "*.html" -type f -size +2k \
                 | sed -e 's/metadata\/annotation\/\(.*\)/\1/' \
                 | while IFS= read -r ANNOTATION_URL; do
                     if ! grep --fixed-strings --line-regexp --quiet "$ANNOTATION_URL" "$CHECKED_URLS_FILE"; then
                       echo "$ANNOTATION_URL"
                     fi
                   done; )
   CHECK_RANDOM_ANNOTATION="$(echo "$FILTERED_ANNOTATIONS" | shuf | head -1)"
   CHECK_RANDOM_ANNOTATION_ENCODED=$(echo "$CHECK_RANDOM_ANNOTATION" | xargs urlencode | xargs urlencode | sed -e 's/^\(.*\)$/https:\/\/gwern\.net\/metadata\/annotation\/\1/'; ) # urlencode twice: once for the on-disk escaping, once for the URL argument to the W3C checker
   CHECK_REF=$(head -1 metadata/annotation/"$CHECK_RANDOM_ANNOTATION" | tr ' ' '\n' | gf 'id=' | sed -e 's/annotation-//' | cut --delimiter='"' --field=2 | head -1)
   echo "$CHECK_RANDOM_ANNOTATION_ENCODED" >> "$CHECKED_URLS_FILE"

   cloudflare-expire-urls "$CHECK_RANDOM_PAGE" "$CHECK_RANDOM_ANNOTATION_ENCODED" > /dev/null

       # wait a bit for the CF cache to expire so it can refill with the latest version to be checked:
        everyNDays 7 && chromium "https://validator.w3.org/nu/?doc=$CHECK_RANDOM_PAGE_ENCODED" &
        sleep 5s; chromium "https://validator.w3.org/checklink?uri=$CHECK_RANDOM_PAGE_ENCODED&no_referer=on" &
        sleep 15s; chromium "https://validator.w3.org/checklink?uri=$CHECK_RANDOM_ANNOTATION_ENCODED&no_referer=on" "https://gwern.net/ref/$CHECK_REF" &
        if everyNDays 100; then
            # check Google PageSpeed report for any regressions:
            chromium "https://pagespeed.web.dev/report?url=$CHECK_RANDOM_PAGE_ENCODED&form_factor=desktop" &
            bold "Checking print-mode CSS as well…"
            ## WARNING: we cannot simply use `--headless` & `--print-to-pdf` because Chrome does not, in fact, save the same PDF
            ## as it would if you print-to-PDF in-browser! It *mostly* does use the print CSS, but it skips things like transcludes
            ## that would correctly fire when you print in-browser, so is not useful for the purpose of checking Gwern.net for regressions.
            chromium "$CHECK_RANDOM_PAGE#reminder-to-manually-print-out-and-check-the-page" && evince ~/"$TODAY"-gwernnet-printmode.pdf >/dev/null 2>&1 &
        fi

    (chromium --temp-profile "https://gwern.net/index#footer" &> /dev/null &) # check the X-of-the-day in a different & cache-free browser instance

    λ(){ run_gold_test; }
    wrap λ "Lorem pages changed? Review, and if good, run 'lorem_update' to update the gold snapshots."

    # once in a while, do a detailed check for accessibility issues using WAVE Web Accessibility Evaluation Tool:
    everyNDays 200 && chromium "https://wave.webaim.org/report#/$CHECK_RANDOM_PAGE" &

    # some of the live popups have probably broken, since websites keep adding X-FRAME options…
    everyNDays 50 && ghci -istatic/build/ ./static/build/LinkLive.hs -e 'linkLiveTestHeaders'
    # …and a few blacklisted ones may have become frameable again (eg. a dead domain revived, or a site dropping X-Frame-Options); candidates only, to check in a popup by hand:
    everyNDays 180 && ghci -istatic/build/ ./static/build/LinkLive.hs -e 'linkLiveTestHeadersBad'

    # it is rare, but some duplicates might've crept into the X-of-the-day databases:
    everyNDays 30 && (runghc --ghc-arg="-package random" -istatic/build/ ./static/build/duplicatequotesitefinder.hs &)

    # check the holiday themes function:
    everyNDays 180 && chromium "https://gwern.net/lorem-halloween" "https://gwern.net/lorem-christmas"

    # Testing post-sync:
    bold "Checking MIME types, redirects, content…"
    c () { curl --max-filesize 200000000 --compressed --silent --output /dev/null --head "$@"; }
    λ(){ cr () { [[ "$2" != $(c --location --write-out '%{url_effective}' "$1") ]] && echo "$1" "$2"; }
         cr 'https://gwern.net/DNM-archives' 'https://gwern.net/dnm-archive'
         cr 'https://gwern.net/doc/dnb/1978-zimmer.pdf' 'https://gwern.net/doc/psychology/music/distraction/1978-zimmer.pdf'
         cr 'https://gwern.net/AB%20testing' 'https://gwern.net/ab-test'
         cr 'https://gwern.net/Archiving%20URLs.html' 'https://gwern.net/archiving'
         cr 'https://gwern.net/Book-reviews' 'https://gwern.net/review/book'
         cr 'https://gwern.net/doc/ai/2019-10-21-gwern-gpt2-folkrnn-samples.ogg' 'https://gwern.net/doc/ai/music/2019-10-21-gwern-gpt2-folkrnn-samples.mp3';
         cr 'https://gwern.net/doc/sr/2013-06-07-premiumdutch-profile.htm' 'https://gwern.net/doc/darknet-market/silk-road/1/2013-06-07-premiumdutch-profile.html'
         cr 'https://gwern.net/doc/elections/2012-gwern-notes.txt' 'https://gwern.net/doc/statistics/prediction/election/2012-gwern-notes.md.txt'
         cr 'https://gwern.net/doc/statistics/peerreview/1976-rosenthal-experimenterexpectancyeffects-ch3.pdf' 'https://gwern.net/doc/statistics/peer-review/1976-rosenthal-experimenterexpectancyeffects-ch3.pdf'
         cr 'https://gwern.net/doc/longnow/form990-longnowfoundation-2001-12.pdf' 'https://gwern.net/doc/long-now/form990-longnowfoundation-2001-12.pdf'
         cr 'https://gwern.net/doc/eva/2011-house' 'https://gwern.net/doc/anime/eva/2011-house'
         cr 'https://gwern.net/doc/cs/1955-nash' 'https://gwern.net/doc/cs/cryptography/nash/1955-nash'
         cr 'https://gwern.net/doc/cs/cryptography/nash/1955-nash' 'https://gwern.net/doc/cs/cryptography/nash/1955-nash' # check www.gwern.net → gwern.net redirect
         cr 'https://gwern.net/dropcap.page' 'https://gwern.net/dropcap.md'

       }
    wrap λ "Check that some redirects go where they should"
    λ() { cm () { [[ "$1" != $(c --write-out '%{content_type}' "$2") ]] && echo "$1" "$2"; }
          ### check key pages:
          ## check every possible extension:
          ## check some arbitrary ones:
          cm "application/epub+zip" 'https://gwern.net/doc/anime/gainax/notenki-memoirs/2002-takeda-notenkimemoirs.epub'
          cm "application/font-sfnt" 'https://gwern.net/static/font/dropcap/kanzlei/Kanzlei-Initialen-M.ttf'
          cm "application/javascript" 'https://gwern.net/doc/statistics/order/beanmachine-multistage/script.js'
          cm "application/javascript" 'https://gwern.net/static/js/rewrite.js'
          cm "application/javascript" 'https://gwern.net/static/js/sidenotes.js'
          cm "application/json" 'https://gwern.net/doc/touhou/2013-c84-downloads.json'
          cm "application/msword" 'https://gwern.net/doc/iq/2014-tenijenhuis-supplement.doc'
          cm "application/octet-stream" 'https://gwern.net/doc/zeo/firmware-v2.6.3R-zeo.img'
          cm "application/pdf" 'https://gwern.net/doc/cs/hardware/2010-bates.pdf'
          cm "application/pdf" 'https://gwern.net/doc/history/1694-gregory.pdf'
          cm "application/pdf" 'https://gwern.net/doc/statistics/decision/1994-benter.pdf'
          cm "application/vnd.ms-excel" 'https://gwern.net/doc/dual-n-back/2012-05-30-kundu-dnbrapm.xls'
          cm "application/vnd.oasis.opendocument.spreadsheet" 'https://gwern.net/doc/genetics/heritable/1980-osborne-twinsblackandwhite-appendix.ods'
          cm "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet" 'https://gwern.net/doc/cs/hardware/2010-nordhaus-nordhaus2007twocenturiesofproductivitygrowthincomputing-appendix.xlsx'
          cm "application/vnd.openxmlformats-officedocument.wordprocessingml.document" 'https://gwern.net/doc/genetics/heritable/2015-mosing-supplement.docx'
          cm "application/x-maff" 'https://gwern.net/doc/anime/eva/2001-pulpmag-hernandez-2.html.maff'
          cm "application/x-shockwave-flash" 'https://gwern.net/doc/rotten.com/library/bio/entertainers/comic/patton-oswalt/patton.swf'
          cm "application/x-tar" 'https://gwern.net/doc/dual-n-back/2011-zhong.tar'
          cm "application/x-xz" 'https://gwern.net/doc/personal/2013-09-25-gwern-googlealertsemails.tar.xz'
          cm "application/zip" 'https://gwern.net/doc/statistics/bayes/2014-tenan-supplement.zip'
          cm "audio/mpeg" 'https://gwern.net/doc/history/1969-schirra-apollo11flighttothemoon.mp3'
          cm "audio/mpeg" 'https://gwern.net/doc/rotten.com/library/bio/crime/serial-killers/elmer-wayne-henley/areyouguilty.mp3'
          cm "image/gif" 'https://gwern.net/doc/gwern.net-gitstats/arrow-none.gif'
          cm "image/gif" 'https://gwern.net/doc/rotten.com/library/religion/creationism/creationism6.gif'
          cm "image/jpeg" 'https://gwern.net/doc/personal/2011-gwern-yourmorals.org/schwartz_process.php_files/schwartz_graph.jpg'
          cm "image/jpeg" 'https://gwern.net/doc/rotten.com/library/bio/pornographers/al-goldstein/goldstein-fuck-you.jpg'
          cm "image/jpeg" 'https://gwern.net/doc/rotten.com/library/religion/heresy/circumcellions/circumcellions-augustine.jpg'
          cm "image/png" 'https://gwern.net/doc/statistics/order/beanmachine-multistage/beanmachine-demo.png'
          cm "image/png" 'https://gwern.net/static/img/logo/logo.png'
          cm "image/svg+xml" 'https://gwern.net/doc/psychology/spaced-repetition/gwern-forgetting-curves.svg'
          cm "image/svg+xml" 'https://gwern.net/static/img/logo/logo-smooth.svg'
          cm "image/svg+xml" 'https://gwern.net/static/img/icon/alcor.svg'
          cm "image/svg+xml" 'https://gwern.net/doc/genetics/selection/www.mountimprobable.com/assets/images/verm_darkeryellow.svg'
          cm "image/svg+xml" 'https://gwern.net/static/img/triple-question-mark.svg'
          cm "image/svg+xml" 'https://gwern.net/static/img/icon/arrow-up.svg'
          cm "image/x-icon" 'https://gwern.net/static/img/favicon.ico'
          cm "image/x-ms-bmp" 'https://gwern.net/doc/rotten.com/library/bio/hackers/robert-morris/morris.bmp'
          cm "image/x-xcf" 'https://gwern.net/doc/personal/businesscard-front-draft.xcf'
          cm "message/rfc822" 'https://gwern.net/doc/cs/linkrot/2009-08-20-b3ta-fujitsuhtml.mht'
          cm "text/css; charset=utf-8" 'https://gwern.net/doc/gwern.net-gitstats/gitstats.css'
          cm "text/css; charset=utf-8" 'https://gwern.net/doc/statistics/order/beanmachine-multistage/offsets.css'
          cm "text/css; charset=utf-8" 'https://gwern.net/doc/statistics/order/beanmachine-multistage/style.css'
          cm "text/css; charset=utf-8" 'https://gwern.net/static/css/default.css'
          cm "text/css; charset=utf-8" 'https://gwern.net/static/css/fonts.css'
          cm "text/css; charset=utf-8" 'https://gwern.net/static/css/initial.css'
          cm "text/css; charset=utf-8" 'https://gwern.net/static/css/links.css'
          cm "text/css; charset=utf-8" 'https://gwern.net/static/css/colors.css'
          cm "text/csv; charset=utf-8" 'https://gwern.net/doc/statistics/2013-google-index.csv'
          cm "text/html" 'https://gwern.net/atom.xml'
          cm "text/html; charset=utf-8" 'https://gwern.net/doc/cs/security/2012-terencetao-anonymity.html'
          cm "text/html; charset=utf-8" 'https://gwern.net/doc/darknet-market/silk-road/1/2013-06-07-premiumdutch-profile.html'
          cm "text/html; charset=utf-8" 'https://gwern.net/'
          cm "text/html; charset=utf-8" 'https://gwern.net/doc/ai/nn/transformer/attention/abstract'
          cm "text/html; charset=utf-8" 'https://gwern.net/note/faster'
          cm "text/html; charset=utf-8" 'https://gwern.net/nootropic/magnesium'
          cm "text/html; charset=utf-8" 'https://gwern.net/zeo/co2'
          cm "text/html; charset=utf-8" 'https://gwern.net/review/book'
          cm "text/html; charset=utf-8" 'https://gwern.net/review/anime'
          cm "text/html; charset=utf-8" 'https://gwern.net/review/movie'
          cm "text/html; charset=utf-8" 'https://gwern.net/doc/existential-risk/1985-hofstadter'
          cm "text/html; charset=utf-8" 'https://gwern.net/review/bakewell'
          cm "text/html; charset=utf-8" 'https://gwern.net/backfire-effect'
          cm "text/html; charset=utf-8" 'https://gwern.net/console-insurance'
          cm "text/xml" 'https://gwern.net/sitemap.xml'
          cm "text/markdown; charset=utf-8" 'https://gwern.net/2014-spirulina.md'
          cm "text/markdown; charset=utf-8" 'https://gwern.net/dnm-archive.md'
          cm "text/markdown; charset=utf-8" 'https://gwern.net/gpt-3.md'
          cm "text/markdown; charset=utf-8" 'https://gwern.net/catitecture.md'
          cm "text/plain; charset=utf-8" 'https://gwern.net/doc/personal/2009-sleep.txt'
          cm "text/plain; charset=utf-8" 'https://gwern.net/static/nginx/redirect/move.conf'
          cm "text/x-adobe-acrobat-drm" 'https://gwern.net/doc/dual-n-back/2012-zhong.ebt'
          cm "text/x-haskell; charset=utf-8" 'https://gwern.net/static/build/app/hakyll.hs'
          cm "text/x-opml; charset=utf-8" 'https://gwern.net/doc/personal/rss-subscriptions.opml'
          cm "text/x-patch; charset=utf-8" 'https://gwern.net/doc/ai/music/2019-12-22-gpt2-preferencelearning-gwern-abcmusic.patch'
          cm "text/x-r; charset=utf-8" 'https://gwern.net/doc/darknet-market/2013-05-05-moore-bitcoinexchangesurvivalanalysis.R'
          cm "text/plain; charset=utf-8" 'https://gwern.net/static/build/linkArchive.sh'
          cm "text/x-gtx; charset=utf-8" 'https://gwern.net/metadata/full.gtx'
          cm "text/x-gtx; charset=utf-8" 'https://gwern.net/metadata/me.gtx'
          cm "video/mp4"  'https://gwern.net/doc/genetics/selection/artificial/2019-coop-illinoislongtermselectionexperiment-responsetoselection-animation.mp4'
          cm "video/webm" 'https://gwern.net/doc/statistics/2003-gwern-murray-humanaccomplishment-region-proportions-bootstrap.webm'
          cm "image/jpeg" 'https://gwern.net/doc/cs/security/lobel-frogandtoadtogether-thebox-crop.jpg'
          cm "image/png"  'https://gwern.net/doc/technology/google/gwern-googlesearch-tools-daterange.png'
          cm "image/png"  'https://gwern.net/doc/technology/google/gwern-15-predicted-survivorship-curves.png'
          cm "application/wasm"  'https://gwern.net/static/js/patterns/en-us.wasm'
          # special-case rewrite, handling double-slashed prefixes:
          cm "application/pdf" 'https://gwern.net//doc/sociology/2022-yuan.pdf'
          cm "text/html; charset=utf-8" 'https://gwern.net//index'
        }
    wrap λ "The live MIME types are incorrect" &

    ## known-content check:
    elinks -dump 'https://gwern.net/index'   | gf --quiet -e 'This is the website of' || red "/index content-check failed"
    elinks -dump 'https://gwern.net/zeo/zeo' | gf --quiet -e 'lithium orotate'        || red "/zeo/zeo content-check failed"

    ## check that tag-directories have the right thumbnails (ie. *not* the fallback thumbnail):
    λ(){ curl --silent 'https://gwern.net/doc/sociology/index' 'https://gwern.net/doc/psychology/index' 'https://gwern.net/doc/economics/index' | \
             gf 'https://gwern.net/static/img/logo/logo-whitebg-large-border.png'; }
    wrap λ "Tag-directories missing their automatically-extracted-from-annotation thumbnails & instead having the site-wide default thumbnail?"

    λ() { OUTPUT=$(./static/nginx/memoriam.sh) # NOTE: time is set to 'America/New_York' in the script
          if [[ -n $OUTPUT ]]; then
              HEADER=$(curl --head --silent -- 'https://gwern.net/index' | gf --ignore-case 'X-Clacks-Overhead')
              if [[ -z "$HEADER" ]]; then
                  echo "$OUTPUT"
              fi
          fi; }
    wrap λ "X-Clacks-Overhead HTTP header check failed."

    wait;
    ## check that the robots-headers are being set appropriately:
    curl --silent --head "https://gwern.net/doc/www/www.usagi.org/4b4194c682efeeab1f37fd9956dff3fc3807e3c8.html"  "https://gwern.net/doc/www/www.usagi.org/df4966e6908602944e3f0f22e9a818ffbfe09086.html" | ge --quiet "^x-robots-tag: " || red "/doc/www/ paths missing robots tag! ✗" # these mirrors are chosen to trigger SSI errors, if SSI processing is incorrectly happening on /doc/www/ files
    curl --silent --head "https://gwern.net/doc/index" | ge --quiet "^x-robots-tag: " && red "/doc/index has robots tag! ✗"

    ## check that Range requests are working on Gwtar files like </doc/philosophy/religion/2010-02-brianmoriarty-thesecretofpsalm46.gwtar.html>:
    GWTAR_RANGE=$(curl --silent --head --header "Range: bytes=0-99" 'https://gwern.net/doc/philosophy/religion/1999-03-17-brianmoriarty-whoburiedpaul.gwtar.html')
    echo "$GWTAR_RANGE" | ge --quiet "^HTTP/[0-9.]* 206" || red "gwtar Range request not returning 206! ✗"
    echo "$GWTAR_RANGE" | ge --quiet "^content-range:"   || red "gwtar Range request missing Content-Range! ✗"

    ## check that all tag shortcuts are working, and create missing ones:
    ( find ./doc/ -type f -name "index.md" | sort | while IFS= read -r file; do
        dir=$(basename "$(dirname "$file")")
        fullpath=${file#./}
        fullpath=${fullpath%.md}
        url="https://gwern.net/$dir"
        if timeout 30s curl --silent --output /dev/null --write "%{http_code}" "$url" | \
                gf --quiet "404"; then
            echo "\"~^/$dir\$\" \"/$fullpath\";" >> ./static/nginx/redirect/move.conf
        fi
    done; ) &

    ## did any of the key pages mysteriously vanish from the live version?
    linkchecker --ignore-url='https://www.googletagmanager.com' --ignore-url="https://docs.google.com/forms/d/e/1FAIpQLSd7uqL7B_l1HFIfXc8D_nZyumaOv58msK7jhl4XzQjWODWKdA/viewform" --threads=5 --check-extern --recursion-level=1 'https://gwern.net/index' &
    ## - traffic checks/alerts are done in Google Analytics: alerts on <900 pageviews/daily, <40s average session length/daily.
    ## - latency/downtime checks are done in `updown.io` (every 1h, 1s response-time for /index)
    set +e
  fi

    # Cleanup post:
    rm --recursive --force -- ./_cache/ ./_site/ || true

  if [ "$SLOW" ]; then
    # Testing files, post-sync
    bold "Checking for file anomalies…"
    λ(){
        # Use one invocation so duplicates across directories are compared.
        local -a dirs
        mapfile -d '' -t dirs < <(find ./* -type d -print0 | gev -z -e 'static' -e '.git' -e 'gwern/wiki/$' -e 'metadata/annotation/backlink' -e 'metadata/annotation/similar' -e 'metadata/annotation/link-bibliography' -e 'doc/www/')
        (( ${#dirs[@]} )) || return 0
        fdupes --quiet --sameline --size --nohidden "${dirs[@]}" | gfv -e 'bytes each' -e 'trimfill.png' -e 'logarithmicspiralsunflower-schematic' | gev -e 'doc/www/.*/.*\.woff2'
    }
    wrap λ "Duplicate file check"

    λ(){ find ./ -type f | gfv -e 'git/' -e 'newsletter/' -e 'doc/rotten.com/' -e 'doc/www/' -e 'metadata/annotation/' -e 'doc/personal/2011-gwern-yourmorals.org/' -e 'index.md' -e 'abstract.md' -e 'index.html' -e 'favicon.ico' -e 'generator_config.txt' -e '.gitignore' -e 'static/build/Config/' -e 'README.md' -e 'static/build/test/fixtures/' -e 'static/font/dropcap/' -e 'static/img/ornament/' -e '2024-11-22-gwern-midjourneyv6-logarithmicspiralsunflower-schematic' | xargs --max-procs=0 --max-args=1 basename  | sort | uniq --count | gev -e '^ +1 ' | sort --numeric-sort; }
    wrap λ "File base names are preferably globally-unique, to avoid issues with duplicate search results and clashing link IDs."

    λ() { find . -perm u=r -path '.git' -prune; }
    wrap λ "Read-only file check" ## check for read-only outside ./.git/ (weird but happened):

    λ() { find . -executable -type f | gfv -e 'static/build/' -e 'nginx/memoriam.sh' -e 'haskell/lcp.hs' -e '.git/hooks/post-commit' -e '.git/hooks/pre-commit'; }
    wrap λ "Executable bit set on files that shouldn't be executable?"

    λ(){ gf -e 'RealObjects' -e '404 Not Found Error: No Page' -e '403 Forbidden' ./metadata/auto.gtx; }
    wrap λ "Broken links, corrupt authors, or failed scrapes in auto.gtx."

    λ(){ (find . -type f -name "*--*"; find . -type f -name "*~*"; ) | gfv -e metadata/annotation/; }
    wrap λ "No files should have double hyphens or tildes in their names."

    λ(){ find ./ -printf "%P\n" | gfv 'metadata/annotation/' | \
             awk 'length($0) > 240 {print "WARNING: Long path (" length($0) " chars):", $0}'; }
    wrap λ "Dangerously long full filepaths; shorten them."

    λ(){ printf '%s\0' "${PAGE_FILES[@]}" | xargs -0 -r -n 1 basename --suffix='.md' \
             | awk '{ n=length($0); if (n<2 || n>=45) print }'; }
    wrap λ "Dangerously long/short Markdown filenames; fix." # maximum set by 'Tale of the Just Man', minimum set by monthly newsletters

    λ(){ gf --before-context=1 -e 'Right Nothing' -e 'Just ""' ./metadata/archive.hs; }
    wrap λ "Links failed to archive (broken)."
    λ(){ gf -e '//"' ./metadata/archive.hs | gfv -e 'https://esolangs.org/wiki////' | cut --delimiter='"' --fields=2; }
    wrap λ "Links rewritten incorrectly (double trailing-slash) in archive DB (broken)."

    λ(){ find . -type f | gfv -e '.'; }
    wrap λ "Every file should have at least one period in them (extension)."

    λ(){ find . -type f -name "*\.*\.md" | gfv -e '404.md'; }
    wrap λ "Markdown files should have exactly one period in them."

    λ(){ find . -type f -name "*.html.html.html"; }
    wrap λ "Found a triple-'.html' HTML file; weird! Syntax-highlighting gone astray?"

    λ(){ find . -type f -mtime +2 -name "*#*" -or -type f -name "temp[0-9]*"; }
    wrap λ "Stale temporary files?"

    λ(){ find ./* -type d -empty -not -name '.aws' -not -name '.git' -not -name '.codex' -not -name '.agents'; } # mount points left by Codex's sandbox
    wrap λ "Unused or empty directories?"

    bold "Checking for HTML anomalies…"
    λ(){ BROKEN_HTMLS="$(find ./ -type f -mtime -31 -name "*.html" | gfv 'static/' | \
                         parallel --jobs "$N" --max-args=500 "gf --ignore-case --files-with-matches \
                         -e '404 Not Found' -e '<title>Sign in - Google Accounts</title' -e 'Download Limit Exceeded' -e 'Access Denied' -e '403 Forbidden'")"
         for BROKEN_HTML in $BROKEN_HTMLS; do
             grep --before-context=3 "$BROKEN_HTML" ./metadata/archive.hs | gfv -e 'Right' -e 'Just';
         done; }
    wrap λ "Archives of broken links"

    ## 'file' throws a lot of false negatives on HTML pages, often detecting XML and/or ASCII instead, so we whitelist some:
    λ(){ find ./ -type f -mtime -31 -name "*.html" -not -name "*.gwtar.html" \
             | gfv -e '4a4187fdcd0c848285640ce9842ebdf1bf179369' -e '5fda79427f76747234982154aad027034ddf5309' \
                   -e 'f0cab2b23e1929d87f060beee71f339505da5cad' -e 'a9abc8e6fcade0e4c49d531c7d9de11aaea37fe5' \
                   -e '2015-01-15-outlawmarket-index.html' -e 'ac4f5ed5051405ddbb7deabae2bce48b7f43174c.html' \
                   -e '%3FDaicon-videos.html' -e '86600697f8fd73d008d8383ff4878c25eda28473.html' \
                   -e '16aacaabe05dfc07c0e966b994d7dd0a727cd90e' -e 'metadata/today-quote.html' -e 'metadata/today-annotation.html' \
                   -e '023a48cb80d48b1438d2accbceb5dc8ad01e8e02' -e '/Starr_Report/' -e '88b3f6424a0b31dcd388ef8364b11097e228b809.html' \
                   -e '7f81f4ef122b83724448beb1f585025dbc8505d0' -e '/static/include/sidebar.html' -e 'unfortunatelytheclockisticking.html' -e 'idealconditionsdonotexistandwillneverhappen.html' -e '32938f5a1be0697eaca1f747631fc17550c1e862' -e './static/include/navbar.html' \
             | parallel --jobs "$N" --max-args=500 file | gfv -e 'HTML document, ' -e 'ASCII text' -e 'LaTeX document, UTF-8 Unicode text' -e 'CSV Unicode text, UTF-8 text'; }
    wrap λ "Corrupted filetype: HTML" &

    ## having noindex tags causes conflicts with the robots.txt and throws SEO errors; except in the ./doc/www/ mirrors, where we don't want them to be crawled:
    λ(){ find ./ -type f -mtime -31 -name "*.html" | gfv -e './doc/www/' -e './404' -e './static/template/default.html' -e 'lucky-luciano' | parallel gf --files-with-matches 'noindex'; }
    wrap λ "Noindex tags detected in HTML pages."

    λ(){ find ./doc/www/ -type f | gfv -e '.html' -e '.pdf' -e '.txt' -e 'www/misc/' -e '.gif' -e '.mp4' -e '.png' -e '.jpg' -e '.dat' -e '.bak' -e '.woff' -e '.webp' -e '.ico' -e '.svg' -e '.ttf' -e '.otf' -e '.js' -e '.mp3' -e '.ogg' -e '.wav' -e '.webm' -e '.bmp' -e '.m4a' -e '.mov'; }
    wrap λ "Unexpected filetypes in /doc/www/ WWW archives."

    λ(){ find ./ -type f -name "*.ogg" | gfv -e '/doc/www/'; }
    wrap λ "OGG files need to be converted to MP3 for compatibility with Apple devices (which refuses to support OGG to push its own monopoly file formats)."

    λ(){ find ./ -type f | gf -e ".pkl.xz" -e ".h5.xz" -e ".weights.xz" -e ".t7.xz"; }
    wrap λ "There is no point in XZ-compressing these sorts of binary archives."

    λ(){
        # GNU Parallel assigns each path in the worker shell.
        # shellcheck disable=SC2016
        find ./ -type f -name "*.mp3" -print0 | parallel -0 'file={}; output=$(mp3val "$file" 2>&1); if echo "$output" | gf --quiet "ERROR"; then echo "Corrupt file: $file"; echo "$output" | gf "ERROR"; fi'
    }
    wrap λ "Corrupted MP3 files detected! Maybe try fixing in-place with 'mp3val -f'?"

    # ensure all Markdown & text files are ordinary Unix text files with a trailing newline:
    find . -type f \( -name "*.md" -o -name "*.txt" \) -exec dos2unix --quiet --add-eol -- {} + > /dev/null &

    λ(){ find . -type f -name "*.txt" -or -type f -name "*.md" | parallel file | awk '/ CRLF/ || !/:.*text/'; }
    wrap λ "Corrupted text file (either CRLF or not a text file at all eg. a misnamed PDF)? use 'file' or 'dos2unix' on it."

    bold "Checking for PDF anomalies…"
    λ(){ BROKEN_PDFS="$(find ./ -type f -mtime -31 -name "*.pdf" -not -size 0 | parallel --jobs "$N" --max-args=500 file | \
                                grep --invert-match 'PDF document' | cut -d ':' -f 1)"
         for BROKEN_PDF in $BROKEN_PDFS; do
             echo "$BROKEN_PDF"; grep --before-context=3 "$BROKEN_PDF" ./metadata/archive.hs;
         done; }
    wrap λ "Corrupted or broken PDFs" &

    λ(){ find ./doc/ -path ./doc/www -prune -o -type f -mtime -31 -name "*.pdf" -size +0 -print0 | xargs --null --no-run-if-empty ./static/build/pdf-metadata-checker.py; }
    wrap λ "PDFs with misencoded metadata (which would be scraped into annotations); fix with 'pdf-metadata-checker.py --fix'." &

    λ(){
        local LL
        LL=$(curl --fail --silent https://ifconfig.me/ip) || LL=""
        export LL # some academic publishers inject spam, but not in an easy-to-grep way; I've noticed they sometimes insert the download IP, however, so we add that dynamically as a search string.
        # GNU Parallel invokes the exported worker below.
        # shellcheck disable=SC2317
        checkSpamHeader () {
            local HEADER
            # An empty fixed-string grep pattern matches every page.
            local -a ip_pattern=()
            if [[ $LL =~ ^[0-9a-fA-F:.]+$ ]]; then ip_pattern=(-e "$LL"); fi
            # extract text from first page, where the junk usually is (some insert at the end, but those are less of an issue & harder to check):
            HEADER=$(pdftotext -f 1 -l 1 "$@" - 2> /dev/null | head -100 | \
                         gf -e 'INFORMATION TO USERS' -e 'Your use of the JSTOR archive indicates your acceptance of JSTOR' \
                               -e 'This PDF document was made available from www.rand.org as a public' -e 'A journal for the publication of original scientific research' \
                               -e 'This is a PDF file of an unedited manuscript that has been accepted for publication.' \
                               -e 'Additional services and information for ' -e 'Access to this document was granted through an Emerald subscription' \
                               -e 'PLEASE SCROLL DOWN FOR ARTICLE' -e 'ZEW Discussion Papers' "${ip_pattern[@]}" -e 'eScholarship.org' \
                  -e 'Full Terms & Conditions of access and use can be found at' -e 'This paper is posted at DigitalCommons' -e 'This paper is included in the Proceedings of the' \
                  -e 'See discussions, stats, and author profiles for this publication at' \
                  -e 'This article appeared in a journal published by Elsevier. The attached' \
                  -e 'The user has requested enhancement of the downloaded file' \
                  -e 'See discussions, stats, and author profiles for this publication at: https://www.researchgate.net' \
                  -e 'This paper has been accepted for publication in '\
                  -e 'Online First Publication, ' )
            if [ "$HEADER" != "" ]; then echo "Header: $*"; fi;
        }
        export -f checkSpamHeader
        find ./doc/ -type f -mtime -31 -name "*.pdf" | gfv -e 'doc/www/' -e '2012-kirk.pdf' -e '1929-tolmachoff.pdf' -e '1920-courtierforster.pdf' | parallel checkSpamHeader
    }
    wrap λ "Remove academic-publisher wrapper junk from PDFs using 'pdfcut'. (Reminder: can use 'pdfcut-append' to move low-quality-but-not-deletion-worthy first pages to the end, and 'pdfcut-last' to remove the last page.)" &

    removeEncryption () { local ENCRYPTION TEMP; ENCRYPTION=$(exiftool -quiet -quiet -Encryption "$@");
                          if [ "$ENCRYPTION" != "" ] && is_signed_pdf "$@"; then
                              echo "Leaving digitally-signed PDF encrypted (decrypting would invalidate the signature): $*"
                          elif [ "$ENCRYPTION" != "" ]; then
                              echo "Stripping encryption from $*…"
                              TEMP=$(mktemp /tmp/encrypted-XXXX.pdf)
                              pdftk "$@" input_pw output "$TEMP" && mv "$TEMP" "$@";
                          fi; }
    export -f removeEncryption
    find ./ -type f -mtime -31 -name "*.pdf" -not -size 0 | parallel removeEncryption &

    λ(){ find ./ -type f -name "*.djvu"; }
    wrap λ "Legacy DjVu detected (convert to JBIG2 PDF; see <https://gwern.net/design-graveyard#djvu-files>)."

    bold "Checking for image anomalies…"
    ## Privacy: no image should embed GPS coordinates (phone cameras add them; `compressJPG` preserves EXIF, and refuses such files without `--force`).
    ## We check *all* images every time, not just recent ones, because a leaked location is not something to discover a month late (~40s for ~53k images).
    λ(){ find ./doc/ ./static/ -type f \( -iname "*.jpg" -o -iname "*.jpeg" -o -iname "*.png" -o -iname "*.gif" -o -iname "*.webp" -o -iname "*.avif" -o -iname "*.heic" -o -iname "*.tif" -o -iname "*.tiff" \) | \
             parallel --jobs "$N" --max-args=500 exiftool -quiet -quiet -m -if "'\$GPSLatitude or \$GPSLongitude or \$GPSPosition'" -printFormat "'\$Directory/\$FileName'"; }
    wrap λ "Images with embedded GPS coordinates (privacy leak! strip with \`exiftool -overwrite_original '-gps*=' FILE\`)" &

    λ(){ CORRUPT=$(find ./doc/ -type f -mtime -31 -name "*.jpg" | parallel --jobs "$N" --max-args=500 file | gf -e 'PNG image data' -e 'GIF image data' | cut --delimiter=':' --fields=1)
     if [ -n "$CORRUPT" ]; then
         echo "Found JPGs with PNG/GIF data: $CORRUPT"
         echo "attempting to convert the PNG/GIF ones into JPG…"
         for FILE in $CORRUPT; do
             if file "$FILE" | grep --fixed-strings --silent -e 'PNG image data' -e 'GIF image data'; then
                 echo "Converting $FILE"
                 TMP=$(mktemp /tmp/XXXX.jpg)
                 convert "$FILE" "$TMP" && mv "$TMP" "$FILE" && identify "$FILE"
             fi
         done
     fi; }
    wrap λ "JPGs with PNG data"
    λ(){ find ./doc/ -type f -mtime -31 -name "*.jpg" | parallel --jobs "$N" --max-args=500 file | gfv 'JPEG image data'; }
    wrap λ "Remaining corrupted JPGs post-repair-attempts (were not PNGs and so not attempting to repair)" &

    λ(){ CORRUPT=$(find ./doc/ -type f -mtime -31 -name "*.png" | parallel --jobs "$N" --max-args=500 file | gfv 'PNG image data' | cut --delimiter ':' -f 1)
         if [ -n "$CORRUPT" ]; then
             echo -e "Found broken PNGs:\n$CORRUPT"
             echo "Now attempting to convert the JPG/GIF/PNG ones into PNG…"
             for FILE in $CORRUPT; do
                 if file "$FILE" | grep --fixed-strings --silent -e 'JPEG image data' -e 'PNG image data' -e 'GIF image data'; then
                     echo "Converting $FILE"
                     TMP=$(mktemp /tmp/XXXX.png)
                     convert "$FILE" "$TMP" && mv "$TMP" "$FILE" && identify "$FILE"
                 fi
             done
         fi; }
    wrap λ "Corrupted PNGs (attempted to repair JPG/GIF ones)" &

    ## The compress* tools require a file's name & content to agree, and (under `--skip-invalid`, as called below) skip one which does not;
    ## the checks above report & repair such JPGs/PNGs, & 'Corrupted or broken PDFs' reports PDFs. This covers the remaining type, GIFs
    ## (not repaired: in /doc/www/ snapshots a '.gif' which is really an HTML error page has no image to recover):
    λ(){ find ./doc/ -type f -mtime -31 -name "*.gif" | parallel --jobs "$N" --max-args=500 file | gfv 'GIF image data'; }
    wrap λ "Corrupted GIFs: '.gif' files which are not GIF data (skipped by compressGIF)" &

    λ(){ find ./ -name "*.svg" -mtime -31 -print0 | xargs --null --max-procs="$N" -I {} sh -c \
          'xmllint --noout "{}" 2>/dev/null && identify "{}" >/dev/null 2>&1 || echo "{}"'; }
    wrap λ "Corrupted SVGs" &

    λ(){  find ./doc/ -type f -mtime -31 -name "*.png" | gfv -e '/static/img/' -e '/doc/www/misc/' | \
              xargs identify -ping -format '%i %[opaque]\n' | gf ' false' | cut --delimiter=' ' --field=1 | \
              xargs mogrify -background white -alpha remove -alpha off |
              gfv -e ': ICC profile tag start not a multiple of 4' | \
              gfv -e '2024-12-04-gwern-claude36-secondlifesentence-sls-square-thumbnail-512px.png'; }
    wrap λ "Partially transparent PNGs (may break in dark mode, converting with 'mogrify -background white -alpha remove -alpha off'…)" &

    λ(){ find ./ -type f -name "*.gif" | gfv -e 'static/img/' -e 'doc/gwern.net-gitstats/' \
             -e 'doc/rotten.com/' -e 'doc/genetics/selection/www.mountimprobable.com/' -e 'doc/www/' | \
             parallel --jobs "$N" --max-args=500 identify | ge '\.gif\[[0-9]\] '; }
    wrap λ "Animated GIF is deprecated; GIFs should be converted to WebMs/MP4s."

    # ensure all MP4 files have the 'moov atom' (the MP4 "table of contents") at the front of the file, to allow browser streaming:
    find ./ -type f -name '*.mp4' \
        | parallel --jobs "$N" --max-args="50" mp4-check-faststart 2>/dev/null \
        | parallel --jobs "$N" --max-args="50" mp4-fix-faststart &

    # check MP4 validity by forcing ffmpeg to decode every frame to /dev/null; this forces ffmpeg to actually parse and decode the full stream, and it'll report any corruption or truncation. If it prints nothing, the file is clean. Any output means something is wrong.
    # This is intrinsically slow for huge collections like Gwern.net (>955 MP4 files) since it fully decodes every file, so we only do it occasionally.
    λ(){
        everyNDays 31 || return 0
        local video errors
        while IFS= read -r -d '' video; do
            errors=$(ffmpeg -nostdin -v error -i "$video" -f null - 2>&1 |
                     grep --fixed-strings --invert-match -- "non monotonically increasing dts to muxer") || true
            if [[ -n $errors ]]; then printf 'FAIL: %s\n%s\n' "$video" "$errors"; fi
        done < <(find ./ -type f -name '*.mp4' -print0)
    }
    wrap λ "Some MP4 files are invalid?" &

    λ(){ everyNDays 365 && find . -type f -name "*.xz" -exec xz --test {} \; ; }
    wrap λ "Some XZ archives are corrupted?" &

    λ(){ find . -type f -name "*.gwtar.html" | parallel --jobs "$N" --max-args=500 grep --files-without-match --fixed-strings -e "PAR2"; }
    wrap λ "Gwtar archive file found which likely does not contain any PAR2 FEC (no hit for the string 'PAR2')? Add PAR2 to it."

    λ(){ JPGS_BIG="$(find ./doc/ -type f -mtime -31 -name "*.jpg" | gfv -e 'doc/www/misc/' | \
                          parallel --jobs "$N" --max-args=500 "identify -ping -format '%Q %i\n'" {} | sort --numeric-sort | \
                          ge -e '^[7-9][0-9] ' -e '^6[6-9]' -e '^100')"
         echo "$JPGS_BIG"
         local -a images
         mapfile -t images < <(printf '%s\n' "$JPGS_BIG" | cut --only-delimited --delimiter=' ' --fields=2-)
         (( ${#images[@]} )) || return 0
         compressJPG --skip-invalid "${images[@]}"; }
    wrap λ "Compressing high-quality JPGs to ≤65% quality…" &

    bold "Compressing new PNGs…"
    find ./doc/ -type f -name "*.png" -mtime -3 ! -path './doc/www/misc/*' \
        ! -name '2025-05-03-gwern-gpto3-demotivationalposter-heraclitus-youcanneverreproducethesamebugtwice.png' \
        -exec compressPNG --skip-invalid {} + &> /dev/null &

    # because GIF videos are *so* big, we lossily-compress GIFs in the WWW split archives using `gifsicle`:
    λ(){ find ./doc/www/ -type f -name "*.gif" -mtime -3 -print0 | xargs --null --no-run-if-empty compressGIF --skip-invalid; }
    wrap λ "Optimized WWW archive GIFs."

    ## Find JPGs/PNGs which are too wide (1600px is an entire screen width on even wide monitors, which is too large for a figure/illustration):
    ## TODO: images currently sit uneasily between 'archival' full-resolution originals (suitable for research/design/close examination) and 'optimized' web images for pleasant fast efficient browsing.
    ## We should probably return to a regular image thumbnail system, so we never downscale the originals, and serve appropriate thumbnails instead.
    # λ() { for IMAGE in $(find ./doc/ -type f -mtime -31 -name "*.jpg" -or -name "*.png" | gfv -e 'doc/www/' -e '2020-07-19-oceaninthemiddleofanisland-gpt3-chinesepoetrytranslation.png' -e '2020-05-22-caji9-deviantart-stylegan-ahegao.jpg' -e '2021-anonymous-meme-virginvschad-journalpapervsblogpost.jpg' -e 'tadne-l4rz-kmeans-k256-n120k-centroidsamples.jpg' -e '2009-august-newtype-rebuildinterview-maayasakamoto-pg090091.jpg' -e 'doc/fiction/science-fiction/batman/' -e 'dall-e' -e 'midjourney' -e 'stablediffusion' -e '2022-09-27-gwern-gwernnet-indentjustification2x2abtest.png' -e 'reinforcement-learning/2022-bakhtin' -e 'technology/2021-roberts-figure2' -e '2022-10-02-mollywhite-annotate-latecomersdesktopscreenshot.png' -e '/doc/anime/eva/' -e 'doc/www/misc/' -e '2021-power-poster.png' -e '2002-change-table2-preandposttestscoresultsfrommindmappingshowminimaleffect.png' -e 'genetics/selection/www.mountimprobable.com/assets/images/card.png' -e 'reinforcement-learning/imperfect-information/diplomacy/2022-bakhtin-figure6-successfulcicerohumandialogueexamplesfromtestgames.jpg' -e 'reinforcement-learning/imperfect-information/diplomacy/2022-bakhtin-figure3-differentcicerointentsleadtodifferentdialogues.jpg' -e 'reinforcement-learning/imperfect-information/diplomacy/2022-bakhtin-figure5-theeffectofdialogueoncicerosplanningandintents3possiblescenariosinanegotiationwithengland.jpg' -e 'reinforcement-learning/imperfect-information/diplomacy/2022-bakhtin-figure2-trainingandinferenceofcicerointentcontrolleddialogue.jpg' -e 'reinforcement-learning/imperfect-information/diplomacy/2022-bakhtin-figure1-architectureofcicerodiplomacyagent.jpg' -e '2021-roberts-figure2-manufacturingofhumanbloodbricks.jpg' -e 'gwern-gwernnet' -e '2023-11-03-gwern-googleimages-catwindowbox-imagequilt.jpg' -e '1999-marklombardi-olivernorthlakeresourcespanamairancontra198486-v4-detail.jpg' -e '2022-09-24-aella-fetishtaboonessvspopularity-chart-large.jpg' -e '2024-perkovic-figure1-kidneydiseasesurvivalcurvesonsemaglutidevsplacebo.jpg' -e '1992-02-18-neilgaiman-sandman-issue36-agameofyoupart5-overtheseatothesky-theendoftheland.jpg' -e 'elementsglass-amberantelope-triptych' ); do
    #           SIZE_W=$(identify -ping -format "%w" "$IMAGE")
    #           if (( SIZE_W > 1800 )); then
    #               echo "Too wide image: $IMAGE $SIZE_W; shrinking…";
    #               mogrify -resize 1700x10000 "$IMAGE";
    #           fi;
    #       done; }
    # wrap λ "Too-wide images (downscale)" # run this before 'png2JPGQualityCheck' to avoid that deleting images

    λ() { TARGETS=$(find doc/ -type f -mtime -31 -name "*.png" | gfv -e 'static/' -e 'doc/www/' -e 'doc/rotten.com/' -e 'www.mountimprobable.com' | parallel png2JPGQualityCheck);
          if [[ -n "$TARGETS" ]]; then
              echo "Converting $TARGETS…"
              # `gwmv` handles PNG → JPG as a special-case, so we don't need to munge the filename:
              for PNG in $TARGETS; do gwmv "$PNG"; done
          fi; }
    wrap λ "png2JPGQualityCheck: Converting PNGs that should have been JPGs" &

    sync_stage regression_tests
    bold "Running site functionality checks…"
    # All the backend regression tests, compiled & in parallel: every Cabal test-suite in gwernnet.cabal (which includes the
    # standalone `TestHost` & `TestIdentUniquefy` checks) & every Python test in static/build/test/. Interpreted 1-by-1
    # (`ghc -e main` × 22, plus the Python tests which loaded Haskell into the interpreter), they took ~8 minutes here; this
    # takes ~20s when the development build is up to date, & a few minutes after a change to a core module. The runner
    # keeps its own unoptimized build outside the wiki (~/.cache/gwernnet/dist-dev), so the `cabal clean` above does not
    # discard it. `--quiet`: no output unless something fails, so `wrap` stays silent on success. `--no-testall`: the
    # slow Hakyll build has already run `testAll`. To add a test: a test-suite stanza in gwernnet.cabal, or a
    # static/build/test/*.py file; nothing needs adding here.
    λ() { GWERNNET_TEST_REPORT="${SYNC_DIR:-}" ./static/build/test/run-tests.sh --dev --quiet --no-testall; }
    wrap λ "Backend regression tests (static/build/test/run-tests.sh): failures?" --report sync_test_result backend
    # (Not in the runner, because it checks live site content rather than the backend:)
    λ() { python3 ./static/build/test/content-fixtures.py .; }
    wrap λ "Lorem/Help content regressions?" --report sync_test_result content
    sync_stage final_lints

    ## Look for domains that may benefit from link icons or link live status now:
    λ() { everyNDays 7 && ghci -istatic/build/ ./static/build/LinkIcon.hs  -e 'linkIconPrioritize' | gfv -e ' secs,' -e 'it :: [(Natural, T.Text)]' -e '[]'; }
    wrap λ "Need link icons?" &
    λ() { gf '>{.archive-not .link-annotated-not .link-live}' ./lorem-link.md; }
    wrap λ "Sites needing link live whitelist/blacklisting? (see <https://gwern.net/lorem-link#live-link-testcases>)"

    λ() { ghci -istatic/build/ ./static/build/LinkBacklink.hs  -e 'suggestAnchorsToSplitOut' | gfv -e ' secs,' -e 'it :: [(Natural, T.Text)]' -e '[]' -e '/me#contact'; }
    wrap λ "Refactor out pages?" &

    λ() { find ./metadata/annotation/similar/ -type f -name "*.html" | xargs --max-args=1000 grep --fixed-strings --no-filename -e '<a href="' -- | sort | uniq --count | sort --numeric-sort | ge '^ +[4-9][0-9][0-9][0-9]+ +' | gfv '/design#similar-links'; }
    wrap λ "Similar-links: overused links (>999) indicate pathological lookups; blacklist links as necessary." &

    λ(){ ghci -istatic/build/ ./static/build/XOfTheDay.hs -e 'sitePrioritize' | \
             gfv -e ' secs,' -e 'it :: [T.Text]' -e '[]' || true; }
    wrap λ "Site-of-the-day: check for recommendations?" &

    # Typecheck the source files actually present; -v0 suppresses progress only.
    # -XHaskell2010 matches `default-language` in gwernnet.cabal: bare GHC defaults to GHC2021,
    # which accepts code (eg. inferred FlexibleContexts constraints) that the Cabal build rejects.
    # -iapp: executables' own helper modules (`GTXRecords`, `LinkSuggestions`) live beside them in app/.
    λ() {
        (cd ./static/build/ &&
         find ./ -type f -name "*.hs" \
             -exec ghc -v0 -XHaskell2010 -package random -package parallel -O0 -Wall -Werror -fno-code -iapp {} \;)
    }
    wrap λ "Test-compilation of all Haskell files in static/build: something fail?" &

    λ() { find . -type f -name "*.hs" | gfv -e 'static/' -e 'metadata/' | xargs hlint --hint=./static/build/.hlint.yaml | gfv 'No hints'; }
    wrap λ "Check hosted Haskell files for Hlint style suggestions."

    # The infrastructure is kept 100% hlint-clean (modulo the hints disabled in `.hlint.yaml`).
    # One file per hlint process, because the large `Config.*` modules take minutes each to lint.
    λ() {
        (cd ./static/build/ &&
         find ./ -type f -name "*.hs" -print0 |
             xargs --null --max-args=1 --max-procs="$N" hlint --hint=./.hlint.yaml | gfv 'No hints')
    }
    wrap λ "Hlint suggestions for Haskell files in static/build: fix, or disable the hint in static/build/.hlint.yaml." &

    λ() { find ./static/build/ -type f -name "*.hs" -exec grep --fixed-strings 'nub ' {} \; ; }
    wrap λ "Haskell blacklist functions: 'nub' (use 'Data.Containers.ListUtils.nubOrd' for safety instead)."

    # Accidentally-quadratic list operations: fine when written, but they silently go quadratic as the databases grow
    # (eg. a `notElem` over 2 URL lists in `GTX.rewriteLinkMetadata` came to cost 17 minutes per `checkMetadata` run).
    # Banned: Data.List's `intersect`/`union`/`\\`, and `elem`/`notElem` against a variable inside a loop's lambda.
    # (Exempt: a character literal on the left, eg. "'.' `elem` u"; & qualified `Config.*` constants on the right.)
    # If the list really is small by construction, say so by appending a '-- O(n) OK: $REASON' comment to the line.
    λ() {
        # The backticks are Haskell infix syntax in the patterns.
        # shellcheck disable=SC2016
        find ./static/build/ -type f -name "*.hs" -not -path '*/old/*' -exec grep --with-filename --line-number --extended-regexp \
               -e '`(intersect|union)`' -e ' \\\\ ' \
               -e '(filter|map|any|all|mapM_?|concatMap|partition|takeWhile|dropWhile|filterWithKey) *\(?\\[^>]*->.*[^'"'"'] `(elem|notElem)` +[a-z]' {} \; | \
              gfv -e 'O(n) OK' -e '" \\ ' | gev -e '^[^:]*:[0-9]*: *-- '
    }
    wrap λ "Haskell blacklist: possibly-quadratic list operations (use a Set/Map, or Utils.intersectOrd/differenceOrd; or mark the line '-- O(n) OK: reason')."

    # Checks one random file per extension for incorrect text/html MIME type.
    λ() { everyNDays 7 && (
              BASE_URL="https://gwern.net"
              DEFAULT_MIME_TYPE="text/html"
              # Define paths to exclude (relative to the starting directory)
              # (the rsyncs skip all dotfiles/dot-directories, so those are never on the live site)
              EXCLUDE_PATHS=( \( -path '*/.*' -o -path './metadata' \) )

              # Step 1: Get unique, lowercase extensions, respecting exclusions
              find . \
                   "${EXCLUDE_PATHS[@]}" -prune \
                   -o \
                   \( -type f -name '*.*' ! -name '.*' -print \) \
                  | sed 's/.*\.//' \
                  | tr '[:upper:]' '[:lower:]' \
                  | sort -u \
                  | while IFS= read -r ext; do
                  # Skip empty lines and html/htm extensions
                  if [[ -z "$ext" ]] || [[ "$ext" == "html" ]] || [[ "$ext" == "html5" ]]; then
                      continue
                  fi

                  # Step 2: Find *all* files with this extension (case-insensitive),
                  # respecting exclusions, shuffle, and pick one random example.
                  example_rel_with_dot_slash=$(find . \
                                                    "${EXCLUDE_PATHS[@]}" -prune \
                                                    -o \
                                                    \( -type f -iname "*.${ext}" -print \) \
                                                   | shuf -n 1)

                  if [[ -z "$example_rel_with_dot_slash" ]]; then
                      # No examples found for this extension outside excluded paths
                      # Report to stderr, not stdout
                      echo "Info: No non-excluded example found for .$ext" >&2
                      continue
                  fi

                  # Step 3: Prepare path and URL
                  example_rel=${example_rel_with_dot_slash#./}
                  file_url="${BASE_URL}/${example_rel}"

                  # Step 4: Get Content-Type via curl (HEAD request, because some samples are gigabytes)
                  mime_type=$(curl --head --fail --silent --location --max-time 10 --output /dev/null --write-out '%{content_type}' "$file_url")
                  curl_status=$?

                  if [[ "$curl_status" -ne 0 ]]; then
                      # Report curl errors to stderr
                      echo "Error: curl failed (status $curl_status) for .$ext sample: $file_url"
                      sleep 1s
                      continue # Skip this extension on error
                  fi

                  # Step 5: Check if base MIME type is the default text/html
                  if [[ "${mime_type%%;*}" == "$DEFAULT_MIME_TYPE" ]]; then
                      # Output only problematic files: Filename Extension MimeType
                      echo "$example_rel .$ext $mime_type"
                  fi
              done;
          ); }
    wrap λ "MIME type checking: filetype which has a wrong (default) HTML MIME type? Update gwern.net.conf if so, or whitelist it here."

    # if the first of the month, download all pages and check that they have the right MIME type and are not suspiciously small or redirects.
    if [ "$(date +"%d")" == "1" ]; then

        bold "Checking all MIME types…"
        c () { curl --max-filesize 200000000 --compressed --silent --output /dev/null --head "$@"; }
        for PAGE in "${PAGE_FILES[@]}"; do
            MIME=$(c --max-redirs 0 --write-out '%{content_type}' "https://gwern.net/$PAGE")
            if [ "$MIME" != "text/html; charset=utf-8" ]; then red "$PAGE : $MIME"; fi

            SIZE=$(curl --max-filesize 200000000 --max-redirs 0 --compressed --silent "https://gwern.net/$PAGE" | wc --bytes)
            if [ "$SIZE" -lt 7500 ]; then red "$PAGE : $SIZE : $MIME"; fi
        done

        # check for any pages that could use multi-columns now:
        λ(){ (find . -name "*.md"; find ./metadata/annotation/ -maxdepth 1 -name "*.html") | \
                 parallel --jobs "$N" --max-args=500 runghc --ghc-arg="-package random" -istatic/build/ ./static/build/Columns.hs --print-filenames; }
        wrap λ "Multi-columns use?"
    fi
    # if the end of the month, expire all of the annotations to get rid of stale ones:
    if [ "$(date --date=tomorrow +"%d")" == "01" ]; then # last day of any month (not just the 7 months with a 31st)
        find ./metadata/annotation/ -maxdepth 1 -name "*.html" -delete
    fi

    # once a year, check all on-site local links to make sure they point to the true current URL; this avoids excess redirects and various possible bugs (such as an annotation not being applied because it's defined for the true current URL but not the various old ones, or going through HTTP nginx redirects first)
    if [ "$(date +"%j")" == "002" ]; then
        bold "Checking all URLs for redirects…"
        for URL in $(find . -type f -name "*.md" | parallel --jobs "$N" --max-args=500 linkExtractor | \
                         ge -e '^/' | cut --delimiter=' ' --field=1 | sort --unique); do
            echo "$URL"
            MIME=$(curl --max-filesize 200000000 --silent --max-redirs 0 --output /dev/null --write '%{content_type}' "https://gwern.net$URL");
            if [[ "$MIME" == "" ]]; then red "redirect! $URL (MIME: $MIME)"; fi;
        done

        for URL in $(find . -type f -name "*.md" | parallel --jobs "$N" --max-args=500 linkExtractor | \
                         ge -e '^https://gwern.net' | sort --unique); do
            MIME=$(curl --max-filesize 200000000 --silent --max-redirs 0 --output /dev/null --write '%{content_type}' "$URL");
            if [[ "$MIME" == "" ]]; then red "redirect! $URL"; fi;
        done
    fi
  fi

    rm static/build/generateLinkBibliography static/build/*.hi static/build/*.o &>/dev/null || true

    sync_stage complete
    if [[ -n $SYNC_FAILURES ]]; then
        red "Site uploaded. Failed checks:$SYNC_FAILURES"
    else
        bold "Sync successful: $(date)"
    fi
    echo -n -e '\a'; # ring bell because done
fi
