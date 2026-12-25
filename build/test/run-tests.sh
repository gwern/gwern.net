#!/bin/bash
# Run the backend's developer test suite: every Cabal test-suite (compiled, linked against the optimized library),
# `testAll` (the `test-all` suite; run from the wiki root because it reads metadata/ & page sources), and the Python tests.
#
# Usage: build/test/run-tests.sh [--dev] [--quiet] [--no-python] [--no-testall] [--slow] [-j N]
#   --dev         unoptimized build in its own directory, outside the wiki ($GWERNNET_DEV_BUILDDIR, default
#                 ~/.cache/gwernnet/dist-dev; the site sync transfers everything under static/ & `cabal clean` would not remove it): after a change to a core module such as Utils.hs,
#                 the rebuild takes ~2–4 minutes instead of the ~10–15 of the optimized (-O2) build; the tests then run somewhat
#                 slower (`testAll` ~1.5 minutes instead of ~0.5). The fast edit-test loop; does not touch the production build.
#   --quiet       print nothing unless something fails (for the site sync, which reports any output as a problem)
#   --no-python   skip the Python tests
#   --no-testall  skip `testAll` (it reads the live metadata & makes a few Wikipedia API requests)
#   --slow        include tests which only repeat what this script already does (test_backlinks_cli_build compiles
#                 generateBacklinks by hand, ~90s; here Cabal has just built it & test_generate_backlinks_cli runs against that)
#   -j N          run N tests at a time (default: number of cores)
# Exit status: 0 if everything passed; 1 otherwise. Output of each failing test is printed; logs are kept in $LOGS.
#
# Why this exists: run 1-by-1 through the interpreter (`ghc -ibuild build/test/FooTest.hs -e main`), the Haskell tests took
# ~4.5 minutes & `testAll` ~7.5 minutes; compiled, they take ~5 seconds & ~1 minute, & everything here runs in parallel.
# (The interpreted commands in README.md still work, & need no build; use them to iterate on 1 test without a Cabal rebuild.)
set -u
DEVDIR="${GWERNNET_DEV_BUILDDIR:-${XDG_CACHE_HOME:-$HOME/.cache}/gwernnet/dist-dev}"
JOBS="$(nproc)"; PYTHON=1; TESTALL=1; SLOW=0; QUIET=0; DEVBUILD=""; CABALFLAGS=(--enable-tests); MODE="optimized"
while [ $# -gt 0 ]; do
    case "$1" in
        --dev)        CABALFLAGS=(--enable-tests --disable-optimization --disable-shared --disable-executable-dynamic --disable-library-for-ghci --disable-library-profiling "--ghc-options=-O0 -ffull-laziness -j8" "--builddir=$DEVDIR"); DEVBUILD="$DEVDIR"; MODE="unoptimized, $DEVDIR" ;;
        --slow)       SLOW=1 ;;
        --quiet)      QUIET=1 ;;
        --no-python)  PYTHON=0 ;;
        --no-testall) TESTALL=0 ;;
        -j)           shift; JOBS="$1" ;;
        *)            echo "unknown option: $1" >&2; exit 2 ;;
    esac
    shift
done

STATIC="$(cd "$(dirname "$0")/../.." && pwd)"   # …/wiki/static
# sync.sh supplies its private run directory. Nested test runners must not
# publish into the outer report. Keep failed builds and suites for inspection.
REPORT=${GWERNNET_TEST_REPORT:-}
unset GWERNNET_TEST_REPORT
LOGS="$(mktemp -d "${REPORT:-${TMPDIR:-/tmp}}/gwernnet-tests.XXXXXX")" || exit 1
START=$(date +%s)

cd "$STATIC/build" || exit 1
say () { [ "$QUIET" = 1 ] || echo "$@"; }
say "Building ($MODE)…"
if ! cabal build -j all "${CABALFLAGS[@]}" > "$LOGS/cabal-build.log" 2>&1; then
    grep -v '^\[' "$LOGS/cabal-build.log" | tail -n 60
    echo "FAILED: cabal build (log: $LOGS/cabal-build.log)"; exit 1
fi

# Where the binaries are. (`cabal list-bin` takes ~0.6s per call, which for ~30 binaries was half the run time of an up-to-date
# suite; so ask for 1 test-suite & 1 executable, & substitute the other names into those paths.)
TEST_BIN_TEMPLATE="$(cabal list-bin "${CABALFLAGS[@]}" test:test-all)"
GW_TEMPLATE="$(cabal list-bin "${CABALFLAGS[@]}" exe:gw-tools)"
test_bin () { local B="${TEST_BIN_TEMPLATE//test-all/$1}";      [ -x "$B" ] || B="$(cabal list-bin "${CABALFLAGS[@]}" "test:$1")"; echo "$B"; }
# The `gw-*` executables act as the command whose name they are called by, so link the names to them, as `build-tools.sh` does.
COMMANDS="$(realpath "${DEVBUILD:-dist-newstyle}")/commands"
mkdir -p "$COMMANDS"
for GW in gw-tools gw-threaded gw-batch; do
    PROGRAM="${GW_TEMPLATE//gw-tools/$GW}"
    NAMES="$("$PROGRAM" --list)" || { echo "FAILED: $PROGRAM --list"; exit 1; }
    for NAME in $NAMES; do ln -fT "$PROGRAM" "$COMMANDS/$NAME" || exit 1; done
done
exe_bin  () { echo "$COMMANDS/$1"; }

# 1 line per job: NAME <TAB> DIRECTORY <TAB> COMMAND
JOBLIST="$LOGS/jobs.tsv"; : > "$JOBLIST"
while IFS= read -r SUITE; do
    BIN="$(test_bin "$SUITE")"
    # The two fixtures run inside Python tests below.
    [[ $SUITE == thumbnail-anchor-fixture || $SUITE == blog-title-fixture ]] && continue
    if [ "$SUITE" = "test-all" ]; then
        [ "$TESTALL" = 1 ] && printf '%s\t%s\t%s\n' "$SUITE" "${STATIC%/*}" "$BIN +RTS -N8 -A64m -RTS" >> "$JOBLIST"
    else
        printf '%s\t%s\t%s\n' "$SUITE" "$STATIC" "$BIN" >> "$JOBLIST"
    fi
done < <(awk '/^test-suite / { print $2 }' gwernnet.cabal)
if [ "$PYTHON" = 1 ]; then
    for T in "$STATIC"/build/test/*.py; do
        NAME="$(basename "$T" .py)"
        case "$NAME" in
            test_backlinks_cli_build)    [ "$SLOW" = 1 ] || continue; ARG="" ;;
            content-fixtures)            continue ;; # needs the wiki root as an argument & checks live content: run by hand
            # the same test as a Cabal test-suite above; the script only runs it through the interpreter instead:
            test_backlink_target_id|test_directory_sections|test_fallback_link_id_pipeline) continue ;;
            test_blog_title)             ARG="$(test_bin blog-title-fixture)" ;;
            test_thumbnail_anchors)      ARG="$(test_bin thumbnail-anchor-fixture)" ;;
            test_change_metadata_cli)    ARG="$(exe_bin changeMetadata)" ;;
            test_gtx_review)             ARG="$(exe_bin gtx-inspect) $(exe_bin gtx-diff)" ;;
            test_lint_markdown|test_link_attributes) ARG="$(exe_bin lintMarkdown)" ;;
            test_exe_*)                 ARG="$(exe_bin "${NAME#test_exe_}")" ;;
            test_link_extractor)        ARG="$(exe_bin linkExtractor)" ;;
            test_redirect_review)       ARG="$(exe_bin redirectGuesser)" ;;
            test_generate_backlinks_cli) ARG="$(exe_bin generateBacklinks)" ;;
            *)                           ARG="" ;;
        esac
        printf '%s\t%s\t%s\n' "py:$NAME" "$STATIC" "python3 -B build/test/$NAME.py $ARG" >> "$JOBLIST"
    done
fi

# xargs launches a child Bash which calls this exported worker.
# shellcheck disable=SC2317
run_one () {
    local NAME DIR CMD T0 RC
    IFS=$'\t' read -r NAME DIR CMD <<< "$1"
    T0=$(date +%s.%N)
    ( cd "$DIR" && eval "$CMD" ) > "$LOGS/$NAME.log" 2>&1 < /dev/null; RC=$?
    printf '%s\t%d\t%.1f\n' "$NAME" "$RC" "$(echo "$(date +%s.%N) - $T0" | bc)" >> "$LOGS/results.tsv"
}
export -f run_one; export LOGS; export PYTHONDONTWRITEBYTECODE=1 # no __pycache__ litter from modules the tests import in subprocesses
: > "$LOGS/results.tsv"
say "Running $(wc -l < "$JOBLIST") tests, $JOBS at a time…"
dispatch=0
# The child Bash expands its own job argument.
# shellcheck disable=SC2016
tr '\n' '\0' < "$JOBLIST" | xargs -0 -P "$JOBS" -I{} bash -c 'run_one "$1"' _ {} || dispatch=$?

# A worker can die before writing its row. A partial list of passes is not a pass.
if (( dispatch != 0 )) || ! cmp -s <(cut -f1 "$JOBLIST" | sort) <(cut -f1 "$LOGS/results.tsv" | sort); then
    echo "FAILED: incomplete test results (logs: $LOGS)"
    exit 1
fi
if [[ -n $REPORT ]]; then
    cp -- "$LOGS/results.tsv" "$REPORT/results.tsv" || exit 1
fi
FAILED=0
while IFS=$'\t' read -r NAME RC SECONDS_TAKEN; do
    if [ "$RC" != 0 ]; then
        FAILED=$((FAILED+1)); echo; echo "=== FAILED (exit $RC, ${SECONDS_TAKEN}s): $NAME ==="; tail -n 40 "$LOGS/$NAME.log"
    fi
done < <(sort "$LOGS/results.tsv")
# `test-all` exits with status 1 if any check printed an error (`Test.exitIfRed`); as a second line of defence, look for the red lines too:
if [ "$TESTALL" = 1 ] && [ -f "$LOGS/test-all.log" ]; then
    if grep -q $'\033\\[41m' "$LOGS/test-all.log" && grep -q $'^test-all\t0\t' "$LOGS/results.tsv"; then
        FAILED=$((FAILED+1)); echo; echo "=== FAILED: test-all printed errors ==="; grep $'\033\\[41m' "$LOGS/test-all.log" | cut -c1-2000
    fi
fi
if [ "$QUIET" = 0 ]; then
    echo; echo "Slowest:"; sort -t$'\t' -k3 -n -r "$LOGS/results.tsv" | head -n 5 | awk -F'\t' '{printf "  %6.1fs  %s\n", $3, $1}'
fi
TOTAL=$(wc -l < "$LOGS/results.tsv")
if [ "$FAILED" = 0 ]; then
    say "All $TOTAL tests passed in $(( $(date +%s) - START ))s."; rm -rf "$LOGS"; exit 0
else
    echo "$FAILED of $TOTAL tests FAILED in $(( $(date +%s) - START ))s (logs: $LOGS)."; exit 1
fi
