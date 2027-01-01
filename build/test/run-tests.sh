#!/bin/bash
# Run the backend's developer test suite: every Haskell suite (compiled, linked against the optimized library),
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
# $GWERNNET_TEST_PREFIX goes before the command of each test (`test-isolated.py --date` uses it). To test only your own changes in a
# working tree which others are editing too, use `build/test-isolated.py`.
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

# The `gw-*` & `tests*` executables act as the command or test suite whose name they are called by (`app/Dispatch.hs`), so
# link those names to them, as `build-tools.sh` does, in a private directory in case of simultaneous runs.
NAMED="$(mktemp -d "$(realpath "${DEVBUILD:-dist-newstyle}")/by-name.XXXXXX")" || exit 1
trap 'rm -rf -- "$NAMED"' EXIT
printf -v QUOTED %q "$NAMED"
for TARGET in exe:gw-tools exe:gw-threaded exe:gw-batch test:tests test:tests-threaded; do
    PROGRAM="$(cabal list-bin "${CABALFLAGS[@]}" "$TARGET")"
    NAMES="$("$PROGRAM" --list)"
    if [ -z "$NAMES" ]; then echo "FAILED: $TARGET lists no commands"; exit 1; fi
    for NAME in $NAMES; do ln -T "$PROGRAM" "$NAMED/$NAME" || exit 1; done
done

# 1 line per job: NAME <TAB> DIRECTORY <TAB> COMMAND
JOBLIST="$LOGS/jobs.tsv"; : > "$JOBLIST"
# (The 2 `*-fixture` suites run inside Python tests below.)
for SUITE in "$NAMED"/*-tests; do printf '%s\t%s\t%q\n' "${SUITE##*/}" "$STATIC" "$SUITE" >> "$JOBLIST"; done
[ "$TESTALL" = 1 ] && printf 'test-all\t%s\tenv HOME=%q %s\n' "${STATIC%/*}" "${STATIC%/*/*}" "$QUOTED/test-all +RTS -N8 -A64m -RTS" >> "$JOBLIST"
if [ "$PYTHON" = 1 ]; then
    for T in "$STATIC"/build/test/*.py; do
        NAME="$(basename "$T" .py)"
        case "$NAME" in
            test_backlinks_cli_build)    [ "$SLOW" = 1 ] || continue; ARG="" ;;
            test_combine|test_mvuri|test_upload) [ -z "${GWERNNET_TEST_PREFIX:-}" ] || continue; ARG="" ;; # they compare the clock with file timestamps
            content-fixtures)            continue ;; # needs the wiki root as an argument & checks live content: run by hand
            # the same test as a Haskell suite above; the script only runs it through the interpreter instead:
            test_backlink_target_id|test_directory_sections|test_fallback_link_id_pipeline) continue ;;
            test_blog_title)             ARG="$QUOTED/blog-title-fixture" ;;
            test_thumbnail_anchors)      ARG="$QUOTED/thumbnail-anchor-fixture" ;;
            test_change_metadata_cli)    ARG="$QUOTED/changeMetadata" ;;
            test_gtx_review)             ARG="$QUOTED/gtx-inspect $QUOTED/gtx-diff" ;;
            test_lint_markdown|test_link_attributes) ARG="$QUOTED/lintMarkdown" ;;
            test_exe_*)                 ARG="$QUOTED/${NAME#test_exe_}" ;;
            test_link_extractor)        ARG="$QUOTED/linkExtractor" ;;
            test_redirect_review)       ARG="$QUOTED/redirectGuesser" ;;
            test_generate_backlinks_cli) ARG="$QUOTED/generateBacklinks" ;;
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
    ( cd "$DIR" && eval "${GWERNNET_TEST_PREFIX:-} $CMD" ) > "$LOGS/$NAME.log" 2>&1 < /dev/null; RC=$?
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
# `test-all` exits with status 1 if any check printed an error (`Test.exitIfRed`); as a second line of defence, look for its error messages too:
ERRORS='Error \([^ ()]+:[0-9]+\): ' # as printed by `logError`, whatever its color
if grep -qsE "$ERRORS" "$LOGS/test-all.log"; then # (the end of the log, printed above, may have left them out)
    if grep -q $'^test-all\t0\t' "$LOGS/results.tsv"; then FAILED=$((FAILED+1)); fi
    echo; echo "=== test-all printed errors ==="; grep -E "$ERRORS" "$LOGS/test-all.log" | cut -c1-2000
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
