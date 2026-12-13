#!/bin/bash
# Run the backend's developer test suite: every Cabal test-suite (compiled, linked against the optimized library),
# `testAll` (the `test-all` suite; run from the wiki root because it reads metadata/ & page sources), and the Python tests.
#
# Usage: build/test/run-tests.sh [--no-python] [--no-testall] [-j N]
# Exit status: 0 if everything passed; 1 otherwise. Output of each failing test is printed; logs are kept in $LOGS.
#
# Why this exists: run 1-by-1 through the interpreter (`ghc -ibuild build/test/FooTest.hs -e main`), the Haskell tests took
# ~4.5 minutes & `testAll` ~7.5 minutes; compiled, they take ~5 seconds & ~1 minute, & everything here runs in parallel.
# (The interpreted commands in README.md still work, & need no build; use them to iterate on 1 test without a Cabal rebuild.)
set -u
JOBS=8; PYTHON=1; TESTALL=1
while [ $# -gt 0 ]; do
    case "$1" in
        --no-python)  PYTHON=0 ;;
        --no-testall) TESTALL=0 ;;
        -j)           shift; JOBS="$1" ;;
        *)            echo "unknown option: $1" >&2; exit 2 ;;
    esac
    shift
done

STATIC="$(cd "$(dirname "$0")/../.." && pwd)"   # …/wiki/static
WIKI="$(dirname "$STATIC")"
LOGS="$(mktemp -d "${TMPDIR:-/tmp}/gwernnet-tests.XXXXXX")"
START=$(date +%s)

cd "$STATIC/build" || exit 1
echo "Building (cabal build all --enable-tests)…"
if ! cabal build -j all --enable-tests > "$LOGS/cabal-build.log" 2>&1; then
    grep -v '^\[' "$LOGS/cabal-build.log" | tail -n 60
    echo "FAILED: cabal build (log: $LOGS/cabal-build.log)"; exit 1
fi

# 1 line per job: NAME <TAB> DIRECTORY <TAB> COMMAND
JOBLIST="$LOGS/jobs.tsv"; : > "$JOBLIST"
for SUITE in $(grep '^test-suite ' gwernnet.cabal | awk '{print $2}'); do
    BIN="$(cabal list-bin --enable-tests "test:$SUITE")"
    if [ "$SUITE" = "test-all" ]; then
        [ "$TESTALL" = 1 ] && printf '%s\t%s\t%s\n' "$SUITE" "$WIKI" "$BIN +RTS -N4 -A64m -RTS" >> "$JOBLIST"
    else
        printf '%s\t%s\t%s\n' "$SUITE" "$STATIC" "$BIN" >> "$JOBLIST"
    fi
done
if [ "$PYTHON" = 1 ]; then
    for T in "$STATIC"/build/test/*.py; do
        NAME="$(basename "$T" .py)"
        case "$NAME" in
            content-fixtures)            continue ;; # needs the wiki root as an argument & checks live content: run by hand
            test_change_metadata_cli)    ARG="$(cabal list-bin exe:changeMetadata)" ;;
            test_generate_backlinks_cli) ARG="$(cabal list-bin exe:generateBacklinks)" ;;
            *)                           ARG="" ;;
        esac
        printf '%s\t%s\t%s\n' "py:$NAME" "$STATIC" "python3 -B build/test/$NAME.py $ARG" >> "$JOBLIST"
    done
fi

run_one () {
    local NAME DIR CMD T0 RC
    IFS=$'\t' read -r NAME DIR CMD <<< "$1"
    T0=$(date +%s.%N)
    ( cd "$DIR" && eval "$CMD" ) > "$LOGS/$NAME.log" 2>&1 < /dev/null; RC=$?
    printf '%s\t%d\t%.1f\n' "$NAME" "$RC" "$(echo "$(date +%s.%N) - $T0" | bc)" >> "$LOGS/results.tsv"
}
export -f run_one; export LOGS
: > "$LOGS/results.tsv"
echo "Running $(wc -l < "$JOBLIST") tests, $JOBS at a time…"
tr '\n' '\0' < "$JOBLIST" | xargs -0 -P "$JOBS" -I{} bash -c 'run_one "$1"' _ {}

FAILED=0
while IFS=$'\t' read -r NAME RC SECONDS_TAKEN; do
    if [ "$RC" != 0 ]; then
        FAILED=$((FAILED+1)); echo; echo "=== FAILED (exit $RC, ${SECONDS_TAKEN}s): $NAME ==="; tail -n 40 "$LOGS/$NAME.log"
    fi
done < <(sort "$LOGS/results.tsv")
# `testAll` reports problems by printing them (in red), not by its exit status:
if [ "$TESTALL" = 1 ] && [ -f "$LOGS/test-all.log" ]; then
    if grep -q $'\033\\[41m' "$LOGS/test-all.log"; then
        FAILED=$((FAILED+1)); echo; echo "=== FAILED: test-all printed errors ==="; grep $'\033\\[41m' "$LOGS/test-all.log" | cut -c1-2000
    fi
fi
echo
echo "Slowest:"; sort -t$'\t' -k3 -n -r "$LOGS/results.tsv" | head -n 5 | awk -F'\t' '{printf "  %6.1fs  %s\n", $3, $1}'
TOTAL=$(wc -l < "$LOGS/results.tsv")
if [ "$FAILED" = 0 ]; then
    echo "All $TOTAL tests passed in $(( $(date +%s) - START ))s."; rm -rf "$LOGS"; exit 0
else
    echo "$FAILED of $TOTAL tests FAILED in $(( $(date +%s) - START ))s (logs: $LOGS)."; exit 1
fi
