#!/usr/bin/env bash

# Do fixed-string rewrites across the Gwern.net source corpus, inclusive of both code & generated snippets & GTX & Markdown.
# gwsed OLD NEW edits and verifies sources now, then rewrites generated annotations in order.
# gwsed --wait finishes pending annotation edits and reports failures. Use before consuming generated HTML.
# gwsed --sitewide applies the shared cleanup rules synchronously in one batch.
# gwsed --batch OLD NEW ... applies ordered literal pairs from sync.sh, including deletions.
# GWSED_SYNC=1 gwsed OLD NEW waits for earlier edits and performs the entire rewrite in the foreground.

# Keep metadata/annotation/ in the rewrite, even though its HTML is generated.
# Normal builds call writeAnnotationFragments in missing-only mode.
# LinkMetadata.hs checks whether the popup file exists, without comparing
# its metadata or renderer version. In app/hakyll.hs, staticBulk copies that
# HTML into the site. A URL changed in GTX can thus survive in other popups
# that cite it, even after the next build. Periodic expiry is too late.
# --annotation-rebuild refreshes popups. Backlinks, similar links and link
# bibliographies have separate generators. Skip these files only in the
# case-variant report below. Rooted globs are relative to the wiki directory.
gwsed_matches() (
    cd "$HOME/wiki" || return 2
    local -a search_globs exclude extra=() query=( -- "${2-}" )
    [[ $1 != sitewide ]] || query=( --file - -- )
    local path root="$HOME/wiki/"
    if [[ $1 == annotations ]]; then
        root="$HOME/wiki/metadata/annotation"
        [[ -d $root && ! -L $root ]] || return 0
        search_globs=( -g '*.{md,gtx,hs,html}' )
        exclude=("${EXCLUDE_SEARCH_AND_REPLACE[@]}")
    elif [[ $1 == sources || $1 == all || $1 == sitewide ]]; then
        search_globs=( -g '*.md' -g '/{metadata,haskell,static}/**/*.{gtx,hs,html}' -g '!/static/build/test/' )
        exclude=("${EXCLUDE_SEARCH_AND_REPLACE[@]}")
        [[ $1 != sources ]] || search_globs+=( -g '!/metadata/annotation/' )
        shopt -s nullglob
        for path in "$HOME"/*.md; do
            [[ -f $path ]] && extra+=("$path")
        done
    else
        search_globs=( --ignore-case -g '*.md' -g '*.md.txt' -g '*.html' -g '!**/doc/**/*.html'
                -g '/{metadata,haskell}/**/*.{hs,gtx}' -g '/static/**/*.{js,css,hs,conf,gtx}'
                -g '!**/metadata/annotation/' -g '!**/backlink/' )
        exclude=("${EXCLUDE_SEARCH[@]}")
    fi

    # Rewriting a target without its group key invalidates the generated graph.
    search_globs+=( -g '!/metadata/backlinks.hs' )
    # Recovery copies must survive later literal, batch and site-wide edits.
    search_globs+=( -g '!**/metadata/changeMetadata-backup-*/**' )

    # Only sort matching paths. Both rg and grep return 1 for a clean miss.
    set -o pipefail
    { command rg --no-config --hidden --no-ignore --threads 8 --encoding none --text \
          --files-with-matches --null --fixed-strings "${search_globs[@]}" "${query[@]}" "$root" "${extra[@]}" ||
        [[ $? == 1 ]]; } |
        { command grep --null-data --fixed-strings -v "${exclude[@]}" || [[ $? == 1 ]]; } |
        sort --zero-terminated
)

# Run the same literal rewrite in each scope. Finish searching before any writes.
rewrite() {
    local scope=$1 from=$2 to=$3 suffix
    local -a files
    mapfile -d '' -t files < <(gwsed_matches "$scope" "$from")
    wait "$!" || { echo "Search failed; not rewriting $scope." >&2; return 1; }
    if (( ${#files[@]} == 0 )); then
        case $scope in
            sources) echo "No matches in sources. Checking annotations in the background." >&2 ;;
            all)     echo "No matches; exiting while doing nothing." >&2 ;;
        esac
        return 0
    fi

    if [[ $scope != annotations ]]; then
        printf 'Replacing in: '
        printf '%s\n' "${files[@]}"
    fi
    printf '%s\0' "${files[@]}" | xargs --null --no-run-if-empty stringReplace "$from" "$to" || return 1

    if [[ $scope != annotations ]]; then
        # Retain the explicit second pass over archive.hs, and grep's highlighting of case variants.
        stringReplace "$from" "$to" "$HOME/wiki/metadata/archive.hs" || return 1
        gwsed_matches verify "$from" |
            xargs --null --no-run-if-empty grep --fixed-strings --ignore-case --color=always --with-filename -- "$from" |
            cut --characters=1-2548 || return 1
    fi

    # Adding #deepmind to a URL that already has it can double the suffix.
    # Keep both cleanup passes in this scope and under the same lock.
    if [[ $to =~ "$from"\#.+ ]]; then
        suffix=${to##*#}
        rewrite "$scope" "#$suffix#$suffix" "#$suffix" || return 1
        rewrite "$scope" "#$suffix#$suffix" "#$suffix" || return 1
    fi
}

# sync.sh used to discard the diagnostics from hundreds of individual gwsed
# calls. One fixed-string search finds the union of possible targets. A later
# rule can only gain a match in a file that an earlier rule already changed.
rewrite_sitewide() (
    cd "$HOME/wiki" || exit 1
    local rules keys from to
    local -a files options=()
    if [[ $1 == --batch ]]; then
        shift
        (( $# > 0 && $# % 2 == 0 )) || { echo 'gwsed: expected OLD NEW pairs' >&2; exit 2; }
        rules=
        while (( $# )); do
            from=$1 to=$2
            if [[ -z $from || $from$to == *[$'\t\r\n']* || $to == *"$from"* ]]; then
                echo 'gwsed: invalid literal rule' >&2
                exit 2
            fi
            rules+="$from"$'\t'"$to"$'\n'
            shift 2
        done
        rules=${rules%$'\n'}
        options=(--batch)
    else
        rules=$(runghc -i./static/build ./static/build/sitewide-rewrites.hs) || exit 1
    fi
    [[ -n $rules ]] || { echo 'gwsed: empty site-wide rule list' >&2; exit 1; }
    keys=$(cut -f1 <<< "$rules") || exit 1
    mapfile -d '' -t files < <(gwsed_matches sitewide <<< "$keys")
    wait "$!" || { echo 'gwsed: site-wide search failed before rewriting' >&2; exit 1; }
    (( ${#files[@]} )) || exit 0
    printf '%s\0' "${files[@]}" | python3 ./static/build/rewrite_sitewide.py "$rules" "${options[@]}"
)

# Source edits hold lock 8 only through publication of the corresponding rule.
# A separate lock (9) keeps A→B, B→C in order even if the second worker starts
# first. Jobs contain two NUL-delimited strings, never shell code.
queue_annotation() (
    umask 077
    shopt -s nullglob
    local -a jobs=("$state"/*.job)
    local last=0 name
    if (( ${#jobs[@]} )); then
        last=${jobs[-1]##*/}
        last=${last%.job}
    fi
    printf -v name '%012d.job' "$((10#$last + 1))"
    printf '%s\0%s\0' "$1" "$2" > "$state/new" && mv -- "$state/new" "$state/$name"
)

drain_annotations() (
    umask 077
    flock "$@" 9 || exit $?
    shopt -s nullglob
    local job
    local -a rule
    # A killed worker may already have edited some files. Never replay a
    # possibly self-containing replacement (eg. adding a URL fragment).
    if [[ -f $state/active ]]; then
        mapfile -d '' -t rule < "$state/active" || exit 1
        printf 'Interrupted annotation rewrite: %q → %q\n' "${rule[@]}" >> "$state/errors" || exit 1
        rm -- "$state/active" || exit 1
    fi
    for job in "$state"/*.job; do
        mv -- "$job" "$state/active" || exit 1
        mapfile -d '' -t rule < "$state/active" || exit 1
        if (( ${#rule[@]} != 2 )) || ! rewrite annotations "${rule[@]}" 2> "$state/diagnostics"; then
            cat "$state/diagnostics" >> "$state/errors"
            printf 'Failed annotation rewrite: %q → %q\n' "${rule[@]}" >> "$state/errors" || exit 1
        fi
        rm -- "$state/active" || exit 1
    done
) 9>> "$state/annotations.lock"

# A barrier also drains jobs left behind by an interrupted shell. Report
# failures once, keep the diagnostics, and fail the caller before a build.
wait_annotations() {
    drain_annotations || return 1
    if [[ -s $state/errors ]]; then
        mv -- "$state/errors" "$state/last-error.log" || return 1
        cat "$state/last-error.log" >&2
        return 1
    fi
}

# Match the Haskell writers' directory flock. Cover discovery as well as
# replacement. Release fd 7 before queueing or forking the annotation worker.
with_gtx_lock() (
    flock 7 || exit 1
    "$@"
) 7< "$HOME/wiki/metadata"

run_rewrite() {
    # Serialise source edits and publish jobs atomically. Even a source miss
    # must run the annotation search (eg. an HTML-only replacement).
    local state="$HOME/.local/state/gwsed"
    (umask 077; mkdir -p -- "$state") || return 1
    exec 8>> "$state/sources.lock" || return 1
    flock 8 || return 1
    if (( $# == 0 )); then
        wait_annotations
    elif [[ $1 == --batch ]] || { (( $# == 1 )) && [[ $1 == --sitewide ]]; }; then
        wait_annotations && with_gtx_lock rewrite_sitewide "$@"
    elif [[ ${GWSED_SYNC:-} == 1 ]]; then
        wait_annotations && with_gtx_lock rewrite all "$1" "$2"
    else
        if [[ -s $state/errors ]]; then
            echo "gwsed: background errors. Run gwsed --wait for details." >&2
        fi
        with_gtx_lock rewrite sources "$1" "$2" || return 1
        queue_annotation "$1" "$2" || { echo "gwsed: could not queue annotation rewrite." >&2; return 1; }
        # Close the foreground lock and all terminal/pipe streams. Otherwise
        # command substitutions and the next source edit would still block.
        ( trap '' HUP
          shopt -s nullglob
          # A burst of edits needs only one worker. After releasing lock 9,
          # recheck for jobs published while it was busy, including arrivals
          # between the last directory listing and the unlock.
          while drain_annotations --nonblock; do
              pending=("$state"/*.job)
              (( ${#pending[@]} )) || break
          done
        ) 8>&- </dev/null >/dev/null 2>> "$state/errors" &
    fi
}

set -o pipefail

# Blacklist temporary files and the rule lists that would rewrite themselves.
EXCLUDE=( -e '.#' -e 'static/js/tablesorter.js' -e 'Config/Metadata/Format.hs' -e 'Config/Metadata/Sitewide.hs' -e 'Metadata/URLCruft.hs' ) # (the rule lists must not be rewritten by their own rules)
EXCLUDE_SEARCH=("${EXCLUDE[@]}" -e 'auto.hs' -e 'metadata/annotation/' -e 'backlink/')
EXCLUDE_SEARCH_AND_REPLACE=("${EXCLUDE[@]}" -e 'Config/LinkArchive.hs' -e 'Config/Metadata/Author.hs' -e 'Config/Metadata/Title.hs' -e 'Typography.hs' -e 'Metadata/Format.hs' -e 'include/inlined-head.html' -e 'include/inlined-standalone.html' -e 'static/build/test/' -e 'static/build/sitewide-rewrites.hs' -e 'Metadata/TagEdit.hs') # -e 'static/includes/' -e 'Utils.hs'

if { (( $# == 1 )) && [[ $1 == --sitewide ]]; } || [[ $1 == --batch ]]; then
    run_rewrite "$@"
    exit $?
fi
if (( $# == 1 )) && [[ $1 == --wait ]]; then
    run_rewrite
    exit $?
fi

# Accept one quoted TSV pair as equivalent to two separate arguments.
if (( $# == 1 )) && [[ "$1" == *$'\t'* ]]; then
    BEFORE=${1%%$'\t'*}
    AFTER=${1#*$'\t'}

    if [[ -z "$BEFORE" || -z "$AFTER" ||
          "$AFTER" == *$'\t'* ||
          "$1" == *$'\n'* || "$1" == *$'\r'* ]]; then
        printf '%s\n' \
            'Expected exactly two nonempty tab-separated fields on one line.' >&2
        exit 2
    fi

    set -- "$BEFORE" "$AFTER"
fi

if (( $# == 4 )) && [[ $2 == redirected && $3 == to ]]; then
    # Accept "OLD redirected to NEW" from the W3C validator.
    set -- "$1" "$4"
fi
if (( $# != 2 )) || [[ $1 == "$2" ]]; then
    echo "Expected two different strings, a TSV pair, or --wait." >&2
    exit 2
fi
if [[ -z $1 || $1 == *$'\n'* || $2 == *$'\n'* || $1 == *$'\r'* || $2 == *$'\r'* ]]; then
    echo "Empty search string or line break in arguments; not rewriting." >&2
    exit 2
fi
if [[ $1 == 'http://https://' && $2 == 'https://' ]]; then
    echo "Unsafe rewrite specified, erroring out." >&2
    exit 3
fi

# Delegate plain HTTP upgrades to gwhttp before locking. It calls gwsed on
# the whole domain, so a single invocation updates every URL on that host.
if [[ $1 == *http://* && $2 == *https://* && $2 == "${1//http:/https:}" ]]; then
    HTTP="http://$(printf '%s\n' "$1" | sed -e 's/[^/]*\/\/\([^@]*@\)\?\([^:/]*\).*/\2/')"
    if [[ $1 != "$HTTP" ]]; then
        gwhttp "$1"
        exit $?
    fi
fi
run_rewrite "$1" "$2"
