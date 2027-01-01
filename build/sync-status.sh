# shellcheck shell=bash
# Sourced by sync.sh from the wiki root. Only the main shell writes status.json.
# Keep records outside the published tree. See build/test/README.md.

sync_write_status() (
    [[ -n $SYNC_DIR ]] || return 0
    umask 077
    local now=$EPOCHSECONDS rows=/dev/null
    if [[ $SYNC_BACKEND != null && -f $SYNC_DIR/results.tsv ]]; then rows="$SYNC_DIR/results.tsv"; fi
    jq -n --arg run "${SYNC_DIR##*/}" --argjson pid "$$" \
        --argjson start "$SYNC_STARTED" --argjson now "$now" \
        --arg result "${1:-running}" --argjson rc "${2:-null}" \
        --arg phase "$SYNC_PHASE" --arg deployment "$SYNC_DEPLOYMENT" \
        --arg mode "$SYNC_MODE" --argjson skip "$SYNC_SKIP_DIRECTORIES" \
        --argjson metadata "$SYNC_METADATA" --argjson backend "$SYNC_BACKEND" \
        --argjson content "$SYNC_CONTENT" --rawfile rows "$rows" '
        def check($code; $slow):
            {status: (if $slow and $mode == "fast" then "skipped"
                      elif $code == null then "not_run"
                      elif $code == 0 then "passed" else "failed" end),
             exit_code: $code};
        ($rows | split("\n") | map(select(length > 0) | split("\t"))) as $suites |
        {run: $run, pid: $pid, mode: $mode, skip_directories: $skip,
         started_at: ($start | todate), updated_at: ($now | todate),
         finished_at: (if $rc != null then ($now | todate) else null end),
         duration_seconds: ($now - $start), phase: $phase, result: $result,
         exit_code: $rc, deployment: $deployment,
         tests: {metadata: check($metadata; false),
                 backend: (check($backend; true) +
                   {total: ($suites | length), failed: [$suites[] | select(.[1] != "0") | .[0]]}),
                 content: check($content; true)}}' > "$SYNC_DIR/.status.tmp" &&
        mv -fT -- "$SYNC_DIR/.status.tmp" "$SYNC_DIR/status.json" || return 1
    # `latest` is the last run which was not skipped, ie. which got past the preflight (or failed in it).
    [[ $SYNC_PHASE == skipped || $SYNC_PHASE == preflight && -z ${1:-} ]] ||
        { ln -sfn -- "${SYNC_DIR##*/}" "$SYNC_DIR/.latest" && mv -fT -- "$SYNC_DIR/.latest" "${SYNC_DIR%/*}/latest"; }
)

sync_stage() {
    SYNC_PHASE=$1
    SYNC_DEPLOYMENT=${2:-$SYNC_DEPLOYMENT}
    sync_write_status || logWarning file "cannot update $SYNC_DIR/status.json"
}

sync_finish() {
    local rc=$1 result=failed
    if [[ $SYNC_DEPLOYMENT == uploading ]]; then SYNC_DEPLOYMENT=incomplete; fi
    if (( rc == 0 )) && [[ $SYNC_PHASE == complete ]]; then
        result=success
        if [[ -n $SYNC_FAILURES ]]; then result=tests_failed; fi
    elif [[ $SYNC_PHASE == skipped ]]; then
        result=skipped
    elif (( rc == 129 || rc == 130 || rc == 143 )); then
        result=interrupted
    fi
    sync_write_status "$result" "$rc" || logWarning file "cannot finalize $SYNC_DIR/status.json"
    [[ ! -s $SYNC_DIR/lints.log ]] || python3 -B ./static/build/messages.py "$SYNC_DIR/lints.log" || logWarning system "cannot summarize the lints"
    # Last line of the output: an abort is otherwise buried under hours of advisory lints & looks like a finished sync.
    [[ $result != failed && $result != interrupted ]] || logError system "sync $result" "phase: $SYNC_PHASE" "exit: $rc" "deployment: ${SYNC_DEPLOYMENT//_/ }" "$SYNC_DIR"
}

sync_start() {
    local root arg wiki
    SYNC_DIR='' SYNC_STARTED=$EPOCHSECONDS SYNC_PHASE=preflight SYNC_DEPLOYMENT=not_started
    SYNC_METADATA=null SYNC_BACKEND=null SYNC_CONTENT=null SYNC_FAILURES='' SYNC_MODE=full SYNC_SKIP_DIRECTORIES=false
    # shellcheck disable=SC2034 # used by `everyNDays` in bash.sh
    printf -v SYNC_DAY '%(%-j)T' "$SYNC_STARTED" # `everyNDays` goes by when the sync started, as most run past midnight
    for arg in "$@"; do
        case $arg in
            --fast) SYNC_MODE=fast ;;
            --skip-directories) SYNC_SKIP_DIRECTORIES=true ;;
        esac
    done
    root=$(realpath -m -- "${XDG_CACHE_HOME:-$HOME/.cache}/gwernnet/sync") || return 1
    wiki=$(pwd -P) || return 1
    [[ $root != "$wiki" && $root != "$wiki"/* ]] || return 1
    (umask 077 && mkdir -p -- "$root") || return 1
    SYNC_DIR=$(mktemp -d "$root/$(date -u +%Y%m%dT%H%M%SZ).XXXXXXXX") || return 1
    sync_write_status || return 1
    trap 'sync_finish "$?"' EXIT
    trap 'exit 129' HUP
    trap 'exit 130' INT
    trap 'exit 143' TERM
    printf 'Sync record: %s/status.json\n' "$SYNC_DIR" >&2
}

# Preserve the command's exit status, including when tee cannot write a log.
# Only use for commands whose combined output is for the terminal.
sync_logged() {
    local name=$1 log
    local -a codes
    shift
    if [[ -z $SYNC_DIR ]]; then "$@"; return; fi
    log="$SYNC_DIR/$name.log"
    # Suppress errexit just for this pipeline so we can read both statuses.
    ! "$@" 2>&1 | (umask 077; exec tee --output-error=warn -- "$log")
    codes=("${PIPESTATUS[@]}")
    if (( codes[1] != 0 )); then logWarning file "incomplete log $log"; fi
    if (( codes[0] == 0 )); then rm -f -- "$log" || true; fi
    return "${codes[0]}"
}

# Called by wrap in the parent shell, even for a quiet failure. Its usual
# output-based lint warnings have no pass/fail contract and stay advisory.
sync_test_result() {
    local name=$1 rc=$2 output=$3
    case $name in
        metadata) SYNC_METADATA=$rc ;;
        backend)  SYNC_BACKEND=$rc ;;
        content)  SYNC_CONTENT=$rc ;;
    esac
    if (( rc != 0 )); then
        SYNC_FAILURES+=" $name"
        [[ -n $output ]] || logError test "$name check exited with status $rc"
        if [[ -n $SYNC_DIR ]]; then
            (umask 077; printf '%s (exit %s)\n%s\n' "$name" "$rc" "$output" > "$SYNC_DIR/$name.log") ||
                logWarning file "cannot save $name check output"
        fi
    fi
    sync_stage "$SYNC_PHASE"
}
