#!/usr/bin/env bash

# linkArchive.sh: archive a URL through SingleFile and link locally
# Author: Gwern Branwen
# Date: 2020-02-07
# When:  Time-stamp: "2026-04-15 14:03:17 gwern"
# License: CC-0
#
# Shell script to archive URLs/PDFs via SingleFile for use with LinkArchive.hs:
# extract the location of the static serialized HTML, and move it to the wiki's `./doc/www/$DOMAIN/$SHA1($URL).html`;
# if the MIME type indicates a PDF, we download & host locally.
# For detailed background on how this is used & the overall design, see </static/build/LinkArchive.hs> & <https://gwern.net/archiving#preemptive-local-archiving>.
#
# Arguments:
# 1. URL: archive this URL normally & preview it in a web browser, or return the existing archive file path
# 2. --no-preview URL: archive normally and *don't* preview it, or return the existing archive file path
# 3. --check URL: simply check if a file path already exists, and return it, or the empty string if it doesn't; never does any archiving or previewing
# 4. --dry-run URL: return what would be the file path of a URL (minus extension) if we were to archive it; it may or may not exist.
#   This is useful for inserting archive files manually when we do not want to use 'upload.sh' to host them as a regular documents. (For example, we might want to mirror a dangerous web page as part of the local-archive system, but *not* expose it to all & sundry. Or we might simply be dealing with very finicky URLs we have to archive manually in some way, but which we don't want to do all the work of a full regular hosted document—Twitter links especially; for example, we might need to pull a URL out of the IA or Archive.is.)
#   WARNING: because --dry-run does no IO, we cannot know if the remote URL might actually be a PDF, and would be stored at '$HASH.pdf' instead of '$HASH.html'. Therefore, we do not return a full filepath, but only the prefix. For example,
#   $ linkArchive.sh --dry-run "https://x.com/JohSch314/status/1913121983279095831"
#   → doc/www/x.com/8e93ed7854e0d7d8323cdbc667f946fee6f98d3d
#   instead of where it would actually be: 'doc/www/x.com/8e93ed7854e0d7d8323cdbc667f946fee6f98d3d.html'.
#   The caller is required to know what filetypes it is dealing with, and add the appropriate extension.
#
# Example of URL → path:
#
# "https://www.framerated.co.uk/the-haunting-1963/" → /home/gwern/wiki/doc/www/www.framerated.co.uk/31900688e194a1ffa443c2895aaab8f8513370f3.html
#
# Example simple use:
#
# $ linkArchive.sh 'http://www.jacurutu.com/viewtopic.php?p=101694'
# /home/gwern/wiki/doc/www/www.jacurutu.com/718b0de585ef3dcd778a196fb2b8c842b42c7bc2.html
# $ linkArchive.sh 'http://www.jacurutu.com/viewtopic.php?p=101694#p101694'
# /home/gwern/wiki/doc/www/www.jacurutu.com/718b0de585ef3dcd778a196fb2b8c842b42c7bc2.html
#
# Requires: sha1sum, docker+SingleFile+chromium, timeout, curl, wget, ocrmypdf; pdftk recommended for 'decrypting' PDFs;
#           `linkArchiveCheck.py` (Python 3 + `websockets` + Pillow + a host Chromium for its render check; pdfinfo) & `linkArchive-killsticky.js`
#
# Snapshot quality control: a snapshot which 'succeeded' can still be worthless (bot-check interstitials, soft-404s, login walls,
# homepage redirects, parked domains, cookie banners frozen over the text, pages blanked by their own saved JS, truncated PDFs).
# So every fresh snapshot must pass `linkArchiveCheck.py` (static + rendered checks) before it is moved into place; a rejected snapshot
# is deleted & reported as 'Unsuccessful' with the reasons, exactly like a 404. See that file for the catalogue of failure modes.

URL=""
CHECK=0
NO_PREVIEW=0

if (( $# != 1 && $# != 2 )); then
    echo "Must have either 1 or 2 arguments (ie. 'url', '--check url', '--no-preview url', or '--dry-run url'), one of which is a URL. Received: $*" && exit 98
fi

for arg in "$@"
do
    case $arg in
        --check)
            CHECK=1
            ;;
        --no-preview)
            NO_PREVIEW=1
            ;;
        --dry-run)
            DRY_RUN=1
            ;;
        http*://*)
            URL="$arg"
            ;;
        *)
            ;;
    esac
done

if [[ -z $URL ]]; then echo "No URL argument in arguments? $*" && exit 99; fi

USER_AGENT="Mozilla/5.0 (X11; Ubuntu; Linux x86_64; rv:125.0) Gecko/20100101 Firefox/124.0"

## Driver: an archiving run is up to 4 attempts, each a re-invocation of this script (marked by `$LINKARCHIVE_ATTEMPT`) running the single-attempt logic below:
## 1. the live URL;
## 2. the live URL once more, more patiently, if the failure looks transient (network error, rate-limit/5xx, or a snapshot which was rejected:
##    slow pages & bot-check interstitials often clear on a second visit);
## 3. the newest Internet Archive copy of the URL, then one from the middle of its captured lifetime (`linkArchiveCheck.py --wayback`), if the page is
##    dead or cannot be archived live. An IA copy is saved under the *original* URL's path, and must pass the same checks as any snapshot.
## Exit codes of an attempt: 1/3 = curl failed; 2 = dead (404/410/other 4xx); 7 = rate-limited or server error; 4 = bad PDF; 5 = snapshot rejected; 6 = snapshot empty.
if [[ -z "$LINKARCHIVE_ATTEMPT" && $CHECK != 1 && $DRY_RUN != 1 ]]; then
    # If no fallback succeeds, report a retryable failure if any source
    # failed transiently. Otherwise retain the live rejection.
    RETRY_STATUS=0
    attempt() { # attempt FETCH_URL PATIENT
        local RESULT
        local FLAGS=(); if [[ $NO_PREVIEW == 1 ]]; then FLAGS+=(--no-preview); fi
        RESULT=$(LINKARCHIVE_ATTEMPT=1 LINKARCHIVE_FETCH="$1" LINKARCHIVE_PATIENT="$2" "$0" "${FLAGS[@]}" "$URL"); STATUS=$?
        if [[ $STATUS == 0 && -n "$RESULT" ]]; then echo -n "$RESULT"; exit 0; fi
        if [[ $STATUS == 0 ]]; then STATUS=6; fi
        case $STATUS in 2|4) ;; *) RETRY_STATUS=$STATUS ;; esac
    }
    attempt "" ""
    FIRST_STATUS=$STATUS
    case $STATUS in
        1|3|5|6|7) echo "linkArchive.sh: retrying $URL (attempt exited $STATUS)" 1>&2; sleep 20s; attempt "" "1" ;;
    esac
    for WAYBACK in $(./static/build/linkArchiveCheck.py --wayback "$URL"); do
        echo "linkArchive.sh: trying Internet Archive copy $WAYBACK for $URL" 1>&2
        sleep 15s # the IA throttles bursts of requests, answering with empty pages
        attempt "$WAYBACK" "1"
    done
    if [[ $RETRY_STATUS != 0 ]]; then exit "$RETRY_STATUS"; fi
    exit "$FIRST_STATUS"
fi

set -x
TARGET=""
## NOTE: anchor-handling is tricky. We need to drop everything after '#' because it's technically not part of the
## filepath/URL—it's only relevant to the web browser.
## A web browser visiting a URL like "https://foo.com/bar.html#1" is visiting the file "bar.html", *not* "bar.html#1".
## But we still need to return it as part of the final rewritten path/URL.
BASE=${URL%%#*}
ANCHOR=${URL#"$BASE"}
# Match the existing archive keys, including the newline in the hash input.
HASH="$(printf '%s\n' "${BASE#/}" | sha1sum - | cut -d ' ' -f 1)"
DOMAIN="$(echo "$BASE" | awk -F[/:] '{print $4}')"
FILE=""
for candidate in "doc/www/$DOMAIN/$HASH."*; do
    if [[ -f $candidate ]]; then FILE=$candidate; break; fi
done
if [[ $DRY_RUN == 1 ]]; then
    if [[ -z "$FILE" ]]; then
        echo -n "doc/www/$DOMAIN/$HASH.html"
    else echo -n "doc/www/$DOMAIN/$HASH.*"
    fi
elif [[ $CHECK == 1 ]]; then
    # A miss must return no bytes, even when the URL has a fragment.
    if [[ -n $FILE ]]; then printf '%s' "$FILE$ANCHOR"; fi
else
    # Leave tiny, likely corrupt snapshots eligible for recapture.
    if [[ -n $FILE && $(stat -c%s "$FILE") -ge 1024 ]]; then
        printf '%s' "$FILE$ANCHOR"
    else
        ## fetch a substitute for the URL (an Internet Archive copy; see the driver above) while keeping the original URL's path:
        if [[ -n "$LINKARCHIVE_FETCH" ]]; then URL="$LINKARCHIVE_FETCH"; fi
        ## a second, more patient attempt waits longer for the page to load & settle before capturing:
        if [[ -n "$LINKARCHIVE_PATIENT" ]]; then LOAD_MAX_TIME=60000; WAIT_DELAY=8000; else LOAD_MAX_TIME=30000; WAIT_DELAY=0; fi
        URL=$(echo "$URL" | sed -e 's/https:\/\/arxiv\.org/https:\/\/export.arxiv.org/') # NOTE: http://export.arxiv.org/help/robots (we do the rewrite here to keep the directories & URLs as expected like `/doc/www/arxiv.org/`).
        ## 404? NOTE: Infuriatingly, Nitter domains will lie to curl when we use `--head` GET requests to be bandwidth-efficient, and will return 404 hits for *everything*. Jerks. So we can't use `--head` to be efficient, we have to do a full request just to be sure we aren't being lied to about the status. (Jerks.)
        HTTP_STATUS=$(timeout 80s curl --max-filesize 200000000 --user-agent "$USER_AGENT" --compressed -H 'Accept-Language: en-US,en;q=0.5' \
                              -H "Accept: */*" --write-out '%{http_code}' --silent -L -o /dev/null "$URL" || echo "Unsuccessful: $URL $HASH" 1>&2 && exit 1)
        ## A client/server error means there is nothing worth snapshotting: gone for good (404/410 etc), or for now (429 rate-limits & 5xx, which the driver retries).
        ## Exception: 401/403 are what bot-blockers (Reddit, Cloudflare, Akamai…) answer to `curl` for pages which a real browser gets fine, so they prove nothing;
        ## we go on to the browser capture, and leave it to `linkArchiveCheck.py` to reject the snapshot if it really is a wall.
        if [[ "$HTTP_STATUS" =~ ^(429|5[0-9][0-9])$ ]]; then
            echo "Unsuccessful: $URL $HASH (HTTP status: $HTTP_STATUS)" 1>&2
            exit 7
        elif [[ "$HTTP_STATUS" =~ ^4[0-9][0-9]$ && ! "$HTTP_STATUS" =~ ^40[13]$ ]]; then
            echo "Unsuccessful: $URL $HASH (HTTP status: $HTTP_STATUS)" 1>&2
            exit 2
        else
            # Remote HTML, which might actually be a PDF:
            MIME_REMOTE=$(timeout 80s curl --max-filesize 200000000 -H "Accept: */*" --user-agent "$USER_AGENT" \
                              --head --write-out '%{content_type}' --silent -L -o /dev/null "$URL" || echo "Unsuccessful: $URL $HASH" 1>&2 && exit 3)

            if [[ "$MIME_REMOTE" =~ "application/pdf".* || "$URL" =~ .*'.pdf'.* || "$URL" =~ .*'_pdf'.* || "$URL" =~ '#pdf'.* || "$URL" =~ .*'/pdf/'.* ]];
            then

                timeout --kill-after=1800s 1400s wget --user-agent="$USER_AGENT" \
                        --quiet --output-file=/dev/null "$URL" --output-document=/tmp/"$HASH".pdf
                TARGET=/tmp/"$HASH".pdf
                ## sometimes servers lie or a former PDF URL has linkrotted or changed to a HTML landing page, so we need to check
                ## that we actually got a real PDF file:
                MIME_LOCAL=$(file "$TARGET" | grep --fixed-strings 'PDF document, version ') || true

                if [[ -f "$TARGET" ]] && [[ -n "$MIME_LOCAL" ]] && [[ ! "$MIME_REMOTE" =~ .*"text/html".* ]] || \
                       [[ "$MIME_REMOTE" =~ "application/pdf".*  || "$MIME_REMOTE" =~ "application/octet-stream".* ]] || \
                       [[ ! "$MIME_LOCAL" == "" ]];
                then
                    ## is it a complete, parseable PDF (not a truncated download or an error page with a `.pdf` name)?
                    if ! PDF_PROBLEMS=$(./static/build/linkArchiveCheck.py "$TARGET" 2>&1); then
                        rm "$TARGET"
                        echo "Unsuccessful: $URL $HASH ($PDF_PROBLEMS)" 1>&2
                        exit 4
                    fi
                    mkdir --parents "./doc/www/$DOMAIN/"
                    ## move the PDF into the Gwern.net repo:
                    mv "$TARGET" "./doc/www/$DOMAIN/$HASH.pdf"
                    echo -n "doc/www/$DOMAIN/$HASH.pdf$ANCHOR"
                    ## use my local custom installation of recent ocrmypdf + JBIG2 encoder to OCR & optimize PDFs I'm hosting:
                    compressPDF "./doc/www/$DOMAIN/$HASH.pdf" &> /dev/null # NOTE: we use `compressPDF` to benefit from its preservation of metadata & checks to avoid 'compressing' a PDF to 50× its original size (as happened with one Arxiv PDF).
                else
                    echo "Unsuccessful: $URL $HASH" 1>&2
                    exit 4
                fi
                # Handle actual remote HTML file:
            else
                TARGET="/tmp/$HASH.html"
                # Some websites break snapshots if any JS is left in them: the content will display briefly, but then the JS will refresh to an error page. This can be poorly written JS or deliberate anti-archiving. For such websites, we need single-file to remove JS from the snapshot entirely.
                # However, we cannot simply match on the domain, because a major offender here is Substack, which is often used under a custom domain and not just 'foo.substack.com' subdomains.
                # So we must do a quick cheap fingerprint check.
                if curl --max-filesize 200000000 --silent "$URL" | grep --fixed-strings --quiet -e "https://substackcdn.com" -e "https://your.substack.com" || [[ "$URL" == *".substack.com"* ]]; then
                    REMOVE_SCRIPTS="true"
                else
                    REMOVE_SCRIPTS="false"
                fi
                # For every other site, scripts are kept by default (some pages need them to display), and removed *per-snapshot* only when needed:
                # if the saved snapshot renders broken with its scripts (they re-run when it is opened from `/doc/www/`, and can blank the page,
                # throw 'Application error', or client-side-route to a homepage/404) but renders fine without them, `linkArchiveCheck.py --repair`
                # strips them from that one file. (In the 2026-12 audit this was the largest single cause of broken snapshots.)
                # https://github.com/gildas-lormeau/SingleFile/blob/master/cli/README.MD (ArchiveBox didn't work out)
                # WARNING: for me single-file emits misleading errors about needing to `npm install` the browser, but
                # apparently you're supposed to `--browser-executable-path` workaround that, which is documented only in a bug report
                # CURRENT CLI from chrome://version: /home/gwern/snap/chromium/common/chromium/Default
                # REGULAR:                           /home/gwern/snap/chromium/common/chromium/Default
                set -x
                # NOTE: `linkArchive-killsticky.js` is run by SingleFile just before serialization to delete cookie/consent bars, sign-up modals & other
                # fixed-position overlays (and un-stick sticky headers), which otherwise are frozen over the text forever in a static snapshot.
                # NOTE: we must specify '--network="host"' to Docker, so that the Single-file app running inside Docker (which is its own private network namespace) can 'see' the local Nitter instance (running normally) for making Twitter snapshots; if we forget to do this, we get unhelpful 'connection error' messages like "$ docker run singlefile http://localhost:8081/novelaiofficial/status/1723601550927356343 → net::ERR_CONNECTION_REFUSED at http://localhost:8081/novelaiofficial/status/1723601550927356343"
                timeout --kill-after=30s 200s \
                        nice --adjustment=19 \
                        docker run --rm --cpus 0.5 --network="host" --stop-timeout=15 \
                        --volume "$PWD/static/build/linkArchive-killsticky.js:/linkArchive-killsticky.js:ro" \
                        singlefile "$URL" --compress-CSS \
                        --block-scripts "$REMOVE_SCRIPTS" --block-videos false --block-audios false \
                        --browser-script /linkArchive-killsticky.js \
                        --user-agent "$USER_AGENT" \
                        --browser-load-max-time "$LOAD_MAX_TIME" \
                        --browser-wait-delay "$WAIT_DELAY" \
                        --load-deferred-images-max-idle-time "3000" \
                        --max-resource-size 100 \
                        --browser-wait-until "networkIdle" \
                        --browser-height "10000" \
                        > "$TARGET" # 1>&2
                set +x

                if [[ -n "$TARGET" && $(stat -c%s "$TARGET") -ge 1024 && -f "$TARGET" ]]; then
                    ## Check for bad snapshots which nevertheless returned validly (error pages, walls, wrong pages, overlays, blank renders…).
                    ## The check renders the snapshot in the host's Chromium, which (as a snap) cannot read `/tmp/`, so we stage the candidate
                    ## inside the archive directory under a hidden name which no `$HASH.*` lookup can match, and only rename it once it passes.
                    ## `--vision` asks a vision LLM (OA API; skipped with a warning if `$OPENAI_API_KEY` is unset) about a screenshot of any snapshot which passes the local checks.
                    ## `--repair`: if (and only if) the snapshot fails the checks as saved, retry on a copy with its scripts removed, and keep that if it passes.
                    mkdir "./doc/www/$DOMAIN/" &> /dev/null || true # assume that ./doc/www/ exists; if it doesn't we may be in the wrong place.
                    STAGED="./doc/www/$DOMAIN/.$HASH.unchecked.html"
                    ## however this attempt ends (rejected, killed by `timeout`, or Ctrl-C), leave neither the staged file nor an empty domain directory:
                    trap 'rm -f "$STAGED"; rmdir --ignore-fail-on-non-empty "./doc/www/$DOMAIN/" 2> /dev/null' EXIT
                    mv "$TARGET" "$STAGED"
                    if SNAPSHOT_PROBLEMS=$(./static/build/linkArchiveCheck.py --repair --probe --vision --url "$URL" "$STAGED" 2>&1); then
                        mv "$STAGED" "./doc/www/$DOMAIN/$HASH.html"
                        ## everything successful, so return the filepath of the final result to our caller:
                        echo -n "doc/www/$DOMAIN/$HASH.html$ANCHOR"
                        if [[ $NO_PREVIEW == 1 ]]
                        then # do nothing
                            true
                        else
                            ## open original vs archived preview in web browser so the user can check that it preserved OK, or if it needs to be handled manually or domain blacklisted.
                            ## we use `deconstruct_singlefile.php` to either turn into Gwtar archive files (see <https://gwern.net/gwtar>) or explode >5MB .html files from the original monolithic static linearized HTML to a normal HTML file which loads files (put into a subdirectory) including images lazily; this helps avoid the problem where a page may have 100MB+ of images/videos, and so opening the SingleFile snapshot at all entails downloading & rendering *all* of it, because it's all inlined into the .html file as data-URI text (which adds insult to injury by adding a lot of text-encoding overhead, bloating it further). This is good for archiving and ensuring all the assets are there, and so it's good to use the monolith as an intermediate, but then maybe parsing it back out to a normal HTML is the version readers ought to actually see…
                            if [[ $(stat -c%s "./doc/www/$DOMAIN/$HASH.html") -ge 5000000 ]]; then
                                php ./static/build/deconstruct_singlefile.php --save-original=0 "./doc/www/$DOMAIN/$HASH.html"
                                x-www-browser "./doc/www/$DOMAIN/$HASH.html$ANCHOR" "$URL" &
                            else
                                x-www-browser "./doc/www/$DOMAIN/$HASH.html$ANCHOR" "$URL" &
                            fi
                        fi
                    else
                        rm "$STAGED"
                        echo "Unsuccessful: $URL $HASH (bad snapshot: $SNAPSHOT_PROBLEMS)" 1>&2
                        exit 5
                    fi
                else
                    ## <1kB of HTML is never a real page (typically a bare 'Access Denied' or an empty capture); say so instead of exiting silently:
                    rm --force "$TARGET"
                    echo "Unsuccessful: $URL $HASH (snapshot empty or under 1kB)" 1>&2
                    exit 6
                fi
            fi
        fi
    fi
fi
