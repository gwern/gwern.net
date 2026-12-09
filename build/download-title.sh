#!/usr/bin/env bash
# download-title.sh
# Author: Gwern Branwen
# Date: 2024-06-10
# When:  Time-stamp: "2025-03-10 10:23:56 gwern"
# License: CC-0
#
# download-title.sh: download a URL, and if it is a parseable HTML page, print out the contents of the title tag, `<title>TITLE</title>`.
#
# $ ./download-title.sh "http://catb.org/~esr/writings/taoup/html/ch05s01.html"
# The Importance of Being Textual
# $ ./download-title.sh  https://blog.nationalmuseum.ch/en/2024/06/the-dream-of-an-alpine-waterway/
# The dream of an alpine waterway – Swiss National Museum - Swiss history blog
#
# dependencies: curl, python3

set -euo pipefail

if (( $# < 1 )); then echo "download-title.sh: Error: Not enough arguments" >&2; exit 1; fi

SCRIPT_DIR=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
TITLE_TEMP=$(mktemp --directory)
trap 'rm --recursive --force -- "$TITLE_TEMP"' EXIT

# Function to extract the title from HTML
extract_title() {
    local url="$1"
    # curl decompresses the body. Keep all response headers so the decoder can
    # select the final response's charset, not a redirect/proxy response's.
    if ! curl --max-time 20 --max-filesize 100000000 --fail --show-error --silent \
         --location --compressed --dump-header "$TITLE_TEMP/headers" \
         --output "$TITLE_TEMP/body" --url "$url"; then
        printf 'download-title.sh: download failed for %q\n' "$url" >&2
        return 1
    fi
    python3 "$SCRIPT_DIR/download_title.py" --url "$url" \
        "$TITLE_TEMP/headers" "$TITLE_TEMP/body"
}

for PAGE in "$@"; do
    extract_title "$PAGE"
done
