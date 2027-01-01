#!/usr/bin/env bash
# Local syntax/regex and redirect-behavior checks.
# Requires nginx with libnginx-mod-http-lua, lua-filesystem, openssl, curl, and Python >= 3.9.
set -e
cd -- "$(dirname -- "$0")/../nginx"
# nginx -t cannot detect self-redirects or incorrect regex precedence.
python3 redirect/remove-duplicates.py redirect/move.conf redirect/broken.conf
python3 redirect/test-remove-duplicates.py
python3 -B redirect/test-redirect-targets.py
python3 -B redirect/test-flatten-redirects.py
# In the standalone static repository there is no wiki content to check.
target_args=()
if [[ -f ../../index.md || ( -d ../../doc && -d ../../metadata ) ]]; then
    target_args=(--site-root ../.. --known-missing redirect/known-missing.tsv)
    # An extension without a MIME type would be served as `text/html`:
    python3 -B check-mime-types.py ../..
else
    echo "No wiki checkout detected. Skipping local redirect target checks." >&2
fi
# Exit 3 if the only failures are redirects to missing local files (an ordinary 404, so sync.sh just warns):
status=0
python3 redirect/test-redirects.py "${target_args[@]}" || status=$?
(( status == 0 || status == 3 )) || exit "$status"
python3 redirect/test-redirects.py --fallback

NGINX_TEST_DIR="${XDG_CACHE_HOME:-$HOME/.cache}/gwern-nginx-test"
umask 077
mkdir --parents "$NGINX_TEST_DIR"

if [[ ! -s "$NGINX_TEST_DIR/test.key" || ! -s "$NGINX_TEST_DIR/test.cert" ]]; then
    openssl req -x509 -newkey ed25519 -nodes -days 36500 -subj /CN=localhost \
        -keyout "$NGINX_TEST_DIR/test.key" -out "$NGINX_TEST_DIR/test.cert"
fi
cp -- test.conf "$NGINX_TEST_DIR/nginx.conf"
python3 -I memoriam.py > "$NGINX_TEST_DIR/memoriam.conf"
# Adapt deployment paths/ports in the test copy only; use the real redirect files.
sed --regexp-extended \
    -e "s|/home/gwern/gwern\.net/static/nginx/|$PWD/|g" \
    -e "s|/home/gwern/ssl/cloudflare|$NGINX_TEST_DIR/test|g" \
    -e "s|/var/log/nginx/|$NGINX_TEST_DIR/|g" \
    -e "s|/etc/nginx/conf\.d/memoriam\.conf|$NGINX_TEST_DIR/memoriam.conf|g" \
    -e 's/listen[[:space:]]+80([[:space:];])/listen 127.0.0.1:18080\1/g' \
    -e 's/listen[[:space:]]+443([[:space:];])/listen 127.0.0.1:18443\1/g' \
    gwern.net.conf > "$NGINX_TEST_DIR/site.conf"
nginx -t -e stderr -p "$NGINX_TEST_DIR/" -c nginx.conf
exit "$status"
