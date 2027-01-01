# Redirect checks

From the repository root:

```bash
python3 nginx/redirect/remove-duplicates.py nginx/redirect/move.conf nginx/redirect/broken.conf
python3 nginx/redirect/test-remove-duplicates.py
python3 -B nginx/redirect/test-redirect-targets.py
python3 -B nginx/redirect/test-flatten-redirects.py
python3 nginx/redirect/test-redirects.py
```

`build/nginx-check.sh` runs these before the full site configuration test.
The redirect tests require Python >= 3.9 and nginx with the HTTP map/rewrite
modules. Use `--nginx /path/to/nginx` for another build. They bind an ephemeral
loopback port and load the real tables in production include order; no site
files, TLS certificates, or Lua module are needed for this standalone test.

`build/nginx-check.sh` also runs `python3 nginx/redirect/test-redirects.py --fallback`
with the site's Lua handler and temporary files (requires `lua-filesystem`).
For missing `/doc/` files with a substituted `YYYY-MM-DD-` prefix, let the
handler issue a non-cacheable 302 when exactly one file in the same directory
has the identical suffix. Keep explicit 301s for known moves.

`redirect-regressions.tsv` specifies initial statuses and Locations. The runner
also follows local redirects for at most twelve hops, rejecting relative or
malformed Locations and loops. A terminal 204 means **no redirect in the map**,
not a verified live HTTP 200. External destinations and HTML anchors require
separate link checks. Request queries are part of `$request_uri`; `return 301`
does not automatically carry them into the destination.

Specific repairs precede broad article-prefix fallbacks. Generic suffix
stripping is last, uses rooted destinations, and cannot produce `//host` or
`/\host` from leading slashes/backslashes. Keep canonical files (particularly
renamed-back files) outside their own redirect patterns.

The duplicate checker parses directives rather than lines, decodes nginx's
string escapes, retains same-line neighbors when pruning, and rejects malformed
input before changing any file. `--prune-shadowed --in-place` preserves the first
mapping, including when later duplicate values conflict. Review the conflicts
first. It cannot establish that two different regular expressions overlap.

The December 2026 cleanup reproduced the supplied audit at commit `21880cd`
using nginx 1.26.3 / PCRE2 10.46. Redundant-rule removal used duplicate keys or
literal/prefix language-inclusion proofs, not failure to fire on sample inputs.
Conflicting unreachable entries were removed only after the clear content
exceptions were promoted; otherwise existing first-match behavior was retained.
Finite-probe findings, broad intentional patterns, and external link health
must not be mistaken for proven routing defects.

## Flattening chains

`flatten-redirects.py [broken.conf move.conf ...] > replacements.sh` follows each
literal destination through the live site's 301s (one request at a time; never a
temporary redirect) and prints `stringReplace OLD NEW FILE...` commands which point
the rules directly at the final URL. It edits nothing: review the script, then
source it in a shell which has `stringReplace`. Its test serves a scripted site on
127.0.0.1 (`BASE_URL`) and needs curl & Bash.

## Missing local files

In a wiki checkout, `build/nginx-check.sh` checks literal local destinations in
both tables against the wiki source tree. A new missing file makes it exit 3,
which `sync.sh` reports as a warning (other failures abort the sync). The error names the table, line, rule and missing path. To list
**all** unresolved rules, including older ones, run this from the static repo:

```bash
python3 nginx/redirect/test-redirects.py --site-root ..
```

The build supplies `--known-missing nginx/redirect/known-missing.tsv` to report
pre-existing failures separately. Each exception is an exact table name,
parsed map key and destination. A new rule pointing to the same missing file
still fails. Remove the matching row when fixing a rule. The check reports
obsolete exceptions.

The check recognizes same-site URLs, decodes the path once, and checks files,
Markdown routes, directory indexes and generated previews against their
sources. A stale copy in `_site` cannot hide a deletion. For a missing path it
first asks the loopback nginx server to apply the map, preserving the original
query, then follows simple prefix moves from `gwern.net.conf`. A standalone
checkout without the wiki skips this filesystem check.

External hosts, fragments and destinations with variables in the path are
outside this check. Use HTTP fixtures for capture substitutions and other
rewrites. The check does not simulate the Lua 404 fallback or verify the
contents of generated files.

## Directory moves

A whole directory is redirected by one capture-group rule rather than one rule
per file, eg. (2026-12-12):

    "~^/doc/anime/eva/notenki-memoirs(/[^?]*)?(?:\?.*)?$" "/doc/anime/gainax/notenki-memoirs$1";

`$1` keeps the subpath (subdirectories and the tag `index` page included) and the
`(?:\?.*)?` drops any query. Retarget existing entries whose destination lies
inside the old directory, so they do not take two hops, and add fixtures for a
file, a subdirectory file, the tag page and the new canonical path (which must
return 204).
