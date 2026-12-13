# Redirect checks

From the repository root:

```bash
python3 nginx/redirect/remove-duplicates.py nginx/redirect/move.conf nginx/redirect/broken.conf
python3 nginx/redirect/test-remove-duplicates.py
python3 nginx/redirect/test-redirects.py
```

`build/nginx-check.sh` runs these before the full site configuration test.
The redirect tests require Python >= 3.9 and nginx with the HTTP map/rewrite
modules. Use `--nginx /path/to/nginx` for another build. They bind an ephemeral
loopback port and load the real tables in production include order; no site
files, TLS certificates, or Lua module are needed for this standalone test.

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

## Directory moves

A whole directory is redirected by one capture-group rule rather than one rule
per file, eg. (2026-12-12):

    "~^/doc/anime/eva/notenki-memoirs(/[^?]*)?(?:\?.*)?$" "/doc/anime/gainax/notenki-memoirs$1";

`$1` keeps the subpath (subdirectories and the tag `index` page included) and the
`(?:\?.*)?` drops any query. Retarget existing entries whose destination lies
inside the old directory, so they do not take two hops, and add fixtures for a
file, a subdirectory file, the tag page and the new canonical path (which must
return 204).
