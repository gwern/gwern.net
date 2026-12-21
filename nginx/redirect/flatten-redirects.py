#!/usr/bin/python3 -I
"""flatten-redirects: emit Bash commands which point nginx redirect destinations at their final URL.
License: CC-0

    $ flatten-redirects.py [broken.conf move.conf ...] > replacements.sh

Then review replacements.sh and source it where `stringReplace` is available. This edits nothing: it prints
`stringReplace OLD NEW FILE... || return` commands (`stringReplace` must accept literal OLD NEW FILE... arguments).
Requires curl. One request at a time. `BASE_URL` may be overridden for testing; use an origin without a path.

Input: quoted, one-line nginx map entries (`"source regex" "destination";`, optionally followed by a comment).
Escapes in the source regex are OK. Lines are bytes (as under the `LC_ALL=C` of the Bash original), so any
encoding passes through unchanged. Each unique destination is checked once, in byte order:

- This site's error sink, `/404` (as a path or on this origin, with any query or fragment), is excluded both in
  input and at every redirect hop: `/404` fragments are intentional sinks, omitted before deduplication.
- Destinations with nginx variables/captures (`$`), or with characters requiring nginx escaping (quotes,
  backslashes, whitespace, control characters), are skipped; so is anything not an HTTP(S) URL or rooted path.
- `//doc/…` & `//docs/…` are known local namespaces with a stray leading slash, and are always rewritten (to
  wherever `/doc/…` ends); any other `//host/path` is requested with the origin's scheme.
- A destination is followed through 301s only, to a 200: at most 20 redirects, no loops (fragments are not sent
  in HTTP requests, so they do not distinguish URLs), every Location a literal absolute HTTP(S) URL. We never
  give curl `--location`: temporary redirects must never become permanent replacements. curl resolves relative
  Location values (`%{redirect_url}`). HEAD first; HEAD errors and unsupported/non-301 statuses are confirmed
  with GET.
- Browsers inherit the old fragment unless Location specifies one, so the fragment comes from the raw header
  (which also preserves an explicitly empty fragment), else from the URL which was requested.
- Canonical same-origin results are kept in Gwern.net's `/path` form.

Output: the replacement matches the closing source quote plus the entire destination field (with its actual
whitespace, so the same destination with different spacing gets 1 command per spacing), so a destination
substring cannot accidentally rewrite a source regex or prefix. Filenames are absolute, which makes the
generated commands independent of the working directory. Arguments are quoted exactly as Bash's `printf %q`
does in the C locale. The script is printed only at the end, in one piece; progress, `SKIP`/`UPDATE` lines and a
summary go to stderr. Exit status: 0, or 1 for unusable arguments, `BASE_URL` or a missing curl (unreachable
destinations are `SKIP`s, not errors).
"""
import os
import re
import shutil
import subprocess
import sys
import tempfile

MAX_HOPS = 20
SPACE = rb'[ \t\n\v\f\r]'  # C-locale [[:space:]]
ENTRY = re.compile(rb'%s*"(?:[^"\\]|\\.)*"(%s+)"([^"\\]*)"(%s*);%s*(?:#.*)?' % ((SPACE,) * 4), re.DOTALL)
UNSAFE = re.compile(rb'[$"\\\x00-\x20\x7f]')
ANSI_C = {7: b'\\a', 8: b'\\b', 9: b'\\t', 10: b'\\n', 11: b'\\v', 12: b'\\f', 13: b'\\r', 27: b'\\E',
          39: b"\\'", 92: b'\\\\'}


def quote(word):
    """Bash's `printf %q` in the C locale: $'…' if anything is unprintable there, else backslashes."""
    if not word:
        return b"''"
    if re.search(rb'[^ -~]', word):
        return b"$'" + b''.join(ANSI_C.get(c) or (bytes([c]) if 32 <= c < 127 else b'\\%03o' % c) for c in word) + b"'"
    return re.sub(rb'''[ !"$&'()*,;<>?\[\\\]^`{|}]|^[#~]|(?<=[:=])~''', rb'\\\g<0>', word)


def parse(files):
    """Unique destinations, and {'"<space>"destination"<space>;': (prefix, destination, suffix)}."""
    targets, tails = set(), {}
    for file in files:
        with open(file, 'rb') as f:
            for line in f.read().split(b'\n'):
                m = ENTRY.fullmatch(line)
                if not m or not m[2] or is_404(m[2]):
                    continue
                prefix, suffix = b'"' + m[1] + b'"', b'"' + m[3] + b';'
                targets.add(m[2])
                tails[prefix + m[2] + suffix] = (prefix, m[2], suffix)
    return targets, tails


def is_404(url):
    host = BASE.split(b'://', 1)[1]
    return re.split(rb'[?#]', url, maxsplit=1)[0] in (b'/404', b'http://%s/404' % host, b'https://%s/404' % host, b'//%s/404' % host)


def probe(url, work):
    """(status, next URL) of one request; None if curl could not complete even the GET."""
    headers = os.path.join(work, 'headers')
    common = ['curl', '--disable', '--globoff', '--path-as-is', '--silent', '--show-error', '--connect-timeout', '10',
              '--max-time', '30', '--proto', '=http,https', '--dump-header', headers, '--output', os.devnull,
              '--write-out', '%{http_code}\n%{redirect_url}']

    def curl(*method):
        r = subprocess.run([*common, *method, '--url', url], stdout=subprocess.PIPE, stdin=subprocess.DEVNULL,
                           env={**os.environ, 'LC_ALL': 'C'})
        return r.returncode == 0, r.stdout.rstrip(b'\n')
    ok, result = curl('--head')
    status = result.split(b'\n')[0] if ok else b'000'
    if status not in (b'200', b'301'):
        ok, result = curl()
        if not ok:
            return None
        status = result.split(b'\n')[0]
    following = result.partition(b'\n')[2]
    if status == b'301' and following:
        location = b''
        with open(headers, 'rb') as f:
            for line in f.read().split(b'\n'):
                if line.startswith(b'HTTP/'):
                    location = b''
                elif line[:9].lower() == b'location:':
                    location = line[9:].lstrip(b' \t').rstrip(b' \t\r')
        following = following.split(b'#')[0]
        for source in (location, url):
            if b'#' in source:
                following += b'#' + source.partition(b'#')[2]
                break
    return status, following


def resolve(url, work):
    """(final URL, None) or (None, reason)."""
    seen, hops = set(), 0
    while True:
        if is_404(url):
            return None, b'excluded /404 destination: ' + url
        key = url.split(b'#')[0]
        if key in seen:
            return None, b'redirect loop at ' + url
        seen.add(key)
        result = probe(url, work)
        if result is None:
            return None, b'request failed at ' + url
        status, following = result
        if status == b'200':
            return url, None
        if status != b'301':
            return None, b'HTTP %s at %s (requires only 301s, then 200)' % (status, url)
        if hops >= MAX_HOPS:
            return None, b'more than %d redirects' % MAX_HOPS
        if not re.match(rb'https?://', following) or UNSAFE.search(following):
            return None, b'unusable Location at ' + url
        url, hops = following, hops + 1


def log(*parts):
    sys.stderr.buffer.write(b''.join(parts) + b'\n')
    sys.stderr.buffer.flush()


def main(args):
    global BASE
    if args[:1] == ['--help']:
        print(__doc__.split('\n\nInput:')[0])
        return 0
    files = []
    for file in map(os.fsencode, args or ['broken.conf', 'move.conf']):
        if not (os.path.isfile(file) and os.access(file, os.R_OK)):
            log(b'Cannot read: ', file)
            return 1
        cwd = os.environb.get(b'PWD', b'')  # the logical directory, as Bash's $PWD
        if not (cwd.startswith(b'/') and os.path.isdir(cwd) and os.path.samefile(cwd, '.')):
            cwd = os.getcwdb()
        files.append(file if file.startswith(b'/') else cwd + b'/' + file)
    BASE = os.environb.get(b'BASE_URL') or b'https://gwern.net'
    BASE = BASE[:-1] if BASE.endswith(b'/') else BASE
    if not re.fullmatch(rb'https?://[^/?#\n]+', BASE):
        log(b'BASE_URL must be an HTTP(S) origin.')
        return 1
    targets, tails = parse(files)
    if not targets:
        log(b'No eligible literal quoted destinations found.')
        return 0
    if not shutil.which('curl'):
        log(b'Requires curl.')
        return 1
    resolved, checked, skipped = {}, 0, 0
    with tempfile.TemporaryDirectory() as work:
        for target in sorted(targets):
            local = target.startswith((b'//doc/', b'//docs/'))
            if UNSAFE.search(target):
                url, reason = None, b'variable, whitespace, or escaping'
            elif target.startswith((b'http://', b'https://')):
                url = target
            elif local:
                url = BASE + target[1:]
            elif target.startswith(b'//'):
                url = BASE.split(b':')[0] + b':' + target
            elif target.startswith(b'/'):
                url = BASE + target
            else:
                url, reason = None, b'not an HTTP(S) URL or rooted path'
            if url:
                checked += 1
                log(b'[%d/%d] ' % (checked, len(targets)), target)
                final, reason = resolve(url, work)
            if not url or not final:
                log(b'SKIP ', target, b': ', reason)
                skipped += 1
            elif final != url or local:
                resolved[target] = final[len(BASE):] if final.startswith(BASE + b'/') else final
                log(b'UPDATE ', target, b' -> ', resolved[target])
    out = [b'# Generated by flatten-redirects.py; review, then source in Bash.\n',
           b'# stringReplace must accept literal OLD NEW FILE... arguments.\n']
    for tail, (prefix, target, suffix) in sorted(tails.items()):
        if target in resolved:
            words = [tail, prefix + resolved[target] + suffix, *files]
            out.append(b'stringReplace ' + b' '.join(map(quote, words)) + b' || return\n')
    sys.stdout.buffer.write(b''.join(out))
    sys.stdout.buffer.flush()
    log(b'%d unique targets; %d changed; %d skipped.' % (len(targets), len(resolved), skipped))
    return 0


if __name__ == '__main__':
    try:
        sys.exit(main(sys.argv[1:]))
    except KeyboardInterrupt:
        sys.exit(130)
