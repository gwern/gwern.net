#!/usr/bin/env python3
"""site_live.py: check that the live site serves what it should (run by `sync.sh` after the upload).

Author: Gwern Branwen
Date: 2026-12-21
License: CC-0

Usage:
    site_live.py [--base URL] [--root DIR] [--table TSV] [--wait SECONDS] [CHECK…]

With no CHECK, runs the per-sync checks:
    redirect    `site_live.tsv` `redirect` rows: URL ends up at FINAL-URL after following redirects.
    reload      the newest rules (the last few of `move.conf` & `broken.conf`) are in effect: ie. nginx has reloaded them.
    mime        `site_live.tsv` `mime` rows: URL is served with exactly that Content-Type.
    content     known text is present on 2 key pages.
    thumbnail   tag-directories have their own thumbnail, not the site-wide fallback.
    clacks      `X-Clacks-Overhead` is sent on a day when `memoriam.py` has a name for it.
    robots      `/doc/www/` mirrors carry `X-Robots-Tag`, & other rehosted HTML in `/doc/` `nofollow`; `/doc/index` has neither.
    range       Range requests on a `.gwtar.html` return 206 & `Content-Range`.

Only on request:
    pages       page names on stdin (as in `sync.sh`'s `PAGE_FILES`): each is HTML, not a redirect, & ≥7.5kb. (Monthly.)
    links       local links on stdin (`/path` or full URL): none is a redirect. (Yearly; fix with `gwsed`.)
    tags        every tag-directory `/doc/…/TAG/index` has a working `/TAG` shortcut; a 404ing one gets a rule
                appended to `nginx/redirect/move.conf` (once: it 404s on every sync until the rule is deployed).

Findings go to stdout, 1 per line, prefixed by the check; nothing is printed on success, so `wrap` stays silent.
Exit status: 0 no findings; 1 findings; 2 usage error or a check that could not run at all.
A request which fails (DNS, timeout, TLS…) is reported as such with curl's exit status, never as a mismatch.

`--base` replaces `https://gwern.net` in every URL (for testing against a local server); `--root` is the wiki
checkout (default: the one this script is in); `--table` an alternative to `site_live.tsv`;
`--wait` how long `reload` lets nginx take.

NOTE: 'bot-fighting' CloudFlare settings must be largely disabled, otherwise CF will CAPTCHA or block curl.
Traffic alerts are done in Google Analytics, & latency/downtime checks in updown.io; neither is checked here.

Dependencies: curl.
"""

import concurrent.futures
import html
import os
import re
import subprocess
import sys
import time
import urllib.parse

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from messages import log_error

SITE = 'https://gwern.net'
HERE = os.path.dirname(os.path.realpath(__file__))
TABLE = os.path.join(HERE, 'site_live.tsv')
MEMORIAM = os.path.join(HERE, '..', 'nginx', 'memoriam.py')
JOBS = 8
NEWEST = 3          # rules to test per file
RELOAD_WAIT = 60    # seconds for the server's `inotifywait` loop to test & reload the configuration
PER_SYNC = ('redirect', 'reload', 'mime', 'content', 'thumbnail', 'clacks', 'robots', 'range')
ON_REQUEST = ('pages', 'links', 'tags')
FALLBACK_THUMBNAIL = 'https://gwern.net/static/img/logo/logo-whitebg-large-border.png'
PAGE_MIME = 'text/html; charset=utf-8'
PAGE_MIN_BYTES = 7500

base = SITE


class Failed(Exception):
    """A request that got no answer; distinct from an answer that is wrong."""


def curl(url, *options, body=False):
    """Run curl on `url` (rebased); return stdout as text. HEAD unless `body`."""
    command = ['curl', '--silent', '--max-time', '120', '--max-filesize', '200000000', '--compressed', *options]
    if not body:
        command += ['--head']
    target = base + url[len(SITE):] if url.startswith(SITE) else url
    try:
        done = subprocess.run(command + ['--', target], stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, check=False)
    except OSError as error:
        raise Failed(f'cannot run curl: {error}') from error
    if done.returncode != 0:
        raise Failed(f'no answer from {url} (curl exit {done.returncode})')
    return done.stdout.decode('utf-8', 'replace')


def probe(url, variable, *options):
    return curl(url, '--output', '/dev/null', '--write-out', '%{' + variable + '}', *options)


def each(function, items):
    """Apply `function` to every item concurrently; yield findings (strings) in input order."""
    def guarded(item):
        try:
            return function(item)
        except Failed as error:
            return str(error)
    with concurrent.futures.ThreadPoolExecutor(JOBS) as pool:
        yield from (finding for finding in pool.map(guarded, items) if finding)


def table(kind):
    rows = []
    with open(TABLE, encoding='utf-8') as file:
        for number, line in enumerate(file, 1):
            line = line.rstrip('\n')
            if not line or line.startswith('#'):
                continue
            fields = line.split('\t')
            if len(fields) != 3 or fields[0] not in ('redirect', 'mime') or not all(fields):
                log_error('test', 'expected `redirect|mime<TAB>URL<TAB>VALUE`', f'{TABLE}:{number}')
                sys.exit(2)
            if fields[0] == kind:
                rows.append(fields[1:])
    return rows


def redirect():
    def check(row):
        url, expected = row
        final = probe(url, 'url_effective', '--location')
        rebased = SITE + final[len(base):] if final.startswith(base) else final
        return None if rebased == expected else f'{url} → {rebased} (expected {expected})'
    return each(check, table('redirect'))


def newest_rules(path):
    """(old path, destination) of the last `NEWEST` rules which name 1 literal path & a fixed destination."""
    rules = []
    with open(path, encoding='utf-8') as file:
        for line in reversed(file.read().splitlines()):
            rule = re.match(r'"~\^(/[^"]*?)(?:\.\*)?\$?" "([^"$]+)";', line)
            if not rule:
                continue
            literal = re.sub(r'\\(\W)|\.', lambda m: m[1] or '.', rule[1]) # an unescaped '.' matches a '.' too
            if re.search(r'[][*^$+?(){}|\\\s]', re.sub(r'\\\W', '', rule[1])) or re.search(r'[^!-~]', literal):
                continue
            rules.append((literal, rule[2]))
            if len(rules) == NEWEST:
                break
    return rules


def reload(root, wait=RELOAD_WAIT):
    """A failed or missing reload is otherwise silent: the old rules stay in effect (as happened until 2026-12-31)."""
    deadline = time.monotonic() + wait

    def check(rule):
        old, new = rule
        expected = SITE + new if new.startswith('/') else new
        while True:
            status, target = curl(SITE + old, '--output', '/dev/null', '--write-out', '%{http_code}\t%{redirect_url}').split('\t')
            target = SITE + target[len(base):] if target.startswith(base) else target
            if urllib.parse.unquote(target) == urllib.parse.unquote(expected):
                return None
            if time.monotonic() >= deadline:
                return f'{SITE + old} gives {status} {target or "(no redirect)"} (expected {expected}): has nginx reloaded its configuration?'
            time.sleep(5)
    directory = os.path.join(root, 'static', 'nginx', 'redirect')
    return each(check, [rule for name in ('move.conf', 'broken.conf') for rule in newest_rules(os.path.join(directory, name))])


def mime():
    def check(row):
        url, expected = row
        got = probe(url, 'content_type')
        return None if got == expected else f'{url} is {got or "(no Content-Type)"} (expected {expected})'
    return each(check, table('mime'))


def text(page):
    """The page roughly as a reader sees it: no tags, entities decoded, whitespace collapsed."""
    return ' '.join(html.unescape(re.sub(r'<[^>]*>', ' ', page)).split())


def content():
    def check(pair):
        url, phrase = pair
        return None if phrase in text(curl(url, body=True)) else f'{url} lacks {phrase!r}'
    return each(check, [(SITE + '/index', 'This is the website of'), (SITE + '/zeo/zeo', 'lithium orotate')])


def thumbnail():
    def check(url):
        return f'{url} uses the site-wide default thumbnail' if FALLBACK_THUMBNAIL in curl(url, body=True) else None
    return each(check, [f'{SITE}/doc/{tag}/index' for tag in ('sociology', 'psychology', 'economics')])


def has_header(headers, name):
    return re.search(rf'^{re.escape(name)}:', headers, re.IGNORECASE | re.MULTILINE) is not None


def clacks():
    try:  # NOTE: the script uses 'America/New_York' time
        today = subprocess.run([sys.executable, '-I', '-B', MEMORIAM], stdout=subprocess.PIPE, check=True, text=True).stdout
    except (OSError, subprocess.CalledProcessError) as error:
        yield f'memoriam.py failed: {error}'
        return
    if today.strip():
        def check(url):
            return None if has_header(curl(url), 'X-Clacks-Overhead') else f'{url} sends no X-Clacks-Overhead; expected: {today.strip()}'
        yield from each(check, [SITE + '/index'])


def robots():
    mirrors = [SITE + '/doc/www/www.usagi.org/4b4194c682efeeab1f37fd9956dff3fc3807e3c8.html',  # these mirrors are chosen to trigger SSI errors
               SITE + '/doc/www/www.usagi.org/df4966e6908602944e3f0f22e9a818ffbfe09086.html']

    snapshots = [SITE + '/doc/philosophy/ethics/2015-06-24-jai-thecopenhageninterpretationofethics.html',
                 SITE + '/doc/philosophy/religion/2010-02-brianmoriarty-thesecretofpsalm46.gwtar.html'] # Gwtars have their own nginx `location`

    def check(url):
        headers = curl(url)
        if url in snapshots:
            return None if re.search(r'^x-robots-tag:.*\bnofollow\b', headers, re.I | re.M) else f'{url} is missing X-Robots-Tag: nofollow'
        tagged = has_header(headers, 'x-robots-tag')
        if url in mirrors:
            return None if tagged else f'{url} is missing X-Robots-Tag'
        return f'{url} has X-Robots-Tag' if tagged else None
    return each(check, mirrors + snapshots + [SITE + '/doc/index'])


def range_requests():
    def check(url):
        headers = curl(url, '--header', 'Range: bytes=0-99')
        problems = []
        if not re.match(r'HTTP/[0-9.]* 206', headers):
            problems.append('not 206')
        if not has_header(headers, 'content-range'):
            problems.append('no Content-Range')
        return f'{url} Range request: {", ".join(problems)}' if problems else None
    return each(check, [SITE + '/doc/philosophy/religion/1999-03-17-brianmoriarty-whoburiedpaul.gwtar.html'])


def stdin_lines():
    return [line for line in (raw.strip() for raw in sys.stdin) if line]


def pages():
    def check(page):
        url = f'{SITE}/{page}'
        kind, body = probe(url, 'content_type'), curl(url, body=True)
        size = len(body.encode('utf-8'))
        if kind != PAGE_MIME or size < PAGE_MIN_BYTES:
            return f'{page} : {size} bytes : {kind or "(no Content-Type)"}'
        return None
    return each(check, stdin_lines())


def links():
    """A redirect is a 3xx status. (Not an empty Content-Type, which nginx's redirects do not have.)"""
    def check(link):
        url = SITE + link if link.startswith('/') else link
        status, target = curl(url, '--output', '/dev/null', '--write-out', '%{http_code}\t%{redirect_url}').split('\t')
        return f'{link} redirects ({status}) to {target}' if status.startswith('3') else None
    return each(check, sorted(set(stdin_lines())))


def tags(root):
    move = os.path.join(root, 'static', 'nginx', 'redirect', 'move.conf')
    indexes = sorted(os.path.join(directory, 'index.md') for directory, _, files in os.walk(os.path.join(root, 'doc'))
                     if 'index.md' in files)

    def check(index):
        tag = os.path.basename(os.path.dirname(index))
        if '404' not in probe(f'{SITE}/{tag}', 'http_code', '--max-time', '30'):
            return None
        # `tag` goes into an nginx regex, so escape its metacharacters (eg. the '.' of a tag like 'gpt/4.5'):
        target = os.path.relpath(index, root)[:-len('.md')]
        escaped = re.sub(r'([][.*^$+?(){}|\\])', r'\\\1', tag)
        return f'"~^/{escaped}$" "/{target}";'
    for rule in each(check, indexes):
        if not rule.startswith('"~^/'):
            yield rule  # a failed request
            continue
        with open(move, 'r+', encoding='utf-8') as file:
            if rule not in file.read().split('\n'):
                file.write(rule + '\n')
                yield f'added to move.conf: {rule}'


def main(arguments):
    global base, TABLE
    wait = RELOAD_WAIT
    root = os.path.dirname(os.path.dirname(HERE))
    while arguments and arguments[0] in ('--base', '--root', '--table', '--wait'):
        if len(arguments) < 2:
            print(__doc__.strip(), file=sys.stderr)
            return 2
        if arguments[0] == '--base':
            base = arguments[1].rstrip('/')
        elif arguments[0] == '--root':
            root = arguments[1]
        elif arguments[0] == '--wait':
            wait = float(arguments[1])
        else:
            TABLE = arguments[1]
        arguments = arguments[2:]
    checks = arguments or list(PER_SYNC)
    if any(check not in PER_SYNC + ON_REQUEST for check in checks) or len(set(checks) & {'pages', 'links'}) > 1:
        print(__doc__.strip(), file=sys.stderr)
        return 2
    run = {'redirect': redirect, 'reload': lambda: reload(root, wait), 'mime': mime, 'content': content, 'thumbnail': thumbnail, 'clacks': clacks,
           'robots': robots, 'range': range_requests, 'pages': pages, 'links': links, 'tags': lambda: tags(root)}
    found = False
    for check in checks:
        for finding in run[check]():
            found = True
            print(f'{check}: {finding}', flush=True)
    return 1 if found else 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
