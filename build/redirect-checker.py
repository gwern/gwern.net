#!/usr/bin/env python3
# redirect-checker.py: find external links whose page is gone, but which look alive because they redirect to a generic page.
# Author: Claude
# License: CC-0
#
# Usage: redirect-checker.py [--all] [--quiet] [URL…] | --wikipedia   (default: reads `~/wiki/metadata/backlinks.hs`, which also says where each link is used)
#
# A dead page often does not return a 404: the site redirects it to its homepage, a section index, or a parking page, with a
# status of 200 (eg. <https://press.asimov.com/resources/tinker> → <https://press.asimov.com/articles>). So follow each redirect, & report a link if:
#
# - `generic`: it ends at the root of a site, or at an error page
# - `catch-all`: a nonsense URL beside it (`…/resources/x7f3q9zkw`) ends at the same page as it does
#
# Redirects which keep the slug or ID of the page (HTTPS, 'www', renamed directories) are fine. Only redirects are examined: 404s,
# (except on Wikipedia, below), sites which block bots, JavaScript redirects, & squatters who reply at the original URL are not reported.
#
# `sync.sh` runs this every 30 days on 1/12th of the links, so each is checked once a year; `--all` checks every one. A finding is printed
# once: it is then recorded in `metadata/redirects-checked.txt` ("URL<TAB>DESTINATION"), as some are harmless; delete a line to see it again.
# A link with a local snapshot in `/doc/www/` still works for readers, so it needs no repair unless the snapshot is itself of the wrong page.
# Wikipedia links are different: a wrong title looks plausible & is easily added, as annotations are full of guessed titles. So
# `--wikipedia` (every full sync) reports each link to an article which does not exist (`missing`), every time until it is fixed: correct
# the link, or add the title to `Config/Interwiki.tsv` (& perhaps to Wikipedia itself: `wikipedia_redirects.py`). As the API allows only
# ~10 requests a minute, titles which do exist are remembered in `KNOWN`: a run asks only about new ones, & 1/90th of the rest (by day).
#
# Findings must be reviewed by hand, & repaired as described in the Manual of Style, not just updated to the destination.
import collections, concurrent.futures, datetime, difflib, hashlib, os, re, ssl, sys, time, urllib.parse
from pathlib import Path
import requests, urllib3

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import wikipedia_redirects
from messages import log_error

WIKI = os.path.expanduser('~/wiki/')
CHECKED = WIKI + 'metadata/redirects-checked.txt'
KNOWN = os.path.expanduser('~/.cache/gwern.net/wikipedia-titles.txt') # only a cache: safe to delete, but the next `--wikipedia` run then takes an hour
SLICES, WORKERS, DELAY, TIMEOUT = 12, 40, 1, 25
NONSENSE = 'x7f3q9zkw'
USER_AGENT = 'Mozilla/5.0 (compatible; link-checker/1.0)'
# Never worth asking: stable, already an archive, or closed to bots.
SKIP = re.compile(r'(^|\.)(wikipedia\.org|wikimedia\.org|wiktionary\.org|wikisource\.org|wikidata\.org|arxiv\.org|archive\.org|archive\.(is|ph|today|md|fo)|x\.com|twitter\.com'
                  r'|gwern\.net|scholar\.google\.com|linkedin\.com|facebook\.com|instagram\.com|localhost)$|^[^.]*$|^(10|127|169\.254|192\.168|172\.(1[6-9]|2\d|3[01]))\.[\d.]+$')
ERROR = re.compile(r'(^|[/_.-])(404|410|error|errors|not-?_?found|page-?_?not-?_?found|page-?_?missing|expired|parked|domain-?for-?sale|suspended(page)?)([/_.-]|$)', re.I)
# A wall, not a missing page: nothing can be told from these.
WALL = re.compile(r'(^|[/_.-])(log-?_?in|sign-?_?in|sso|auth|authorize|oauth2?|consent|captcha|challenge|blocked|denied|cookie\w*|validate\w*|age-?gate|unsupported\w*|geo\w*|gate|queue|incidents?|maintenance|verify|enrol)([/_.-]|$)|^(accounts|login|consent|auth|sso|idp?|status)\.|(^|\.)queue-it\.net$|vpn', re.I)
INDEX = re.compile(r'^(index|default|home|main)(\.\w+)?$', re.I)


def links(text):
    """{external URL without its fragment: its callers}, from the pretty-printed Haskell of `backlinks.hs`."""
    string, found = r'"(?:[^"\\]|\\.)*"', collections.defaultdict(set)
    decode = lambda s: re.sub(r'\\(?:(\d+)|(&)|(.))', lambda m: chr(int(m[1])) if m[1] else '' if m[2] else m[3], s[1:-1])
    for m in re.finditer(rf'\( ("https?://(?:[^"\\]|\\.)*")\s*,\s*\[\s*({string}(?:\s*,\s*{string})*)\s*\]', text):
        found[decode(m[1]).split('#')[0]].update(decode(c) for c in re.findall(string, m[2]))
    return found

def snapshots(text):
    """{URL without its fragment: its local copy}, from `archive.hs`."""
    return {m[1].split('#')[0]: m[2] for m in re.finditer(r'"(https?://[^"]+)"\s*,\s*Right\s*\(\s*Just\s*"([^"#]+)', text)}

def segments(url):
    """The path of a URL as lowercase words, without its index page or file extensions."""
    path = [s for s in urllib.parse.unquote(urllib.parse.urlsplit(url).path).split('/') if s]
    if path and INDEX.match(path[-1]): path.pop()
    return [re.sub(r'\.(html?|php|aspx?|jsp|cfm|pdf)$', '', s.lower()) for s in path]

def deep(url):
    """Does the URL name a specific page, rather than a site?"""
    return bool(segments(url) or urllib.parse.urlsplit(url).query)

def kept(url, final):
    """Does the destination still name the same page: (nearly) the slug, or an ID, of the original?"""
    squash = lambda s: re.sub(r'[\W_]+', '', urllib.parse.unquote(s).lower())
    u, f = urllib.parse.urlsplit(url), urllib.parse.urlsplit(final)
    path, slug = squash(re.sub(r'(?<=/)index\.\w+$', '', f.path)), (segments(url) or [''])[-1]
    # The query of the destination counts only for IDs: error pages are often '/404?from=/the/old/path'.
    ids = [t for t in re.findall(r'[A-Za-z0-9]+', urllib.parse.unquote(u.path + ' ' + u.query)) if len(t) >= 5 and re.search(r'\d', t)]
    ids += [t for t in segments(url) if re.fullmatch(r'\d{3,}', t) and not re.fullmatch(r'(19|20)\d\d', t) and t in segments(final)]
    if len(slug) > 10 and difflib.SequenceMatcher(None, slug, (segments(final) or [''])[-1]).ratio() > .8: return True
    return bool(squash(slug) and not u.query and squash(slug) in path) or any(t.lower() in path or f'={t}' in f.query for t in ids)

def sibling(url):
    """A URL which should not exist, next to this one."""
    u = urllib.parse.urlsplit(url)
    if u.query and not re.search(r'\.pdf$', u.path, re.I): return urllib.parse.urlunsplit(u._replace(query=re.sub(r'[^=&]*$', NONSENSE, u.query, count=1), fragment=''))
    head, _, last = u.path.rstrip('/').rpartition('/')
    extension = re.search(r'\.(html?|php|aspx?|jsp|cfm|pdf)$', last, re.I)
    return urllib.parse.urlunsplit(u._replace(path=f'{head}/{NONSENSE}{extension[0] if extension else ""}{"/" if u.path.endswith("/") else ""}', query='', fragment=''))

def place(url):
    """The identity of a page: ignores the scheme, 'www', & a query which merely repeats what was asked for."""
    u = urllib.parse.urlsplit(url)
    query = '' if re.search(r'(https?(:|%3a)|%2f|/|' + NONSENSE + ')', u.query, re.I) else u.query
    return (u.hostname or '').removeprefix('www.'), '/'.join(segments(url)), query


class Adapter(requests.adapters.HTTPAdapter):
    """Shares 1 TLS context: by default, `requests` loads all the CA certificates for every connection, which took most of the CPU time."""
    CONTEXT = ssl.SSLContext(ssl.PROTOCOL_TLS_CLIENT)
    CONTEXT.check_hostname, CONTEXT.verify_mode = False, ssl.CERT_NONE # an expired certificate says nothing about where the page went
    def init_poolmanager(self, *args, **kwargs): super().init_poolmanager(*args, ssl_context=self.CONTEXT, **kwargs)

def follow(url):
    """(status, final URL); None if there was no answer. The body is not downloaded."""
    try:
        with requests.Session() as s:
            s.trust_env = False # no `~/.netrc` passwords
            s.mount('https://', Adapter())
            with s.get(url, headers={'User-Agent': USER_AGENT, 'Accept': '*/*'}, timeout=TIMEOUT, stream=True, verify=False) as r: return r.status_code, r.url
    except (requests.RequestException, urllib3.exceptions.HTTPError, UnicodeError, ValueError): return None

def check(url):
    """(kind, destination) if the link is dead in disguise; else None."""
    if not deep(url) or not (r := follow(url)): return None
    status, final = r
    f = urllib.parse.urlsplit(final)
    if status != 200 or place(final) == place(url) or WALL.search(f.path) or WALL.search(f.hostname or ''): return None
    if ERROR.search(f.path): return 'generic', final
    if kept(url, final): return None
    if not deep(final): return 'generic', final
    time.sleep(DELAY)
    probe = follow(sibling(url))
    return ('catch-all', final) if probe and probe[0] == 200 and place(probe[1]) == place(final) else None

def check_host(urls):
    """Check the links to 1 host, slowly."""
    for i, url in enumerate(urls):
        if i: time.sleep(DELAY)
        try: yield url, check(url)
        except Exception as e: log_error('web', 'check failed', url, repr(e)) # 1 strange URL must not lose the rest

def check_wikipedia(urls, known=frozenset(), today=0):
    """(links to Wikipedia articles, in any language, which do not exist; the 'HOST<TAB>TITLE's which do)."""
    hosts, dead = collections.defaultdict(lambda: collections.defaultdict(list)), []
    for url in urls:
        if m := re.match(r'https?://([a-z-]+\.wikipedia\.org)/wiki/.', url): hosts[m[1]][wikipedia_redirects.title(url)].append(url)
    exist = {f'{host}\t{t}' for host, titles in hosts.items() for t in titles} & set(known)
    for host, titles in sorted(hosts.items()):
        ask = [t for t in titles if (key := f'{host}\t{t}') not in exist or int(hashlib.sha1(key.encode()).hexdigest(), 16) % 90 == today % 90]
        try: gone = wikipedia_redirects.missing(ask, host)
        except OSError as e: log_error('web', 'could not check Wikipedia links', host, e); continue
        exist = (exist | {f'{host}\t{t}' for t in ask}) - {f'{host}\t{t}' for t in gone}
        dead += [url for t in sorted(gone) for url in titles[t]]
    return dead, exist


def main(args):
    urls = [a for a in args if not a.startswith('--')]
    if set(args) - set(urls) - {'--all', '--quiet', '--wikipedia'}: sys.exit('usage: redirect-checker.py [--all] [--quiet] [URL…] | --wikipedia')
    urllib3.disable_warnings()
    local = snapshots(f.read_text(encoding='utf-8')) if (f := Path(WIKI, 'metadata/archive.hs')).exists() else {}
    if urls: callers = {u: set() for u in urls}
    else:
        callers = links(Path(WIKI, 'metadata/backlinks.hs').read_text(encoding='utf-8'))
        if not callers: sys.exit('redirect-checker.py: no links in backlinks.hs: has its format changed?')
        if '--wikipedia' in args:
            known = set(Path(KNOWN).read_text(encoding='utf-8').splitlines()) if Path(KNOWN).exists() else set()
            dead, exist = check_wikipedia(callers, known, datetime.date.today().toordinal())
            for url in dead: print(f'{url} (missing): used in {", ".join(sorted(callers[url])[:5])}')
            Path(KNOWN).parent.mkdir(parents=True, exist_ok=True)
            Path(KNOWN).write_text(''.join(f'{k}\n' for k in sorted(exist)), encoding='utf-8')
            return
        now = datetime.date.today().timetuple().tm_yday // 30 % SLICES # `everyNDays 30` is true on days 30, 60…360 of the year
        callers = {u: c for u, c in callers.items() if '--all' in args or int(hashlib.sha1(u.encode()).hexdigest(), 16) % SLICES == now}
    seen = set(Path(CHECKED).read_text(encoding='utf-8').splitlines()) if Path(CHECKED).exists() and not urls else set()
    hosts = collections.defaultdict(list)
    for u in sorted(callers):
        try: host = urllib.parse.urlsplit(u).hostname or ''
        except ValueError: continue
        if not SKIP.search(host): hosts[host].append(u)
    with concurrent.futures.ThreadPoolExecutor(WORKERS) as pool:
        for job in concurrent.futures.as_completed([pool.submit(lambda us: list(check_host(us)), us) for us in sorted(hosts.values(), key=len, reverse=True)]):
            for url, finding in job.result():
                if not finding: continue
                kind, final = finding[0], finding[1].split('?')[0] # queries can hold session tokens, which would also make every finding look new
                if (line := f'{url}\t{final}') in seen: continue
                where = sorted(callers[url])
                if '--quiet' not in args: print(f'{url} → {final} ({kind})' + (f': used in {", ".join(where[:5])}{"…" if len(where) > 5 else ""}' if where else '') + (f'; local snapshot: {local[url]}' if url in local else ''), flush=True)
                if not urls:
                    with open(CHECKED, 'a', encoding='utf-8') as f: f.write(line + '\n')


if __name__ == '__main__': main(sys.argv[1:])
