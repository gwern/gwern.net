#!/usr/bin/env python3
"""canonical-checker.py: find rehosted HTML in `/doc/` whose `rel=canonical` points at a domain which has lapsed or been squatted.

Author: Claude
Date: 2026-12-31
License: CC-0

Usage: canonical-checker.py [FILE…]     (default: every `.html` in `~/wiki/doc/`, except the `noindex`ed `/doc/www/`)

A snapshot keeps the `<link rel=canonical>` of the original page, which tells search engines that the original is the real version, &
should get the credit. That is right while the author owns the domain, but when it lapses, a squatter inherits our endorsement: in 2026-12,
`blog.jaibot.com` & `jackkinsella.ie` had both become online-casino ads. (`X-Robots-Tag: nofollow` in `gwern.net.conf` covers the ordinary
links of snapshots, but not canonicals.) A finding is one of:

- `squatted`: the live page (or the front page of its site) has gambling/parking/pharmacy vocabulary which the snapshot lacks, & a different title
- `lapsed`: the domain no longer resolves, so anyone may be able to register it

To fix: set the canonical to the snapshot's own Gwern.net URL, & remove the links to that domain (or point them at an archived copy).
It is repeated on every run until fixed. Not detected: squatters with innocuous content, & sites which block bots.
Findings go to stdout, 1 per line; nothing is printed on success, so `wrap` in `sync.sh` stays silent.
"""
import concurrent.futures, html, os, re, socket, sys, urllib.parse
from pathlib import Path
import requests, urllib3

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from messages import log_error

WIKI = Path(__file__).resolve().parents[2]
SITE = 'https://gwern.net/'
WORKERS, TIMEOUT, LIMIT = 16, 25, 5_000_000 # bytes to read of a snapshot or page; a canonical is in the <head>
USER_AGENT = 'Mozilla/5.0 (compatible; link-checker/1.0)'
# Will not lapse, or tells bots nothing:
SKIP = re.compile(r'(^|\.)(gwern\.net|archive\.org|archive\.(is|ph|today|md|fo)|x\.com|twitter\.com|google\.com|reddit\.com|medium\.com|youtube\.com|instagram\.com|onion)$')
SPAM = re.compile(r'\b(casinos?|sweepstakes?|sportsbook|betting|slot (?:gacor|online)|gacor|togel|judi online|poker online|bandar|payday loans?|viagra|cialis|escorts?'
                  r'|domain (?:name )?(?:is|may be) for sale|buy this domain|parked (?:free|domain)|hugedomains)\b', re.I)
CANONICAL = re.compile(r'<link\b[^>]*\brel=["\']?canonical\b[^>]*>', re.I)
HREF = re.compile(r'\bhref=(?:"([^"]*)"|\'([^\']*)\'|([^\s>]+))', re.I)


def canonical(text):
    """The canonical URL of a page. Only the first counts: later ones belong to pages embedded in it (`<iframe srcdoc>`)."""
    if not (link := CANONICAL.search(text)) or not (href := HREF.search(link[0])): return None
    return html.unescape(next(g for g in href.groups() if g is not None)).strip()

def title(text):
    m = re.search(r'<title[^>]*>(.*?)</title>', text, re.I | re.S)
    return ' '.join(html.unescape(m[1]).split()) if m else ''

def words(s): return set(re.findall(r'\w{4,}', s.lower()))

def spam(text):
    """Spam vocabulary in the visible text of a page."""
    text = re.sub(r'<(script|style)\b.*?</\1\s*>|<[^>]*>', ' ', text, flags=re.I | re.S)
    return {' '.join(m.lower().split()) for m in SPAM.findall(html.unescape(text))}

def squatted(snapshot, live):
    """Evidence that `live` is not the site of `snapshot`, but spam: the new title & vocabulary; else None."""
    if words(title(snapshot)) & words(title(live)): return None
    new = spam(live) - spam(snapshot)
    return f'"{title(live)}" ({", ".join(sorted(new))})' if new else None

def resolves(host):
    try: return bool(socket.getaddrinfo(host, 443))
    except socket.gaierror as e: return e.errno not in (socket.EAI_NONAME, getattr(socket, 'EAI_NODATA', socket.EAI_NONAME)) # a DNS server failure proves nothing
    except UnicodeError: return True

def fetch(url):
    """The page as text, or '' if there was no answer."""
    try:
        with requests.Session() as s:
            s.trust_env = False # no `~/.netrc` passwords
            with s.get(url, headers={'User-Agent': USER_AGENT}, timeout=TIMEOUT, stream=True, verify=False) as r:
                if 'html' not in r.headers.get('Content-Type', 'html'): return ''
                body = b''
                for chunk in r.iter_content(65536):
                    body += chunk
                    if len(body) > LIMIT: break
                return body.decode('utf-8', 'replace')
    except (requests.RequestException, urllib3.exceptions.HTTPError, UnicodeError, ValueError): return ''

def check(path):
    """A finding about 1 snapshot, or None."""
    with open(path, 'rb') as f: snapshot = f.read(LIMIT).decode('utf-8', 'replace') # `.gwtar.html` are partly binary
    url = canonical(snapshot)
    try: u = urllib.parse.urlsplit(url or '')
    except ValueError: return None
    if u.scheme not in ('http', 'https') or not u.hostname or SKIP.search(u.hostname): return None
    if not resolves(u.hostname): return f'{path}: canonical {url} lapsed: domain does not resolve'
    for page in (url, f'{u.scheme}://{u.netloc}/'):
        if evidence := squatted(snapshot, fetch(page)): return f'{path}: canonical {url} squatted: {page} is now {evidence}'
    return None


def main(args):
    if any(a.startswith('-') for a in args): sys.exit('usage: canonical-checker.py [FILE…]')
    urllib3.disable_warnings()
    if not args and not resolves('gwern.net'): sys.exit('canonical-checker.py: no DNS, so nothing can be checked')
    files = [Path(a) for a in args] or sorted(p for p in (WIKI / 'doc').rglob('*.html') if p.is_file() and 'www' != p.relative_to(WIKI / 'doc').parts[0])
    def job(path):
        try: return check(path)
        except Exception as e: log_error('web', 'check failed', str(path), repr(e)) # 1 strange file must not lose the rest
    with concurrent.futures.ThreadPoolExecutor(WORKERS) as pool:
        for finding in pool.map(job, files):
            if finding: print(finding.replace(f'{WIKI}/', ''), flush=True)


if __name__ == '__main__': main(sys.argv[1:])
