#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""linkArchiveCheck.py: decide whether a local-archive snapshot (SingleFile HTML, or PDF) is a usable archive, and repair it if possible.
Author: Gwern Branwen
Date: 2026-12-11
License: CC-0

Called by `linkArchive.py` on every fresh snapshot before it is accepted into `/doc/www/`; also usable in bulk to audit
the existing archive corpus. Background: <https://gwern.net/archiving#preemptive-local-archiving> & `LinkArchive.hs`.

Why: a snapshot can 'succeed' (HTTP 200, >1kb of HTML) and still be worthless. The 2026-12 audit of `/doc/www/`
(every snapshot rendered & reviewed) found these classes, none of which a `grep '404 Not Found'` detects:

1. *live scripts*: the page's own JS was saved into the snapshot & re-runs when the snapshot is opened from a different
   origin/path, where it blanks the page, client-side-routes to a homepage or 404, or throws 'Application error'
   (Next.js/React hydration; GitHub's 'Looks like something went wrong!'). The static HTML is fine; only a render shows it.
   The largest single cause of breakage. Fix: `--repair` strips the scripts from a snapshot which is broken with them & fine without.
   (Not done blindly to every snapshot: some pages need their scripts to display, so the presence of scripts is reported but is not a failure.)
2. *overlays*: cookie/consent bars, newsletter/sign-up modals, sticky banners, frozen forever over the text.
   Fix: `linkArchive-killsticky.js` at capture time; `--repair` hides `position: fixed` in old snapshots; the render check reports survivors.
3. *error pages & walls served as 200*: soft-404s, Cloudflare 'Just a moment…', 'Checking your browser', rate-limit notices,
   login pages, age gates, private subreddits, 'Tweet not found', Chrome's own error page.
4. *wrong page*: redirect to the site homepage, to a login/consent host, or a parked 'domain for sale' page.
5. *truncating paywalls*: the article starts, then 'Subscribe to keep reading'.
6. *not a web page*: a bare image/video viewer.
7. *blank or mostly-missing renders*, and pages whose images are mostly broken.
8. PDFs: truncated downloads, HTML error pages saved as `.pdf`, invalid page or named destinations.

Usage:

    linkArchiveCheck.py [--url URL] [--repair] [--no-render] [--kill-fixed] [--probe] [--vision] FILE
        exit 0 = usable; exit 1 = bad (one reason per line on stderr); exit 2 = usage/internal error.
        --url:        the URL which was requested (enables the redirect checks).
        --repair:     if FILE fails as it is, try again on a copy with its executable scripts & meta-refreshes removed; if that copy
                      passes, it replaces FILE (exit 0, with a 'repaired:' note on stderr). A snapshot which is fine as saved is never
                      modified: scripts are removed per-file, only where they demonstrably break the snapshot and removing them fixes it.
        --kill-fixed: with --repair, the repair also hides `position: fixed` elements & un-sticks `position: sticky` ones in the CSS.
        --no-render:  static checks only (no headless Chromium).
        --probe:      with --url, also make 2 live requests to the site (a nonexistent sibling URL & the front page) to detect soft-404s.
        --vision:     if the snapshot passes every local check, also show a screenshot of it to a vision LLM (OpenAI API; needs
                      `$OPENAI_API_KEY` & the `openai` module) and ask whether it is a usable archive of the URL. This catches what
                      cannot be measured: the wrong article, a squatted domain serving new content, a garbled layout.
                      If the API is unavailable or errors, a warning is printed & the snapshot is judged on the local checks alone.
    linkArchiveCheck.py --batch [--no-render] [--vision] < TSV(file, url) > JSONL
        audit many snapshots with one browser instance; never modifies files.

    linkArchiveCheck.py --wayback URL
        print up to 2 Internet Archive copies of URL to try instead of the live page (newest first), one per line, in the toolbar-less
        `https://web.archive.org/web/TIMESTAMPif_/URL` form; nothing if the IA has no successful capture; exit status 3 if its index cannot be reached. Used by `linkArchive.py` as its last resort.

Requires: Python 3; for the render check, a `chromium-browser`/`chromium`/`google-chrome` binary & the `websockets` + `Pillow` modules
(if unavailable, the render check is skipped with a warning & only the static checks apply); for PDFs, `pdfinfo` (poppler-utils) and pikepdf for fragments;
for `--vision`, the `openai` module & `$OPENAI_API_KEY`.
"""

import asyncio, base64, io, json, os, re, shutil, signal, subprocess, sys, tempfile, urllib.parse

# ---------------------------------------------------------------- configuration

# <title>s which are never the title of real content:
BAD_TITLES = [re.compile(p, re.I) for p in [
    r'^\s*(40[0-9]|410|429|50[0-9])\s*($|[|:\-–—.]|not found|error|forbidden|gone|page)',  # '404 – Hugging Face', '404 Not Found'; but not '404 Media'
    r'\b(40[134]|410|50[0234])\s+(not found|forbidden|error|gone|bad gateway|service unavailable|unauthorized)\b',
    r'^\s*error\s*($|[|:\-–—]|\d{3})', r'[|:\-–—]\s*error\s*$', r'^\s*(oops|whoops)\b',
    r'\b(page|file|article|post|user|tweet|document|item|repository|site|url|resource|content) (was |is |could |can)?(not|n.t) (be )?found\b',
    r'^\s*not found\b', r'\bpage (does not|doesn.t) exist\b', r'\bno longer (available|exists)\b',
    r'^\s*(access|permission) denied', r'^\s*forbidden\b', r'access to this page has been denied',
    r'just a moment\b', r'attention required', r'one moment,? please', r'checking your browser', r'security (check|verification)',
    r'are you a (robot|human)', r'human verification', r'robot check', r'\bcaptcha\b', r'pardon our interruption', r'you have been blocked',
    r'rate.?limit(ed)?\b', r'too many requests', r'(bad gateway|service (temporarily )?unavailable|gateway time-?out)\s*$',
    r'over 18\?', r':\s*private\s*$', r'^\s*(sign|log) ?in\b', r'^\s*login\b', r'^sign in [-–—|]', r'[›»|]\s*log ?in\s*$', r'^protected blog',
    r'(domain|website|site) (name )?(is |may be )?for sale', r'\bparked\b.*\bdomain\b', r'buy this domain',
    r'application error', r'site can.t be reached', r'^privacy error$', r'account (has been )?suspended', r'^\s*suspended\b',
    r'^[^\s]+\.(gif|png|jpe?g|webp|bmp|svg|mp4|webm|mov|mp3) \(\d+\s*[×x]\s*\d+\)\s*$',  # Chrome's bare image/video viewer
    r'^\s*wayback machine\s*$',  # IA 'no capture' page
]]

# phrases which, near the *start* of a *short* page, mean the page is an error/wall and not content:
BAD_START_PHRASES = re.compile('|'.join([
    r'page (was |is |could |can)?(not|n.t) (be )?found', r'\b40[34] (not found|forbidden|error)', r'error 40[0-9]', r'\b(410 gone|502 bad gateway|503 service)',
    r"(page|link|post|article|thread|file) (you (are|were) (looking|searching) for |you requested )?(doesn.t|does not|no longer) exist", r"this link isn.t here",
    r'page you (are|were) (looking|searching) for', r'(is|are) no longer available', r'has been (removed|deleted|suspended|taken down)', r'(tweet|user|account) not found',
    r'(please )?(enable|turn on) javascript', r'javascript (is )?(required|disabled)', r'checking your browser', r'(verify|confirm|verifying) (that )?you are (a )?human',
    r"check you.re not a robot", r'performing security verification', r'unusual traffic', r'rate.?limited', r'too many requests', r"not able to serve your requests this quickly",
    r'access denied', r'you have been blocked', r'request (was )?blocked', r'this site can.t be reached', r'ERR_[A-Z_]{6,}', r"your file couldn.t be accessed",
    r'(domain|website) is for sale', r'buy this domain', r'application error: a (client|server)-side exception', r'looks like something went wrong',
    r'must be (at least )?18', r'are you (over|at least) (18|eighteen)', r'(log|sign) in to (continue|view|see|read)', r'use your google account',
    r'html (is )?unavailable', r'error establishing a database connection', r'instance has been rate limited', r'token is required', r'download limit exceeded',
    r"wayback machine (has not|hasn.t|doesn.t have) (archived )?that", r'is a private community', r'you must be invited to visit this community',
    r'an error occurred while connecting to the server', r'article not found', r'this (page|content|video|post) is(n.t| not) available',
    r"that page doesn.t exist or is private", r"we can.t (find|preview) (that|this) (page|file)", r'agree and accept',
    r'url you requested could not be found', r'no (research|results|records|items|documents) found for your query', r'must be a registered (forums? )?(member|user)',
    r'this (site|blog) is (marked )?private', r'protected blog',
]), re.I)
BAD_START_WINDOW = 1200   # characters of visible text searched
BAD_START_MAXWORDS = 400  # …but only on pages this short: a long page mentioning '404 Not Found' in passing is an article about HTTP

# phrases which, near the *end* of the main text, mean the article was cut off by a paywall:
PAYWALL_PHRASES = re.compile('|'.join([
    r'subscribe (now )?to (keep|continue) reading', r'(keep|continue) reading with a (7|seven|14|30)-day free trial', r'this post is for (paid|paying) subscribers',
    r'(this|the) (article|story|content|post) is (only )?(available )?(for|to) (paid |paying )?(subscribers|members)', r'to continue reading,? (please )?(subscribe|sign up|sign in|log in|register|create)',
    r'create (a|your) free account to (continue|keep|read)', r'you.ve (reached|read) your (free )?(article )?limit', r'your (last|final) free article',
    r'subscribe to (unlock|read the (full|rest))', r'read the (full|rest of (the|this)) (article|story|post) (by|with|when you) (subscrib|sign|becom)', r'become a (paid |paying )?(subscriber|member) to (read|continue|unlock)',
]), re.I)

# final-URL hosts/paths which mean we were bounced to a login/consent/bot wall rather than the content:
WALL_HOSTS = re.compile(r'^(accounts\.google\.com|login\.|signin\.|sso\.|auth\.|idp\.|consent\.|id\.[a-z]+\.com$|.*\.auth0\.com|www\.facebook\.com/login)', re.I)
WALL_PATHS = re.compile(r'/(login|log-in|signin|sign-in|sso|auth|authorize|captcha|challenge|consent|subscribe|paywall|register)(/|\.|\?|$)', re.I)

MIN_WORDS = 12            # visible words below which a page with no images is 'empty'
BLANK_FRACTION = 0.97     # share of screenshot pixels in the single most common shade above which the render is 'blank'
HIDDEN_RATIO = 0.25       # rendered text / static text below which the content is 'hidden' (only if the static text is substantial)
OVERLAY_AREA = 0.005  # a fixed-position element this large (fraction of the first screen) which *reads like* a banner (`OVERLAY_WORDS`)…
OVERLAY_AREA_ANY = 0.10  # …or one this large whatever it says, is an overlay. Smaller wordless/navigational bars (site headers, share buttons,
# 'back to top') are ignored: against the audit's labels, this flags 6% of clean snapshots instead of 24%, and catches the same banners.
OVERLAY_WORDS = re.compile(r'cookie|consent|privacy|gdpr|accept|agree|subscri|sign.?up|sign in|log ?in|newsletter|donat|support us|join|register|'
                           r'download the app|open in app|get the app|install|free trial|member|notification|ad ?block|continue reading|verify|'
                           r'captcha|we use|your (data|choices)|analytics|personali[sz]e|\[veil\]', re.I)
BROKEN_IMG_RATIO = 0.6    # share of broken <img>s above which media is 'missing' (given ≥5 images)

# ---------------------------------------------------------------- static analysis

_SCRIPT = re.compile(rb'<script\b([^>]*)>.*?</script\s*>', re.S | re.I)
_SCRIPT_OPEN = re.compile(rb'<script\b([^>]*)>', re.I)
_DATA_SCRIPT = re.compile(rb'type\s*=\s*["\']?(application/(ld\+)?json|text/template|text/x-)', re.I)  # inert data blocks, not executable
_META_REFRESH = re.compile(rb'<meta\b[^>]*http-equiv\s*=\s*["\']?refresh[^>]*>', re.I)

def repair(html: bytes, kill_fixed: bool = False) -> bytes:
    """Neutralize a snapshot: drop executable <script>s & meta-refreshes; optionally 'kill sticky' at the CSS level."""
    html = _SCRIPT.sub(lambda m: m.group(0) if _DATA_SCRIPT.search(m.group(1)) else b'', html)
    html = _META_REFRESH.sub(b'', html)
    if kill_fixed:  # only inside CSS (<style> blocks & style="" attributes), never in the page's text (eg. a CSS tutorial's code samples)
        def kill(css: bytes) -> bytes:
            css = re.sub(rb'position\s*:\s*fixed(\s*!important)?', b'display:none!important', css)
            return re.sub(rb'position\s*:\s*(-webkit-)?sticky(\s*!important)?', b'position:static!important', css)
        html = re.sub(rb'(<style\b[^>]*>)(.*?)(</style\s*>)', lambda m: m.group(1) + kill(m.group(2)) + m.group(3), html, flags=re.S | re.I)
        html = re.sub(rb'(\sstyle\s*=\s*)("[^"]*"|\'[^\']*\'|[^\s>]+)', lambda m: m.group(1) + kill(m.group(2)), html, flags=re.I)
    return html

def count_scripts(html: bytes) -> int:
    # first drop the inert data blocks whole: their JSON payload often *quotes* markup like `<script async src=\"…\">`, which is not a script
    html = _SCRIPT.sub(lambda m: b'' if _DATA_SCRIPT.search(m.group(1)) else m.group(0), html)
    return len(_SCRIPT_OPEN.findall(html))

def visible_text(html: str) -> str:
    t = re.sub(r'data:[a-zA-Z0-9/+.;=,-]{0,80}base64,[A-Za-z0-9+/=]+', '', html)
    t = re.sub(r'<(script|style|noscript|template|svg|head)\b.*?</\1>', ' ', t, flags=re.S | re.I)
    t = re.sub(r'<!--.*?-->', ' ', t, flags=re.S)
    t = re.sub(r'<[^>]+>', ' ', t)
    t = re.sub(r'&[a-z#0-9]+;', ' ', t)
    return re.sub(r'\s+', ' ', t).strip()

def normalize_url(u: str) -> str:
    """Canonicalize a URL for 'is this the same page?' comparison, undoing `LinkArchive.transformURLsForArchiving` rewrites."""
    u = u.split('#')[0].strip()
    u = re.sub(r'^https?://', '', u, flags=re.I)
    u = re.sub(r'^(www|old|export|m|mobile)\.', '', u, flags=re.I)
    u = re.sub(r'^localhost:8081/', 'x.com/', u)
    u = re.sub(r'^(nitter\.[a-z.]+|twitter\.com)/', 'x.com/', u)
    u = re.sub(r'^greaterwrong\.com/', 'lesswrong.com/', u)
    u = re.sub(r'^antifandom\.com/([^/]+)/', r'\1.fandom.com/', u)
    u = re.sub(r'^(web\.archive\.org/web/\d+)[a-z_]*/', r'\1/', u)
    return u.rstrip('/').lower()

def check_redirect(requested: str, final: str) -> list:
    """Compare the URL we asked for with the URL SingleFile actually saved (`location.href` at capture time)."""
    if not requested or not final: return []
    if re.match(r'^(chrome-error|about|data):', final): return [f'wrong-page: browser error page ({final[:60]})']
    req, fin = normalize_url(requested), normalize_url(final)
    if req == fin: return []
    reqHost, _, reqPath = req.partition('/'); finHost, _, finPath = fin.partition('/')
    finPathOnly = finPath.split('?')[0]
    if WALL_HOSTS.match(fin) and not WALL_HOSTS.match(req): return [f'wall: redirected to login/consent host <{final[:100]}>']
    if WALL_PATHS.search('/' + finPath) and not WALL_PATHS.search('/' + reqPath): return [f'wall: redirected to login/consent path <{final[:100]}>']
    # requested a specific page, got the front page (hash-routers like '/#!/details?id=' are not front pages):
    if reqPath.split('?')[0].strip('/') and not finPathOnly.strip('/') and '?' not in finPath and '#!' not in final and '#/' not in final:
        return [f'wrong-page: redirected to site root <{final[:100]}>']
    return []

def check_html_static(html: bytes, url: str = '') -> dict:
    text = html.decode('utf-8', 'replace')
    reasons = []
    m = re.search(r'Page saved with SingleFile\s*url: (\S+)', text[:5000])
    final = m.group(1) if m else ''
    slim = re.sub(r'data:[a-zA-Z0-9/+.;=,-]{0,80}base64,[A-Za-z0-9+/=]+', '', text)
    t = re.search(r'<title[^>]*>(.*?)</title>', slim, re.S | re.I)
    title = re.sub(r'\s+', ' ', re.sub(r'&nbsp;|&#160;', ' ', t.group(1))).strip() if t else ''
    body = visible_text(text)
    words = len(body.split())
    images = len(re.findall(r'<(img|picture|video|canvas|svg|iframe|object|embed)\b', slim, re.I))

    for p in BAD_TITLES:
        if p.search(title): reasons.append(f'error-title: <title> "{title[:80]}" matches /{p.pattern[:40]}/'); break
    if words <= BAD_START_MAXWORDS:
        m = BAD_START_PHRASES.search(body[:BAD_START_WINDOW])
        if m: reasons.append(f'error-text: short page ({words} words) says "{m.group(0)[:60]}"')
    m = PAYWALL_PHRASES.search(body)
    if m and (words < 800 or m.start() > 0.4 * len(body)):  # where the article ought to continue, not a stray call-to-action in a header
        reasons.append(f'paywall: "{m.group(0)[:70]}"')
    reasons += check_redirect(url, final)
    if words < MIN_WORDS and images == 0: reasons.append(f'empty: {words} visible words & no media')
    scripts = count_scripts(html)
    if scripts: reasons.append(f'live-scripts: {scripts} executable <script>s (informational)')
    if _META_REFRESH.search(html): reasons.append('meta-refresh: snapshot has a <meta http-equiv=refresh> (informational)')
    return dict(reasons=reasons, title=title, words=words, chars=len(body), final=final, scripts=scripts, body=body)

USER_AGENT = 'Mozilla/5.0 (X11; Ubuntu; Linux x86_64; rv:125.0) Gecko/20100101 Firefox/124.0'  # same as `linkArchive.py`

def fetch(url: str):
    """(HTTP status, body) of a live URL via curl, or (0, '') on any failure."""
    try:
        r = subprocess.run(['curl', '--silent', '--location', '--compressed', '--max-time', '25', '--max-filesize', '5000000', '--user-agent', USER_AGENT,
                            '--write-out', '\n%{http_code}', url], capture_output=True, timeout=40)
        body, _, status = r.stdout.decode('utf-8', 'replace').rpartition('\n')
        return (int(status) if status.isdigit() else 0), body
    except (subprocess.TimeoutExpired, OSError):
        return 0, ''

def similarity(a: str, b: str) -> float:
    A, B = set(a.lower().split()), set(b.lower().split())
    return len(A & B) / float(len(A | B)) if A and B else 0.0

def check_soft404(url: str, body: str) -> list:
    """The classic soft-404 test: ask the live site for a URL which cannot exist, and for its front page.
    If either comes back '200 OK' with the same text as our snapshot, then our snapshot is not the page we wanted:
    the server answers every dead URL with a stock page (a 'not found' notice, the homepage, a parking page) & no error status.
    Catches what no phrase list can, eg. `dnstats.net/market/*` all silently serving the homepage.
    (Compares raw served HTML against the snapshot, so a JS-rendered 'app shell' site has too little raw text to compare & is skipped.)"""
    parts = urllib.parse.urlsplit(url.split('#')[0])
    if parts.scheme not in ('http', 'https') or not parts.netloc or 'localhost' in parts.netloc or parts.netloc == 'web.archive.org': return []
    if not parts.path.strip('/') and not parts.query: return []  # the front page itself was requested
    # NOTE: the impossible URL is at the site root, not beside the requested page: many sites ignore trailing path segments
    # (`/post/$ID/any-slug-at-all` on Tumblr, Stack Overflow, Amazon…), so a mangled sibling URL legitimately serves the same page.
    probes = [('a URL which cannot exist', f'{parts.scheme}://{parts.netloc}/linkarchivecheck-{os.urandom(6).hex()}'),
              ('the site front page', f'{parts.scheme}://{parts.netloc}/')]
    for what, probe in probes:
        status, html = fetch(probe)
        if not 200 <= status < 300: continue
        text = visible_text(html)
        if len(text.split()) < 20: continue
        sim = similarity(text, body)
        if sim >= 0.9: return [f'soft-404: {what} <{probe}> serves the same text as this snapshot ({sim:.0%} similar)']
    return []

def check_pdf(path: str, url: str = '') -> list:
    reasons = []
    size = os.path.getsize(path)
    with open(path, 'rb') as f:
        head = f.read(1024); f.seek(max(0, size - 4096)); tail = f.read()
    if b'%PDF-' not in head:
        kind = 'an HTML page' if re.search(rb'<(!doctype|html|head|body)\b', head, re.I) else 'not a PDF'
        return [f'pdf: no %PDF header in first 1kb ({kind})']
    if b'%%EOF' not in tail: reasons.append('pdf: no %%EOF trailer (truncated download?)')
    if shutil.which('pdfinfo'):
        try:
            r = subprocess.run(['pdfinfo', path], capture_output=True, text=True, timeout=120)
            pages = re.search(r'Pages:\s+(\d+)', r.stdout)
            if r.returncode != 0 or not pages or int(pages.group(1)) < 1:
                reasons.append(f'pdf: pdfinfo cannot read it ({(r.stderr.strip().splitlines() or ["no page count"])[0][:80]})')
        except subprocess.TimeoutExpired:
            reasons.append('pdf: pdfinfo timed out')
    if not reasons and '#' in url:
        import pdf_fragments
        try:
            pdf_fragments.check_download(path, url)
        except pdf_fragments.PDF_ERRORS as error:
            reasons.append(f'pdf: {url}: {error}')
    return reasons

# ---------------------------------------------------------------- render analysis (headless Chromium over the DevTools protocol)

METRICS_JS = r"""
(() => {
  const vw = innerWidth, vh = innerHeight, body = document.body;
  if (!body) return {href: location.href, title: document.title, text: 0, overlays: [], imgs: 0, broken: 0};
  const pageText = (body.innerText || '').trim().length, overlays = [];
  // every element, including those inside open shadow roots (where consent managers like to put their dialogs):
  function* all(root) { for (const e of root.querySelectorAll('*')) { yield e; if (e.shadowRoot) yield* all(e.shadowRoot); } }
  for (const e of all(body)) {
    const s = getComputedStyle(e);
    if (s.position !== 'fixed' && s.position !== 'absolute') continue;
    if (s.display === 'none' || s.visibility === 'hidden' || +s.opacity < 0.05) continue;
    const r = e.getBoundingClientRect(), w = Math.min(r.right, vw) - Math.max(r.left, 0), h = Math.min(r.bottom, vh) - Math.max(r.top, 0);
    if (w <= 0 || h <= 0) continue;
    const text = (e.innerText || '').trim();
    // a 'veil': a translucent layer over the whole viewport (a modal's backdrop, dimming the page); never the page itself, even if not `fixed`:
    const bg = /^rgba?\(([^)]+)\)/.exec(s.backgroundColor), parts = bg ? bg[1].split(/[,\/ ]+/).filter(Boolean) : [];
    const alpha = bg ? (parts.length >= 4 ? parseFloat(parts[3]) : 1) * parseFloat(s.opacity) : 0;
    if (w >= 0.9 * vw && h >= 0.9 * vh && alpha >= 0.15 && alpha < 0.98) {
      overlays.push({tag: e.tagName.toLowerCase(), id: e.id, area: w * h / (vw * vh), text: ('[veil] ' + text).slice(0, 60).replace(/\s+/g, ' ')});
      continue;
    }
    if (s.position !== 'fixed') continue;
    // an invisible click-catcher or empty mount point covers nothing; it must paint something to be an overlay:
    const paints = text.length > 0 || !/rgba\(\d+, \d+, \d+, 0\)|transparent/.test(s.backgroundColor) || s.backgroundImage !== 'none' || e.querySelector('img, svg, video, canvas, iframe');
    if (!paints) continue;
    const isPage = w >= 0.7 * vw && h >= 0.7 * vh && pageText > 0 && text.length >= 0.5 * pageText;  // an 'app shell', not an overlay
    if (!isPage) overlays.push({tag: e.tagName.toLowerCase(), id: e.id, area: w * h / (vw * vh), text: text.slice(0, 60).replace(/\s+/g, ' ')});
  }
  const imgs = [...document.images].filter(i => i.getAttribute('src') && !/^data:image\/svg/.test(i.currentSrc || ''));
  return {href: location.href, title: document.title, text: pageText, textStart: (body.innerText || '').trim().slice(0, 3000), overlays,
          imgs: imgs.length, broken: imgs.filter(i => i.complete && i.naturalWidth === 0).length};
})()
"""

def find_chromium():
    for name in ('chromium-browser', 'chromium', 'google-chrome', 'google-chrome-stable'):
        p = shutil.which(name)
        if p: return p
    return None

class Browser:
    """One headless Chromium, driven over CDP; `render(path)` loads a local file & returns metrics + a blankness score."""
    VIEWPORT = (1280, 1600)

    async def start(self):
        import websockets
        exe = find_chromium()
        if not exe: raise RuntimeError('no chromium binary on $PATH')
        # snap-packaged Chromium can only write inside ~/snap/chromium/common/ (and cannot read /tmp/):
        snap = os.path.expanduser('~/snap/chromium/common')
        self.profile = tempfile.mkdtemp(prefix='linkArchiveCheck-', dir=snap if os.path.isdir(snap) else None)
        self.proc = subprocess.Popen([exe, '--headless=new', '--disable-gpu', '--hide-scrollbars', '--no-first-run', '--disable-extensions',
                                      '--remote-debugging-port=0', f'--user-data-dir={self.profile}', f'--window-size={self.VIEWPORT[0]},{self.VIEWPORT[1]}', 'about:blank'],
                                     stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                                     start_new_session=True)  # own process group, so `stop` can kill the wrapper script's children too
        portFile = os.path.join(self.profile, 'DevToolsActivePort')
        for _ in range(150):
            if os.path.exists(portFile) and len(open(portFile).read().split()) >= 2: break
            await asyncio.sleep(0.1)
        else: raise RuntimeError('chromium did not open a DevTools port')
        port, wsPath = open(portFile).read().split()[:2]
        self.ws = await websockets.connect(f'ws://127.0.0.1:{port}{wsPath}', max_size=None, ping_interval=None)
        self.n = 0; self.events = []

    async def call(self, method, params=None, session=None, timeout=60):
        self.n += 1; n = self.n
        msg = {'id': n, 'method': method, 'params': params or {}}
        if session: msg['sessionId'] = session
        await self.ws.send(json.dumps(msg))
        while True:
            reply = json.loads(await asyncio.wait_for(self.ws.recv(), timeout))
            if reply.get('id') == n:
                if 'error' in reply: raise RuntimeError(f"{method}: {reply['error'].get('message')}")
                return reply.get('result', {})
            self.events.append(reply)

    async def wait_event(self, name, session, timeout):
        loop = asyncio.get_event_loop(); deadline = loop.time() + timeout
        while True:
            for e in self.events:
                if e.get('method') == name and e.get('sessionId') == session: self.events.clear(); return True
            self.events.clear()
            left = deadline - loop.time()
            if left <= 0: return False
            try: self.events.append(json.loads(await asyncio.wait_for(self.ws.recv(), left)))
            except asyncio.TimeoutError: return False

    async def render(self, path, settle=2.0, timeout=45):
        target = (await self.call('Target.createTarget', {'url': 'about:blank'}))['targetId']
        try:
            session = (await self.call('Target.attachToTarget', {'targetId': target, 'flatten': True}))['sessionId']
            await self.call('Page.enable', session=session)
            self.events.clear()
            await self.call('Page.navigate', {'url': 'file://' + urllib.parse.quote(os.path.abspath(path))}, session=session)
            loaded = await self.wait_event('Page.loadEventFired', session, timeout)
            await asyncio.sleep(settle)  # let any surviving JS do its damage
            for attempt in (1, 2, 3):
                try:
                    metrics = (await self.call('Runtime.evaluate', {'expression': METRICS_JS, 'returnByValue': True}, session=session, timeout=30))['result'].get('value') or {}
                    break
                except RuntimeError:  # 'Inspected target navigated or closed': the snapshot is busy redirecting itself; let it land & measure where it ends up
                    if attempt == 3: raise
                    await asyncio.sleep(settle)
            shot = (await self.call('Page.captureScreenshot', {'format': 'jpeg', 'quality': 60}, session=session, timeout=30))['data']
            metrics['loaded'] = loaded
            metrics['blank'] = blank_fraction(base64.b64decode(shot))
            # for `--vision`: the first screen, plus (if the page is longer) its middle & its end, where paywalls & dead embeds hide:
            metrics['shots'] = [shot]
            try:
                height = (await self.call('Runtime.evaluate', {'expression': 'Math.max(document.documentElement.scrollHeight, document.body ? document.body.scrollHeight : 0)', 'returnByValue': True}, session=session, timeout=10))['result'].get('value') or 0
                w, h = self.VIEWPORT
                tops = [] if height < 1.5 * h else [height - h] if height < 3 * h else [(height - h) // 2, height - h]
                for top in tops:
                    clip = {'x': 0, 'y': top, 'width': w, 'height': h, 'scale': 1}
                    metrics['shots'].append((await self.call('Page.captureScreenshot', {'format': 'jpeg', 'quality': 60, 'clip': clip, 'captureBeyondViewport': True}, session=session, timeout=30))['data'])
                metrics['height'] = height
            except Exception: pass  # the first screen alone will do
            return metrics
        finally:
            try: await self.call('Target.closeTarget', {'targetId': target}, timeout=10)
            except Exception: pass

    async def stop(self):
        try: await asyncio.wait_for(self.ws.close(), 5)
        except Exception: pass
        for sig in (signal.SIGTERM, signal.SIGKILL):
            try: os.killpg(self.proc.pid, sig)
            except (ProcessLookupError, PermissionError): break
            try: self.proc.wait(5); break
            except subprocess.TimeoutExpired: continue
        shutil.rmtree(self.profile, ignore_errors=True)

def blank_fraction(jpeg: bytes) -> float:
    from PIL import Image
    im = Image.open(io.BytesIO(jpeg)).convert('L').resize((160, 200))
    h = im.histogram()
    # JPEG noise spreads a flat colour over neighbouring shades, so pool ±2:
    peak = max(range(256), key=lambda i: h[i])
    return sum(h[max(0, peak - 2):peak + 3]) / float(sum(h))

def judge_render(metrics: dict, static: dict, path: str) -> list:
    reasons = []
    href = metrics.get('href', '')
    if href and not href.startswith('file://'):
        reasons.append(f'navigates-away: snapshot leaves itself for <{href[:100]}>')
    elif href and os.path.basename(urllib.parse.unquote(href.split('#')[0].split('?')[0])) != os.path.basename(path):
        reasons.append(f'navigates-away: snapshot leaves itself for <{href[:100]}>')
    for p in BAD_TITLES:
        if p.search(metrics.get('title') or '') and not p.search(static.get('title') or ''):
            reasons.append(f'error-title-after-render: "{(metrics.get("title") or "")[:80]}"'); break
    # an error which exists only after rendering was put there by the snapshot's own JS failing (eg. GitHub's 'Looks like something went wrong!'):
    m = BAD_START_PHRASES.search(metrics.get('textStart') or '')
    if m and not re.search(re.escape(m.group(0)), static.get('body') or '', re.I):
        reasons.append(f'error-after-render: the rendered page says "{m.group(0)[:60]}" but the saved HTML does not')
    if metrics.get('blank', 0) >= BLANK_FRACTION and static['words'] >= 30:
        reasons.append(f'blank-render: {metrics["blank"]:.1%} of the first screen is one flat colour, though the file holds {static["words"]} words')
    elif metrics.get('blank', 0) >= BLANK_FRACTION and static['words'] < MIN_WORDS:  # eg. a consent wall whose dialog was deleted, leaving nothing
        reasons.append(f'blank-render: {metrics["blank"]:.1%} of the first screen is one flat colour, and the file holds only {static["words"]} words')
    if static['chars'] >= 1500 and metrics.get('text', 0) < HIDDEN_RATIO * static['chars']:
        reasons.append(f'hidden-content: only {metrics.get("text", 0)} of {static["chars"]} characters of text are rendered')
    big = [o for o in metrics.get('overlays', []) if o['area'] >= OVERLAY_AREA_ANY or (o['area'] >= OVERLAY_AREA and OVERLAY_WORDS.search(o['text']))]
    if big:
        o = max(big, key=lambda o: o['area'])
        reasons.append(f'overlay: {len(big)} fixed-position element(s) over the content, largest {o["area"]:.0%} of screen: <{o["tag"]}{"#" + o["id"] if o["id"] else ""}> "{o["text"]}"')
    if metrics.get('imgs', 0) >= 5 and metrics.get('broken', 0) / metrics['imgs'] >= BROKEN_IMG_RATIO:
        reasons.append(f'missing-media: {metrics["broken"]} of {metrics["imgs"]} images are broken')
    return reasons

INFORMATIONAL = ('live-scripts', 'meta-refresh')  # reported, but not by themselves a reason to reject a snapshot
def failures(reasons: list) -> list:
    return [r for r in reasons if not r.startswith(INFORMATIONAL)]

# ---------------------------------------------------------------- vision LLM check
VISION_MODEL = 'gpt-6-luna'
VISION_PROMPT = """You are auditing a web archive. The images are screenshots of a locally-saved snapshot of a web page: first the top of the page, then (if the page is long) a screenful from its middle and its last screenful; the parts in between are not shown, which is normal. \
Decide whether this snapshot is a usable archive of what a reader following the link wanted.

Requested URL: {url}
Snapshot <title>: {title}
Words of text in the saved HTML: {words}
Start of the saved text: {text}

It is BROKEN if it is any of:
- error_page: a 404/410/500/'not found'/'something went wrong' page, a browser error page, or a rate-limit notice.
- wall: a login, sign-up, age, consent, CAPTCHA, or 'checking your browser' wall instead of the content.
- paywall: the content is cut off by a subscription/registration prompt.
- wrong_page: a different page from the one the URL implies: the site's homepage or a generic landing page for an article URL, a parked/for-sale/squatted domain, casino/SEO spam, an unrelated article.
- overlay: a cookie/consent bar, modal, popup, or dimming layer covers part of the content.
- blank_or_broken_render: blank or nearly blank, only a header/skeleton, or the layout is garbled (overlapping or squashed text, raw code or template text).
- missing_media: the page exists to show images/video/an embed which are missing or broken placeholders.
- deleted_content: the post/tweet/video itself is deleted, removed, or unavailable.
- not_html_content: a bare file viewer or download prompt rather than a page.

It is OK if the intended content is present and readable, even if it is plain, old-fashioned, short, in another language, has empty ad slots, or has minor cosmetic flaws. \
A homepage is OK when the URL itself is a homepage. When unsure, answer ok: a wrongly rejected snapshot is lost, while a doubtful one can be reviewed later.

Answer with only a JSON object: {{"verdict": "ok" or "broken", "category": one of the names above or "ok", "reason": one short sentence}}"""

_vision_client = None
def check_vision(shots: list, static: dict, url: str) -> list:
    """Ask a vision LLM about a screenshot. Returns [] (fine, or could not ask) or one 'vision: …' reason."""
    global _vision_client
    try:
        if _vision_client is None:
            from openai import OpenAI
            _vision_client = OpenAI()  # reads $OPENAI_API_KEY
        prompt = VISION_PROMPT.format(url=url or static.get('final') or '(unknown)', title=static.get('title') or '(none)',
                                      words=static.get('words', 0), text=(static.get('body') or '')[:600])
        completion = _vision_client.chat.completions.create(
            model=VISION_MODEL,
            extra_body={"reasoning_effort": "none"},  # compatible with openai 1.12
            messages=[{"role": "user", "content": [
                {"type": "text", "text": prompt}] +
                [{"type": "image_url", "image_url": {"url": f"data:image/jpeg;base64,{shot}"}} for shot in shots]}])
        answer = completion.choices[0].message.content or ''
        m = re.search(r'\{.*\}', answer, re.S)
        verdict = json.loads(m.group(0)) if m else {}
    except Exception as e:
        print(f'linkArchiveCheck.py: WARNING: vision check unavailable ({type(e).__name__}: {str(e)[:120]}); local checks only.', file=sys.stderr)
        return []
    if str(verdict.get('verdict', '')).lower() == 'broken':
        return [f'vision: {verdict.get("category", "other")}: {str(verdict.get("reason", ""))[:200]}']
    return []

# ---------------------------------------------------------------- Internet Archive fallback
def wayback_candidates(url: str) -> list:
    """IA copies worth trying for a URL which is dead or unarchivable live: the newest HTTP-200 capture (the most complete version of the
    page, if it died cleanly), then one from the middle of its captured lifetime (in case the newest ones are already of a soft-404, a
    parked domain, or a wall). Each still has to pass the same checks as any snapshot."""
    if re.match(r'https?://(web\.archive\.org|archive\.org|localhost|127\.)', url): return []
    query = 'https://web.archive.org/cdx/search/cdx?' + urllib.parse.urlencode(
        {'url': url.split('#')[0], 'output': 'json', 'filter': 'statuscode:200', 'collapse': 'timestamp:6', 'fl': 'timestamp,original'})
    for attempt in (1, 2):  # the CDX server is slow & flaky
        try:
            out = subprocess.run(['curl', '--silent', '--max-time', '60', '--user-agent', USER_AGENT, query], capture_output=True, timeout=70).stdout
            rows = json.loads(out.decode('utf-8', 'replace') or '[]')[1:]
            break
        except Exception: pass
    else: raise ConnectionError('the Internet Archive index is unreachable')
    if not rows: return []
    picks = [rows[-1]] + ([rows[len(rows) // 2]] if len(rows) >= 3 else [])
    return [f'https://web.archive.org/web/{timestamp}if_/{original}' for timestamp, original in picks]

# ---------------------------------------------------------------- drivers

async def check_files(items, render=True, out=None, probe=False, vision=False):
    """items: [(path, url)]. Returns {path: [reasons]}; streams JSONL to `out` if given."""
    if vision and not render:
        print('linkArchiveCheck.py: WARNING: --vision needs the render check for its screenshot; skipping it.', file=sys.stderr)
    browser = None
    if render and any(not p.lower().endswith('.pdf') for p, _ in items):
        try:
            browser = Browser(); await browser.start()
        except Exception as e:
            print(f'linkArchiveCheck.py: WARNING: render check unavailable ({e}); static checks only.', file=sys.stderr)
            browser = None
    results = {}
    try:
        for path, url in items:
            record = {'file': path, 'url': url}
            try:
                if path.lower().endswith('.pdf'):
                    reasons = check_pdf(path, url)
                else:
                    static = check_html_static(open(path, 'rb').read(), url)
                    reasons = static.pop('reasons'); record.update({k: v for k, v in static.items() if k != 'body'})
                    if probe and url: reasons += check_soft404(url, static['body'])
                    if browser:
                        try:
                            metrics = await asyncio.wait_for(browser.render(path), 90)
                            record['render'] = {k: v for k, v in metrics.items() if k not in ('textStart', 'shots')}
                            reasons += judge_render(metrics, static, path)
                            # only pay for a second opinion on snapshots which nothing else has already rejected:
                            if vision and metrics.get('shots') and not failures(reasons):
                                reasons += check_vision(metrics['shots'], static, url)
                        except Exception as e:
                            reasons.append(f'render-failed: {type(e).__name__}: {str(e)[:80]}')
                            try: await browser.stop()  # a browser which errored once may be wedged; start afresh
                            except Exception: pass
                            try: browser = Browser(); await browser.start()
                            except Exception: browser = None
            except OSError as e:
                reasons = [f'unreadable: {e}']
            record['reasons'] = reasons; results[path] = reasons
            if out: out.write(json.dumps(record, ensure_ascii=False) + '\n'); out.flush()
    finally:
        if browser: await browser.stop()
    return results

def main(argv):
    flags = {a for a in argv if a.startswith('--')}
    args = [a for a in argv if not a.startswith('--')]
    url = ''
    if '--url' in argv:
        i = argv.index('--url'); url = argv[i + 1]; args.remove(url)
    if '--wayback' in flags:
        if len(args) != 1: print(__doc__, file=sys.stderr); return 2
        try: candidates = wayback_candidates(args[0])
        except ConnectionError as e: print(f'linkArchiveCheck.py: {e}', file=sys.stderr); return 3
        for candidate in candidates: print(candidate)
        return 0
    unknown = flags - {'--url', '--repair', '--kill-fixed', '--no-render', '--batch', '--probe', '--vision'}
    if unknown or ('--batch' in flags) == bool(args) or len(args) > 1:
        print(__doc__, file=sys.stderr); return 2
    render = '--no-render' not in flags

    if '--batch' in flags:
        items = [tuple((line.rstrip('\n').split('\t') + [''])[:2]) for line in sys.stdin if line.strip()]
        asyncio.run(check_files(items, render, sys.stdout, vision='--vision' in flags))
        return 0

    path = args[0]
    if not os.path.isfile(path): print(f'linkArchiveCheck.py: no such file: {path}', file=sys.stderr); return 2
    check = lambda p: asyncio.run(check_files([(p, url)], render, probe='--probe' in flags, vision='--vision' in flags))[p]
    reasons = failures(check(path))
    if reasons and '--repair' in flags and not path.lower().endswith('.pdf'):
        old = open(path, 'rb').read(); new = repair(old, '--kill-fixed' in flags)
        if new != old:
            # a hidden sibling, so relative asset paths still resolve & no `$HASH.*` lookup can match it:
            tmp = os.path.join(os.path.dirname(path), '.' + os.path.basename(path) + '.repair-tmp.html')
            try:
                with open(tmp, 'wb') as f: f.write(new)
                shutil.copymode(path, tmp)
                if not failures(check(tmp)):
                    os.replace(tmp, path)
                    print(f'repaired: removed scripts from {path}, which was broken with them ({reasons[0][:120]})', file=sys.stderr)
                    return 0
            finally:
                if os.path.exists(tmp): os.remove(tmp)
    for r in reasons: print(r, file=sys.stderr)
    return 1 if reasons else 0

if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
