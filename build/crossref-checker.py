#!/usr/bin/env python3
# crossref-checker.py: compare the GTX databases with Crossref, for truncated bylines & preprints which have since been published.
# Author: Claude
# License: CC-0
#
# Usage: crossref-checker.py [--all] [--quiet] (bylines|published)…   (reads `~/wiki/metadata/{me,full,half,auto}.gtx`)
#
# Lints which need the network, so `sync.sh` runs them only every month. A finding is printed once: it is then recorded in
# `metadata/crossref-checked.txt` ("LINT<TAB>URL<TAB>DOI"), as most of the rest are deliberate or need no action; delete a line to see it again.
# `--quiet` records the findings without printing them. Nothing is recorded for a request which failed, so it is retried next time.
#
# - `bylines`: the authors of a record with a DOI whom its byline omits. PDF metadata & citation tags often give only the first
#   author, & bioRxiv papers gain authors in later versions; nothing about "Jane Doe" alone looks wrong, so only an outside list
#   can tell. Only annotations created in the last `RECENT` days are looked up, unless `--all` (12,000 DOIs: ~15 minutes).
#   Ignored: institutions, the members of consortia (>`ROLL` names), & differing spellings of a listed author's name.
# - `published`: preprints (bioRxiv/medRxiv, OSF & PsyArXiv/SocArXiv, SSRN) with a journal version. bioRxiv & OSF tell Crossref
#   (`is-preprint-of`); SSRN does not, so its papers are searched for by title & author. (arXiv is omitted: it is always free, & stays the canonical link.)
#   Also: whether the paywalled ones, marked by a `<!-- TODO (…): replace this preprint… https://doi.org/DOI -->` comment, are now free, using OpenAlex.
#
# There is no lint for a DOI which is another paper's. Comparing every title with Crossref's (2027-01-01: 13,726 non-arXiv DOIs, 8 minutes, free) found
# 51 which differ, but only 1 wrong DOI: the rest are retitled preprints, translations, & DOIs shared by a whole column, issue, or book.
import datetime, difflib, html, json, os, re, sys, time, unicodedata, urllib.error, urllib.parse, urllib.request
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from messages import log_error

WIKI = os.path.expanduser('~/wiki/')
CHECKED = WIKI + 'metadata/crossref-checked.txt'
RECENT, ROLL, BATCH = 100, 50, 50
INSTITUTION = re.compile(r'\b(universit|college|department|institut|laborator|inc\b|journal|cent(er|re)\b|school|consortium|group|team|study|project|society|network|initiative'
                         r'|investigators|collaborati|foundation|hospital|company|association|council|committee|corporation|academy|bureau|office|program)', re.I)
PREPRINT = re.compile(r'^10\.(1101|64898|31234|31235|31219|2139|21203|48550|20944|26434|3386)/|ssrn|osf\.io', re.I)
TODO = re.compile(r'<!-- TODO \([^)]*\): replace this preprint.*?https://doi\.org/(10\.\S+)', re.S)


def words(s):
    """Names & titles as lowercase ASCII words: "Hernández-Orallo" → "hernandez orallo"."""
    s = html.unescape(re.sub('<[^>]+>', '', s or '')).translate(str.maketrans({'ø': 'o', 'Ø': 'O', 'ł': 'l', 'Ł': 'L', 'đ': 'd', 'ß': 'ss', 'æ': 'ae', 'Æ': 'Ae', 'ı': 'i', '’': '', "'": ''}))
    return ' '.join(re.findall('[a-z0-9]+', unicodedata.normalize('NFKD', s).encode('ascii', 'ignore').decode().lower()))

def records(text):
    """(url, title, byline, creation date, DOI, abstract) of each GTX record."""
    for r in re.split(r'(?m)^---\n', text):
        l = r.split('\n')
        if len(l) < 7 or not l[0]: continue
        doi = re.search(r'\("doi","([^"]+)"\)', l[5])
        yield l[0], l[1], l[2], l[4], doi[1].lower() if doi else '', '\n'.join(l[7:])

def preprint_doi(url, doi=''):
    """The DOI of a preprint's URL; '' if the URL is no preprint."""
    if m := re.search(r'(?:bio|med)rxiv\.org/content/(?:(?:biorxiv/)?early/\d+/\d+/\d+/(\d+)|(10\.\d+/\d+(?:\.\d+)*))', url): return m[2] or '10.1101/' + m[1]
    if m := re.search(r'ssrn\.com/.*?abstract(?:_id)?=(\d+)', url): return '10.2139/ssrn.' + m[1]
    if re.search(r'^https?://(osf\.io|psyarxiv\.com)/', url) and re.match(r'10\.312\d\d/osf\.io/', doi): return doi
    if m := re.search(r'^https?://(?:osf\.io/preprints/(\w+)|(psyarxiv)\.com)/([a-z0-9]{5})(?![a-z0-9])', url):
        prefix = {'psyarxiv': '31234', 'socarxiv': '31235', 'osf': '31219'}.get(m[1] or m[2])
        return f'10.{prefix}/osf.io/{m[3]}' if prefix else ''
    return ''

def person(a):
    return bool(a.get('family') and a.get('given')) and not INSTITUTION.search(a['given'] + ' ' + a['family'])

def omitted(byline, authors):
    """The people among Crossref's `authors` whose surname is nowhere in a shorter `byline`."""
    ours, people = [words(a) for a in byline.split(', ') if a], [a for a in authors if person(a)]
    if not ours or len(ours) >= len(people) or (len(ours) == 1 and INSTITUTION.search(byline)): return []
    joined = ' '.join(ours).replace(' ', '')
    def listed(a):
        f = words(a['family'])
        return not f or any(f' {f} ' in f' {o} ' for o in ours) or (len(f) > 4 and f.replace(' ', '') in joined) \
            or any(difflib.SequenceMatcher(None, words(a['given'] + ' ' + a['family']), o).ratio() > .85 for o in ours)
    missing = [html.unescape(a['given'] + ' ' + a['family']) for a in people if not listed(a)]
    return list(dict.fromkeys(missing)) if len(missing) <= ROLL else []

def same_paper(title, byline, item):
    """Is a Crossref search result a published version of the paper? (Titles do change; but looser matches are nearly all wrong.)"""
    if item.get('type') in ('posted-content', 'report', 'component', 'peer-review', 'dataset') or PREPRINT.search(item['DOI']): return False
    t, main = words(title), (item.get('title') or [''])[0]
    ours = {words(a).split()[-1] for a in byline.split(', ') if words(a)}
    theirs = {words(a['family']).split()[-1] for a in item.get('author', []) if words(a.get('family'))}
    return len(ours & theirs) * 2 >= max(1, len(ours)) and \
        max(difflib.SequenceMatcher(None, t, words(x)).ratio() for x in [main] + [main + ' ' + s for s in item.get('subtitle') or []]) > .9


def get(url):
    for attempt in range(4):
        try:
            with urllib.request.urlopen(urllib.request.Request(url, headers={'User-Agent': 'metadata-checker/1.0'}), timeout=60) as r: return json.load(r)
        except (urllib.error.URLError, TimeoutError, ConnectionError, json.JSONDecodeError) as e: error = e
        time.sleep(4 * (attempt + 1))
    log_error('web', 'request failed', url[:120], error)
    return None

def crossref(dois):
    """{DOI: record}, for the DOIs which Crossref knows."""
    dois, found = sorted(d for d in set(dois) if ',' not in d), {}
    for i in range(0, len(dois), BATCH):
        r = get('https://api.crossref.org/works?' + urllib.parse.urlencode({'filter': ','.join('doi:' + d for d in dois[i:i+BATCH]), 'rows': BATCH * 2, 'select': 'DOI,title,author,relation'}))
        for m in ((r or {}).get('message') or {}).get('items', []): found[m['DOI'].lower()] = m
    return found


def bylines(rs, everything):
    since = str(datetime.date.today() - datetime.timedelta(days=RECENT))
    rs = [r for r in rs if r[2] and r[4] and not r[4].startswith('10.48550') and (everything or r[3] >= since)]
    found = crossref(r[4] for r in rs)
    for url, _, byline, _, doi, _ in rs:
        if missing := omitted(byline, found.get(doi, {}).get('author') or []):
            yield url, doi, f'{url} ({byline[:80]}{"…" if len(byline) > 80 else ""}): omits {len(missing)}: {", ".join(missing[:12])}{"…" if len(missing) > 12 else ""}'

def published(rs, _):
    preprints = [(r, d) for r in rs if (d := preprint_doi(r[0], r[4])) and not TODO.search(r[5])]
    found = crossref(d for _, d in preprints)
    for (url, title, byline, _, _, _), doi in preprints:
        versions = [x['id'] for x in (found.get(doi, {}).get('relation') or {}).get('is-preprint-of', []) if x.get('id-type') == 'doi']
        if not versions and not doi.startswith(('10.1101', '10.64898')) and len(words(title)) > 10 and byline:
            r = get('https://api.crossref.org/works?' + urllib.parse.urlencode({'query.bibliographic': re.sub('<[^>]+>', '', title)[:300], 'query.author': ' '.join(words(a).split()[-1] for a in byline.split(', ')[:3] if words(a)),
                                                                                'rows': 12, 'select': 'DOI,title,subtitle,author,type'}))
            versions = [m['DOI'] for m in ((r or {}).get('message') or {}).get('items', []) if same_paper(title, byline, m)]
        if versions: yield url, versions[0].lower(), f'{url} ({title}): published as https://doi.org/{versions[0]}'
    waiting = {m[1].lower(): (r[0], r[1]) for r in rs if (m := TODO.search(r[5]))}
    for i in range(0, len(waiting), BATCH):
        r = get('https://api.openalex.org/works?' + urllib.parse.urlencode({'filter': 'doi:' + '|'.join(list(waiting)[i:i+BATCH]), 'per-page': BATCH, 'select': 'doi,locations'}))
        for w in (r or {}).get('results', []):
            doi = w['doi'].removeprefix('https://doi.org/').lower()
            free = [l.get('pdf_url') or l.get('landing_page_url') for l in w.get('locations') or [] if l.get('is_oa') and l.get('version') in ('publishedVersion', 'acceptedVersion')]
            if free and doi in waiting: yield waiting[doi][0], doi, f'{waiting[doi][0]} ({waiting[doi][1]}): the paywalled version is now free: {free[0]}'


def main(args):
    lints = {'bylines': bylines, 'published': published}
    names = [a for a in args if not a.startswith('--')]
    if not names or set(names) - set(lints) or set(args) - set(names) - {'--all', '--quiet'}: sys.exit('usage: crossref-checker.py [--all] [--quiet] (bylines|published)…')
    rs = [r for db in ('me', 'full', 'half', 'auto') if (f := Path(WIKI, f'metadata/{db}.gtx')).exists() for r in records(f.read_text(encoding='utf-8'))]
    seen = set(Path(CHECKED).read_text(encoding='utf-8').splitlines()) if Path(CHECKED).exists() else set()
    for name in names:
        for url, doi, message in lints[name](rs, '--all' in args):
            line = f'{name}\t{url}\t{doi}'
            if line in seen: continue
            seen.add(line)
            if '--quiet' not in args: print(message, flush=True)
            with open(CHECKED, 'a', encoding='utf-8') as f: f.write(line + '\n')


if __name__ == '__main__': main(sys.argv[1:])
