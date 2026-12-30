#!/usr/bin/env python3
# wikipedia_redirects.py: prepare a batch of new Wikipedia redirects, each as a prefilled edit page, to be reviewed & saved by hand.
# Author: Claude
# Date: 2026-12-30
# License: CC-0
#
# Usage: wikipedia_redirects.py [--open] < REDIRECTS
#
# Each line of the input is 'SOURCE<TAB>TARGET[#Section][<TAB>CATEGORIES]', as in `Config/Interwiki.tsv` (underscores & percent-escapes
# are allowed); CATEGORIES are comma-separated templates, eg. 'R from plural,R with possibilities'. 'R to section' & 'R from other
# capitalisation' are added automatically. Targets which are URLs are skipped. So, for the redirects not yet committed to `Interwiki.tsv`:
#
# $ git diff --unified=0 -- Config/Interwiki.tsv | sed --quiet 's/^+\([^+]\)/\1/p' | ./wikipedia_redirects.py --open
#
# A redirect is refused (exit 1) if its source already exists, or its target is missing, is itself a redirect, or lacks the section.
# Warnings: the source was deleted before, or the target never mentions it (editors often delete such redirects as confusing).
# Prints the edit URLs; `--open` opens them as Firefox tabs instead. This never saves anything: that needs a logged-in human.
#
# Prefilling: `preload=MediaWiki:Rawmessage` is a page containing only '$1', which `preloadparams[]` replaces by any wikitext.
#
# `redirect-checker.py` uses `missing` to find links to articles which do not exist.
import json, re, subprocess, sys, time, urllib.error, urllib.parse, urllib.request

USER_AGENT = 'link-checker/1.0 (Python urllib)'
BATCH, DELAY, RETRIES = 50, 1.5, 8 # the API's maximum number of titles per request; seconds

def api(host='en.wikipedia.org', **parameters):
    """The reply to an API request. Anonymous clients get only ~10 a minute (2026-12-30), so wait as long as a 429 says to, & retry."""
    data = urllib.parse.urlencode({'format': 'json', 'formatversion': 2, **parameters}).encode()
    for attempt in range(RETRIES):
        time.sleep(DELAY)
        wait = DELAY * 10 * (attempt + 1)
        try:
            with urllib.request.urlopen(urllib.request.Request(f'https://{host}/w/api.php', data, {'User-Agent': USER_AGENT}), timeout=60) as r: reply = json.load(r)
            if 'error' not in reply: return reply
            error = reply['error'].get('code')
        except urllib.error.HTTPError as e:
            error = e
            if (after := e.headers.get('Retry-After') or '').isdigit(): wait = int(after) + 1
        except (OSError, ValueError) as e: error = e
        time.sleep(wait)
    raise OSError(f'{host}: no answer from the Wikipedia API: {error}')

def title(url):
    """The article title of a Wikipedia URL, or of a field of `Interwiki.tsv`; without its section or query."""
    page = url.split('/wiki/', 1)[-1].split('#')[0]
    return urllib.parse.unquote(re.sub(r'\?[A-Za-z_-]+=.*', '', page)).replace('_', ' ').strip()

def missing(titles, host='en.wikipedia.org'):
    """Those of the titles which have no page (nor a Commons file or special page), even through a redirect."""
    titles, gone = sorted({t for t in titles if t and '|' not in t}), set()
    for i in range(0, len(titles), BATCH):
        batch = titles[i:i + BATCH]
        q = api(host, action='query', redirects=1, titles='|'.join(batch)).get('query', {})
        onward = {x['from']: x['to'] for x in q.get('normalized', []) + q.get('redirects', [])}
        absent = {p['title'] for p in q.get('pages', []) if (p.get('missing') or p.get('invalid')) and not p.get('known')}
        for t in batch:
            end, seen = t, set()
            while end in onward and end not in seen: seen.add(end); end = onward[end]
            if end in absent: gone.add(t)
    return gone

def wikitext(source, target, categories):
    categories = list(dict.fromkeys(categories + (['R to section'] if '#' in target else []) + (['R from other capitalisation'] if source != target and source.lower() == target.lower() else [])))
    shell = '\n\n{{Redirect category shell|\n' + '\n'.join(f'{{{{{c}}}}}' for c in categories) + '\n}}' if categories else ''
    return f'#REDIRECT [[{target}]]{shell}'

def edit_url(source, target, categories):
    return 'https://en.wikipedia.org/w/index.php?' + urllib.parse.urlencode({
        'title': source, 'action': 'edit', 'summary': f'Redirect to [[{target}]]',
        'preload': 'MediaWiki:Rawmessage', 'preloadparams[]': wikitext(source, target, categories)})

def problems(source, target):
    """(errors, warnings) about a proposed redirect."""
    page, _, section = target.partition('#')
    errors, warnings = [], []
    if not missing([source]): errors.append('already exists')
    reply = api(action='query', titles=page, prop='info|revisions', rvprop='content', rvslots='main')['query']['pages'][0]
    if reply.get('missing'): return errors + [f'no such target: {page}'], warnings
    if reply.get('redirect'): errors.append(f'the target is a redirect: {page}')
    if section and section not in [urllib.parse.unquote(s['anchor']).replace('_', ' ') for s in api(action='parse', page=page, prop='sections')['parse']['sections']]: errors.append(f'no such section: {target}')
    if re.sub(r' \(.*', '', source).lower() not in reply['revisions'][0]['slots']['main']['content'].lower(): warnings.append('not mentioned in the target')
    if log := api(action='query', list='logevents', letype='delete', letitle=source, lelimit=1)['query']['logevents']: warnings.append(f"deleted {log[0]['timestamp'][:10]}: {log[0].get('comment', '')}")
    return errors, warnings


def main(args):
    if set(args) - {'--open'}: sys.exit('usage: wikipedia_redirects.py [--open] < REDIRECTS')
    urls, failed = [], False
    for line in sys.stdin:
        if not line.strip() or line.startswith('#'): continue
        source, target, *rest = line.rstrip('\n').split('\t')
        if target.startswith('http'): continue
        page, hash_, section = target.partition('#')
        source, target = title(source), title(page) + hash_ + urllib.parse.unquote(section).replace('_', ' ')
        errors, warnings = problems(source, target)
        for p in errors + warnings: print(f'{source} → {target}: {p}', file=sys.stderr, flush=True)
        if errors: failed = True; continue
        urls.append(edit_url(source, target, [c.strip() for c in rest[0].split(',') if c.strip()] if rest else []))
        if '--open' not in args: print(urls[-1], flush=True)
    if urls and '--open' in args: subprocess.run(['firefox-open', *urls], check=True)
    return int(failed)


if __name__ == '__main__': sys.exit(main(sys.argv[1:]))
