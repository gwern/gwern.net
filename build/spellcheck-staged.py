#!/usr/bin/env python3
# spellcheck-staged.py: warn-only spellcheck of *newly added* prose in staged Markdown & GTX changes, and in `auto.gtx`.
# Author: gwern+Claude, 2026-12-12
#
# Called from the wiki's .git/hooks/pre-commit; NEVER blocks a commit (always exits 0).
# For the staged diff of *.md files (excluding doc/ and _site/): take added lines, drop words also present in removed lines
# (so edited/moved lines don't re-flag), strip code/links/attributes/HTML/URLs/LaTeX, run `aspell list` (en_US, Markdown mode,
# personal dictionary ~/.aspell.en.pws), and keep only 'near misses': aspell's first suggestion is within Damerau-Levenshtein
# distance 2 AND the word appears <=1 times in existing wiki prose (ie. a genuinely new token, not an established name).
# Replay over 200 past commits (2026-12-12): ~1 warning per 12 commits, ~1 real typo per 100 commits.
#
# GTX (2026-12-24): bulk imports of PDF/Crossref titles put typos like 'mlticenter' into `half.gtx` unchecked. For the tracked
# GTX files, we check the title & abstract fields of added lines (not URLs, key-values, tags; not authors, as surnames are mostly
# near-misses of some other surname), and additionally flag words glued together ('LSTMuses', 'MovementsImplications').
# `auto.gtx` is not in git & so never in a diff: instead we compare it to the unknown words seen as of the last check
# (AUTO_SEEN), so each new one is reported once. The first run only records that baseline: use `--auto-all` to list everything.
#
# Skip with SPELL_OK=1 git commit ...; usage outside git: spellcheck-staged.py [--rev COMMIT] to check a past commit.

import collections, html, json, os, re, subprocess, sys, time

WIKI = os.path.expanduser('~/wiki')
CACHE = os.path.expanduser('~/.cache/gwern-wiki-wordfreq.json')
AUTO = os.path.join(WIKI, 'metadata/auto.gtx')
AUTO_SEEN = os.path.expanduser('~/.cache/gwern-wiki-auto-gtx-seen.json')
WORD = re.compile(r"[A-Za-z][A-Za-z']+[A-Za-z]")
STRIP = [r'```.*?```', r'`[^`]*`', r'\]\([^)]*\)', r'\{[^}]*\}', r'<[^>]+>', r'https?://\S+', r'\$[^$]*\$',
         r'\[\^?[^\]]*\]:\s*\S+', r'^\s{4,}.*$', r'!W']

def clean(t):
    for p in STRIP: t = re.sub(p, ' ', t, flags=re.S | re.M)
    return t

def word_freq():
    """Lowercased word counts over own-prose pages; cached for a day."""
    try:
        if time.time() - os.path.getmtime(CACHE) < 86400:
            return collections.Counter(json.load(open(CACHE)))
    except OSError: pass
    c = collections.Counter()
    for root, dirs, files in os.walk(WIKI):
        rel = os.path.relpath(root, WIKI)
        if rel.split(os.sep)[0] in ('doc', '_site', '.git', 'static', 'metadata', '.spelling-audit'):
            dirs[:] = []; continue
        for f in files:
            if f.endswith('.md'):
                try: c.update(w.lower() for w in WORD.findall(clean(open(os.path.join(root, f), errors='replace').read())))
                except OSError: pass
    os.makedirs(os.path.dirname(CACHE), exist_ok=True)
    json.dump(c, open(CACHE, 'w'))
    return c

def dl(a, b):
    a, b = a.lower(), b.lower(); d = {}
    for i in range(-1, len(a) + 1): d[i, -1] = i + 1
    for j in range(-1, len(b) + 1): d[-1, j] = j + 1
    for i in range(len(a)):
        for j in range(len(b)):
            c = a[i] != b[j]
            d[i, j] = min(d[i-1, j] + 1, d[i, j-1] + 1, d[i-1, j-1] + c)
            if i and j and a[i] == b[j-1] and a[i-1] == b[j]: d[i, j] = min(d[i, j], d[i-2, j-2] + c)
    return d[len(a)-1, len(b)-1]

def check_markdown(rev):
    cmd = ['git', '-C', WIKI] + (['show', '--format=', rev] if rev else ['diff', '--cached']) + \
          ['--unified=0', '--', '*.md', ':(exclude)doc/', ':(exclude)_site/']
    diff = subprocess.run(cmd, capture_output=True, text=True, errors='replace').stdout
    add, rem, where, cur = [], [], {}, None
    for l in diff.splitlines():
        if l.startswith('+++ b/'): cur = l[6:]; continue
        if l.startswith('+++') or l.startswith('---'): continue
        if l.startswith('+'):
            add.append(l[1:])
            for w in WORD.findall(clean(l[1:])): where.setdefault(w, cur)
        elif l.startswith('-'): rem.append(l[1:])
    if not add: return []
    remwords = set(WORD.findall(clean('\n'.join(rem))))
    out = subprocess.run(['aspell', 'list', '--lang=en_US', '--mode=markdown'], input=clean('\n'.join(add)),
                         capture_output=True, text=True).stdout
    cands = sorted({w for w in out.split() if len(w) > 2 and w not in remwords})
    if not cands: return []
    sug = subprocess.run(['aspell', '-a', '--lang=en_US', '--mode=none'], input='\n'.join('^' + w for w in cands),
                         capture_output=True, text=True).stdout
    freq = word_freq(); hits = []
    for l in sug.splitlines():
        if not l.startswith('&'): continue
        head, s = l.split(':', 1); w = head.split()[1]; top = s.split(',')[0].strip()
        if dl(w, top) <= 2 and freq[w.lower()] <= 1 and top.replace(' ', '').replace('-', '').lower() != w.lower():
            hits.append((w, top))
    return [(where.get(w, '?'), w, top) for w, top in hits]

GTX_WORD = re.compile(r"[^\W\d_]+(?:'[^\W\d_]+)*")
GTX_INLINE = re.compile(r'</?(?:em|strong|span|a|i|b)\b[^>]*>')
GTX_DROP = re.compile(r'<(code|pre|math|style|script)\b.*?</\1>|<su[bp]>.*?</su[bp]>|<!--.*?-->|<[^>]*>', re.S)
GTX_PATH = re.compile(r'\S*[/@#_\\]\S*') # URLs, paths, handles, LaTeX; only after the tags are gone, or it eats 'word.</p>'
GLUE = re.compile(r"(.{3,}?)(uses|used|using|and|the|with|from|that|which)$")
CAMEL = re.compile(r"([A-Z]?[a-z]{3,})([A-Z][a-z]{3,})$")

def gtx_words(line):
    t = GTX_PATH.sub(' ', html.unescape(GTX_DROP.sub(' ', GTX_INLINE.sub('', line))))
    return GTX_WORD.findall(t.replace('\u2019', "'"))

def gtx_prose(lines):
    """Yield (line number, record URL, line) for the title & abstract lines of a GTX file; see GTX.hs for the fields."""
    field, url = None, ''
    for n, l in enumerate(lines, 1):
        if l == '---': field = -1; continue
        if field is None: continue
        field += 1
        if field == 0: url = l
        # skip tag-directories (generated from other entries' titles) & Wikipedia articles (correct proper nouns)
        elif (field == 1 or field >= 7) and not url.endswith('/index') and '.wikipedia.org/' not in url: yield n, url, l

def aspell_unknown(words):
    out = subprocess.run(['aspell', 'list', '--lang=en_US', '--encoding=utf-8', '--mode=none'], input='\n'.join(words),
                         capture_output=True, text=True).stdout
    return set(out.split('\n')) & set(words)

def gtx_typos(where, text):
    """Filter {word: URL} down to {word: (URL, suggestion)}: near misses & glued words, which are rare in TEXT (the file)."""
    unknown = sorted(w for w in aspell_unknown(where) if len(w) > 3)
    if not unknown: return {}
    out = subprocess.run(['aspell', '-a', '--lang=en_US', '--encoding=utf-8', '--mode=none'],
                         input='\n'.join('^' + w for w in unknown), capture_output=True, text=True).stdout
    top = {}
    for l in out.splitlines():
        if l.startswith('& ') and ':' in l: top[l.split()[1]] = l.split(':', 1)[1].split(',')[0].strip()
    splits = {w: m.groups() for w in unknown for m in [CAMEL.match(w) or GLUE.match(w)] if m}
    bad = aspell_unknown({p for s in splits.values() for p in s})
    lower = {s.lower() for s in top.values()}; ordinary = lower - aspell_unknown(lower)
    freq = word_freq(); hits = {}
    for w in unknown:
        s = None
        if w in splits and not bad & set(splits[w]): s = ' '.join(splits[w])
        # the suggestion must be an ordinary word: a name is no evidence of a typo ('tabac' → 'Tavac')
        elif w in top and (top[w].islower() if w.islower() else w.istitle() and len(w) > 6 and top[w].lower() in ordinary):
            if top[w].replace(' ', '').replace('-', '').lower() != w.lower() and dl(w, top[w]) <= (2 if len(w) > 6 else 1): s = top[w]
        if s and freq[w.lower()] <= 1 and text.count(w) <= 3: hits[w] = (where[w], s)
    return hits

def check_gtx(rev):
    """Added title/abstract lines in the staged (or REV's) versions of the tracked GTX files."""
    git = ['git', '-C', WIKI]; hits = {}
    for path in ('metadata/me.gtx', 'metadata/full.gtx', 'metadata/half.gtx'):
        diff = subprocess.run(git + (['show', '--format=', rev] if rev else ['diff', '--cached']) + ['--unified=0', '--', path],
                              capture_output=True, text=True, errors='replace').stdout
        added, removed, n = set(), set(), 0
        for l in diff.split('\n'):
            m = re.match(r'@@ -\S+ \+(\d+)', l)
            if m: n = int(m[1])
            elif l.startswith('+') and not l.startswith('+++ '): added.add(n); n += 1
            elif l.startswith('-') and not l.startswith('--- '): removed.update(gtx_words(l[1:]))
        if not added: continue
        text = subprocess.run(git + ['show', f'{rev or ""}:{path}'], capture_output=True, text=True, errors='replace').stdout
        where = {}
        for n, url, l in gtx_prose(text.split('\n')):
            if n in added:
                for w in gtx_words(l):
                    if w not in removed: where.setdefault(w, f'{path} {url}')
        hits.update(gtx_typos(where, text))
    return hits

def check_auto(everything=False):
    """Unknown words which have appeared in `auto.gtx` since the last check."""
    try: mtime = os.path.getmtime(AUTO)
    except OSError: return {}
    try: state = json.load(open(AUTO_SEEN))
    except (OSError, ValueError): state = None
    if state and state['mtime'] == mtime and not everything: return {}
    text = open(AUTO, encoding='utf-8', errors='replace').read()
    where = {}
    for _, url, l in gtx_prose(text.split('\n')):
        for w in gtx_words(l): where.setdefault(w, f'metadata/auto.gtx {url}')
    unknown = aspell_unknown(where)
    if everything: return gtx_typos({w: where[w] for w in unknown}, text)
    seen = set(state['seen']) if state else unknown
    hits = gtx_typos({w: where[w] for w in unknown - seen}, text)
    os.makedirs(os.path.dirname(AUTO_SEEN), exist_ok=True)
    with open(AUTO_SEEN + '.tmp', 'w') as f: json.dump({'mtime': mtime, 'seen': sorted(unknown | seen)}, f)
    os.replace(AUTO_SEEN + '.tmp', AUTO_SEEN)
    return hits

def report(hits):
    if not hits: return
    print('spellcheck (warning only; SPELL_OK=1 to skip): possible typos in new text:', file=sys.stderr)
    for place, w, top in hits: print(f'  {place}: {w} → {top}?', file=sys.stderr)

def main():
    if os.environ.get('SPELL_OK'): return
    rev = sys.argv[sys.argv.index('--rev') + 1] if '--rev' in sys.argv else None
    if '--auto-all' in sys.argv: gtx = check_auto(everything=True)
    else:
        report(check_markdown(rev))
        gtx = check_gtx(rev)
        if not rev: gtx.update(check_auto())
    report([(place, w, top) for w, (place, top) in sorted(gtx.items(), key=lambda x: (x[1][0], x[0]))])

if __name__ == '__main__':
    try: main()
    except Exception as e: print(f'spellcheck-staged: skipped ({e})', file=sys.stderr)
    sys.exit(0)
