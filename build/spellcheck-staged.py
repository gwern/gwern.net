#!/usr/bin/env python3
# spellcheck-staged.py: warn-only spellcheck of *newly added* prose in staged Markdown changes.
# Author: gwern+Claude, 2026-12-12
#
# Called from the wiki's .git/hooks/pre-commit; NEVER blocks a commit (always exits 0).
# For the staged diff of *.md files (excluding doc/ and _site/): take added lines, drop words also present in removed lines
# (so edited/moved lines don't re-flag), strip code/links/attributes/HTML/URLs/LaTeX, run `aspell list` (en_US, Markdown mode,
# personal dictionary ~/.aspell.en.pws), and keep only 'near misses': aspell's first suggestion is within Damerau-Levenshtein
# distance 2 AND the word appears <=1 times in existing wiki prose (ie. a genuinely new token, not an established name).
# Replay over 200 past commits (2026-12-12): ~1 warning per 12 commits, ~1 real typo per 100 commits.
#
# Skip with SPELL_OK=1 git commit ...; usage outside git: spellcheck-staged.py [--rev COMMIT] to check a past commit.

import collections, json, os, re, subprocess, sys, time

WIKI = os.path.expanduser('~/wiki')
CACHE = os.path.expanduser('~/.cache/gwern-wiki-wordfreq.json')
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

def main():
    if os.environ.get('SPELL_OK'): return
    rev = sys.argv[sys.argv.index('--rev') + 1] if '--rev' in sys.argv else None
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
    if not add: return
    remwords = set(WORD.findall(clean('\n'.join(rem))))
    out = subprocess.run(['aspell', 'list', '--lang=en_US', '--mode=markdown'], input=clean('\n'.join(add)),
                         capture_output=True, text=True).stdout
    cands = sorted({w for w in out.split() if len(w) > 2 and w not in remwords})
    if not cands: return
    sug = subprocess.run(['aspell', '-a', '--lang=en_US', '--mode=none'], input='\n'.join('^' + w for w in cands),
                         capture_output=True, text=True).stdout
    freq = word_freq(); hits = []
    for l in sug.splitlines():
        if not l.startswith('&'): continue
        head, s = l.split(':', 1); w = head.split()[1]; top = s.split(',')[0].strip()
        if dl(w, top) <= 2 and freq[w.lower()] <= 1 and top.replace(' ', '').replace('-', '').lower() != w.lower():
            hits.append((w, top))
    if hits:
        print('spellcheck (warning only; SPELL_OK=1 to skip): possible typos in new text:', file=sys.stderr)
        for w, top in hits: print(f'  {where.get(w, "?")}: {w} → {top}?', file=sys.stderr)

if __name__ == '__main__':
    try: main()
    except Exception as e: print(f'spellcheck-staged: skipped ({e})', file=sys.stderr)
    sys.exit(0)
