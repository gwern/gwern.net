#!/usr/bin/env python3
# gtx-link-title-checker.py: audit a page's quoted link text against the canonical title the GTX databases hold for that URL (an audit, not a gate: a finding shows the 2 disagree, not which is wrong).
# Usage: gtx-link-title-checker.py [--content] FILE.md…   (from the wiki root, which must hold metadata/*.gtx)
#
# House style writes a citation as ["Title"](URL) with the title in quotes, so quoted link text claims to *be* what the work is
# called, while unquoted link text is the author's own description. That claim can be checked against the databases, which hold
# the canonical title for the same URL --- and it needs checking, because nothing else guards a title on a page. The GTX `title`
# field is easy to protect, since it is a whole line of a known record; link text is buried in prose, so a proofreading pass which
# silently "corrects" a title's grammar will not be stopped. This happened in the 2026-12 sitewide LLM proofread: an article was
# inserted into "A Population Based Study of Child Cohort" (Fareed & Afzal 2014), which is ungrammatical as published, & which
# /style-guide-writing#published-titles says must stand.
#
# Equality is the wrong test: ~36% of quoted citations legitimately differ, because a long title is abbreviated ("Acne Clubs" for
# "Acne Club: A New Way to Fight Acne"), or the quoted text is a line from the work rather than its title. What distinguishes
# damage is that it leaves the title *nearly* identical: an abbreviation drops a whole clause & a gloss shares almost no words,
# while a silent correction changes 1 article or preposition. So only a near-match which differs in function words is reported by
# default; `--content` adds the differences in a content word, where either side may be at fault (the databases have their own
# typos, eg. a record reading "psuedo"). Markdown emphasis & dashes are normalized, as is numeral style, since the MoS converts
# number words in a way a source's title does not follow.
#
# Exit status: 0 = no findings; 1 = findings, printed one per line; 2 = usage error.
import difflib, html, re, sys

# ["Title"](URL): curly or straight quotes, and the URL up to the first space (a Pandoc link title) or the closing paren
QUOTED = re.compile(r'\[[\u201c"]([^\]]{4,300}?)[\u201d"]\]\(([^) ]+)')
NUMBER = {'one': '1', 'two': '2', 'three': '3', 'four': '4', 'five': '5', 'six': '6', 'seven': '7', 'eight': '8', 'nine': '9',
          'ten': '10', 'twenty': '20', 'thirty': '30', 'forty': '40', 'fifty': '50', 'sixty': '60', 'hundred': '100'}
FUNCTION = {'a', 'an', 'the', 'of', 'to', 'in', 'on', 'for', 'and', 'or', 'is', 'are', 'was', 'were', 'be', 'been', 'with',
            'as', 'by', 'from', 'at', 'that', 'it', 'its', 'their'}

def normalize(t):
    t = re.sub(r'<[^>]+>', '', html.unescape(t))
    t = t.replace('---', '\u2014').replace('--', '\u2013') # Markdown dashes, before the dashes are folded together
    t = re.sub(r'[_*]{1,2}([^_*]+)[_*]{1,2}', r'\1', t)    # Markdown emphasis: _Bacopa monnieri_
    for a, b in [('\u2019', "'"), ('\u2018', "'"), ('\u201c', '"'), ('\u201d', '"'), ('\u2014', '-'), ('\u2013', '-')]:
        t = t.replace(a, b)
    t = re.sub(r'\s+', ' ', re.sub(r"[^\w\s']", ' ', t)).strip().lower()
    return ' '.join(NUMBER.get(w, w) for w in t.split())

def canonical_titles(paths=('metadata/auto.gtx', 'metadata/half.gtx', 'metadata/full.gtx', 'metadata/me.gtx')):
    """URL → title, reading least-curated first so that a more curated database wins."""
    titles = {}
    for path in paths:
        try:
            with open(path, encoding='utf-8') as f: body = f.read()
        except OSError: continue # auto.gtx is gitignored and may be absent
        for record in body.split('\n---\n'):
            lines = record.split('\n')
            if len(lines) > 1 and lines[0].strip() and lines[1].strip(): titles[lines[0].strip()] = lines[1].strip()
    return titles

def drift(text, title):
    """None, or (kind, description) where the link text is a near-match to the title rather than a deliberate rewording."""
    a, b = normalize(text), normalize(title)
    if a == b or not a or not b: return None
    ta, tb = a.split(), b.split()
    ops = [o for o in difflib.SequenceMatcher(None, ta, tb).get_opcodes() if o[0] != 'equal']
    changed = sum(max(i2 - i1, j2 - j1) for _, i1, i2, j1, j2 in ops)
    if changed > 2 or len(ta) < 4 or abs(len(ta) - len(tb)) > 1: return None # an abbreviation or a rewrite, not a drift
    if difflib.SequenceMatcher(None, a, b).ratio() < 0.90: return None
    words = set(sum([ta[i1:i2] + tb[j1:j2] for _, i1, i2, j1, j2 in ops], []))
    described = '; '.join(f"{op} {' '.join(ta[i1:i2])!r}/{' '.join(tb[j1:j2])!r}" for op, i1, i2, j1, j2 in ops)
    return ('function' if words <= FUNCTION else 'content', described)

def main():
    argv = [a for a in sys.argv[1:] if a != '--content']
    content = len(argv) != len(sys.argv) - 1
    if not argv: print('usage: gtx-link-title-checker.py [--content] FILE.md…', file=sys.stderr); return 2
    titles = canonical_titles()
    if not titles: print('no metadata/*.gtx found: run from the wiki root', file=sys.stderr); return 2
    found = False
    for path in argv:
        try:
            with open(path, encoding='utf-8') as f: lines = f.read().split('\n')
        except OSError as e: print(f'{path}: {e}', file=sys.stderr); found = True; continue
        for n, line in enumerate(lines, 1):
            for text, url in QUOTED.findall(line):
                title = titles.get(url)
                if not title or title.startswith('http'): continue # no record, or a record whose title is just its URL
                result = drift(text, title)
                if result and (content or result[0] == 'function'):
                    found = True
                    print(f'{path}:{n}: {url}: link text differs from the canonical title in a {result[0]} word ({result[1]}): '
                          f'{text!r} vs {title!r}')
    return 1 if found else 0

if __name__ == '__main__': sys.exit(main())
