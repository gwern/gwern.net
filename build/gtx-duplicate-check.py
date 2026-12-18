#!/usr/bin/env python3
# gtx-duplicate-check.py: before a PDF is uploaded, check whether the same document is already annotated.
# Usage: gtx-duplicate-check.py FILE.pdf [/doc/target/path.pdf]
# Reads the PDF's Title & DOI (exiftool) and looks for another GTX entry with the same DOI or the same normalized
# title, whether that entry is a hosted /doc/ file under a different name (eg. '2005-knopnik.pdf' vs '2005-knopik.pdf',
# a preprint vs the published version) or an external URL which the hosted copy would supersede.
# Exit status: 0 = no match (or nothing to check); 3 = possible duplicate(s), printed one per line; 2 = usage/tool error.
# Why this exists: filename collisions catch only exact-name duplicates, & `crossref`'s title lookup is advisory output
# which scrolls past or is discarded in batch uploads. In 2026-12, a batch of 182 uploads included 5 files already hosted
# under other names & 10 already annotated as external links.
import html, json, os, re, subprocess, sys

def norm(s): return re.sub(r'[^a-z0-9]', '', html.unescape(re.sub(r'<[^>]+>', '', s)).lower())

def main():
    if len(sys.argv) < 2: print(__doc__ or 'usage: gtx-duplicate-check.py FILE.pdf [/doc/target]', file=sys.stderr); return 2
    path = sys.argv[1]; target = sys.argv[2] if len(sys.argv) > 2 else ''
    try:
        meta = json.loads(subprocess.run(['exiftool', '-j', '-Title', '-DOI', path], capture_output=True, text=True, check=True).stdout)[0]
    except Exception as e:
        print(f'gtx-duplicate-check: could not read metadata of {path}: {e}', file=sys.stderr); return 2
    title = norm(str(meta.get('Title', ''))); doi = str(meta.get('DOI', '')).strip().lower()
    if len(title) <= 20: title = '' # too short/generic to match on ('Introduction', 'Editorial')
    if not title and not doi:
        print(f'gtx-duplicate-check: {path} has neither a usable Title nor a DOI; cannot check for duplicates.', file=sys.stderr); return 0
    wiki = os.path.expanduser('~/wiki/metadata/'); hits = []
    for gtx in ('full.gtx', 'half.gtx', 'auto.gtx', 'me.gtx'):
        try: lines = open(wiki + gtx, encoding='utf-8', errors='replace').read().split('\n')
        except OSError: continue
        for s in [0] + [i + 1 for i, l in enumerate(lines) if l == '---']:
            if s + 5 >= len(lines) or not lines[s] or lines[s] == target: continue
            why = []
            if doi and doi in lines[s + 5].lower(): why.append('DOI')
            if title and norm(lines[s + 1]) == title: why.append('title')
            if why: hits.append(f'{lines[s]}\t({" & ".join(why)}; {gtx}): {lines[s + 1][:100]}')
    for h in hits: print(h)
    return 3 if hits else 0

if __name__ == '__main__': sys.exit(main())
