#!/usr/bin/env python3
# nested-class-checker.py: find an element nested in another of the same class, for classes where that is meaningless.
# Author: Claude
# License: CC-0
#
# Usage: nested-class-checker.py FILE…   (compiled HTML pages/fragments, or `metadata/*.gtx`, which are checked by record & reported by line)
#
# `<div class="editorial">…<div class="editorial">` marks a note inside a note, & is always a mistake: usually an editing script
# which wrapped something without looking at its ancestors. (In 2026-12, one such run doubled 210 `div.editorial`s in the GTX databases.)
# It is not harmless: the CSS applies twice (indents, borders, reduced font size), and the JS transforms the inner element twice.
# The element does not matter: `div.editorial span.editorial` is as redundant as `div.editorial div.editorial`.
#
# `NOT_NESTED` is drawn from `html_classes_whitelist` in `sync.sh`: when adding a class there, add it here too unless it can nest.
# A heading may repeat the classes of its own `<section>`: Pandoc copies `# Foo {.mobile-not}` onto both.
# Deliberately omitted: `.backlinks`/`.similars`/`.link-bibliography` (the annotation template puts the class on both the wrapper & its link), `.collapse` (nested collapses are routine), `.include*`, `.heading`/`.level*`, `.sourceCode` & the syntax highlighting & MathJax classes.
import re, sys
from collections import Counter
from html.parser import HTMLParser

NOT_NESTED = set('''
    abstract abstract-small abstract-tag-directory admonition admonition-title aux-links aux-links-append see-also-append
    backlinks-append similars-append link-bibliography-append link-bibliography-context
    author full-authors-list date cite cite-author cite-author-plural cite-date cite-joiner
    book-review-meta book-review-review book-review-author book-review-date book-review-rating book-review-title
    editorial epigraph interview margin-note poem poem-html triptych columns quote-of-the-day page-description-annotation
    date-range years-since inflation-adjusted filesize fraction separator-inline
    logotype-tex logotype-latex smallcaps smallcaps-not
    float-left float-right full-width text-center text-right table-small
    desktop-not mobile-not reader-mode-not print-mode-not
    TOC footnotes markdownBody
'''.split())
VOID = set('area base br col embed hr img input link meta source track wbr'.split())

class Nesting(HTMLParser):
    def __init__(self):
        super().__init__(convert_charrefs=False)
        self.open, self.found = [], []
    def handle_starttag(self, tag, attrs):
        classes = NOT_NESTED.intersection((dict(attrs).get('class') or '').split())
        section = self.open[-1] if re.fullmatch('h[1-6]', tag) and self.open and self.open[-1][0] == 'section' else None
        for c in sorted(classes - (section[1] if section else set())):
            outer = next((name for name, cs in reversed(self.open) if c in cs), None)
            if outer: self.found.append((self.getpos()[0], f'{tag}.{c} inside {outer}.{c}'))
        if tag not in VOID: self.open.append((tag, classes))
    def handle_startendtag(self, tag, attrs): pass # '<path />' etc
    def handle_endtag(self, tag):
        for i in range(len(self.open) - 1, -1, -1):
            if self.open[i][0] == tag:
                del self.open[i:]
                break

CLASS = re.compile(r'''\bclass\s*=\s*(?:"([^"]*)"|'([^']*)'|([^\s"'>]+))''')

def nested(html):
    """Return [(line, message)]."""
    # most annotations use no class twice, so skip the slow parse:
    counts = Counter(c for m in CLASS.finditer(html) for c in (m[1] or m[2] or m[3] or '').split())
    if not any(n > 1 and c in NOT_NESTED for c, n in counts.items()): return []
    p = Nesting(); p.feed(html); p.close()
    return p.found

def check(path):
    try:
        with open(path, encoding='utf-8') as f: text = f.read()
    except (FileNotFoundError, IsADirectoryError): return # not every Markdown file is compiled
    if not path.endswith('.gtx'):
        for line, message in nested(text): yield f'{path}:{line}: {message}'
        return
    start = 1
    for record in re.split(r'(?m)^---\n', text):
        lines = record.split('\n')
        for line, message in nested('\n'.join(lines[7:])): yield f'{path}:{start + 6 + line}: {lines[0]}: {message}'
        start += record.count('\n') + 1

if __name__ == '__main__':
    if len(sys.argv) < 2: sys.exit('usage: nested-class-checker.py FILE…')
    for path in sys.argv[1:]:
        for problem in check(path): print(problem)
