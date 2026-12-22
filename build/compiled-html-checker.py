#!/usr/bin/env python3
"""compiled-html-checker.py: find Markdown/HTML syntax errors which leaked into the prose of compiled pages.
Author: Claude
License: CC-0

Usage: compiled-html-checker.py FILE…

HTML comments, code, scripts & styles are skipped: they legitimately contain '**', '``', '[ [http://…' etc.
Prints 'FILE: …context⟦match⟧context…' for each hit; missing files are ignored (not every Markdown file is compiled)."""
import re
import sys

SKIP = re.compile(r'<!--.*?-->|<(pre|code|script|style)\b[^>]*>.*?</\1>|<link\b[^>]*>', re.S | re.I)
ERRORS = re.compile('|'.join([
    r'\]\(/image/', r'\]\(/images/', r'<p>\[\[', r' _</span><a ', r' _<a ', r'\{\.marginnote\}', r'(?m:^\[\])',
    '‘’', '``', r'href="\\%', r'\*\*', r'<a href="!W"', '[a-z]’S ', '<span id="#', ' abd ',
    '<p><span class="abstract-collapse-only">', r'\{=HTML\}', r'\{=html\}', ' 1_e_', '>><', '</>', r'\]\(!W “',
    r'\.- ', '<div class="cite', 'id="reader-mode-disable-when-here', '&gt; &gt;', r' \[https?://']))

def check(path):
    try:
        with open(path, encoding='utf-8') as f:
            html = f.read()
    except (FileNotFoundError, IsADirectoryError):
        return
    html = SKIP.sub('⬚', html) # a placeholder, so that the text on either side does not appear adjacent ('‘<code>x</code>’' → '‘’')
    for m in ERRORS.finditer(html):
        a, b = max(0, m.start() - 70), m.end() + 70
        print(f'{path}: …{html[a:m.start()]}⟦{m[0]}⟧{html[m.end():b]}…'.replace('\n', ' '))

if __name__ == '__main__':
    for path in sys.argv[1:]:
        check(path)
