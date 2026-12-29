#!/usr/bin/env python3
# -*- coding: utf-8 -*-

# duplicate-id-checker.py: lint Markdown pages for an explicit ID written more than once on a page
# Author: Gwern Branwen
# Date: 2026-12-20
# License: CC-0
#
# Usage: $ duplicate-id-checker.py foo.md bar.md
#
# An ID assigned by hand, as a Pandoc attribute (`[Foo](/bar){#foo-2}`) or raw HTML (`<span id="foo">`), must be unique
# on its page, or else the page is invalid HTML & anchor links to it are ambiguous. The usual cause is copy-paste,
# or numbering a repeated link by hand (see <https://gwern.net/style-guide-gwerndown#link-ids>) and reusing a number.
# The full check is the HTML validation pass late in `sync.sh` ("anchor already defined"), which also sees
# auto-generated IDs but needs the whole site compiled; this lint catches the hand-written subset from the source in seconds.
#
# Prints `FILE: #ID ×N` for each duplicated ID; silent on success. Code blocks & inline code (ie. examples) are ignored.

import collections
import re
import sys

FENCED = re.compile(r'(?ms)^[ \t>]*(```|~~~).*?^[ \t>]*\1[^\n]*$')
INLINE = re.compile(r'`[^`\n]+`')
ATTRIBUTE = re.compile(r'\{[^{}\n]*?(?<=[{ ])#([\w][\w\-.:]*)[^{}\n]*\}')
HTML = re.compile(r'<[a-z][a-z0-9]*\b[^>]*?\bid="([^"]+)"')

def duplicates(text):
    text = INLINE.sub('', FENCED.sub('', text))
    counts = collections.Counter(ATTRIBUTE.findall(text) + HTML.findall(text))
    return sorted((i, n) for i, n in counts.items() if n > 1)

for path in sys.argv[1:]:
    try:
        with open(path, encoding='utf-8') as f:
            text = f.read()
    except (OSError, UnicodeDecodeError) as e:
        print(f"{path}: unreadable ({e})")
        continue
    for ident, n in duplicates(text):
        print(f"{path}: #{ident} ×{n}")
