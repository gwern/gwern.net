#!/usr/bin/env python3
# Lint GTX annotation titles & abstracts for quotation-mark problems in *text* (not attributes, code, or math):
#  - straight quotes (" or ') that should be curly (apostrophes between digits, eg. "2'500", are allowed);
#  - unbalanced curly double quotes (odd parity): a ” with no open quote, a “ while one is already open, or a quote
#    never closed. Quotes may span paragraphs, including the convention of re-opening “ at each continued paragraph.
# Nested quotes should use ‘’ inside “”.
# /doc/*/index entries (generated tag-directory tables of contents) are skipped.
# Usage: gtx-quote-checker.py metadata/me.gtx metadata/full.gtx metadata/half.gtx
import sys, re
from html.parser import HTMLParser

SKIP = {'code', 'pre', 'math', 'kbd', 'samp', 'script', 'style', 'svg'}
BLOCK = {'p', 'li', 'blockquote', 'figcaption', 'td', 'th', 'dd', 'dt', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6', 'div', 'br', 'hr', 'figure', 'ul', 'ol', 'table', 'tr'}

class Paras(HTMLParser):
    def __init__(self):
        super().__init__(convert_charrefs=True); self.paras = [[]]; self.skip = 0
    def handle_starttag(self, tag, attrs):
        if tag in SKIP: self.skip += 1
        if tag in BLOCK: self.paras.append([])
    def handle_startendtag(self, tag, attrs):
        if tag in BLOCK: self.paras.append([])
    def handle_endtag(self, tag):
        if tag in SKIP and self.skip: self.skip -= 1
        if tag in BLOCK: self.paras.append([])
    def handle_data(self, d):
        if not self.skip: self.paras[-1].append(d)
    def handle_comment(self, d): pass

def problems(html):
    p = Paras(); p.feed(html); p.close(); out = []
    paras = [para for chunks in p.paras for para in re.split(r'\n\s*\n', ''.join(chunks)) if para.strip()]
    depth = 0; opened_at = ''
    for para in paras:
        straight = [m.start() for m in re.finditer(r'"|(?<!\d)\'|\'(?!\d)', para)]
        if straight:
            i = straight[0]; out.append('straight quote: …' + para[max(0, i-60):i+60].replace('\n', ' ') + '…')
        for j, ch in enumerate(para):
            if ch == '“':
                if depth and para[:j].strip(' …[') == '': continue      # conventional re-opening quote at start of a continued paragraph
                if depth: out.append('“ while a quote is already open: …' + para[max(0, j-60):j+60].replace('\n', ' ') + '…')
                depth = 1; opened_at = para[max(0, j-20):j+60]
            elif ch == '”':
                if not depth: out.append('” with no open quote: …' + para[max(0, j-60):j+60].replace('\n', ' ') + '…')
                depth = 0
    if depth: out.append('quote never closed: …' + opened_at.replace('\n', ' ') + '…')
    return out

for path in sys.argv[1:]:
    for rec in open(path, encoding='utf-8').read().split('\n---\n'):
        lines = rec.lstrip('-\n').split('\n') if rec.startswith('---\n') else rec.split('\n')
        if len(lines) < 2: continue
        url = lines[0]
        if url.startswith('/doc/') and url.endswith('/index'): continue
        for field, html in [('title', lines[1]), ('abstract', '\n'.join(lines[7:]))]:
            for prob in problems(html):
                print(f'{path}: {url} [{field}]: {prob}')
