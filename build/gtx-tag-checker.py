#!/usr/bin/env python3
# Lint GTX annotation titles & abstracts for malformed HTML, of any kind rather than a list of previously-seen typos:
#  - unknown elements ('<cdoe>', '</dov>', '</sup.>'); if a legitimate element is reported, add it to `KNOWN`
#  - elements which are never closed, or closed without having been opened
#  - block elements inside a <p> (which browsers & Tidy treat as silently ending the <p>)
#  - HTML comments inside an attribute
#  - markup (an element opened & closed) inside an `alt` attribute (plain text, where a lone '<' is fine; link `title`s may hold markup, which is stripped later; Tidy calls it a 'suspected missing quote mark')
#  - <em> nested in <em> (no CSS toggles it back to roman, so the inner emphasis is invisible)
#  - a named or numeric character reference without its ';' (eg. '&quot</a>;', left by a rewrite which moved the ';')
# Unlike `tidy`, this reads the GTX source, so it reports the line to fix, and needs no site build.
# The key-value field is skipped: its values may hold literal '<https://…>'.
# Usage: gtx-tag-checker.py metadata/*.gtx
import re, sys

VOID = set('area base br col embed hr img input link meta param source track wbr'.split())
KNOWN = VOID | set('''a abbr audio b bdi bdo blockquote button caption cite code colgroup dd del details dfn div dl dt em figcaption
    figure footer h1 h2 h3 h4 h5 h6 header i iframe ins kbd label li mark math noscript ol p picture pre q rp rt ruby s samp section
    small span strong style sub summary sup table tbody td tfoot th thead time tr u ul var video
    annotation menclose mfrac mi mn mo mover mpadded mphantom mroot mrow mspace msqrt mstyle msub msubsup msup mtable mtd mtext
    mtr munder munderover semantics svg circle defs g line path polygon rect text use'''.split())
NOT_IN_P = set('blockquote div dl figure h1 h2 h3 h4 h5 h6 hr ol p pre section table ul'.split())
TAG = re.compile(r'''<!--.*?-->|<(?P<close>/?)(?P<name>[a-zA-Z][\w:.-]*)(?P<attrs>(?:"[^"]*"|'[^']*'|[^<>"'])*?)(?P<self>/?)>''', re.S)

# a few common entity names, & numeric references, directly followed by something which cannot continue them (so not 'AT&T' or '&oldid='):
UNTERMINATED = re.compile(r'&(?:quot|amp|lt|gt|apos|nbsp|mdash|ndash|hellip|rsquo|lsquo|rdquo|ldquo|#[0-9]+|#x[0-9a-fA-F]+)(?=[^;0-9a-zA-Z]|$)')

def problems(html):
    """Yield (offset, message) for each problem."""
    stack, found = [], []
    for m in TAG.finditer(html):
        if not m['name']: continue
        name, at = m['name'].lower(), m.start()
        if name not in KNOWN:
            found.append((at, f'unknown element {m[0][:40]}'))
            continue
        if m['attrs'] and re.search(r'''=\s*"[^"]*<!--''', m['attrs']): found.append((at, f'HTML comment inside an attribute of <{name}>'))
        elif m['attrs'] and re.search(r'''\balt\s*=\s*"[^"]*<([a-zA-Z][\w-]*)\b[^"]*</\1>''', m['attrs']): found.append((at, f'markup inside an alt attribute of <{name}>'))
        if name == 'em' and not m['close'] and any(open_name == 'em' for open_name, _ in stack): found.append((at, '<em> nested inside <em>'))
        if m['close']:
            if name not in (open_name for open_name, _ in stack):
                found.append((at, f'</{name}> was never opened'))
                continue
            while stack[-1][0] != name: found.append((stack[-1][1], f'<{stack.pop()[0]}> is never closed'))
            stack.pop()
        elif name not in VOID and not m['self'] or name == 'hr':
            if name in NOT_IN_P and any(open_name == 'p' for open_name, _ in stack): found.append((at, f'<{name}> inside a <p>'))
            if name not in VOID: stack.append((name, at))
    found += [(at, f'<{name}> is never closed') for name, at in stack]
    found += [(m.start(), f'character reference {m[0]!r} lacks its ";"') for m in UNTERMINATED.finditer(html)]
    return sorted(found)

def records(text):
    """Yield (line number of the record's URL, its lines)."""
    lines = text.split('\n'); start = None
    for i, line in enumerate(lines + ['---']):
        if line == '---':
            if start is not None and i > start: yield start + 1, lines[start:i]
            start = i + 1

def main(files):
    for f in files:
        with open(f, encoding='utf-8') as h: text = h.read()
        for number, record in records(text):
            for field_line, html in ((number + 1, '\n'.join(record[1:2])), (number + 7, '\n'.join(record[7:]))):
                found = problems(html)
                for at, message in found[:3]: # later problems are usually knock-on effects of the first
                    context = html[max(0, at-50):at+70].replace('\n', ' ')
                    print(f'{f}:{field_line + html.count(chr(10), 0, at)}: {record[0]}: {message}: …{context}…')

if __name__ == '__main__': main(sys.argv[1:])
