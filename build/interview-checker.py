#!/usr/bin/env python3
# interview-checker.py: find `div.interview`s which `rewrite.js` cannot format.
# Author: Claude
# License: CC-0
#
# Usage: interview-checker.py FILE…   (compiled HTML pages/fragments, or `metadata/*.gtx`, which are checked by record & reported by line)
#
# An interview must be (see /style-guide, "Interview"):
#
#     <div class="interview"> <ul> <li><p><strong>Speaker</strong>: text</p> …</li> … </ul> <hr> <ul>…</ul> </div>
#
# ie. only lists, separated by rulers between topics (compiled as `<div class="horizontal-rule-nth-1"><hr></div>`), where every item starts with a bold speaker name (which may be a link) & a colon.
# If it does not start with a list, `rewrite.js` only logs "Malformed interview!" in the browser console, & leaves it as plain text;
# if an item has no <strong>, it throws an exception. Neither is visible to whoever wrote it: 23 annotations & 3 pages were broken this way by 2026-12.
import re, sys
from html.parser import HTMLParser

VOID = set('area base br col embed hr img input link meta source track wbr'.split())
WRAPPERS = {'a', 'em', 'span', 'p'} # may be around the speaker's <strong>

class Node:
    def __init__(self, tag, classes, line):
        self.tag, self.classes, self.line, self.children = tag, classes, line, [] # children: Nodes & strings
    def elements(self): return [c for c in self.children if isinstance(c, Node)]
    def text(self): return ''.join(c if isinstance(c, str) else c.text() for c in self.children)

class Tree(HTMLParser):
    def __init__(self):
        super().__init__() # decodes character references
        self.root = Node('', set(), 0); self.open = [self.root]; self.interviews = []
    def handle_starttag(self, tag, attrs):
        node = Node(tag, set((dict(attrs).get('class') or '').split()), self.getpos()[0])
        self.open[-1].children.append(node)
        if tag == 'div' and 'interview' in node.classes: self.interviews.append(node)
        if tag not in VOID: self.open.append(node)
    def handle_startendtag(self, tag, attrs):
        self.handle_starttag(tag, attrs)
        if tag not in VOID: self.open.pop()
    def handle_endtag(self, tag):
        for i in range(len(self.open) - 1, 0, -1):
            if self.open[i].tag == tag:
                del self.open[i:]
                break
    def handle_data(self, data): self.open[-1].children.append(data)

def speaker(item):
    """The start of a list item must be: any wrappers, <strong>Name</strong>, any closing wrappers, a colon. Return the problem, or None."""
    node, path = item, []
    while True:
        content = [c for c in node.children if not (isinstance(c, str) and not c.strip())]
        if not content or isinstance(content[0], str): return 'does not start with a bold speaker name'
        path.append((node, content[0])); node = content[0]
        if node.tag == 'strong': break
        if node.tag not in WRAPPERS: return f'starts with <{node.tag}>, not a bold speaker name'
    if not node.text().strip(): return 'empty speaker name'
    for parent, child in reversed(path): # what directly follows the name, possibly outside its wrappers?
        after = ''.join(c if isinstance(c, str) else c.text() for c in parent.children[parent.children.index(child) + 1:])
        if after: return None if after.startswith(':') else 'no colon directly after the speaker name'
        if parent.tag in ('p', 'li'): break
    return 'no colon directly after the speaker name'

def problems(html):
    """Return [(line, message)]."""
    if 'interview' not in html: return []
    tree = Tree(); tree.feed(html); tree.close()
    found = []
    def check(node):
        children = [c for c in node.children if isinstance(c, Node) or c.strip()]
        if not children: found.append((node.line, 'empty interview'))
        for c in children:
            if isinstance(c, str): found.append((node.line, f'bare text: {c.strip()[:60]!r}'))
            elif c.tag == 'div' and 'collapse' in c.classes: check(c) # `div.interview > .collapse` is formatted too
            elif c.tag == 'ul':
                for item in c.elements():
                    problem = speaker(item)
                    if problem: found.append((item.line, f'utterance {problem}: {" ".join(item.text().split())[:60]!r}'))
            elif c.tag != 'hr' and not (c.tag == 'div' and [x.tag for x in c.elements()] == ['hr']): found.append((c.line, f'<{c.tag}> which is not in a list: {" ".join(c.text().split())[:60]!r}'))
    for interview in tree.interviews: check(interview)
    return found

def check(path):
    try:
        with open(path, encoding='utf-8') as f: text = f.read()
    except (FileNotFoundError, IsADirectoryError): return # not every Markdown file is compiled
    if not path.endswith('.gtx'):
        for line, message in problems(text): yield f'{path}:{line}: {message}'
        return
    start = 1
    for record in re.split(r'(?m)^---\n', text):
        lines = record.split('\n')
        for line, message in problems('\n'.join(lines[7:])): yield f'{path}:{start + 6 + line}: {lines[0]}: {message}'
        start += record.count('\n') + 1

if __name__ == '__main__':
    if len(sys.argv) < 2: sys.exit('usage: interview-checker.py FILE…')
    for path in sys.argv[1:]:
        for problem in check(path): print(problem)
