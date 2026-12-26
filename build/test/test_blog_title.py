#!/usr/bin/env python3
"""Quiet regression for real Blog.generateBlogLink HTML and Markdown output.

Requires GHC and the site's build dependencies. --verbose shows unittest output.
"""
from html import unescape
from html.parser import HTMLParser
import io
import json
from pathlib import Path
import subprocess
import sys
import unittest

ROOT = Path(__file__).resolve().parents[2]
# With the compiled fixture's path as 1st argument (a link of that name to `cabal list-bin test:tests`), run that; otherwise
# interpret build/test/BlogTitleFixture.hs, which needs no build but takes far longer.
FIXTURE = (str(Path(sys.argv.pop(1)).resolve())
           if len(sys.argv) > 1 and not sys.argv[1].startswith('-') else None)
VOID = {'area', 'base', 'br', 'col', 'embed', 'hr', 'img', 'input', 'link',
        'meta', 'param', 'source', 'track', 'wbr'}


class Fragment(HTMLParser):
    def __init__(self, source):
        super().__init__(convert_charrefs=True)
        self.stack = []
        self.errors = []
        self.tags = []
        self.text = []
        self.in_link = 0
        self.label = []
        self.feed(source)
        self.close()
        if self.stack:
            self.errors.append(f'unclosed elements: {self.stack}')

    def handle_starttag(self, tag, attrs):
        self.tags.append((tag, attrs))
        if tag == 'a':
            if self.in_link:
                self.errors.append('nested anchor')
            self.in_link += 1
        if tag not in VOID:
            self.stack.append(tag)

    def handle_startendtag(self, tag, attrs):
        self.handle_starttag(tag, attrs)
        if tag not in VOID:
            self.handle_endtag(tag)

    def handle_endtag(self, tag):
        if tag in VOID or not self.stack or self.stack[-1] != tag:
            self.errors.append(f'unexpected </{tag}> in {self.stack}')
        else:
            self.stack.pop()
        if tag == 'a':
            self.in_link -= 1

    def handle_data(self, text):
        self.text.append(text)
        if self.in_link:
            self.label.append(text)


def old_cutoff(text):
    if len(text) <= 70:
        return text
    prefix = text[:67]
    split = prefix.rfind(' ')
    return (prefix if split < 0 else prefix[:split]) + '…'


class BlogTitleTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        command = [FIXTURE] if FIXTURE else [
            'ghc', '-ignore-dot-ghci', '-v0', '-package', 'random', '-Wall', '-Werror',
            '-i' + str(ROOT / 'build'), str(ROOT / 'build/test/BlogTitleFixture.hs'), '-e', 'main']
        result = subprocess.run(command, cwd=ROOT, text=True, capture_output=True)
        if result.stderr:
            sys.stderr.write(result.stderr)
        if result.returncode:
            raise RuntimeError(f'Blog title fixture failed ({result.returncode}): {result.stdout}')
        cls.rows = {row[0]: row[1:] for row in json.loads(result.stdout)}

    def test_actual_producer_and_markdown_roundtrip_are_balanced(self):
        for name, (original, labels, direct, published) in self.rows.items():
            with self.subTest(name=name):
                self.assertEqual(len(labels), 1)
                for output in (direct, published):
                    parsed = Fragment(output)
                    self.assertFalse(parsed.errors, (name, output, parsed.errors))
                    links = [dict(attrs) for tag, attrs in parsed.tags if tag == 'a']
                    self.assertEqual(len(links), 1)
                    self.assertEqual(links[0]['href'], '/blog/2026/example')
                    self.assertEqual(links[0]['id'], '2026-12-07')
                    self.assertEqual(links[0]['data-include-selector-not'], '#return-to-blog-index-link')
                    literal = name in {'short-angle-url', 'long-angle-url', 'unfinished-markup'}
                    visible = original if literal else ''.join(Fragment(original).text)
                    self.assertEqual(''.join(parsed.label), old_cutoff(visible))

    def test_short_titles_preserve_original_html_bytes(self):
        for name in ['short-plain', 'exact-limit', 'short-rich', 'long-attribute', 'comment']:
            with self.subTest(name=name):
                original, labels, *_ = self.rows[name]
                self.assertEqual(labels, [original])

    def test_ordinary_title_behavior_and_boundary_are_unchanged(self):
        for name in ['short-plain', 'long-plain', 'exact-limit', 'over-limit']:
            with self.subTest(name=name):
                original, labels, *_ = self.rows[name]
                self.assertEqual(labels, [old_cutoff(original)])

    def test_entities_remain_literal_text_and_decode_once(self):
        for name in ['entity-boundary', 'escaped-markup']:
            with self.subTest(name=name):
                original, labels, *_ = self.rows[name]
                self.assertEqual(unescape(labels[0]), old_cutoff(unescape(original)))
                self.assertFalse(Fragment(labels[0]).tags)

    def test_rich_wrappers_and_attribute_values_survive_truncation(self):
        for name, expected in [('nested-rich', ['em', 'span', 'sup']),
                               ('unknown-inline', ['abbr']), ('mixed-case', ['em']),
                               ('voids', ['em', 'br', 'wbr', 'img']),
                               ('mixed-voids', ['em', 'br', 'wbr', 'img']),
                               ('custom-element', ['not-html'])]:
            with self.subTest(name=name):
                original, labels, *_ = self.rows[name]
                original_tags = Fragment(original).tags
                actual_tags = Fragment(labels[0]).tags
                self.assertEqual([tag for tag, _ in actual_tags], expected)
                self.assertEqual(actual_tags, original_tags)

    def test_title_anchor_is_unwrapped_but_its_formatting_remains(self):
        for name in ['long-link', 'long-link-text']:
            with self.subTest(name=name):
                _, labels, *_ = self.rows[name]
                self.assertEqual([tag for tag, _ in Fragment(labels[0]).tags], ['em'])


if __name__ == '__main__':
    if '--verbose' in sys.argv:
        sys.argv.remove('--verbose')
        unittest.main(verbosity=2)
    else:
        output = io.StringIO()
        result = unittest.main(testRunner=unittest.TextTestRunner(stream=output), exit=False).result
        if not result.wasSuccessful():
            sys.stderr.write(output.getvalue())
            sys.exit(1)
