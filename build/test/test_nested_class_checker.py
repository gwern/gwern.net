#!/usr/bin/env python3
"""Tests of `nested-class-checker.py`."""
import importlib.util
from pathlib import Path
import re
import tempfile
import unittest

BUILD = Path(__file__).resolve().parent.parent
spec = importlib.util.spec_from_file_location('nested_class_checker', BUILD / 'nested-class-checker.py')
checker = importlib.util.module_from_spec(spec); spec.loader.exec_module(checker)


class NestedClassCheckerTest(unittest.TestCase):
    def test_nested(self):
        for html in ['<div class="editorial">\n<div class="editorial"><p>[x]</p></div></div>', '<div class="editorial"><p>a <span class="editorial">[b]</span></p></div>',
                     '<div class="interview"><ul><li><div class="collapse interview">x</div></li></ul></div>', '<span class="date-range" title="2012–2013"><span class="date-range">2012–2013</span></span>',
                     '<div class="editorial"><img src="/a.jpg"><br><p>unclosed<div class=\'float-left editorial\'>x</div></div>',
                     '<section class="editorial"><h1>X</h1><section><h2 class="editorial">Y</h2></section></section>']:
            with self.subTest(html): self.assertEqual(len(checker.nested(html)), 1)

    def test_valid(self):
        for html in ['<div class="editorial">a</div><div class="editorial">b</div>', '<div class="collapse"><div class="collapse">x</div></div>',
                     '<div class="editorial"><div class="interview">x</div></div>', '<figure class="width-full"><video class="width-full"></video></figure>',
                     '<div class="editorial"><a title="<span class=editorial>[x]</span>" href="/x">y</a></div>', '<!-- <div class="editorial"> --><div class="editorial">x</div>',
                     '<span class="backlinks"><a class="backlinks" href="/x">b</a></span>',
                     '<section class="level1 mobile-not"><h1 class="mobile-not"><a href="#x">X</a></h1></section>']:
            with self.subTest(html): self.assertEqual(checker.nested(html), [])

    def test_gtx_line_numbers(self):
        text = '---\n/a\nT\n\n\n\n\n\n<p>ok</p>\n---\n/b\nT\n\n\n\n\ntag\n<div class="editorial">\n<div class="editorial">x</div>\n</div>\n'
        with tempfile.TemporaryDirectory() as d:
            path = Path(d, 'x.gtx'); path.write_text(text, encoding='utf-8')
            self.assertEqual(list(checker.check(str(path))), [f'{path}:19: /b: div.editorial inside div.editorial'])

    def test_classes_are_whitelisted(self):
        self.assertEqual({c for c in checker.NOT_NESTED if f'"{c}"' not in (BUILD / 'sync.sh').read_text(encoding='utf-8')}, set())


if __name__ == '__main__': unittest.main()
