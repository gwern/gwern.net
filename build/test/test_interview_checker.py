#!/usr/bin/env python3
"""Tests of `interview-checker.py`, mostly on forms which have occurred on the site."""
import importlib.util
from pathlib import Path
import tempfile
import unittest

spec = importlib.util.spec_from_file_location('interview_checker', Path(__file__).resolve().parent.parent / 'interview-checker.py')
checker = importlib.util.module_from_spec(spec); spec.loader.exec_module(checker)


def interview(*items):
    return '<div class="interview">\n<ul>\n' + '\n'.join(f'<li>{item}</li>' for item in items) + '\n</ul>\n</div>'


class InterviewCheckerTest(unittest.TestCase):
    def test_valid(self):
        for html in [interview('<strong>A</strong>: x', '<p><strong>B</strong>: y</p>\n<p>more</p><blockquote><p>z</p></blockquote>'),
                     interview('<p><strong><a href="/x">A B</a></strong>: x</p>', '<p>\n<a href="/x"><strong>C</strong></a>: y</p>', '<strong>D <span class="editorial">[?]</span></strong>: z'),
                     interview('<strong>A</strong>&#58; x', '<strong>B</strong>: <ul><li>not an utterance</li></ul>'),
                     '<div class="interview"><ul><li><strong>A</strong>: x</li></ul><hr><ul><li><strong>B</strong>: y</li></ul></div>',
                     '<div class="interview"><ul><li><strong>A</strong>: x</li></ul><div class="horizontal-rule-nth-1"><hr></div><ul><li><strong>B</strong>: y</li></ul></div>',
                     '<div class="interview"><div class="collapse"><ul><li><strong>A</strong>: x</li></ul></div></div>',
                     '<div class="editorial"><p>an interview</p></div>', '<!-- <div class="interview"><p>x</p></div> -->']:
            with self.subTest(html): self.assertEqual(checker.problems(html), [])

    def test_malformed(self):
        for html in ['<div class="interview"></div>', '<div class="interview">text</div>', '<div class="interview"><p><strong>A</strong>: x</p></div>',
                     '<div class="interview"><blockquote><ul><li><strong>A</strong>: x</li></ul></blockquote></div>',
                     '<div class="collapse interview"><ul><li><strong>A</strong>: x</li></ul><p>y</p></div>',
                     interview('no speaker'), interview('…<strong>A</strong>: x'), interview('<strong>A</strong> x: y'), interview('<strong>A:</strong> x'),
                     interview('<strong>A</strong> (critic): x'), interview('<strong></strong>: x'), interview('<em>A</em>: x'), interview('<strong>A</strong>')]:
            with self.subTest(html): self.assertEqual(len(checker.problems(html)), 1)

    def test_gtx_line_numbers(self):
        text = '---\n/a\nT\n\n\n\n\n\n<p>ok</p>\n---\n/b\nT\n\n\n\n\ntag\n<div class="interview">\n<p><strong>A</strong>: x</p>\n</div>\n'
        with tempfile.TemporaryDirectory() as d:
            path = Path(d, 'x.gtx'); path.write_text(text, encoding='utf-8')
            self.assertEqual(list(checker.check(str(path))), [f"{path}:19: /b: <p> which is not in a list: 'A: x'"])


if __name__ == '__main__': unittest.main()
