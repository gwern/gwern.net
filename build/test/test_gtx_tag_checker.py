#!/usr/bin/env python3
"""Tests of `gtx-tag-checker.py`, on typos which have occurred in the GTX databases & on valid markup."""
import importlib.util
from pathlib import Path
import unittest

spec = importlib.util.spec_from_file_location('gtx_tag_checker', Path(__file__).resolve().parent.parent / 'gtx-tag-checker.py')
checker = importlib.util.module_from_spec(spec); spec.loader.exec_module(checker)


class GTXTagCheckerTest(unittest.TestCase):
    def test_malformed(self):
        for html in ['<p>the <cdoe>sort</code> tool</p>', '<div><p>x</p></dov>', '<p>CO<sub>2</sup.></p>', 'Design Graveyard § srcset</code>',
                     'Radiance: A Novel § 75</sup>', '<ul><li><p>One<ul><li><p>Two</p></li></ul></li></ul>', '<p>one<p>two</p>', '<p>[See also foo]',
                     '<p><a href="/x">SAM2<a></p>', '<figure><img src="/x.jpg"><figcaption><p>y</p></figure>', '<p>x</p></p>', '<p><hr /></p>',
                     '<figure><img src="/x.jpg" title="Logo. <!-- NOTE: see /y.png -->"></figure>',
                     '<figure><img src="/x.jpg" alt="Figure 2: editing of <em>PCSK9</em>"></figure>', '<p><em>see <a href="/x"><em>Title</em></a></em></p>',
                     '<p>tweet @ &quot;2025-02-13&quot</p>', '<p>&#8212 dash</p>']:
            with self.subTest(html): self.assertTrue(checker.problems(html))

    def test_valid(self):
        for html in ['', 'Plain &amp; simple: 1 &lt; 2', '<p>a<br>b<br />c <img src="/x.jpg" alt="if a<b> then c > d"></p>', '<p><em>a <strong>b</strong></em></p>',
                     '<ul><li><p>One</p><ul><li>Two</li></ul></li></ul>', '<p>x</p><!-- <p>commented <dov> --><hr><p>y</p>',
                     '<table><tbody><tr><td><p>1</p></td></tr></tbody></table>', '<P>upper</p>',
                     '<p>AT&T, P&G, ?a=1&oldid=2 &amp; &#8212; &#x2014;</p>', '<p><em>a</em> <em>b</em></p>']:
            with self.subTest(html): self.assertEqual(checker.problems(html), [])

    def test_key_value_field_is_skipped_and_line_numbers(self):
        text = '---\n/a\nTitle\n\n\n\n[("caption","see <https://example.com>")]\ntag\n<p>ok</p>\n<p>bad\n---\n/b\nT</em>\n\n\n\n\n\n'
        found = [(n, r[0], [m for _, m in checker.problems('\n'.join(r[7:]))]) for n, r in checker.records(text)]
        self.assertEqual(found[0], (2, '/a', ['<p> is never closed']))
        self.assertEqual(found[1][:2], (12, '/b'))


if __name__ == '__main__': unittest.main()
