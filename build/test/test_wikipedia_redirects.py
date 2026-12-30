#!/usr/bin/env python3
"""Tests of `wikipedia_redirects.py` (no network)."""
from pathlib import Path
import sys
import unittest
from unittest import mock
import urllib.parse

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))
import wikipedia_redirects as wp


class WikipediaRedirectsTest(unittest.TestCase):
    def test_title(self):
        for url, expected in (('https://en.wikipedia.org/wiki/Rao%E2%80%93Kupper_model#x', 'Rao–Kupper model'), ('Where%27s_Wally%3F', "Where's Wally?"),
                              ('https://en.wikipedia.org/wiki/Special:RecentChanges?limit=70', 'Special:RecentChanges'), ("https://en.wikipedia.org/wiki/Where's_Wally?", "Where's Wally?")):
            with self.subTest(url): self.assertEqual(wp.title(url), expected)

    def test_missing(self):
        reply = {'query': {'normalized': [{'from': 'gone', 'to': 'Gone'}], 'redirects': [{'from': 'Old', 'to': 'Lost'}, {'from': 'A', 'to': 'B'}],
                           'pages': [{'title': 'Gone', 'missing': True}, {'title': 'Lost', 'missing': True}, {'title': 'B'},
                                     {'title': 'File:Commons.jpg', 'missing': True, 'known': True}, {'title': 'Special:Random', 'special': True}]}}
        with mock.patch.object(wp, 'api', lambda *a, **k: reply):
            self.assertEqual(wp.missing(['gone', 'Old', 'A', 'File:Commons.jpg', 'Special:Random', '']), {'gone', 'Old'})

    def test_wikitext(self):
        self.assertEqual(wp.wikitext('X', 'Y', []), '#REDIRECT [[Y]]')
        self.assertEqual(wp.wikitext('X', 'Y#Z', ['R with possibilities']), '#REDIRECT [[Y#Z]]\n\n{{Redirect category shell|\n{{R with possibilities}}\n{{R to section}}\n}}')
        self.assertIn('{{R from other capitalisation}}', wp.wikitext('Long peace', 'Long Peace', []))

    def test_edit_url(self):
        q = urllib.parse.parse_qs(urllib.parse.urlsplit(wp.edit_url('A & B', 'C#D', [])).query)
        self.assertEqual((q['title'], q['preloadparams[]']), (['A & B'], [wp.wikitext('A & B', 'C#D', [])]))


if __name__ == '__main__': unittest.main()
