#!/usr/bin/env python3
"""Tests of the parsing & squatter detection of `canonical-checker.py` (no network)."""
import importlib.util, os, unittest

PATH = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'canonical-checker.py')
spec = importlib.util.spec_from_file_location('canonical_checker', PATH)
cc = importlib.util.module_from_spec(spec)
spec.loader.exec_module(cc)


class Canonical(unittest.TestCase):
    def test_quoting_styles(self):
        for link in ('<link rel=canonical href=https://a.com/x>', '<link rel="canonical" href="https://a.com/x">', "<link href='https://a.com/x' rel='canonical'/>"):
            self.assertEqual(cc.canonical(link), 'https://a.com/x')

    def test_first_wins_and_empty(self):
        self.assertEqual(cc.canonical('<link rel=canonical href=https://a.com/><iframe srcdoc="<link rel=canonical href=https://b.com/>">'), 'https://a.com/')
        self.assertIsNone(cc.canonical('<link rel=canonical class=sf-hidden>'))

    def test_squatted(self):
        old = '<title>The Copenhagen Interpretation of Ethics</title><p>Uber'
        self.assertIn('casinos', cc.squatted(old, '<title>Best Sweeps</title><p>Compare casinos'))
        self.assertIsNone(cc.squatted(old, '<title>Copenhagen Ethics</title><p>casinos'))          # same page
        self.assertIsNone(cc.squatted(old, '<title>Just a moment...</title><p>Checking'))          # bot wall
        self.assertIsNone(cc.squatted(old + ' casinos', '<title>New</title><p>casinos'))           # the snapshot's own topic
        self.assertIsNone(cc.squatted(old, '<title>New</title><script>"casinos"</script><p>Hi'))   # not visible


if __name__ == '__main__': unittest.main()
