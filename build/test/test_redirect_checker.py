#!/usr/bin/env python3
"""Tests of `redirect-checker.py` (no network)."""
import contextlib
import importlib.util
import io
from pathlib import Path
import tempfile
import unittest
from unittest import mock

BUILD = Path(__file__).resolve().parent.parent
spec = importlib.util.spec_from_file_location('redirect_checker', BUILD / 'redirect-checker.py')
checker = importlib.util.module_from_spec(spec); spec.loader.exec_module(checker)

BACKLINKS = r'''[ ( "/clippy"
  , [ ( "/clippy" , [ "/about" ] ) ]
  )
, ( "https://a.com/resources/tinker"
  , [ ( "https://a.com/resources/tinker" , [ "/clippy" , "/doc/ai/index" ] )
    , ( "https://a.com/resources/tinker#\167x"
      , [ "https://b.com/\"q\"" ]
      )
    ]
  )
]
'''


class RedirectCheckerTest(unittest.TestCase):
    def check(self, url, site):
        with mock.patch.multiple(checker, follow=lambda u: site.get(u, (404, u)), DELAY=0): return checker.check(url)

    def test_links(self):
        self.assertEqual(dict(checker.links(BACKLINKS)), {'https://a.com/resources/tinker': {'/clippy', '/doc/ai/index', 'https://b.com/"q"'}, })

    def test_snapshots(self):
        self.assertEqual(checker.snapshots('[ ( "https://a.com/b#c" , Right (Just "doc/www/a.com/1.html#c") )\n, ( "https://a.com/d"\n  , Right\n      (Just "doc/www/a.com/2.html")\n  )\n, ( "https://a.com/e" , Left 60228 ), ( "https://a.com/f" , Right Nothing )'),
                         {'https://a.com/b': 'doc/www/a.com/1.html', 'https://a.com/d': 'doc/www/a.com/2.html'})

    def test_sibling(self):
        n = checker.NONSENSE
        for url, expected in (('https://a.com/b/c', f'https://a.com/b/{n}'), ('https://a.com/b/c/', f'https://a.com/b/{n}/'), ('https://a.com/b/c.html', f'https://a.com/b/{n}.html'),
                              ('https://a.com/?p=12', f'https://a.com/?p={n}'), ('https://a.com/v.php?a=1&b=2', f'https://a.com/v.php?a=1&b={n}'), ('https://a.com/b/c.pdf?sequence=1', f'https://a.com/b/{n}.pdf')):
            with self.subTest(url): self.assertEqual(checker.sibling(url), expected)

    def test_dead(self):
        for url, final, kind in (('https://a.com/b/c', 'https://a.com/', 'generic'), ('https://a.com/b/c', 'https://parked.com/index.html', 'generic'), ('https://a.com/b/c', 'https://a.com/404?from=/b/c', 'generic'),
                                 ('https://a.com/resources/tinker', 'https://a.com/articles', 'catch-all'), ('https://a.com/2013/05/03/x', 'https://a.com/news/latest', 'catch-all')):
            with self.subTest(url + final): self.assertEqual(self.check(url, {url: (200, final), checker.sibling(url): (200, final)}), (kind, final))

    def test_alive(self):
        for url, final in (('http://a.com/b/c', 'https://www.a.com/b/c/'), ('http://a.com/b/my-page.html', 'https://a.com/posts/my_page'), ('https://youtu.be/dQw4w9WgXcQ', 'https://www.youtube.com/watch?v=dQw4w9WgXcQ'),
                           ('https://a.com/q/123456/old', 'https://a.com/q/123456/new'), ('https://a.com/', 'https://b.com/'), ('https://a.com/t/674/x', 'https://a.com/discussion/674'), ('https://a.com/product/1/anbar-by-comme-des-garcons-series-4-cologne', 'https://a.com/products/anbar-by-comme-des-garcons-cologne'),
                           ('https://a.com/b/c', 'https://a.com/error/maintenance.html'), ('https://a.com/b/c', 'https://a.com/login?next=/b/c'), ('https://a.com/b/c', 'https://accounts.a.com/'), ('https://a.com/b/c', 'https://a.queue-it.net/?c=a'), ('https://a.com/b/c', 'https://a.com/gate?next=%2Fb%2Fc')):
            with self.subTest(url): self.assertIsNone(self.check(url, {url: (200, final), checker.sibling(url): (200, final)}))
        self.assertIsNone(self.check('https://doi.org/10.1/x', {'https://doi.org/10.1/x': (200, 'https://j.org/article/9')})) # the nonsense URL is a 404
        self.assertIsNone(self.check('https://a.com/b/c', {'https://a.com/b/c': (403, 'https://a.com/')}))
        self.assertIsNone(self.check('https://a.com/b/c', {'https://a.com/b/c': None}))

    def test_skip(self):
        for host in ('en.wikipedia.org', 'x.com', 'web.archive.org', 'localhost', '127.0.0.1', '192.168.1.2'): self.assertTrue(checker.SKIP.search(host), host)
        for host in ('netflix.com', 'a.com', '194.81.189.19'): self.assertFalse(checker.SKIP.search(host), host)

    def test_wikipedia(self):
        urls, asked = ['https://en.wikipedia.org/wiki/Gone#x', 'https://en.wikipedia.org/wiki/Here', 'https://de.wikipedia.org/wiki/Gone', 'https://en.wikipedia.org/w/index.php?title=Gone', 'https://a.com/wiki/Gone'], []
        def missing(titles, host): asked.extend(titles); return {'Gone'} & set(titles) if host.startswith('en') else set()
        with mock.patch.object(checker.wikipedia_redirects, 'missing', missing):
            dead, known = checker.check_wikipedia(urls)
            self.assertEqual((dead, known), (urls[:1], {'en.wikipedia.org\tHere', 'de.wikipedia.org\tGone'}))
            asked.clear(); days = [checker.check_wikipedia(urls[:2], known, day) for day in range(90)]
            self.assertTrue(all(d == urls[:1] for d, _ in days)) # still reported
            self.assertEqual(asked.count('Here'), 1) # a known title is checked again once in 90 days

    def test_findings_are_printed_once(self):
        def run(*args):
            with contextlib.redirect_stdout(io.StringIO()) as out: checker.main(list(args))
            return out.getvalue()
        with tempfile.TemporaryDirectory() as d:
            Path(d, 'metadata').mkdir(); Path(d, 'metadata/backlinks.hs').write_text(BACKLINKS, encoding='utf-8')
            with mock.patch.multiple(checker, WIKI=d + '/', CHECKED=d + '/checked.txt', DELAY=0, follow=lambda u: (200, 'https://a.com/articles?token=1')):
                self.assertIn('https://a.com/resources/tinker → https://a.com/articles (catch-all): used in /clippy, /doc/ai/index', run('--all'))
                self.assertEqual(run('--all'), '')


if __name__ == '__main__': unittest.main()
