#!/usr/bin/env python3
"""Regression tests for local files behind nginx redirects."""

from contextlib import redirect_stdout
import io
from pathlib import Path
import tempfile
import unittest

from redirect_targets import check_targets, lint


class TargetTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.move = self.root / 'move.conf'
        self.broken = self.root / 'broken.conf'
        self.move.write_text('default "";\n')
        self.broken.touch()

    def file(self, path):
        target = self.root / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.touch()
        return target

    def check(self, locations=None):
        def request(uri):
            if locations is None:
                self.fail(f'unexpected request for {uri}')
            return (301, locations[uri]) if uri in locations else (204, '')
        return check_targets(self.root, self.root, request)

    def test_removed_archive_and_stale_build(self):
        name = 'doc/www/example.org/' + 'a' * 40 + '.html'
        archive = self.file(name)
        self.file('_site/' + name)
        self.file(name + '.md')
        self.broken.write_text(f'# archive\n"~^/legacy$" "/{name}#section";\n')
        self.assertEqual(self.check(), (1, [], set()))
        archive.unlink()
        _, failures, _ = self.check({})
        self.assertEqual(len(failures), 1)
        self.assertIn('broken.conf:2:', failures[0][1])
        self.assertIn('/' + name, failures[0][1])

    def test_public_routes(self):
        for name in ['index.md', '404.md', 'doc/paper.pdf', 'doc/notes/index.md',
                     'static/build/Check.hs', 'metadata/annotation/%2Fabout.html',
                     'doc/a b+c.pdf', 'placeholder.md', 'static/css/fonts-VERSIONED.css']:
            self.file(name)
        urls = ['/', '/404#002', '/doc/paper.pdf?source=old#page=2', '/doc/notes/',
                '/doc/notes/index', '/static/build/Check.hs.html',
                '/metadata/annotation/%252Fabout.html', '/doc/a%20b+c.pdf',
                '/ref/citation', '/static/css/fonts.css', '/sitemap.xml',
                '/style-guide-llms-full.md.txt']
        self.move.write_text(' '.join(f'"~^/{i}$" "{url}";' for i, url in enumerate(urls)))
        self.assertEqual(self.check(), (len(urls), [], set()))

    def test_missing_sources_and_external_urls(self):
        self.file('doc/www/original.js')
        self.file('doc/paper.pdf')
        self.file('doc/empty/.keep')
        self.move.write_text('''
"~^/a$" "/static/missing.hs.html"; "~^/b$" "/doc/www/original.js.html";
"~^/c$" "https://gwern.net/doc/missing.pdf?x=1#p";
"~^/d$" "/doc/paper.pdf.html"; "~^/e$" "/doc/empty/";
"~^/f$" "https://gwern.net.example.com/doc/missing.pdf";
"~^/g$" "//example.org/page"; "~^/h/(.*)$" "/doc/$1";
"~^/i$" "/doc/${name}.png"; "~^/j$" "https://www.gwern.net/missing";
''')
        count, failures, _ = self.check({})
        self.assertEqual((count, len(failures)), (6, 6))

    def test_chains_and_loops(self):
        self.file('essay.md')
        self.move.write_text('"~^/a$" "/intermediate?x=1#old";')
        self.assertFalse(self.check({'/intermediate?x=1': '/essay#part'})[1])
        self.assertFalse(self.check({'/intermediate?x=1': 'https://example.com/'})[1])
        for dest in ['/missing.pdf', '/intermediate?x=1', '/%2e%2e/outside']:
            with self.subTest(dest=dest):
                self.assertEqual(len(self.check({'/intermediate?x=1': dest})[1]), 1)

    def test_prefix_after_map(self):
        tables = self.root / 'redirect'
        tables.mkdir()
        self.move.rename(tables / 'move.conf')
        self.broken.rename(tables / 'broken.conf')
        (tables / 'move.conf').write_text('"~^/a$" "/images/photo.jpg";')
        (self.root / 'gwern.net.conf').write_text(
            'rewrite ^/images/(?<old>.*)$ /image/$old permanent;\n'
            'rewrite ^/image/(?<old>.+)$ /doc/$old permanent;\n')
        self.file('doc/photo.jpg')
        def request(uri):
            return (204, '')
        self.assertFalse(check_targets(tables, self.root, request)[1])
        # A map redirect wins over a location-level prefix that would work.
        def override(uri):
            return (301, '/lost.jpg') if uri.startswith('/images/') else (204, '')
        self.assertTrue(check_targets(tables, self.root, override)[1])

    def test_exception_is_one_rule_only(self):
        baseline = self.root / 'known-missing.tsv'
        baseline.write_text('move.conf\t~^/old$\t/missing.pdf\n')
        self.move.write_text('"~^/old$" "/missing.pdf";')
        with redirect_stdout(io.StringIO()) as report:
            def run():
                return lint(self.root, self.root, lambda uri: (204, ''), baseline)
            self.assertFalse(run())
            self.broken.write_text('"~^/new$" "/missing.pdf";')
            self.assertTrue(run())
            self.assertIn('broken.conf:1:', report.getvalue())
            self.file('missing.pdf')
            self.assertFalse(run())
            self.assertIn('obsolete exception', report.getvalue())


if __name__ == '__main__':
    unittest.main()
