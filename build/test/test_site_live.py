#!/usr/bin/env python3
"""Tests for site_live.py: real curl against a local HTTP server standing in for the live site."""
import http.server
import os
import subprocess
import sys
import tempfile
import threading
import unittest

BUILD = os.path.dirname(os.path.dirname(os.path.realpath(__file__)))
SCRIPT = os.path.join(BUILD, 'site_live.py')
HTML = 'text/html; charset=utf-8'
MIRROR = '/doc/www/www.usagi.org/'
GWTAR = '/doc/philosophy/religion/1999-03-17-brianmoriarty-whoburiedpaul.gwtar.html'
TABLE = 'redirect\thttps://gwern.net/Old\thttps://gwern.net/new\n# comment\n\nmime\thttps://gwern.net/a.pdf\tapplication/pdf\n'

# Tested: the last 3 literal rules, ie. not '/older', nor those with a regexp or a variable.
MOVE = r'''"~^/older$" "/x";
"~^/moved\.pdf.*$" "/a.pdf";
"~^/doc/(a|b)$" "/x";
"~^/v(.*)$" "/x$1";
# comment
"~^/4\.5$" "/new";
"~^/unescaped.pdf.*$" "/a.pdf"; # comment
'''


SNAPSHOTS = ('/doc/philosophy/ethics/2015-06-24-jai-thecopenhageninterpretationofethics.html',
             '/doc/philosophy/religion/2010-02-brianmoriarty-thesecretofpsalm46.gwtar.html')


def good():
    """Routes (path → status, headers, body) of a site which passes every per-sync check."""
    page = lambda body: (200, {'Content-Type': HTML, 'X-Clacks-Overhead': 'GNU Terry Pratchett'}, body)
    routes = {'/Old': (301, {'Location': '/new'}, ''), '/new': page('x'), '/a.pdf': (200, {'Content-Type': 'application/pdf'}, ''),
              '/index': page('<p>This is the\nwebsite <span>of</span> &amp;c</p>'),
              '/zeo/zeo': page('<b>lithium</b> orotate'), '/doc/index': page(''),
              GWTAR: (206, {'Content-Type': HTML, 'Content-Range': 'bytes 0-99/1000'}, '')}
    routes.update({old: (301, {'Location': new}, '') for old, new in (
        ('/moved.pdf', '/a.pdf'), ('/4.5', '/new'), ('/unescaped.pdf', '/a.pdf'), ('/ext', 'https://example.org/a%20b'))})
    for tag in ('sociology', 'psychology', 'economics'):
        routes[f'/doc/{tag}/index'] = page('<img src="https://gwern.net/doc/x.jpg">')
    for name in ('4b4194c682efeeab1f37fd9956dff3fc3807e3c8', 'df4966e6908602944e3f0f22e9a818ffbfe09086'):
        routes[f'{MIRROR}{name}.html'] = (200, {'Content-Type': HTML, 'X-Robots-Tag': 'noindex'}, '')
    for snapshot in SNAPSHOTS:
        routes[snapshot] = (200, {'Content-Type': HTML, 'X-Robots-Tag': 'nofollow'}, '')
    return routes


class Handler(http.server.BaseHTTPRequestHandler):
    routes = {}

    def do_GET(self):
        status, headers, body = self.routes.get(self.path, (404, {'Content-Type': HTML}, 'missing'))
        data = body.encode()
        self.send_response(status)
        for name, value in headers.items():
            self.send_header(name, value)
        self.send_header('Content-Length', str(len(data)))
        self.end_headers()
        if self.command == 'GET':
            self.wfile.write(data)
    do_HEAD = do_GET

    def log_message(self, *arguments):
        pass


class SiteLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.server = http.server.ThreadingHTTPServer(('127.0.0.1', 0), Handler)
        cls.base = f'http://127.0.0.1:{cls.server.server_address[1]}'
        threading.Thread(target=cls.server.serve_forever, daemon=True).start()
        cls.directory = tempfile.TemporaryDirectory()
        cls.table = os.path.join(cls.directory.name, 'table.tsv')
        with open(cls.table, 'w', encoding='utf-8') as file:
            file.write(TABLE)
        conf = os.path.join(cls.directory.name, 'static/nginx/redirect')
        os.makedirs(conf)
        with open(os.path.join(conf, 'move.conf'), 'w', encoding='utf-8') as file:
            file.write(MOVE)
        with open(os.path.join(conf, 'broken.conf'), 'w', encoding='utf-8') as file:
            file.write('"~^/ext$" "https://example.org/a b";\n')

    @classmethod
    def tearDownClass(cls):
        cls.server.shutdown()
        cls.server.server_close()
        cls.directory.cleanup()

    def run_checks(self, routes, *arguments, stdin='', base=None, table=None):
        Handler.routes = routes
        done = subprocess.run([sys.executable, '-I', '-B', SCRIPT, '--base', base or self.base, '--table', table or self.table,
                               '--root', self.directory.name, '--wait', '0',
                               *arguments], input=stdin, capture_output=True, text=True, check=False)
        return done.returncode, done.stdout.splitlines(), done.stderr

    def test_good_site_is_silent(self):
        self.assertEqual(self.run_checks(good()), (0, [], ''))

    def broken(self, check, path, route, expected):
        routes = good()
        routes[path] = route
        status, lines, _ = self.run_checks(routes)
        self.assertEqual(status, 1)
        self.assertEqual(len(lines), 1, lines)
        self.assertTrue(lines[0].startswith(check + ': '), lines)
        self.assertIn(expected, lines[0])

    def test_each_check_reports_its_own_failure(self):
        ok = {'Content-Type': HTML, 'X-Clacks-Overhead': 'x'}
        self.broken('redirect', '/Old', (301, {'Location': '/elsewhere'}, ''), 'https://gwern.net/Old → https://gwern.net/elsewhere (expected https://gwern.net/new)')
        self.broken('reload', '/4.5', (404, {}, ''), 'https://gwern.net/4.5 gives 404 (no redirect) (expected https://gwern.net/new)')
        self.broken('reload', '/moved.pdf', (301, {'Location': '/new'}, ''), 'gives 301 https://gwern.net/new (expected https://gwern.net/a.pdf)')
        self.broken('mime', '/a.pdf', (200, {'Content-Type': 'text/html'}, ''), 'is text/html (expected application/pdf)')
        self.broken('content', '/zeo/zeo', (200, ok, 'lithium'), "lacks 'lithium orotate'")
        self.broken('thumbnail', '/doc/psychology/index', (200, ok, 'https://gwern.net/static/img/logo/logo-whitebg-large-border.png'), '/doc/psychology/index uses')
        self.broken('robots', MIRROR + 'df4966e6908602944e3f0f22e9a818ffbfe09086.html', (200, ok, ''), 'is missing X-Robots-Tag')
        self.broken('robots', '/doc/index', (200, {**ok, 'x-robots-tag': 'noindex'}, ''), '/doc/index has X-Robots-Tag')
        for snapshot in SNAPSHOTS:
            self.broken('robots', snapshot, (200, ok, ''), 'is missing X-Robots-Tag: nofollow')
        self.broken('range', GWTAR, (200, ok, ''), 'not 206, no Content-Range')

    def test_clacks_header_required_only_on_a_memorial_day(self):
        today = subprocess.run([sys.executable, '-I', '-B', os.path.join(BUILD, '..', 'nginx', 'memoriam.py')],
                               capture_output=True, text=True, check=True).stdout.strip()
        routes = good()
        routes['/index'] = (200, {'Content-Type': HTML}, 'This is the website of')
        status, lines, _ = self.run_checks(routes, 'clacks')
        self.assertEqual((status, len(lines)), (1, 1) if today else (0, 0))

    def test_unreachable_site_is_not_a_mismatch(self):
        status, lines, _ = self.run_checks({}, 'mime', 'redirect', base='http://127.0.0.1:1')
        self.assertEqual(status, 1)
        self.assertEqual(lines, ['mime: no answer from https://gwern.net/a.pdf (curl exit 7)',
                                 'redirect: no answer from https://gwern.net/Old (curl exit 7)'])

    def test_pages(self):
        page = (200, {'Content-Type': HTML}, 'x' * 7500)
        routes = {'/big': page, '/small': (200, {'Content-Type': HTML}, 'x' * 7499), '/moved': (301, {'Location': '/big'}, ''),
                  '/plain': (200, {'Content-Type': 'text/plain'}, 'x' * 9000)}
        status, lines, _ = self.run_checks(routes, 'pages', stdin='big\nsmall\nmoved\nplain\n')
        self.assertEqual(status, 1)
        self.assertEqual(lines, [f'pages: small : 7499 bytes : {HTML}', 'pages: moved : 0 bytes : (no Content-Type)',
                                 'pages: plain : 9000 bytes : text/plain'])

    def test_links(self):
        routes = {'/a': (200, {'Content-Type': HTML}, ''), '/b': (301, {'Location': '/a', 'Content-Type': 'text/html'}, '')}
        status, lines, _ = self.run_checks(routes, 'links', stdin='/a\n/b\nhttps://gwern.net/b\n/b\n')
        self.assertEqual(status, 1)
        self.assertEqual(lines, [f'links: /b redirects (301) to {self.base}/a', f'links: https://gwern.net/b redirects (301) to {self.base}/a'])

    def test_tags_appends_each_missing_shortcut_once(self):
        with tempfile.TemporaryDirectory() as root:
            for tag in ('ai/gpt/4.5', 'ai/gpt', 'cs'):
                os.makedirs(os.path.join(root, 'doc', tag), exist_ok=True)
                open(os.path.join(root, 'doc', tag, 'index.md'), 'w').close()
            move = os.path.join(root, 'static', 'nginx', 'redirect', 'move.conf')
            os.makedirs(os.path.dirname(move))
            with open(move, 'w', encoding='utf-8') as file:
                file.write('"~^/old$" "/new";\n')
            routes = {'/gpt': (200, {}, ''), '/ai': (200, {}, ''), '/cs': (301, {'Location': '/doc/cs/index'}, '')}
            rule = '"~^/4\\.5$" "/doc/ai/gpt/4.5/index";'
            self.assertEqual(self.run_checks(routes, '--root', root, 'tags')[:2], (1, ['tags: added to move.conf: ' + rule]))
            self.assertEqual(self.run_checks(routes, '--root', root, 'tags')[:2], (0, []))
            with open(move, encoding='utf-8') as file:
                self.assertEqual(file.read(), '"~^/old$" "/new";\n' + rule + '\n')

    def test_usage_and_table_errors(self):
        self.assertEqual(self.run_checks({}, 'bogus')[0], 2)
        self.assertEqual(self.run_checks({}, 'pages', 'links')[0], 2)
        bad = os.path.join(self.directory.name, 'bad.tsv')
        with open(bad, 'w', encoding='utf-8') as file:
            file.write('mime\thttps://gwern.net/a.pdf\n')
        status, lines, error = self.run_checks({}, 'mime', table=bad)
        self.assertEqual((status, lines), (2, []))
        self.assertIn('bad.tsv:1', error)

    def test_shipped_table_parses(self):
        with open(os.path.join(BUILD, 'site_live.tsv'), encoding='utf-8') as file:
            rows = [line.split('\t') for line in file.read().splitlines() if line and not line.startswith('#')]
        self.assertGreater(len(rows), 90)
        for row in rows:
            self.assertEqual(len(row), 3, row)
            self.assertIn(row[0], ('redirect', 'mime'))
            self.assertTrue(row[1].startswith('https://gwern.net/'), row)


if __name__ == '__main__':
    unittest.main()
