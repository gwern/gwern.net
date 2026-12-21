#!/usr/bin/env python3
"""Run flatten-redirects.py against a scripted HTTP server on 127.0.0.1 (via BASE_URL) and temporary map files:
nothing touches the real tables, the site or the network. CC0."""
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import importlib.util
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import threading
import unittest

sys.dont_write_bytecode = True  # keep the deployment tree clean when importing the CLI module
SCRIPT = Path(__file__).with_name('flatten-redirects.py')
spec = importlib.util.spec_from_file_location('flatten', SCRIPT)
flatten = importlib.util.module_from_spec(spec)
spec.loader.exec_module(flatten)

# path: (status, raw Location or None). {O} is the server's origin. Anything else is a 404.
ROUTES = {
    b'/ok': (200, None), b'/c': (200, None), b'/doc/x': (200, None), b'/doc/y': (200, None), b'/hop/30': (200, None),
    b'/a': (301, b'/b'), b'/b': (301, b'{O}/c'),               # relative, then absolute, Location
    b'/loop1': (301, b'/loop2'), b'/loop2': (301, b'/loop1#x'),
    b'/temp': (302, b'/temp-target'), b'/temp-target': (200, None), b'/perm-temp': (301, b'/temp'),
    b'/sink': (301, b'/404#gone'), b'/404': (404, None),
    b'/nohead': (301, b'/ok'),                                  # HEAD: 405
    b'/drophead': (200, None), b'/to-drop': (301, b'/drophead'),  # HEAD: connection closed without an answer
    b'/frag': (301, b'/ok'), b'/frag2': (301, b'/ok#new'), b'/frag3': (301, b'/ok#'),
    b"/it's": (301, b'/ok'), b'/q?a=1&b=(2)*;~': (301, b'/ok?[x]=~y'), b'/ok?[x]=~y': (200, None),
    b'/uni': (301, b'/caf\xc3\xa9'), b'/caf%c3%a9': (200, None),  # curl percent-encodes what it resolves
    b'/docs/y': (301, b'/doc/y'),
    b'/dot/../up': (301, b'/ok'), b'/up': (404, None),         # only --path-as-is reaches the first
    b'/bare': (301, None), b'/ftp': (301, b'ftp://127.0.0.1/x'), b'/spaced': (301, b'/has space'),
    b'/to-dollar': (301, b'/x$1'), b'/missing': (404, None), b'/to-missing': (301, b'/missing'),
    b'/away': (301, b'http://localhost:{P}/ok'),               # another origin stays absolute
}
BASH = ['bash', '--norc', '--noprofile', '-c']  # with a socket as stdin, Bash would read ~/.bashrc
ROUTES.update({b'/hop/%d' % i: (301, b'/hop/%d' % (i + 1)) for i in range(30)})


class Handler(BaseHTTPRequestHandler):
    def answer(self):
        path = self.path.encode('latin-1')
        self.server.requests.append((self.command.encode(), path))
        if self.command == 'HEAD' and path == b'/drophead':
            return
        status, location = ROUTES.get(path, (404, None))
        if self.command == 'HEAD' and path == b'/nohead':
            status, location = 405, None
        head = b'HTTP/1.0 %d X\r\nContent-Length: 0\r\n' % status
        if location is not None:
            origin = b'http://127.0.0.1:%d' % self.server.server_port
            head += b'LOCATION:  ' + location.replace(b'{O}', origin).replace(b'{P}', b'%d' % self.server.server_port) + b' \r\n'
        self.wfile.write(head + b'\r\n')
    do_HEAD = do_GET = answer

    def log_message(self, *args):
        pass


def bash_q(words):
    """What Bash's own `printf %q` makes of each word in the C locale."""
    out = subprocess.run([*BASH, r'printf "%q\0" "$@"', '_', *words], env={'LC_ALL': 'C', 'PATH': os.defpath},
                         stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, check=True).stdout
    return out.split(b'\0')[:-1]


class FlattenTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.server = ThreadingHTTPServer(('127.0.0.1', 0), Handler)
        cls.server.requests = []
        threading.Thread(target=cls.server.serve_forever, daemon=True).start()
        cls.origin = b'http://127.0.0.1:%d' % cls.server.server_port

    @classmethod
    def tearDownClass(cls):
        cls.server.shutdown()
        cls.server.server_close()

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.home = os.fsencode(os.path.realpath(self.tmp.name))
        # every shell metacharacter class which `printf %q` treats differently, in the filenames it must quote
        self.dir = self.home + b'/a b$c\'d"\xc3\xa9'
        os.mkdir(self.dir)
        self.server.requests.clear()

    def run_tool(self, tables, origin=None, args=None, path=None, command=None):
        """Write each table to its own file; return (process, absolute filenames)."""
        files = []
        for i, table in enumerate(tables):
            files.append(self.dir + b'/%d.conf' % i)
            Path(os.fsdecode(files[-1])).write_bytes(table)
        env = {'PATH': path or os.defpath, 'HOME': os.fsdecode(self.home), 'TMPDIR': os.fsdecode(self.home),
               'BASE_URL': os.fsdecode(origin or self.origin)}
        result = subprocess.run((command or [sys.executable, '-I', str(SCRIPT)]) + (files if args is None else args),
                                env=env, cwd=self.dir, stdin=subprocess.DEVNULL, capture_output=True, timeout=120)
        for file, table in zip(files, tables):
            self.assertEqual(Path(os.fsdecode(file)).read_bytes(), table, 'the tool edits nothing')
        self.assertEqual(os.listdir(self.home), [os.path.basename(self.dir)], 'no temporary files are left')
        return result, files

    def commands(self, stdout):
        """Source the generated script in Bash with a stub stringReplace; return the argument lists it was given."""
        script = Path(os.fsdecode(self.home + b'/replacements.sh'))
        script.write_bytes(stdout)
        self.assertEqual(stdout.split(b'\n')[:2], [b'# Generated by flatten-redirects.py; review, then source in Bash.',
                                                    b'# stringReplace must accept literal OLD NEW FILE... arguments.'])
        seen = []
        for locale in ('C', 'C.UTF-8'):  # the script is generated in the C locale, but sourced in the user's
            r = subprocess.run([*BASH, r'stringReplace() { printf "%s\0" "$@"; printf "\0"; }; f() { source "$1"; }; f "$1"',
                                '_', str(script)], env={'LC_ALL': locale, 'PATH': os.defpath}, stdin=subprocess.DEVNULL,
                               capture_output=True, check=True)
            self.assertEqual(r.stderr, b'')
            seen.append([c.split(b'\0') for c in r.stdout.split(b'\0\0')[:-1]])
        self.assertEqual(seen[0], seen[1])
        script.unlink()
        return seen[0]

    def flatten(self, tables, **kwargs):
        """(replacements as [(old, new)], stderr lines) of a successful run, checking the script's shape."""
        result, files = self.run_tool(tables, **kwargs)
        self.assertEqual(result.returncode, 0, result)
        commands = self.commands(result.stdout)
        for command in commands:
            self.assertEqual(command[2:], files)
        self.assertEqual(result.stdout.count(b'\n'), 2 + len(commands))
        for line, command in zip(result.stdout.split(b'\n')[2:], commands):
            self.assertEqual(line, b'stringReplace ' + b' '.join(bash_q(command)) + b' || return')
        return [tuple(c[:2]) for c in commands], result.stderr.split(b'\n')[:-1]

    def test_chain_is_flattened_and_whitespace_kept_per_file(self):
        one = b'# comment\n"~^/old1$" "/a";\n"~^/old\\"1b$" "/a";\n"~^/same$" "/ok";\n"~^/abs$" "{O}/a"; # note\r\n'
        two = b'  "~^/old2$"   "/a" \t; # comment\n"~^/b$" "/b";\n"~^/rel$" "//{H}/a";\n"~^/last$" "/c";'  # no final newline
        one, two = (t.replace(b'{O}', self.origin).replace(b'{H}', self.origin[7:]) for t in (one, two))
        replacements, log = self.flatten([one, two])
        host = self.origin[7:]
        self.assertEqual(replacements, [                       # sorted by bytes; one per distinct spacing
            (b'"   "/a" \t;', b'"   "/c" \t;'), (b'" "//%s/a";' % host, b'" "/c";'), (b'" "/a";', b'" "/c";'),
            (b'" "/b";', b'" "/c";'), (b'" "%s/a";' % self.origin, b'" "/c";')])
        self.assertEqual(log, [
            b'[1/6] //%s/a' % host, b'UPDATE //%s/a -> /c' % host, b'[2/6] /a', b'UPDATE /a -> /c', b'[3/6] /b',
            b'UPDATE /b -> /c', b'[4/6] /c', b'[5/6] /ok', b'[6/6] %s/a' % self.origin, b'UPDATE %s/a -> /c' % self.origin,
            b'6 unique targets; 4 changed; 0 skipped.'])
        # one request at a time: HEAD only, as every answer was a 200 or a 301
        self.assertEqual(self.server.requests[:8], [(b'HEAD', p) for p in (b'/a', b'/b', b'/c') * 2 + (b'/b', b'/c')])
        self.assertEqual({m for m, _ in self.server.requests}, {b'HEAD'})

    def test_exact_script_bytes(self):
        result, files = self.run_tool([b'"~^/x$" "/it\'s";\n"~^/y$" "/uni";\n'])
        names = b"$'" + self.home + b"/a b$c\\'d\"\\303\\251/0.conf'"
        self.assertEqual(result.stdout, b'# Generated by flatten-redirects.py; review, then source in Bash.\n'
                         b'# stringReplace must accept literal OLD NEW FILE... arguments.\n'
                         b'stringReplace \\"\\ \\"/it\\\'s\\"\\; \\"\\ \\"/ok\\"\\; ' + names + b' || return\n'
                         b'stringReplace \\"\\ \\"/uni\\"\\; \\"\\ \\"/caf%c3%a9\\"\\; ' + names + b' || return\n')
        self.assertEqual(self.commands(result.stdout), [[b'" "/it\'s";', b'" "/ok";', files[0]],
                                                        [b'" "/uni";', b'" "/caf%c3%a9";', files[0]]])

    def test_only_permanent_chains_to_a_200(self):
        targets = [b'/loop1', b'/temp', b'/perm-temp', b'/sink', b'/bare', b'/ftp', b'/spaced', b'/to-dollar',
                   b'/to-missing', b'/missing', b'/hop/9', b'/hop/10', b'/404', b'/404#deleted', b'/404?x', b'%s/404#y' % self.origin,
                   b'/has space', b'/$1', b'/ctrl\x7f', b'relative', b'ftp://example.org/x', b'']
        table = b''.join(b'"~^/%d$" "%s";\n' % (i, t) for i, t in enumerate(targets))
        table += b'"~^/bs$" "/a\\.b";\n\'~^/sq$\' \'/a\';\n"~^/two$" "/a"; "~^/three$" "/a";\n~^/bare$ /a;\n"~^/open$" "/a"\n'
        replacements, log = self.flatten([table])
        self.assertEqual(replacements, [(b'" "/hop/10";', b'" "/hop/30";')])
        o = self.origin
        self.assertEqual([line for line in log if not line.startswith(b'[')], [
            b'SKIP /$1: variable, whitespace, or escaping',
            b'SKIP /bare: unusable Location at %s/bare' % o,
            b'SKIP /ctrl\x7f: variable, whitespace, or escaping',
            b'SKIP /ftp: unusable Location at %s/ftp' % o,
            b'SKIP /has space: variable, whitespace, or escaping',
            b'UPDATE /hop/10 -> /hop/30',
            b'SKIP /hop/9: more than 20 redirects',
            b'SKIP /loop1: redirect loop at %s/loop1#x' % o,
            b'SKIP /missing: HTTP 404 at %s/missing (requires only 301s, then 200)' % o,
            b'SKIP /perm-temp: HTTP 302 at %s/temp (requires only 301s, then 200)' % o,
            b'SKIP /sink: excluded /404 destination: %s/404#gone' % o,
            b'SKIP /spaced: HTTP 404 at %s/has%%20space (requires only 301s, then 200)' % o,
            b'SKIP /temp: HTTP 302 at %s/temp (requires only 301s, then 200)' % o,
            b'SKIP /to-dollar: unusable Location at %s/to-dollar' % o,
            b'SKIP /to-missing: HTTP 404 at %s/missing (requires only 301s, then 200)' % o,
            b'SKIP ftp://example.org/x: not an HTTP(S) URL or rooted path',
            b'SKIP relative: not an HTTP(S) URL or rooted path',
            b'17 unique targets; 1 changed; 16 skipped.'])
        self.assertEqual([line for line in log if line.startswith(b'[')][-1], b'[12/17] /to-missing')  # 5 were never requested
        paths = [p for _, p in self.server.requests]
        for never in (b'/temp-target', b'/404', b'/hop/30#', b'/has space', b'/x$1'):
            self.assertNotIn(never, paths)
        self.assertEqual(self.server.requests.count((b'HEAD', b'/temp')), 2)  # a 302 is confirmed with GET, then dropped
        self.assertEqual(self.server.requests.count((b'GET', b'/temp')), 2)
        # /hop/30 is reached from /hop/10 by 20 redirects; from /hop/9 the 21st 301 (of /hop/29) is not followed
        self.assertEqual((paths.count(b'/hop/29'), paths.count(b'/hop/30')), (2, 1))

    def test_head_refused_or_dropped_is_confirmed_with_get(self):
        replacements, log = self.flatten([b'"~^/x$" "/nohead";\n"~^/y$" "/to-drop";\n'])
        self.assertEqual(replacements, [(b'" "/nohead";', b'" "/ok";'), (b'" "/to-drop";', b'" "/drophead";')])
        self.assertEqual(self.server.requests, [(b'HEAD', b'/nohead'), (b'GET', b'/nohead'), (b'HEAD', b'/ok'), (b'HEAD', b'/to-drop'),
                                                (b'HEAD', b'/drophead'), (b'GET', b'/drophead')])
        self.assertIn(b'2 unique targets; 2 changed; 0 skipped.', log)

    def test_fragments(self):
        targets = [b'/frag#old', b'/frag', b'/frag2#old', b'/frag3#old', b'/ok#same', b'/a#deep']
        replacements, _ = self.flatten([b''.join(b'"~^/%d$" "%s";\n' % (i, t) for i, t in enumerate(targets))])
        self.assertEqual(dict(replacements), {
            b'" "/frag#old";': b'" "/ok#old";',                # inherited: Location has none
            b'" "/frag";': b'" "/ok";',
            b'" "/frag2#old";': b'" "/ok#new";',               # Location's own wins
            b'" "/frag3#old";': b'" "/ok#";',                  # …even if empty
            b'" "/a#deep";': b'" "/c#deep";'})                 # carried over 2 hops; /ok#same needs no change
        self.assertNotIn(b'#', b''.join(p for _, p in self.server.requests))

    def test_stray_slash_other_origins_and_raw_paths(self):
        targets = [b'//doc/x', b'//docs/y', b'/dot/../up', b'/q?a=1&b=(2)*;~', b'/away', b'http://localhost:%d/a' % self.server.server_port]
        replacements, log = self.flatten([b''.join(b'"~^/%d$" "%s";\n' % (i, t) for i, t in enumerate(targets))])
        port = self.server.server_port
        self.assertEqual(dict(replacements), {
            b'" "//doc/x";': b'" "/doc/x";',                   # rewritten although it is a 200 as it stands
            b'" "//docs/y";': b'" "/doc/y";',
            b'" "/dot/../up";': b'" "/ok";',
            b'" "/q?a=1&b=(2)*;~";': b'" "/ok?[x]=~y";',
            b'" "/away";': b'" "http://localhost:%d/ok";' % port,
            b'" "http://localhost:%d/a";' % port: b'" "/c";'})   # …until it redirects here
        self.assertIn((b'HEAD', b'/dot/../up'), self.server.requests)
        self.assertIn(b'6 unique targets; 6 changed; 0 skipped.', log)

    def test_unreachable_origin_skips_everything(self):
        with ThreadingHTTPServer(('127.0.0.1', 0), Handler) as closed:
            origin = b'http://127.0.0.1:%d' % closed.server_port
        result, _ = self.run_tool([b'"~^/x$" "/a";\n'], origin=origin + b'/')
        self.assertEqual((result.returncode, self.commands(result.stdout)), (0, []))
        self.assertIn(b'SKIP /a: request failed at %s/a\n1 unique targets; 0 changed; 1 skipped.\n' % origin, result.stderr)
        self.assertIn(b'curl: (7)', result.stderr)

    def test_arguments(self):
        table = [b'"~^/x$" "/a";\n']
        for kwargs, status, stderr in [
                (dict(args=['missing.conf']), 1, b'Cannot read: missing.conf\n'),
                (dict(args=['.']), 1, b'Cannot read: .\n'),
                (dict(origin=b'http://127.0.0.1/path'), 1, b'BASE_URL must be an HTTP(S) origin.\n'),
                (dict(origin=b'ftp://127.0.0.1'), 1, b'BASE_URL must be an HTTP(S) origin.\n'),
                (dict(args=[]), 1, b'Cannot read: broken.conf\n'),
                (dict(path=os.fsdecode(self.home)), 1, b'Requires curl.\n')]:
            with self.subTest(kwargs):
                result, _ = self.run_tool(table, **kwargs)
                self.assertEqual((result.returncode, result.stdout, result.stderr), (status, b'', stderr))
        self.assertEqual(self.server.requests, [])
        result, _ = self.run_tool([b'# nothing\n"~^/x$" "/404#gone";\n"~^/y$" "";\n'], path=os.fsdecode(self.home))
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, b'', b'No eligible literal quoted destinations found.\n'))
        result, _ = self.run_tool(table, args=['--help'])
        self.assertEqual((result.returncode, result.stderr), (0, b''))
        self.assertIn(b'flatten-redirects.py [broken.conf move.conf ...] > replacements.sh', result.stdout)

    def test_default_and_relative_files_become_absolute(self):
        for name in ('broken.conf', 'move.conf'):
            Path(os.fsdecode(self.dir), name).write_bytes(b'"~^/%s$" "/a";\n' % name.encode())
        expected = [self.dir + b'/broken.conf', self.dir + b'/move.conf']
        for args in ([], ['broken.conf', 'move.conf']):
            result, _ = self.run_tool([], args=args)
            self.assertEqual(self.commands(result.stdout), [[b'" "/a";', b'" "/c";', *expected]])

    def test_executable_as_installed(self):
        self.assertTrue(os.access(SCRIPT, os.X_OK))
        result, _ = self.run_tool([b'"~^/x$" "/a";\n'], command=[str(SCRIPT)])
        self.assertEqual(self.commands(result.stdout)[0][:2], [b'" "/a";', b'" "/c";'])

    def test_quote_is_printf_q(self):
        words = [b'', b'#', b'a#', b'~', b'a~', b'a:~', b'=~b', b'/~', b'~~', b'#~', b' ', b'a\nb', b'\\', b"'", b"it's\t", b'\xc3\xa9"$',
                 b'\x1b[0m', b'" "/a";', b'"\t"/b" ;', bytes(range(1, 256))]
        words += [bytes([c]) for c in range(1, 256)] + [b'a' + bytes([c]) + b'b' for c in range(1, 256)]
        words += [b'\x80' + bytes([c]) for c in range(1, 128)]
        self.assertEqual([flatten.quote(w) for w in words], bash_q(words))

    def test_entry_syntax(self):
        flatten.BASE = b'https://gwern.net'
        for line, fields in [
                (b'"~^/a$" "/b";', (b' ', b'/b', b'')), (b' \t"~^/a\\"\\\\$"\t "/b"  ;  # c "x" "y";', (b'\t ', b'/b', b'  ')),
                (b'"~^/a$" "/b";\r', (b' ', b'/b', b'')), (b'"" "/b";#', (b' ', b'/b', b'')),
                (b'"~^/a$" "/b\xa0\x85";', (b' ', b'/b\xa0\x85', b'')),  # not whitespace in the C locale
                (b'"~^/a$""/b";', None), (b'"~^/a$" "/b"', None), (b'"~^/a$" "/b"; x', None), (b'"~^/a$" "/b\\"";', None),
                (b'"~^/a$"\xa0"/b";', None), (b'"~^/a$" /b;', None), (b'x "~^/a$" "/b";', None)]:
            with self.subTest(line):
                m = flatten.ENTRY.fullmatch(line)
                self.assertEqual(m and m.groups(), fields)
        for url, literal in [(b'/essay', True), (b"/it's?a=1&b=(2)#\xc3\xa9", True), (b'/bad\\path', False), (b'/bad$1', False),
                             (b'/bad space', False), (b'/bad"quote', False), (b'/bad\ttab', False), (b'/bad\x7f', False), (b'/bad\0', False)]:
            self.assertEqual(not flatten.UNSAFE.search(url), literal, url)
        for url, sink in [(b'/404', True), (b'/404#x', True), (b'/404?y#x', True), (b'https://gwern.net/404', True),
                          (b'http://gwern.net/404#x', True), (b'//gwern.net/404', True), (b'/404/', False), (b'/4040', False),
                          (b'https://example.org/404', False), (b'/doc/404', False)]:
            self.assertEqual(flatten.is_404(url), sink, url)


if __name__ == '__main__':
    if not shutil.which('curl'):
        sys.exit('test-flatten-redirects.py requires curl')
    unittest.main()
