#!/usr/bin/env python3
"""Regression tests for the map parser and non-destructive duplicate pruning."""
import importlib.util
import io
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

# Keep the deployment tree clean when this test imports the CLI module.
sys.dont_write_bytecode = True

SCRIPT = Path(__file__).with_name('remove-duplicates.py')
spec = importlib.util.spec_from_file_location('duplicates', SCRIPT)
duplicates = importlib.util.module_from_spec(spec)
sys.modules[spec.name] = duplicates
spec.loader.exec_module(duplicates)


class MapParserTests(unittest.TestCase):
    def test_comments_escapes_and_multiple_entries(self):
        text = r'''# comment
"~^/a$" "/404#123"; "~^/b;\\\"$" "/b"; # comment
'''
        entries = duplicates.parse(text)
        self.assertEqual(len(entries), 2)
        self.assertEqual(entries[0].value, '/404#123')
        self.assertEqual(entries[1].key, '~^/b;\\"$')
        self.assertEqual([e.line for e in entries], [2, 2])
        pruned = duplicates.prune(text, [entries[0]])
        self.assertEqual(duplicates.parse(pruned)[0].key, entries[1].key)
        self.assertIn('# comment', pruned)

    def test_nginx_escape_equivalence(self):
        entries = duplicates.parse(r'''"~^/a\.pdf$" "/a"; "~^/a\\.pdf$" "/b";''')
        self.assertEqual(entries[0].key, entries[1].key)

    def test_destination_validation(self):
        for value in ('404', 'fiction/genshiken', '.gitignore', 'https:/example.org/view',
                      'https/www.example.org/page', 'http:example.org', 'HTTPS:/example.org'):
            with self.subTest(value=value), self.assertRaisesRegex(ValueError, r'fixture.conf:2:.*destination'):
                duplicates.parse('# first line\n"~^/old$" "' + value + '";', 'fixture.conf')
        for value in ('', '/404', '/rss#feed', '//example.org/path', 'https://example.org/view',
                      'HTTP://example.org', 'ftp://example.org/file', 'irc://example.org/channel',
                      'rsync://example.org/archive', '$1', '/$1', '${destination}',
                      'https://$host/path'):
            with self.subTest(value=value):
                self.assertEqual(duplicates.parse('"~^/old$" "' + value + '";')[0].value, value)

    def test_bad_destination_prevents_pruning_any_file(self):
        for value in ('404', 'https:/example.org/path'):
            with self.subTest(value=value), tempfile.TemporaryDirectory() as d:
                good, bad = Path(d)/'good.conf', Path(d)/'bad.conf'
                original = '"~^/a$" "/a"; "~^/a$" "/b";\n'
                malformed = '"~^/bad$" "' + value + '";\n'
                good.write_text(original)
                bad.write_text(malformed)
                result = subprocess.run([sys.executable, str(SCRIPT), '--prune-shadowed',
                                         '--in-place', str(good), str(bad)], capture_output=True, text=True)
                self.assertEqual(result.returncode, 2)
                self.assertIn('destination', result.stderr)
                self.assertEqual(good.read_text(), original)
                self.assertEqual(bad.read_text(), malformed)
                self.assertFalse(good.with_suffix('.conf.bak').exists())

    def test_malformed_input_is_not_silently_skipped(self):
        for text in ('+"~^/robots.txt$" "/robots.txt";', '"a" "b";',
                     '"~^/a$" "/a"', '"~^/a$" "/a" extra;', '"~^/a$" "unterminated'):
            with self.subTest(text=text), self.assertRaises(ValueError):
                duplicates.parse(text)

    def test_cli_prunes_only_shadowed_directive_and_preserves_mode(self):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / 'map.conf'
            original = '"~^/a$" "/first";\n"~^/a$" "/second"; "~^/b$" "/keep#tag";\n'
            path.write_text(original)
            path.chmod(0o644)
            command = [sys.executable, str(SCRIPT)]
            lint = subprocess.run(command + [str(path)], capture_output=True)
            self.assertEqual(lint.returncode, 1)
            result = subprocess.run(command + ['--prune-shadowed', '--in-place', str(path)], capture_output=True)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual([(e.key, e.value) for e in duplicates.parse(path.read_text())],
                             [('~^/a$', '/first'), ('~^/b$', '/keep#tag')])
            self.assertEqual(path.with_suffix('.conf.bak').read_text(), original)
            self.assertEqual(path.stat().st_mode & 0o777, 0o644)
            self.assertEqual(subprocess.run(command + [str(path)], capture_output=True).returncode, 0)

    def test_parse_failure_prevents_any_write(self):
        with tempfile.TemporaryDirectory() as d:
            good, bad = Path(d)/'good.conf', Path(d)/'bad.conf'
            original = '"~^/a$" "/a"; "~^/a$" "/b";\n'
            good.write_text(original)
            bad.write_text('+"~^/bad$" "/bad";\n')
            result = subprocess.run([sys.executable, str(SCRIPT), '--prune-shadowed', '--in-place', str(good), str(bad)], capture_output=True)
            self.assertEqual(result.returncode, 2)
            self.assertEqual(good.read_text(), original)
            self.assertFalse(good.with_suffix('.conf.bak').exists())


if __name__ == '__main__':
    output = io.StringIO()
    result = unittest.TextTestRunner(stream=output, verbosity=2).run(
        unittest.defaultTestLoader.loadTestsFromModule(sys.modules[__name__]))
    if not result.wasSuccessful():
        sys.stderr.write(output.getvalue())
        sys.exit(1)
