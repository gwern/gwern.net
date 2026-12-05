#!/usr/bin/env python3
"""Run against a compiled changeMetadata executable; no site data/network needed."""
import pathlib
import subprocess
import sys
import tempfile
import unittest

EXECUTABLE = str(pathlib.Path(sys.argv.pop(1)).resolve())


def entry(url, kv='', date='2000-01-02'):
    return '\n'.join(['---', url, 'Original title', 'Unnormalized_Author', '1999',
                      date, kv, 'first/tag second/tag', '<p>Original abstract.</p>', ''])


class ChangeMetadataTest(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = pathlib.Path(self.temporary.name)
        self.metadata = self.root / 'metadata'
        self.metadata.mkdir()
        self.write('me', entry('/doc/curated.png', '[("note","preserve")]'))
        self.write('full', '')
        self.write('half', entry('/doc/half.jpg', '10.1000/xyz'))
        self.write('auto', entry('/doc/auto.svg', 'stable-link-id'))

    def write(self, name, content):
        (self.metadata / (name + '.gtx')).write_text(content)

    def read(self, name):
        return (self.metadata / (name + '.gtx')).read_bytes()

    def snapshot(self):
        return {p.name: p.read_bytes() for p in self.metadata.glob('*.gtx')}

    def run_cli(self, *args, succeeds=True):
        result = subprocess.run([EXECUTABLE, '--root', str(self.root), *args],
                                capture_output=True, text=True)
        if succeeds:
            self.assertEqual(result.returncode, 0, result.stderr)
        else:
            self.assertNotEqual(result.returncode, 0, result.stdout)
        return result

    def test_batch_and_idempotence(self):
        original = self.snapshot()
        batch = self.root / 'edits.tsv'
        batch.write_text('/doc/curated.png\tinvert\ttrue\n'
                         '/doc/curated.png\tinvert\ttRuE\n'
                         '/doc/auto.svg\tinvert\tfAlSe\n'
                         '/doc/new.png\tinvert\ttrue\n')
        self.run_cli('--dry-run', '--batch', str(batch))
        self.assertEqual(original, self.snapshot())
        self.assertEqual(list(self.metadata.glob('changeMetadata-backup-*')), [])
        self.run_cli('--batch', str(batch))
        self.assertEqual(self.read('me'), original['me.gtx'].replace(
            b'[("note","preserve")]', b'[("note","preserve"),("invert","True")]'))
        self.assertEqual(self.read('full'), original['full.gtx'])
        self.assertTrue(self.read('half').startswith(original['half.gtx']))
        self.assertIn(b'[("id","stable-link-id"),("invert","False")]', self.read('half'))
        self.assertIn(b'/doc/new.png', self.read('half'))
        self.assertEqual(self.read('auto'), b'')
        backups = list(self.metadata.glob('changeMetadata-backup-*'))
        self.assertEqual(len(backups), 1)
        self.assertEqual((backups[0] / 'auto.gtx').read_bytes(), original['auto.gtx'])
        after = self.snapshot()
        mtimes = {p.name: p.stat().st_mtime_ns for p in self.metadata.glob('*.gtx')}
        batch.write_text('/doc/curated.png\tinvert\tTrue\n'
                         '/doc/auto.svg\tinvert\tFALSE\n'
                         '/doc/new.png\tinvert\ttRuE\n')
        self.run_cli('--batch', str(batch))
        self.assertEqual(after, self.snapshot())
        self.assertEqual(mtimes, {p.name: p.stat().st_mtime_ns for p in self.metadata.glob('*.gtx')})
        self.assertEqual(len(list(self.metadata.glob('changeMetadata-backup-*'))), 1)

    def test_invert_case_variants(self):
        for value, canonical in [('True', 'True'), ('true', 'True'), ('tRuE', 'True'),
                                 ('False', 'False'), ('FALSE', 'False'), ('fAlSe', 'False')]:
            with self.subTest(value=value):
                self.run_cli('invert=' + value, '/doc/curated.png')
                self.assertEqual(self.read('me'), entry(
                    '/doc/curated.png', '[("note","preserve"),("invert","' + canonical + '")]').encode())

    def test_conflicting_boolean_batch_writes_nothing(self):
        before = self.snapshot()
        batch = self.root / 'edits.tsv'
        batch.write_text('/doc/curated.png\tinvert\ttRuE\n'
                         '/doc/curated.png\tinvert\tFALSE\n')
        result = self.run_cli('--batch', str(batch), succeeds=False)
        self.assertIn('Conflicting batch values', result.stderr)
        self.assertEqual(before, self.snapshot())
        self.assertEqual(list(self.metadata.glob('changeMetadata-backup-*')), [])

    def test_invalid_batch_writes_nothing(self):
        before = self.snapshot()
        batch = self.root / 'edits.tsv'
        batch.write_text('/doc/curated.png\tinvert\ttrue\n/doc/new.jpg\tinvert\tmaybe\n')
        self.run_cli('--batch', str(batch), succeeds=False)
        self.assertEqual(before, self.snapshot())
        self.assertFalse((self.metadata / '.changeMetadata.lock').exists())

    def test_duplicate_target_preserves_every_record(self):
        self.write('half', entry('/doc/half.jpg', '10.1000/a') + entry('/doc/half.jpg', '10.1000/b'))
        before = self.snapshot()
        self.run_cli('invert=true', '/doc/half.jpg', succeeds=False)
        self.assertEqual(before, self.snapshot())

    def test_precedence_keeps_lower_copies(self):
        self.write('auto', entry('/doc/curated.png', '10.1000/lower'))
        auto = self.read('auto')
        self.run_cli('invert=true', '/doc/curated.png')
        self.assertEqual(self.read('auto'), auto)

    def test_delete_and_quoted_value(self):
        self.run_cli('note=tRuE', '/doc/half.jpg')
        self.assertIn(b'("note","tRuE")', self.read('half'))
        self.run_cli('note=contains "quotes" and a \\ slash', '/doc/half.jpg')
        self.assertIn(b'contains \\"quotes\\" and a \\\\ slash', self.read('half'))
        self.run_cli('--delete', 'note', '/doc/half.jpg')
        self.assertIn(b'[("doi","10.1000/xyz")]', self.read('half'))

    def test_lock_refuses_concurrent_writer(self):
        (self.metadata / '.changeMetadata.lock').mkdir()
        before = self.snapshot()
        self.run_cli('invert=true', '/doc/curated.png', succeeds=False)
        self.assertEqual(before, self.snapshot())


if __name__ == '__main__':
    unittest.main()
