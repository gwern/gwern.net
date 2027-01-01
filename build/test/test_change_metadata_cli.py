#!/usr/bin/env python3
"""Run against a compiled changeMetadata executable; no site data/network needed."""
import fcntl
import os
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
        (self.root / 'doc').mkdir()
        for name in ['curated.png', 'half.jpg', 'auto.svg', 'new.png']:
            (self.root / 'doc' / name).write_bytes(b'image fixture')

    def write(self, name, content):
        (self.metadata / (name + '.gtx')).write_text(content)

    def read(self, name):
        return (self.metadata / (name + '.gtx')).read_bytes()

    def snapshot(self):
        return {p.name: p.read_bytes() for p in self.metadata.glob('*.gtx')}

    def run_cli(self, *args, succeeds=True):
        result = subprocess.run([EXECUTABLE, '--root', str(self.root), *args],
                                capture_output=True, text=True, timeout=20)
        if succeeds:
            self.assertEqual(result.returncode, 0, result.stderr)
        else:
            self.assertNotEqual(result.returncode, 0, result.stdout)
        return result

    def test_checked_misc_is_atomic_and_repairable(self):
        self.write('half', entry('/doc/half.jpg', '[("doi","/10.1234/old")]'))
        original = self.snapshot()
        for args in [('doi=not/a-doi',), ('doii=10.1234/typo',),
                     ('--dry-run', 'thumbnail-text=orphan',), ('status=draft',)]:
            self.run_cli(*args, '/doc/half.jpg', succeeds=False)
            self.assertEqual(self.snapshot(), original)
        batch = self.root / 'edits.tsv'
        batch.write_text('/doc/curated.png\tstatus\tdraft\n/doc/half.jpg\tthumbnail-css\tinvert\n')
        self.run_cli('--batch', str(batch), succeeds=False)
        self.assertEqual(self.snapshot(), original)
        self.assertEqual(list(self.metadata.glob('changeMetadata-backup-*')), [])
        self.run_cli('doi=10.1234/old', 'thumbnail-text=alt', 'thumbnail=/doc/half.jpg', '/doc/half.jpg')
        saved = self.read('half')
        self.assertIn(b'("doi","10.1234/old")', saved)
        self.run_cli('--delete', 'thumbnail', '/doc/half.jpg', succeeds=False)
        self.assertEqual(self.read('half'), saved)
        self.run_cli('--delete', 'doi', '/doc/half.jpg')
        self.assertNotIn(b'("doi",', self.read('half'))

    def test_invalid_id_is_atomic_and_repairable(self):
        original = self.snapshot()
        batch = self.root / 'edits.tsv'
        batch.write_text('/doc/curated.png\tnote\tvalid\n/doc/half.jpg\tid\tbad/id\n')
        for args in [('id=bad/id', '/doc/half.jpg'), ('--batch', str(batch)),
                     ('--dry-run', 'id=2024-02-29', '/doc/half.jpg')]:
            result = self.run_cli(*args, succeeds=False)
            self.assertIn('Invalid GTX ID', result.stderr)
            self.assertEqual(self.snapshot(), original)
            self.assertEqual(list(self.metadata.glob('changeMetadata-backup-*')), [])
        self.write('half', entry('/doc/half.jpg', '[("id","bad/id")]'))
        self.run_cli('--delete', 'id', '/doc/half.jpg')
        self.assertNotIn(b'bad/id', self.read('half'))
        self.run_cli('id=good-test', '/doc/half.jpg')
        self.assertIn(b'("id","good-test")', self.read('half'))

    def test_auto_noop_neither_promotes_nor_backs_up(self):
        before = self.snapshot()
        times = {p: p.stat().st_mtime_ns for p in self.metadata.glob('*.gtx')}
        self.run_cli('--delete', 'absent', '/doc/auto.svg')
        self.run_cli('id=stable-link-id', '/doc/auto.svg')
        self.assertEqual(before, self.snapshot())
        self.assertEqual(times, {p: p.stat().st_mtime_ns for p in times})
        self.assertEqual(list(self.metadata.glob('changeMetadata-backup-*')), [])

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

    def test_single_url_preserves_everything_outside_kv(self):
        url = '/doc/été'
        other = entry(url + '-longer', 'unparsed extra words').replace(
            'Original title', url).replace('<p>Original abstract.</p>', '  α---\n' + url + '\n---text ')
        for nl in ['\n', '\r\n']:
            for place in range(3):
                with self.subTest(newline=nl, place=place):
                    def contents(kv):
                        records = [other, other]
                        records.insert(place, entry(url, kv))
                        return ''.join(records).rstrip('\n').replace('\n', nl)
                    self.write('full', contents('stable-id'))
                    path = self.metadata / 'full.gtx'
                    path.chmod(0o640)
                    self.run_cli('description=1', 'title=2', url)
                    self.assertEqual(self.read('full'), contents(
                        '[("id","stable-id"),("title","2"),("description","1")]').encode())
                    self.assertEqual(path.stat().st_mode & 0o777, 0o640)

    def test_unrelated_malformed_records_abort_before_backup(self):
        for bad in [b'---\n', b'---\n/short\nx\n', entry('/a\u2003b').encode(),
                    entry('/abc').encode().replace(b'abstract', b'\xff')]:
            with self.subTest(bad=bad):
                (self.metadata / 'auto.gtx').write_bytes(entry('/ok').encode() + bad)
                before = self.snapshot()
                for options in [(), ('--dry-run',)]:
                    self.run_cli(*options, 'note=changed', '/doc/curated.png', succeeds=False)
                    self.assertEqual(self.snapshot(), before)
                    self.assertFalse((self.metadata / '.changeMetadata.lock').exists())
                    self.assertEqual(list(self.metadata.glob('changeMetadata-backup-*')), [])

    def test_promotion_adopts_destination_newlines(self):
        for src, dest in [('\r\n', '\n'), ('\n', '\r\n')]:
            with self.subTest(src=src):
                self.write('auto', (entry('/a') + entry('/b') + entry('/c')).replace('\n', src))
                self.write('half', entry('/d').replace('\n', dest))
                self.run_cli('note=keep', '/b')
                self.assertEqual(self.read('auto'), (entry('/a') + entry('/c')).replace('\n', src).encode())
                # The final newline before the next separator belongs to the separator.
                expected = entry('/d') + '\n' + entry('/b', '[("note","keep")]').rstrip('\n')
                self.assertEqual(self.read('half'), expected.replace('\n', dest).encode())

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
        self.write('auto', entry('/doc/curated.png', '10.1000/lower') * 2)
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

    def test_read_only_destination_aborts_whole_batch(self):
        path = self.metadata / 'half.gtx'
        path.chmod(0o444)
        if os.access(path, os.W_OK):
            self.skipTest('User can write files with no write bits')
        before = self.snapshot()
        args = ('note=added', '/doc/curated.png', '/doc/half.jpg')
        self.run_cli('--dry-run', *args)
        result = self.run_cli(*args, succeeds=False)
        self.assertIn('read-only GTX file', result.stderr)
        self.assertEqual(before, self.snapshot())
        self.assertFalse((self.metadata / '.changeMetadata.lock').exists())
        self.assertEqual(list(self.metadata.glob('changeMetadata-backup-*')), [])

    def test_lock_refuses_concurrent_writer(self):
        before = self.snapshot()
        fd = os.open(self.metadata, os.O_RDONLY | os.O_DIRECTORY)
        try:
            fcntl.flock(fd, fcntl.LOCK_EX)
            result = self.run_cli('invert=true', '/doc/curated.png', succeeds=False)
            self.assertIn('GTX lock', result.stderr)
            self.assertEqual(before, self.snapshot())
            self.assertEqual(list(self.metadata.glob('changeMetadata-backup-*')), [])
        finally:
            os.close(fd)
        self.run_cli('invert=true', '/doc/curated.png')
        self.assertNotEqual(before, self.snapshot())

    def test_missing_local_images_reject_entire_batch_before_writes(self):
        (self.root / 'doc' / 'curated.png').unlink()
        before = self.snapshot()
        batch = self.root / 'edits.tsv'
        batch.write_text('/doc/new.png\tinvert\ttrue\n'
                         '/doc/curated.png\tinvert\tfalse\n'
                         '/doc/absent.png\tinvert\ttrue\n')
        for arguments in [('--dry-run',), ()]:
            with self.subTest(arguments=arguments):
                result = self.run_cli(*arguments, '--batch', str(batch), succeeds=False)
                self.assertIn(str(self.root / 'doc' / 'curated.png'), result.stderr)
                self.assertIn(str(self.root / 'doc' / 'absent.png'), result.stderr)
                self.assertEqual(before, self.snapshot())
                self.assertEqual(list(self.metadata.glob('changeMetadata-backup-*')), [])
                self.assertFalse((self.metadata / '.changeMetadata.lock').exists())

    def test_filename_case_is_preserved_not_guessed(self):
        (self.root / 'doc' / 'Upper.PNG').write_bytes(b'image fixture')
        before = self.snapshot()
        result = self.run_cli('invert=true', '/doc/Upper.png', succeeds=False)
        self.assertIn('filename/case', result.stderr)
        self.assertIn(str(self.root / 'doc' / 'Upper.png'), result.stderr)
        self.assertEqual(before, self.snapshot())
        self.run_cli('invert=true', '/doc/Upper.PNG')
        self.assertIn(b'/doc/Upper.PNG\n', self.read('half'))
        self.assertNotIn(b'/doc/Upper.png\n', self.read('half'))

    def test_url_escaped_local_path_is_checked_without_changing_key(self):
        filename = 'space + é #.png'
        (self.root / 'doc' / filename).write_bytes(b'image fixture')
        key = '/doc/space%20+%20%C3%A9%20%23.png'
        self.run_cli('invert=true', 'https://gwern.net' + key + '?size=3#zoom')
        self.assertIn(key.encode() + b'\n', self.read('half'))

    def test_deleting_invert_from_missing_file_is_allowed(self):
        (self.root / 'doc' / 'curated.png').unlink()
        self.write('me', entry('/doc/curated.png', '[("note","preserve"),("invert","True")]'))
        self.run_cli('--delete', 'invert', '/doc/curated.png')
        self.assertEqual(self.read('me'), entry('/doc/curated.png', '[("note","preserve")]').encode())

    def test_literal_percent_and_hash_filenames_remain_usable(self):
        for filename in ['literal%20.png', 'hash#inside.png']:
            with self.subTest(filename=filename):
                (self.root / 'doc' / filename).write_bytes(b'image fixture')
                key = '/doc/' + filename
                self.run_cli('invert=true', key)
                self.assertIn(key.encode() + b'\n', self.read('half'))
        # A stray '%' is not a valid URL (`decodeURIComponent` throws an exception), so it must be escaped:
        (self.root / 'doc' / '100%.png').write_bytes(b'image fixture')
        self.run_cli('invert=true', '/doc/100%.png', succeeds=False)
        self.run_cli('invert=false', '/doc/100%25.png')
        self.assertIn(b'/doc/100%25.png\n', self.read('half'))

    def test_encoded_escape_never_checks_outside_root(self):
        outside = self.root.parent / (self.root.name + '-outside.png')
        outside.write_bytes(b'image fixture')
        self.addCleanup(outside.unlink)
        key = '/%2e%2e/' + outside.name
        before = self.snapshot()
        self.run_cli('invert=true', key, succeeds=False)
        self.assertEqual(before, self.snapshot())

    def test_external_and_other_metadata_do_not_require_local_files(self):
        external = 'https://example.invalid/image.png?crop=1'
        self.run_cli('invert=false', external)
        self.assertIn(external.encode() + b'\n', self.read('half'))
        self.run_cli('note=preserve', '/doc/no-such-image.png')
        self.assertIn(b'/doc/no-such-image.png\n', self.read('half'))

    def test_invalid_encoded_local_paths_fail_without_writes(self):
        before = self.snapshot()
        for path in ['/doc/bad%FF.png', '/doc/bad%GG.png', '/doc/%2e%2e/../escape.png']:
            with self.subTest(path=path):
                result = self.run_cli('invert=true', path, succeeds=False)
                self.assertIn(path, result.stderr)
                self.assertEqual(before, self.snapshot())

    def test_abstract_and_drafts(self):
        before = self.snapshot()
        self.run_cli('abstract=<p>open', '/doc/curated.png', succeeds=False)
        self.assertEqual(before, self.snapshot())
        self.run_cli('abstract=<p>A = 1.</p>\n<p>B.</p>', '/doc/curated.png')
        self.assertEqual(self.read('me'), before['me.gtx'].replace(b'<p>Original abstract.</p>', b'<p>A = 1.</p>\n<p>B.</p>'))
        drafts = self.root / 'drafts.gtx'
        drafts.write_text('---\n/doc/auto.svg\n\n\n1999-05-06\n2027-01-01\n\n\n<p>Draft.</p>\n')
        self.run_cli('--dry-run', '--gtx', str(drafts))
        self.assertEqual(self.read('auto'), before['auto.gtx'])
        self.run_cli('--gtx', str(drafts))
        self.assertEqual(self.read('auto'), b'')
        self.assertTrue(self.read('half').endswith(b'<p>Draft.</p>\n'))
        self.assertIn(b'/doc/auto.svg\nOriginal title\nUnnormalized_Author\n1999-05-06\n2000-01-02\n', self.read('half'))
        self.run_cli('--delete', 'abstract', '/doc/curated.png')
        self.assertNotIn(b'<p>', self.read('me'))


if __name__ == '__main__':
    unittest.main()
