#!/usr/bin/env python3
"""Run against a compiled generateBacklinks executable in a disposable ~/wiki."""
import ast
import io
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from urllib.parse import quote

EXEC = str(Path(sys.argv.pop(1)).resolve())
PAGES = ['t', 'u', 'v', 'a', 'b', 'one', 'two', 'three', 'four', 'target', 'paper', 'new', 'old', 'ordinary', 'aa', 'zz']
UNLINKED_RECORD = '---\n/unlinked\nA record\n\n2020\n2020\n\n\nNo links.\n'
MISSING = 'links to or from local files which do not exist (not recorded)'


class BacklinksTest(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.home = Path(temporary.name)
        self.root = self.home / 'wiki'
        self.meta = self.root / 'metadata'
        self.meta.mkdir(parents=True)
        (self.root / 'doc').mkdir()
        self.db = self.meta / 'backlinks.hs'
        for name in ['me', 'full', 'half', 'auto']:
            (self.meta / (name + '.gtx')).write_text(UNLINKED_RECORD)
        # Pages which the tests link to: a link to a nonexistent page is not recorded. (Without '.md', so they are not sources.)
        for name in PAGES:
            (self.root / name).touch()

    def run_build(self, files=(), full=False, success=True, empty=False):
        result = subprocess.run([EXEC] + (['--full'] if full else []) + (['--empty'] if empty else []),
                                input=''.join(f + '\n' for f in files),
                                env={**os.environ, 'HOME': str(self.home)},
                                capture_output=True, text=True)
        self.assertEqual(result.returncode == 0, success, result.stdout + result.stderr)
        return result.stdout + result.stderr

    def callers(self):
        return {target: dict(groups) for target, groups in ast.literal_eval(self.db.read_text())}

    def html(self, key):
        return self.meta / 'annotation' / 'backlink' / (quote(key, safe='')[:246] + '.html')

    def assert_rejected_without_writes(self, files, *diagnostics, full=False):
        def snapshot():
            return {p: (p.stat().st_ino, p.stat().st_mtime_ns, p.read_bytes())
                    for p in self.root.rglob('*') if p.is_file() and p.name != 'lock'}
        before = snapshot()
        output = self.run_build(files, full=full, success=False)
        self.assertEqual(snapshot(), before)
        for message in diagnostics:
            self.assertIn(message, output)

    def test_sources_fragments_and_deletions(self):
        a = self.root / 'a.md'
        a.write_text('[ordinary](/t) [explicit](/u#section){#figure.2} [skip](/ignore){.backlink-not}\n')
        (self.root / 'doc/b.html').write_text('<a href="/t">t</a><a href="">empty</a>')
        (self.root / 'off.md').write_text('---\nbacklink: false\n---\n\n[ignored](/off-target)\n')
        self.run_build(['a.md', 'doc/b.html', 'off.md'])
        self.assertEqual(self.callers(), {'/t': {'/t': ['/a', '/doc/b.html']},
                                          '/u': {'/u#section': ['/a#figure.2']}})
        self.assertIn('href="/a#figure.2"', self.html('/u').read_text())
        self.assertIn('data-target-id="figure.2"', self.html('/u').read_text())
        old = self.db.read_bytes()
        self.run_build(['./a.md'], full=False)
        self.assertEqual(self.db.read_bytes(), old)
        a.write_text('[only](/v)')
        self.run_build(['a.md'])
        self.assertEqual(self.callers(), {'/t': {'/t': ['/doc/b.html']}, '/v': {'/v': ['/a']}})
        self.assertFalse(self.html('/u').exists())
        (self.root / 'doc/b.html').unlink()
        self.run_build(['doc/b.html'])
        self.assertFalse(self.html('/t').exists())
        self.run_build([], full=True, empty=True)
        self.assertEqual(self.callers(), {})
        self.assertFalse(self.html('/v').exists())

    def test_backlink_flag_is_a_boolean(self):
        path = self.root / 'flag.md'
        for spelling in ('false', '"False"', "'FALSE'"):
            path.write_text(f'---\nbacklink: {spelling}\n...\n\n[ignore](/ignored)\n')
            self.run_build(['flag.md'])
            self.assertEqual(self.callers(), {})
        path.write_text('---\nbacklink: flase\n...\n\n[ignore](/ignored)\n')
        self.assert_rejected_without_writes(['flag.md'], 'backlink requires')

    def test_checked_full_manifest_and_incremental_routes(self):
        self.assert_rejected_without_writes([], "incomplete", "--empty", full=True)
        a = self.root / 'a b.md'
        a.write_text('[one](/one)')
        b = self.root / 'b.md'
        b.write_text('[two](/two)')
        html = self.root / 'doc/c.html'
        html.write_text('<a href="/three">third</a>')
        (self.root / 'doc/archive.html').write_text('<a href="/never">archive</a>')
        self.assert_rejected_without_writes([a.name], 'omitted', b.name, full=True)
        files = [a.name, b.name, 'doc/c.html']
        self.run_build(files + ['./b.md'], full=True)
        self.assertEqual(set(self.callers()), {'/one','/two','/three'})
        self.assert_rejected_without_writes([], 'incomplete', full=True)
        self.assert_rejected_without_writes(files[:-1], 'omitted', 'doc/c.html', full=True)
        self.assert_rejected_without_writes(files + ['missing.md'], 'missing listed source', full=True)
        self.assert_rejected_without_writes([a.name,'doc/c.html'], 'omitted', b.name, full=True)
        other = self.root / 'a-b.md'
        other.write_text('[four](/four)')
        self.assert_rejected_without_writes([other.name], 'conflicting source routes', a.name, other.name)
        self.assert_rejected_without_writes(files + [other.name], 'conflicting source routes', full=True)
        other.unlink()
        b.unlink()
        self.run_build([a.name,'doc/c.html'], full=True)
        self.assertEqual(set(self.callers()), {'/one','/three'})
        self.assertFalse(self.html('/two').exists())

    def test_markdown_caller_uses_published_page_route(self):
        name = "Alice's Day, Two.md"
        second = self.root / 'paper-v2.md'
        second.write_text('No links.')
        (self.root / name).write_text('[a](/target){#custom} [paper](/paper-v2)')
        def check_diagnostics(output):
            self.assertNotIn(MISSING, output)
        check_diagnostics(self.run_build([name, second.name], full=True))
        check_diagnostics(self.run_build())
        second.unlink()
        self.assertIn(MISSING + ':\x1b[0m "/paper-v2" ← /Alices-Day-Two', self.run_build([second.name]))
        self.assertNotIn('/paper-v2', self.callers())
        self.assertEqual(self.callers()['/target'], {'/target': ['/Alices-Day-Two#custom']})
        self.assertIn('href="/Alices-Day-Two#custom"', self.html('/target').read_text())

    def test_deleted_source_is_forgotten_without_being_listed(self):
        # The nightly job lists only the files which exist, so a deleted essay is never named.
        (self.root / 'keep.md').write_text('[t](/t)')
        (self.root / 'gone.md').write_text('[t](/t) [u](/u)')
        self.run_build(['keep.md', 'gone.md'])
        self.assertEqual(self.callers(), {'/t': {'/t': ['/gone', '/keep']}, '/u': {'/u': ['/gone']}})
        (self.root / 'gone.md').unlink()
        output = self.run_build(['keep.md'])
        self.assertIn('dropping the links of deleted files', output)
        self.assertNotIn(MISSING, output)
        self.assertEqual(self.callers(), {'/t': {'/t': ['/keep']}})
        self.assertFalse(self.html('/u').exists())
        self.assertNotIn('deleted files', self.run_build(['keep.md']))

    def test_missing_pages_are_reported_but_not_recorded(self):
        (self.root / 'script').touch()  # no extension
        (self.root / '_site').mkdir()
        (self.root / '_site/all.md.txt').touch()  # generated
        page = self.root / 'a.md'
        page.write_text('[1](/t) [2](/typo#x) [3](/doc/typo.pdf#page=2) [4](/script) [5](/all.md.txt) [6](https://example.org/typo)')
        # an annotation of a nonexistent file is not a caller, either:
        (self.meta / 'me.gtx').write_text('---\n/doc/lost.pdf\nLost\n\n2020\n2020\n\n\n<a href="/u">u</a>\n')
        output = self.run_build(['a.md'])
        for missing, caller in [('/typo', '/a'), ('/doc/typo.pdf', '/a'), ('/doc/lost.pdf', '/doc/lost.pdf')]:
            self.assertIn(f'"{missing}" ← {caller}', output)
        self.assertEqual((output.count(MISSING), output.count(' ← ')), (1, 3))
        self.assertEqual(set(self.callers()), {'/t', '/script', '/all.md.txt', 'https://example.org/typo'})
        self.assertFalse(self.html('/typo').exists())
        (self.root / 'typo.md').touch()  # once it exists, it is recorded
        self.run_build(['a.md', 'typo.md'])
        self.assertEqual(self.callers()['/typo'], {'/typo#x': ['/a']})

    def test_dotted_essay_name_is_rejected(self):
        # An essay's name has no dot: an extension outside Config.FileExtension is an error, not a guess between essay & file.
        (self.root / 'a.md').write_text('[paper](/paper.v2)')
        (self.root / 'paper.v2').touch()
        self.assertIn('unknown file extension', self.run_build(['a.md'], success=False))

    def test_external_markdown_and_nested_site_urls(self):
        targets = ['https://example.org/README.md',
                   'https://example.org/link?source=https://gwern.net/essay']
        (self.root / 'a.md').write_text(' '.join('[x](' + t + ')' for t in targets))
        self.run_build(['a.md'])
        self.assertEqual(set(self.callers()), set(targets))

    def test_metadata_and_file_have_overlapping_source_identity(self):
        a = self.root / 'a.md'
        a.write_text('[paper](/paper)')
        gtx = self.meta / 'me.gtx'
        gtx.write_text('---\n/a\nAn essay\n\n2020\n2020\n\n\n<a href="/paper">paper</a>\n')
        self.run_build(['a.md'], full=True)
        self.assertEqual(self.callers()['/paper'], {'/paper': ['/a']})
        a.write_text('no links')
        self.run_build(['a.md'])
        self.assertEqual(self.callers()['/paper'], {'/paper': ['/a']})
        gtx.write_text(UNLINKED_RECORD)
        self.run_build()
        self.assertEqual(self.callers(), {})
        self.assertFalse(self.html('/paper').exists())

    def test_legacy_duplicate_groups_and_full_migration(self):
        self.db.write_text('[("/t",[("/t#x",["/a","/a"])]),("/t",[("/t#x",["/b"]),("/t#y",["/b"])])]')
        self.run_build()
        self.assertEqual(self.callers(), {'/t': {'/t#x': ['/a', '/b'], '/t#y': ['/b']}})
        self.run_build([], full=True, empty=True)
        self.assertEqual(self.callers(), {})
        self.assertFalse(self.html('/t').exists())

    def test_spellings_of_a_target_are_one_row(self):
        good, bad = 'https://a.org/~b/c', 'https://a.org/%7Eb/c'
        (self.root / 'a.md').write_text(f'[x]({bad}#one) [y]({good}#one) [z](https://gwern.net/t)')
        # An old database's spelling is not kept, nor the fragment which was named by it; no `--full` is needed.
        self.db.write_text(f'[("{bad}",[("{bad}",["/b"])])]')
        self.html(bad).parent.mkdir(parents=True)
        self.html(bad).write_text('old')
        self.run_build(['a.md'])
        self.assertEqual(self.callers(), {good: {good: ['/b'], good + '#one': ['/a']}, '/t': {'/t': ['/a']}})
        self.assertFalse(self.html(bad).exists())
        self.assertTrue(self.html(good).is_file())

    def test_invalid_stored_rows_fail_even_with_a_warm_cache(self):
        source = self.root / 'a.md'
        source.write_text('[old](/old)')
        self.run_build(['a.md'], full=True)
        source.write_text('[new](/new)')
        for key, target, caller, reason in [
                ('/t', '', '/a', 'empty target'),
                ('/t', '#local', '/a', 'fragment-only target'),
                ('/t', '/t#part', '', 'caller has no base URL'),
                ('/wrong', '/t#part', '/a', 'target does not match key'),
                ('', '/t', '/a', 'invalid base')]:
            with self.subTest(key=key, target=target, caller=caller):
                self.db.write_text(f'[("{key}",[("{target}",["{caller}"])])]')
                self.assert_rejected_without_writes(
                    ['a.md'], 'metadata/backlinks.hs', reason, f'key="{key}"',
                    f'target="{target}"', f'caller="{caller}"', '--full')

    def test_check_reports_all_bad_keys_without_creating_state(self):
        def check():
            return subprocess.run([EXEC, '--check'], env={**os.environ, 'HOME': str(self.home)},
                                  capture_output=True, text=True, stdin=subprocess.DEVNULL)
        self.db.write_text('[("/left",[("/t",["/x"])]),("/right",[("/u",["/y"])])]')
        before = self.db.read_bytes()
        result = check()
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(result.stderr.count('target does not match key'), 2)
        self.assertEqual(self.db.read_bytes(), before)
        self.assertFalse((self.root / '.backlinks').exists())
        (self.root / 'a.md').write_text('[link](/t#anchor)')
        self.run_build(['a.md'], full=True)
        rebuilt = self.db.read_bytes()
        self.assertEqual(check().returncode, 0)
        self.run_build()
        self.assertEqual(self.db.read_bytes(), rebuilt)

    def test_full_rebuild_recovers_without_retiring_untrusted_keys(self):
        self.db.write_text('[("",[("#local",["/a"])]),("/wrong",[("/t#part",["/a"])]),'
                           '("/old",[("/old",["/b"])])]')
        self.html('').parent.mkdir(parents=True)
        for key in ['', '/wrong', '/old']:
            self.html(key).write_text('original')
        (self.root / 'a.md').write_text('[local](#intro) [valid](/t#part)')
        self.assert_rejected_without_writes(['a.md'], 'metadata/backlinks.hs')
        output = self.run_build(['a.md'], full=True)
        self.assertIn('preserving files during --full:\x1b[0m metadata/backlinks.hs', output)
        self.assertIn('key=""', output)
        self.assertIn('key="/wrong"', output)
        self.assertEqual(self.callers(), {'/t': {'/t#part': ['/a']}})
        self.assertEqual(self.html('').read_text(), 'original')
        self.assertEqual(self.html('/wrong').read_text(), 'original')
        self.assertFalse(self.html('/old').exists())
        self.assertNotIn('preserving files during --full:\x1b[0m metadata/backlinks.hs', self.run_build())

    def test_cache_requires_exactly_one_binary_value(self):
        source = self.root / 'a.md'
        source.write_text('[old](/old)')
        self.run_build(['a.md'], full=True)
        source.write_text('[new](/new)')
        cache = self.root / '.backlinks/file-edges-v1'
        original = cache.read_bytes()
        for damaged in [original + b'junk', original * 2, original[:-1]]:
            cache.write_bytes(damaged)
            self.assert_rejected_without_writes(['a.md'], 'file-edges-v1')
        # A complete source manifest can replace an unreadable edge cache.
        self.run_build(['a.md'], full=True)
        self.assertEqual(self.callers()['/new'], {'/new': ['/a']})

    def test_invalid_cached_edge_names_source_before_any_writes(self):
        source = self.root / 'a.md'
        source.write_text('[old](/old)')
        (self.root / 'z.md').write_text('[target](/zz#part)')
        self.run_build(['a.md', 'z.md'], full=True)
        source.write_text('[new](/new)')
        cache = self.root / '.backlinks/file-edges-v1'
        original = cache.read_bytes()
        # Keep the binary record lengths intact, but leave a fragment without a base.
        self.assertEqual(original.count(b'/zz#part'), 1)
        cache.write_bytes(original.replace(b'/zz#part', b'#zz#part'))
        self.assert_rejected_without_writes(
            ['a.md'], 'generated graph', 'fragment-only target', 'key=""',
            'target="#zz#part"', 'caller="/z"', 'source="z.md"')
        self.run_build(['a.md', 'z.md'], full=True)
        self.assertEqual(self.callers()['/zz'], {'/zz#part': ['/z']})

    def test_invalid_pending_key_cannot_drive_cleanup(self):
        (self.root / 'a.md').write_text('[target](/zz)')
        blocked = self.html('/zz')
        blocked.mkdir(parents=True)
        self.run_build(['a.md'], full=True, success=False)
        blocked.rmdir()
        pending = self.root / '.backlinks/pending-targets'
        original = pending.read_bytes()
        pending.write_bytes(original + b'junk')
        self.assert_rejected_without_writes(['a.md'], 'pending-targets', 'trailing bytes')
        self.assertEqual(original.count(b'/zz'), 1)
        pending.write_bytes(original.replace(b'/zz', b'#zz'))
        self.html('#zz').write_text('unowned')
        self.assert_rejected_without_writes(['a.md'], 'pending-targets', 'key="#zz"')
        output = self.run_build(['a.md'], full=True)
        self.assertIn('Warning (GenerateBacklinks.generate:', output)
        self.assertIn('pending-targets', output)
        self.assertFalse(pending.exists())
        self.assertEqual(self.html('#zz').read_text(), 'unowned')
        self.assertTrue(self.html('/zz').is_file())

    def test_legacy_collisions_preserve_files_and_allow_unrelated_updates(self):
        prefix = 'https://example.org/' + 'x' * 260
        first, second = prefix + 'a', prefix + 'b'
        source = self.root / 'a.md'
        source.write_text('[first](' + first + ') [ordinary](/ordinary)')
        self.run_build(['a.md'], full=True)

        def names(key):
            encoded = quote(key, safe='')
            return {self.root / ('metadata/annotation/backlink/' + encoded + '.html')[:274],
                    self.meta / 'annotation/backlink' / (encoded[:246] + '.html')}

        protected = names(first) | names(second)
        writer = self.html(first)
        self.assertTrue(writer.is_file())
        for path in protected:
            path.write_text('ambiguous fragment: ' + path.name)
        saved = {path: path.read_bytes() for path in protected}
        source.write_text('[first](' + first + ') [second](' + second + ') [new](/new)')
        output = self.run_build(['a.md'])
        self.assertIn('ambiguous backlink fragment paths', output)
        self.assertEqual({path: path.read_bytes() for path in protected}, saved)
        self.assertEqual(set(self.callers()), {first, second, '/new'})
        self.assertTrue(self.html('/new').is_file())
        self.assertFalse(self.html('/ordinary').exists())

        # The remaining sole owner can regenerate; its filename is still
        # protected from retirement because its earlier ownership was ambiguous.
        source.write_text('[first](' + first + ') [new](/new)')
        self.assertNotIn('ambiguous backlink fragment paths', self.run_build(['a.md']))
        self.assertIn('href="/a', writer.read_text())
        self.assertNotEqual(writer.read_bytes(), saved[writer])
        remaining = {path: path.read_bytes() for path in protected}
        source.write_text('No links.')
        self.run_build(['a.md'])
        self.assertEqual(self.callers(), {})
        self.assertFalse(self.html('/new').exists())
        self.assertEqual({path: path.read_bytes() for path in protected}, remaining)
        self.run_build([], full=True, empty=True)
        self.assertEqual({path: path.read_bytes() for path in protected}, remaining)

    def test_long_backlink_retirement(self):
        source = self.root / 'a.md'
        key = 'https://example.org/' + 'z' * 260
        source.write_text('[one](' + key + ')')
        self.run_build(['a.md'], full=True)
        current = self.html(key)
        old = self.root / ('metadata/annotation/backlink/' + quote(key, safe='') + '.html')[:274]
        self.assertTrue(current.is_file())
        self.assertFalse(old.exists())
        current.rename(old)
        self.run_build(['a.md'])
        self.assertTrue(current.is_file())
        source.write_text('none')
        self.run_build(['a.md'])
        self.assertFalse(current.exists())
        self.assertFalse(old.exists())

    def test_retry_after_partial_render(self):
        (self.root / 'a.md').write_text('[one](/aa) [two](/zz)')
        blocked = self.html('/zz')
        blocked.mkdir(parents=True)
        self.run_build(['a.md'], full=True, success=False)
        self.assertTrue(self.html('/aa').is_file())
        self.assertFalse(self.db.exists())
        blocked.rmdir()
        (self.root / 'a.md').write_text('[changed](/b)')
        self.run_build(['a.md'])
        self.assertEqual(self.callers(), {'/b': {'/b': ['/a']}})
        self.assertFalse(self.html('/aa').exists())


if __name__ == '__main__':
    stream = io.StringIO()
    result = unittest.TextTestRunner(stream=stream).run(
        unittest.defaultTestLoader.loadTestsFromTestCase(BacklinksTest))
    if not result.wasSuccessful():
        sys.stderr.write(stream.getvalue())
        sys.exit(1)
