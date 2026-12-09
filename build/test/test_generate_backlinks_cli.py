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
UNLINKED_RECORD = '---\n/unlinked\nA record\n\n2020\n2020\n\n\nNo links.\n'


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

    def run_build(self, files=(), full=False, success=True):
        result = subprocess.run([EXEC] + (['--full'] if full else []),
                                input=''.join(f + '\n' for f in files),
                                env={**os.environ, 'HOME': str(self.home)},
                                capture_output=True, text=True)
        self.assertEqual(result.returncode == 0, success, result.stdout + result.stderr)
        return result.stdout + result.stderr

    def callers(self):
        return {target: dict(groups) for target, groups in ast.literal_eval(self.db.read_text())}

    def html(self, key):
        return self.meta / 'annotation' / 'backlink' / (quote(key, safe='') + '.html')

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
        self.run_build([], full=True)
        self.assertEqual(self.callers(), {})
        self.assertFalse(self.html('/v').exists())

    def test_markdown_caller_uses_published_page_route(self):
        name = "Alice's Day, Two.md"
        dotted = self.root / 'paper.v2.md'
        dotted.write_text('No links.')
        (self.root / name).write_text('[a](/target){#custom} [paper](/paper.v2)')
        def check_diagnostics(output):
            self.assertNotIn('local file does not exist: Alices-Day-Two', output)
            self.assertNotIn('local file does not exist: paper.v2', output)
            self.assertIn('local file does not exist: target.md', output)
        check_diagnostics(self.run_build([name, dotted.name], full=True))
        check_diagnostics(self.run_build())
        dotted.unlink()
        self.assertIn('local file does not exist: paper.v2', self.run_build([dotted.name]))
        self.assertEqual(self.callers()['/target'], {'/target': ['/Alices-Day-Two#custom']})
        self.assertIn('href="/Alices-Day-Two#custom"', self.html('/target').read_text())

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
        self.run_build([], full=True)
        self.assertEqual(self.callers(), {})
        self.assertFalse(self.html('/t').exists())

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
        writer = self.root / ('metadata/annotation/backlink/' + quote(first, safe='') + '.html')[:274]
        self.assertTrue(writer.is_file())
        for path in protected:
            path.write_text('ambiguous fragment: ' + path.name)
        saved = {path: path.read_bytes() for path in protected}
        source.write_text('[first](' + first + ') [second](' + second + ') [new](/new)')
        output = self.run_build(['a.md'])
        self.assertIn('Ambiguous backlink fragment paths', output)
        self.assertEqual({path: path.read_bytes() for path in protected}, saved)
        self.assertEqual(set(self.callers()), {first, second, '/new'})
        self.assertTrue(self.html('/new').is_file())
        self.assertFalse(self.html('/ordinary').exists())

        # The remaining sole owner can regenerate; its filename is still
        # protected from retirement because its earlier ownership was ambiguous.
        source.write_text('[first](' + first + ') [new](/new)')
        self.assertNotIn('Ambiguous backlink fragment paths', self.run_build(['a.md']))
        self.assertIn('href="/a', writer.read_text())
        self.assertNotEqual(writer.read_bytes(), saved[writer])
        remaining = {path: path.read_bytes() for path in protected}
        source.write_text('No links.')
        self.run_build(['a.md'])
        self.assertEqual(self.callers(), {})
        self.assertFalse(self.html('/new').exists())
        self.assertEqual({path: path.read_bytes() for path in protected}, remaining)
        self.run_build([], full=True)
        self.assertEqual({path: path.read_bytes() for path in protected}, remaining)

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
