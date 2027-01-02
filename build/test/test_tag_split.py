#!/usr/bin/env python3
"""Run tag-split.py on a scratch wiki in a temporary HOME, with a stand-in for gwmv.py: nothing touches the real ~/wiki. CC0."""
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

BUILD = Path(__file__).resolve().parents[1]
TAGS = '''module Config.Tags where
tagsShort2LongRewrites =
   [("x", "a")
   , ("old-alias", "a")
   ]
tagsLong2Short = reverse [ -- priority
  ("zzz", "Z")
  , ("a/k/j", "jay")
  , ("a/k", "kay")
  , ("a", "aye")
  , ("b/one", "bee one")
  , ("b", "bee")
  ]
'''
GWMV = '''import os, sys
for line in open(sys.argv[3]):
    old, new = line.rstrip("\\n").split("\\t")
    home = os.path.expanduser("~/wiki")
    os.rename(home + old, home + new)
    for name in ("me", "full", "half", "auto"):
        path = f"{home}/metadata/{name}.gtx"
        text = open(path).read()
        open(path, "w").write(text.replace(old, new))
'''


def record(url, tags, title='', author='', date='', created='', kv='', text=''):
    return '\n'.join([url, title, author, date, created, kv, tags, text])


class TagSplitTest(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.home = Path(temporary.name)
        self.wiki, self.plan = self.home / 'wiki', self.home / 'plan'
        self.build, self.redirects = self.wiki / 'static/build', self.wiki / 'static/nginx/redirect'
        for folder in (self.plan, self.build / 'Config', self.redirects, self.wiki / 'metadata'):
            folder.mkdir(parents=True)
        for tag in ('a', 'a/k', 'a/k/j', 'b', 'b/one', 'zzz'):
            (self.wiki / 'doc' / tag).mkdir(parents=True, exist_ok=True)
            (self.wiki / 'doc' / tag / 'index.md').touch()
        for name in ('tag-split.py', 'messages.py'):
            shutil.copy(BUILD / name, self.build)
        (self.build / 'gwmv.py').write_text(GWMV)
        (self.build / 'Config/Tags.hs').write_text(TAGS)
        (self.build / 'site_live.tsv').write_text('mime\thttps://gwern.net/doc/a/1.pdf\tapplication/pdf\nredirect\thttps://gwern.net/old\thttps://gwern.net/doc/a/1.pdf\n')
        (self.wiki / 'metadata/crossref-checked.txt').write_text('bylines\t/doc/a/1.pdf\t10.1/2\n')
        (self.redirects / 'move.conf').write_text('# header\n"~^/b$" "/doc/b/index";\n')
        (self.redirects / 'broken.conf').write_text('"~^/taken.*$" "/b";\n"~^/ne.*$" "/404#1";\n')
        (self.redirects / 'redirect-regressions.tsv').write_text('request_uri\tstatus\tlocation\treason\n/doc/a/1.pdf\t204\t\tcanonical\n')
        for name in ('1.pdf', '2.mp4', '2.mp4-poster.jpg', '3.pdf', '4.pdf'):
            (self.wiki / 'doc/a' / name).write_text(name)
        self.gtx = {'me': '---\n' + record('/essay', 'a b') + '\n',
                    'full': '---\n' + '\n---\n'.join([record('/doc/a/1.pdf', 'b', 'One', 'A Smith', '2001', text='<p>1</p>\n\n<p>---</p>'),
                                                      record('https://example.com/smith', 'zzz', 'Other', '<em>The Smith</em>', '2001')]) + '\n',
                    'half': '---\n' + '\n---\n'.join([record('/doc/a/2.mp4', 'a b', 'Two'), record('/doc/b/index', '', '‘bee’ tag')]) + '\n',
                    'auto': '---\n' + '\n---\n'.join([record('/doc/a/3.pdf', '', created='2000-01-01'), record('/doc/a/4.pdf', 'b'),
                                                      record('/doc/a/index', 'zzz', 'a', text='<ul>toc</ul>')]) + '\n'}
        for name, text in self.gtx.items():
            (self.wiki / f'metadata/{name}.gtx').write_text(text)
        self.write('tags.tsv', 'a/new\tnew things\tnewish old-alias\tnew', 'a/new/sub\tsub things', 'zzz/orphan\torphan', 'a\t\tpinned')
        self.write('items.tsv', '/doc/a/1.pdf\t-a +a/new/sub', '/doc/a/2.mp4\t+a/new', '/doc/a/3.pdf\t+a/new -a', '/essay\t-a')
        self.write('fields.tsv', '/doc/a/3.pdf\tThe Third <em>Thing</em>\tC Smith\t2001-02-03')
        self.write('crosstags.tsv', 'a/new\tb')

    def write(self, name, *lines):
        (self.plan / name).write_text('\n'.join(lines) + '\n')

    def run_tool(self, command, *arguments, status=0):
        result = subprocess.run(['/usr/bin/python3', '-I', '-B', self.build / 'tag-split.py', command, self.plan, *arguments],
                                env={'HOME': str(self.home), 'PATH': f'{self.home}:/usr/bin:/bin'}, stdin=subprocess.DEVNULL, capture_output=True, text=True)
        self.assertEqual(result.returncode, status, result)
        self.assertNotIn('Traceback', result.stderr)
        return result.stderr

    def metadata(self, name):
        return (self.wiki / f'metadata/{name}.gtx').read_text()

    def snapshot(self):
        return {path: path.read_bytes() for path in self.wiki.rglob('*') if path.is_file()}

    def test_apply(self):
        before = self.snapshot()
        self.run_tool('check')
        self.assertEqual(self.snapshot(), before)
        self.assertEqual((self.plan / 'affected.txt').read_text().split(), ['doc/a/', 'doc/a/new/', 'doc/a/new/sub/', 'doc/b/', 'doc/zzz/', 'doc/zzz/orphan/'])
        self.assertIn('old-alias', self.run_tool('apply'))
        self.assertEqual(self.metadata('me'), '---\n/essay\n\n\n\n\n\nb\n\n')
        self.assertEqual(self.metadata('full'), self.gtx['full'].replace('/doc/a/1.pdf', '/doc/a/new/sub/1.pdf'))  # the directory was implicit
        half = self.metadata('half').split('\n---\n')
        self.assertEqual(half[0], '---\n/doc/a/new/2.mp4\nTwo\n\n\n\n\na/new b\n')  # it was explicit
        self.assertIn('/doc/a/new/3.pdf\nThe Third <em>Thing</em>\nC Smith\n2001-02-03\n2001-02-03\n[("id","smith-2001-third-thing")]\n\n', half)
        self.assertIn('‘new things’ tag', self.metadata('half'))
        self.assertEqual(half[-1], '/doc/b/index\n‘bee’ tag\n\n\n\n\na/new\n\n')
        self.assertNotIn('3.pdf', self.metadata('auto'))
        self.assertIn('/doc/a/4.pdf', self.metadata('auto'))
        self.assertTrue((self.wiki / 'doc/a/new/2.mp4-poster.jpg').exists())
        tags = (self.build / 'Config/Tags.hs').read_text()
        self.assertIn('\n  , ("a/k", "kay")\n  , ("a/new/sub", "sub things")\n  , ("a/new", "new things")\n  , ("a", "aye")', tags)
        self.assertIn('\n  , ("b", "bee")\n  , ("zzz/orphan", "orphan")\n  ]\n', tags)
        self.assertIn(', ("newish", "a/new") , ("pinned", "a")\n   ]\n', tags)
        self.assertEqual(tags.count('"old-alias"'), 1)
        self.assertEqual((self.redirects / 'move.conf').read_text(), '# header\n"~^/new$" "/doc/a/new/index";\n"~^/b$" "/doc/b/index";\n')
        self.assertIn('\n/doc/a/new/sub/1.pdf\t204', (self.redirects / 'redirect-regressions.tsv').read_text())
        self.assertIn('mime\thttps://gwern.net/doc/a/new/sub/1.pdf\t', (self.build / 'site_live.tsv').read_text())
        self.assertIn('\thttps://gwern.net/doc/a/new/sub/1.pdf\n', (self.build / 'site_live.tsv').read_text())
        self.assertEqual((self.wiki / 'metadata/crossref-checked.txt').read_text(), 'bylines\t/doc/a/new/sub/1.pdf\t10.1/2\n')
        self.run_tool('verify')
        # Applying it again is refused, & the edits can be repeated on another version of the files, eg. that of HEAD:
        after = self.snapshot()
        self.run_tool('apply', status=1)
        self.assertEqual(self.snapshot(), after)
        head, out = self.home / 'head', self.home / 'out'
        head.mkdir()
        out.mkdir()
        for name in ('me', 'full', 'half'):
            (head / f'{name}.gtx').write_text(self.gtx[name])
        self.run_tool('metadata', head, out)
        for name in ('me', 'full', 'half'):
            moved = (out / f'{name}.gtx').read_text()
            for old, new in (line.split('\t') for line in (self.plan / 'moves.tsv').read_text().splitlines()):
                moved = moved.replace(old, new)
            self.assertEqual(moved, self.metadata(name))
        # `verify` notices a lost record & a wrong tag:
        (self.wiki / 'metadata/me.gtx').write_text('---\n/essay\n\n\n\n\n\nb zzz\n\n')
        (self.wiki / 'metadata/full.gtx').write_text('')
        problems = self.run_tool('verify', status=1)
        self.assertIn('/essay: has', problems)
        self.assertIn('/doc/a/new/sub/1.pdf has lost its metadata', problems)

    def test_rename(self):
        """A tag moves with its sub-tags, files (even those without metadata), names, page & redirects."""
        (self.wiki / 'doc/a/k/5.pdf').touch()
        (self.wiki / 'doc/a/k/j/6.pdf').touch()
        (self.wiki / 'doc/a/k/5.md').touch()  # the page /doc/a/k/5
        half = self.wiki / 'metadata/half.gtx'
        half.write_text('---\n' + record('/doc/a/k/5.pdf', 'b', text='<a href="/doc/a/k/index">k</a>') + '\n---\n' + record('/doc/a/k/index', 'b', '‘kay’ tag')
                        + '\n---\n' + record('/essay-2', 'a/k/j b') + '\n---\n' + record('/doc/a/k/5', 'b') + '\n')
        (self.redirects / 'move.conf').write_text('"~^/k$" "/doc/a/k/index";\n"~^/kk/(?<x>.*)$" "/doc/a/k/$x";\n"~^/kkk$" "/doc/a/k/j/";\n')
        (self.wiki / 'static/nginx/gwern.net.conf').write_text('rewrite ^/doc/kk/(?<old>.*)$ /doc/a/k/$old permanent;\n')
        gwsed = self.home / 'gwsed'
        gwsed.write_text('''#!/usr/bin/python3
import pathlib, sys
pairs = sys.argv[2:]
for path in (pathlib.Path.home() / "wiki/metadata").glob("*.gtx"):
    text = path.read_text()
    for old, new in zip(pairs[::2], pairs[1::2]):
        text = text.replace(old, new)
    path.write_text(text)
''')
        gwsed.chmod(0o755)
        for name in ('fields.tsv', 'crosstags.tsv'):
            (self.plan / name).unlink()
        self.write('tags.tsv', 'a/new\tnew things')
        self.write('items.tsv', '/doc/a/1.pdf\t-a +a/new', '/essay\t-b +a/new/k', '/doc/a/3.pdf\t-a +b', '/doc/a/3.pdf#page=2\t-a')
        with open(self.wiki / 'metadata/full.gtx', 'a') as full:
            full.write('---\n' + record('/doc/a/3.pdf#page=2', 'zzz') + '\n')
        self.write('renames.tsv', 'a/k\ta/new/k')
        self.run_tool('check')
        self.assertEqual((self.plan / 'affected.txt').read_text().split(), ['doc/a/', 'doc/a/new/', 'doc/a/new/k/', 'doc/a/new/k/j/', 'doc/b/', 'doc/zzz/'])
        self.run_tool('apply')
        self.run_tool('verify')
        self.assertTrue((self.wiki / 'doc/a/new/k/5.pdf').exists() and (self.wiki / 'doc/a/new/k/j/6.pdf').exists())
        self.assertTrue((self.wiki / 'doc/a/new/k/j/index.md').exists())
        self.assertFalse((self.wiki / 'doc/a/k').exists())
        self.assertEqual(half.read_text(), '---\n' + record('/doc/a/new/k/5.pdf', 'b', text='<a href="/doc/a/new/k/index">k</a>') + '\n---\n'
                         + record('/doc/a/new/k/index', 'b', '‘kay’ tag') + '\n---\n' + record('/essay-2', 'a/new/k/j b') + '\n---\n' + record('/doc/a/new/k/5', 'b') + '\n')
        self.assertIn('a/new/k\n', self.metadata('me'))
        tags = (self.build / 'Config/Tags.hs').read_text()
        self.assertIn('\n  , ("a/new/k/j", "jay")\n  , ("a/new/k", "kay")\n  , ("a/new", "new things")\n  , ("a", "aye")', tags)
        self.assertIn(', ("a/k", "a/new/k") , ("a/k/j", "a/new/k/j")\n   ]\n', tags)
        rules = (self.redirects / 'move.conf').read_text()
        self.assertIn('"~^/k$" "/doc/a/new/k/index";\n', rules)
        self.assertIn('"~^/doc/a/k(/(index.*)?)?$" "/doc/a/new/k/index";\n', rules)
        self.assertIn(' "/doc/a/new/k/$x";\n"~^/kkk$" "/doc/a/new/k/j/";\n', rules)
        self.assertIn('"~^/doc/a/k/5([?#].*)?$" "/doc/a/new/k/5";\n', rules)
        self.assertTrue((self.wiki / 'doc/a/new/k/5.md').exists())
        self.assertIn(' /doc/a/new/k/$old ', (self.wiki / 'static/nginx/gwern.net.conf').read_text())
        self.write('renames.tsv', 'a/none\tb/one')
        shutil.rmtree(self.plan / 'backup')
        problems = self.run_tool('check', status=1)
        self.assertIn('a/none (renames.tsv) is not a tag', problems)
        self.assertIn('b/one (renames.tsv) exists already', problems)

    def test_refusals(self):
        """Each mistake is reported, all at once, & nothing changes."""
        self.write('tags.tsv', 'a/new\tkay\t\tb taken essay', 'b/j\tsecond jay')
        self.write('items.tsv', '/doc/a/1.pdf\t-a', '/doc/a/2.mp4\t-zzz +a/none', '/essay\t-a', '/essay\t-a -b', '/nowhere\t+a')
        self.write('fields.tsv', '/doc/a/3.pdf\t\t\t3 May 2001')
        (self.wiki / 'essay.md').touch()
        before = self.snapshot()
        problems = self.run_tool('apply', status=1)
        for expected in ("the display name 'kay' is used twice", '/b is taken', '/taken is taken', '/essay is taken: it is a page',
                         '`j` could now mean b/j or a/k/j', '/doc/a/1.pdf loses the tag of its directory', '/doc/a/2.mp4 does not have the tag zzz',
                         'the tag a/none does not exist', '/essay would have no tags', '/essay is in items.tsv twice', '/nowhere has no metadata',
                         "'3 May 2001' is not a date"):
            self.assertIn(expected, problems)
        self.assertEqual(self.snapshot(), before)


if __name__ == '__main__':
    unittest.main()
