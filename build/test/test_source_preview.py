#!/usr/bin/env python3
"""Exercise source-code-markdown.py (`--publish`, sync.sh's source previews) with the real Pandoc & stand-ins.

Everything runs in a temporary directory with a temporary HOME/TMPDIR; quiet on success."""

import argparse
import importlib.util
from html.parser import HTMLParser
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import stat
import subprocess
import sys
import tempfile
from urllib.parse import unquote, urlsplit


def plain(stderr):
    """Drop the icon & location from the script's error messages, leaving the red failure."""
    return re.sub(r'^\S+ \033\[41;97mError \(source-code-markdown\.main:\d+\): no preview published:\033\[0m (.*)$', '\033[41;97m\\1\033[0m',
                  stderr, flags=re.MULTILINE)


class PreviewHTML(HTMLParser):
    def __init__(self, source):
        super().__init__(convert_charrefs=True)
        self.code = []
        self.in_code = False
        self.links = []
        self.code_classes = []
        self.tags = []
        self.feed(source)

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        self.tags.append(tag)
        if tag == 'code':
            self.in_code = True
            self.code.append('')
            self.code_classes.append(attrs.get('class', ''))
        if tag == 'a':
            self.links.append(attrs.get('href'))

    def handle_endtag(self, tag):
        if tag == 'code':
            self.in_code = False

    def handle_data(self, data):
        if self.in_code:
            self.code[-1] += data


def check(root):
    script = root / 'build/source-code-markdown.py'
    assert os.access(script, os.X_OK) and script.read_text().startswith('#!/usr/bin/python3 -I\n')
    spec = importlib.util.spec_from_file_location('source_code_markdown', script)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    checks = 0

    # The 2 substitutions are what `sed` did: the first match on each line, anywhere in the page.
    link = b'<span id="cb1-%d"><a href="#cb1-%d" aria-hidden="true" tabindex="-1"></a>'
    sample = (b'<style id="mathjax-styles" type="text/css">x</style>\n' + link % (1, 1) + b'x = 1</span>\n'
              + link % (22, 22) + link % (23, 23) + b'</span></span>\n'
              + b'<span id="cb1-3"><a href="#cb1-3" aria-hidden="true" tabindex="0"></a>kept</span>\n'
              + b'<span id="cbx-3"><a href="#cb1-3" aria-hidden="true" tabindex="-1"></a>kept</span>\n\n'
              + link % (4, 5) + b'no final newline')
    expected = (b'<style id="mathjax-styles">x</style>\n<span>x = 1</span>\n<span>' + link % (23, 23)
                + b'</span></span>\n' + b'\n'.join(sample.split(b'\n')[3:5]) + b'\n\n<span>no final newline')
    assert module.clean(sample) == expected, module.clean(sample)
    assert module.clean(b'') == b'' and module.clean(b'\n') == b'\n'
    sed = re.search(r"sed (-e '.*mathjax-styles\"/')", (root / 'build/sync.sh').read_text())
    if sed and 'syntaxHighlight' in (root / 'build/sync.sh').read_text():  # until the Bash is deleted: the same as its sed
        old = subprocess.run(['sed', *shlex.split(sed[1])], input=sample, capture_output=True, check=True).stdout
        assert old == expected, old
    checks += 1
    # The extension table, as it was in sync.sh.
    table = {'R': 'R', 'c': 'C', 'py': 'Python', 'css': 'CSS', 'hs': 'Haskell', 'js': 'Javascript', 'patch': 'Diff',
             'diff': 'Diff', 'sh': 'Bash', 'bash': 'Bash', 'html': 'HTML', 'conf': 'Bash', 'php': 'PHP', 'opml': 'Xml',
             'xml': 'Xml', 'md': 'Markdown', 'txt': 'default', 'jsonl': 'JSON', 'json': 'JSON'}
    assert module.LANGUAGES == table and module.LIMIT == 2000
    for name, expected in (('_site/a.b/x.py', 'Python'), ('x.md.txt', 'Markdown'), ('x.md.txt.txt', 'default'),
                           ('x.MD', ''), ('x.lean', ''), ('Makefile', ''), ('.conf', 'Bash'), ('a.py/noext', ''),
                           ('x.r', ''), ('x.R', 'R'), ('x.', '')):
        assert module.language(name) == expected, (name, module.language(name))
    checks += 1
    with tempfile.TemporaryDirectory(prefix='gwern-source-preview-') as temporary:
        here = Path(temporary) / 'wiki'
        fixtures = here / '_site/doc'
        fixtures.mkdir(parents=True)
        for directory in ('home', 'tmp'):
            (here.parent / directory).mkdir()
        # No inherited exported shell functions (`BASH_FUNC_red%%` etc.), and nothing of the real HOME.
        base = {'PATH': os.environ['PATH'], 'HOME': str(here.parent / 'home'), 'TMPDIR': str(here.parent / 'tmp'),
                'LANG': 'C.UTF-8'}

        def run(*filenames, env=None, cwd=here):
            return subprocess.run([sys.executable, '-I', str(script), '--publish', *filenames],
                                  cwd=cwd, env=env or base, capture_output=True, text=True, check=False)

        def red(message):
            return f'\033[41;97m{message}\033[0m\n'

        def leftovers():
            return [p for p in here.parent.rglob('*') if p.name.startswith('.source-preview.')] + \
                   list((here.parent / 'tmp').iterdir())

        payload = ('payload = """\n' + '~' * 21 + '\n</strong><script>alert("raw")</script>\n'
                   + '~' * 83 + '\n```html\n<a title="&quoted">text</a>\n```\n'
                   + '  ~~~~~~~~~~~~~~~~~~~~~\n\tα\t雪 & < > " \' \\ literal\n"""\n')
        # Every extension is processed by the real function, including unmapped find-loop inputs.
        for extension in ('py', 'js', 'hs', 'md', 'txt', 'md.txt', 'lean', 'gtx', 'unknown'):
            name = f'_site/doc/fence.{extension}'
            (here / name).write_text(payload)
            result = run(name)
            assert result.returncode == 0 and not result.stdout and not result.stderr, (name, result)
            output = (here / (name + '.html')).read_text()
            assert stat.S_IMODE((here / (name + '.html')).stat().st_mode) == 0o644
            assert f'<title>doc/fence.{extension} (syntax-highlighted preview)</title>' in output, name
            assert 'aria-hidden="true" tabindex="-1"' not in output and 'type="text/css"' not in output, name
            parsed = PreviewHTML(output)
            assert len(parsed.code) == 1, (name, parsed.code)
            assert parsed.code[0] in (payload, payload.removesuffix('\n')), (name, repr(parsed.code[0]))
            assert 'script' not in parsed.tags and 'strong' not in parsed.tags, name
            assert not parsed.links, (name, parsed.links)
            highlighted = {'py': 'python', 'js': 'javascript', 'hs': 'haskell', 'md': 'markdown', 'md.txt': 'markdown',
                           'txt': 'default'}.get(extension, '')
            assert highlighted in parsed.code_classes[0].lower().split() or not highlighted, parsed.code_classes
            assert ('sourceCode' in parsed.code_classes[0]) == (extension not in ('lean', 'gtx', 'unknown')), name
            # Re-running cannot append a second document to the same preview.
            assert run(name).returncode == 0
            assert (here / (name + '.html')).read_text() == output, name
            checks += 1

        for i, contents in enumerate((b'', b'no final newline', b'\tstart\tend\r\n\tlast', b'blank\n\n')):
            name = f'_site/doc/line-endings-{i}.txt'
            (here / name).write_bytes(contents)
            result = run(name)
            assert result.returncode == 0 and not result.stdout and not result.stderr, result
            expected = contents.decode().replace('\r\n', '\n')
            parsed = PreviewHTML((here / (name + '.html')).read_text())
            assert len(parsed.code) == 1 and parsed.code[0] in (expected, expected.removesuffix('\n')), parsed.code
            checks += 1

        for lines, final_newline in ((1999, True), (2000, True), (2000, False), (2001, True)):
            name = f'_site/doc/雪 #fragment? %20 & "quotes" \'apostrophe\' {lines}-{final_newline}.txt'
            contents = ''.join(f'\tline {i}\n' for i in range(lines))
            if not final_newline:
                contents = contents.removesuffix('\n')
            (here / name).write_text(contents)
            result = run(name)
            assert result.returncode == 0 and not result.stdout and not result.stderr, result
            parsed = PreviewHTML((here / (name + '.html')).read_text())
            expected = ''.join(contents.splitlines(keepends=True)[:2000])
            assert len(parsed.code) == 1 and parsed.code[0] in (expected, expected.removesuffix('\n')), parsed.code
            expected_links = [name.replace('_site', '', 1)] if contents.count('\n') >= 2000 else []
            assert [unquote(urlsplit(link).path) for link in parsed.links] == expected_links, parsed.links
            assert all(not urlsplit(link).query and not urlsplit(link).fragment and
                       not any(c.isspace() or c in '\"\'<>`' or ord(c) > 127 for c in link)
                       for link in parsed.links), parsed.links
            checks += 1

        # A valid near-limit basename also works; replacement keeps its publication mode.
        name = '_site/doc/' + 'm' * 245 + '.py'
        (here / name).write_text('value = 1\n')
        target = here / (name + '.html')
        target.write_text('previous preview')
        target.chmod(0o640)
        assert run(name).returncode == 0
        assert stat.S_IMODE(target.stat().st_mode) == 0o640
        assert 'value' in target.read_text()
        checks += 1

        # Check exact CodeBlock reader input as well as HTML, whose highlighter drops one final LF.
        code_input = fixtures / 'reader.txt'
        code_input.write_bytes(b'\tstart\r\n' + b'~' * 100 + b'\r\n</strong>\r\n')
        fenced = subprocess.run([sys.executable, '-I', str(script),
                                 str(code_input), '', '2000', '/doc/reader.txt'],
                                capture_output=True, check=True).stdout
        ast = json.loads(subprocess.run(['pandoc', '--from=markdown+smart', '--preserve-tabs', '--to=json'],
                                        input=fenced, capture_output=True, check=True).stdout)
        assert ast['blocks'] == [{'t': 'CodeBlock', 'c': [['', [], []], code_input.read_text()]}], ast['blocks']
        checks += 1

        # Names with spaces, a leading dash, or `_site` twice; several files in 1 run; any working directory.
        (here / '-dash name.py').write_text('value = 1\n')
        (here / '_site/my_site').mkdir()
        (here / '_site/my_site/_site x.py').write_text('value = 2\n' * 2000)
        result = run('--', '-dash name.py', '_site/my_site/_site x.py')
        assert result.returncode == 0 and not result.stdout and not result.stderr, result
        assert '<title>-dash name.py (syntax-highlighted' in (here / '-dash name.py.html').read_text()
        page = (here / '_site/my_site/_site x.py.html').read_text()
        # As the Bash did: every `_site/` leaves the title (also the one in 'my_site/'), the first `_site` the link.
        assert '<title>my_site x.py (syntax-highlighted' in page, re.findall('<title>.*', page)
        assert PreviewHTML(page).links == ['/my_site/_site%20x.py'], PreviewHTML(page).links
        (here / '-dash name.py.html').unlink()
        assert run('-dash name.py').returncode == 0 and (here / '-dash name.py.html').exists()
        other = here.parent / 'elsewhere'
        other.mkdir()
        (other / 'x.sh').write_text('echo 1\n')
        result = run('x.sh', cwd=other)  # the template is found relative to the script
        assert result.returncode == 0 and not result.stderr and 'echo' in (other / 'x.sh.html').read_text(), result
        assert not leftovers(), leftovers()
        checks += 3

        for arguments in ([], ['--publish'], ['--publish', '--'], ['a', 'b', 'c'], ['--help']):
            result = subprocess.run([sys.executable, '-I', str(script), *arguments], cwd=here, env=base,
                                    capture_output=True, text=True, check=False)
            assert result.returncode == 2 and not result.stdout and '--publish [--] FILE...' in result.stderr, result
        checks += 1

        # The call in sync.sh: 1 name per line → GNU parallel → runs of ≤8 files.
        if shutil.which('parallel'):
            names = ['_site/doc/par 1.py', "_site/doc/par '2' $HOME.sh", '_site/doc/missing.py', '_site/doc/par 3.txt']
            for name in names:
                if 'missing' not in name:
                    (here / name).write_text('x=1\n')
            (here / 'static').symlink_to(root, target_is_directory=True)
            result = subprocess.run(['bash', '-c', 'N=2; el () { "$@"; }; printf "%s\\n" "$@" | '
                                     'el parallel --jobs "$N" --max-args 8 python3 ./static/build/source-code-markdown.py --publish --',
                                     'sync', *names], cwd=here, env=base, capture_output=True, text=True, check=False)
            assert result.returncode == 1 and not result.stdout, result  # (parallel: the number of failed runs)
            assert plain(result.stderr).startswith('\033[41;97mNon-UTF-8 or unreadable input: _site/doc/missing.py (') and \
                plain(result.stderr).count('\n') == 1, result
            assert all((here / (name + '.html')).exists() == ('missing' not in name) for name in names)
            checks += 1

        # Files are also cut at `LIMIT_BYTES`, between characters, with the notice.
        cap = module.LIMIT_BYTES
        big = here / 'big.txt'
        for contents, kept in ((b'a' * cap, cap), (b'a' * (cap + 1), cap), (b'a' * (cap - 1) + 'é'.encode(), cap - 1),
                               (b'x\n' + b'b' * (3 * cap), cap)):
            big.write_bytes(contents)
            output = module.source_preview(str(big), 'default', 2000, '/big.txt')
            assert contents[:kept] + b'\n~~~' in output, (len(contents), kept)
            assert (b'File truncated' in output) == (len(contents) > cap), len(contents)
            output.decode()
        checks += 1

        # `--render-to` publishes nothing; `--publish --rendered` uses its page, byte for byte, but only if nothing changed.
        ahead = here / 'ahead'
        ahead.mkdir()
        for name in ('doc/ahead.py', '_site/doc/ahead.py', 'doc/ahead-bad.py'):
            (here / name).parent.mkdir(exist_ok=True)
            (here / name).write_bytes(b'\xff' if 'bad' in name else b'ahead = 1\n')
        call = [sys.executable, '-I', str(script)]
        page = here / '_site/doc/ahead.py.html'
        result = subprocess.run([*call, '--render-to', 'ahead', '--', './doc/ahead.py', 'doc/ahead-bad.py', 'doc/none.py'],
                                cwd=here, env=base, capture_output=True, text=True, check=False)
        assert result.returncode == 0 and not result.stdout and not result.stderr, result
        assert len(list(ahead.iterdir())) == 1 and not page.exists() and not (here / 'doc/ahead.py.html').exists()
        assert run('_site/doc/ahead.py').returncode == 0
        direct = page.read_bytes()
        nothing = here / 'no-pandoc'
        nothing.mkdir()
        reuse = [*call, '--publish', '--rendered', 'ahead', '--', '_site/doc/ahead.py']
        page.unlink()
        result = subprocess.run(reuse, cwd=here, env=dict(base, PATH=str(nothing)), capture_output=True, text=True, check=False)
        assert result.returncode == 0 and not result.stderr and page.read_bytes() == direct, result
        assert stat.S_IMODE(page.stat().st_mode) == 0o644
        (here / '_site/doc/ahead.py').write_text('edited = 2\n')
        result = subprocess.run(reuse, cwd=here, env=base, capture_output=True, text=True, check=False)
        assert result.returncode == 0 and 'edited' in page.read_text() and 'ahead = 1' not in page.read_text(), result
        for arguments in (['--render-to'], ['--render-to', 'missing', 'x'], ['--publish', '--rendered', 'ahead']):
            assert subprocess.run([*call, *arguments], cwd=here, env=base, capture_output=True, check=False).returncode == 2
        assert not leftovers(), leftovers()
        checks += 1

        # Failure must leave an existing preview unchanged and no temporary file; warnings are prefixed.
        name = '_site/doc/keep.py'
        (here / name).write_text('value = 1\n')
        output = here / (name + '.html')
        binary = here / 'bin'
        binary.mkdir()
        environment = dict(base, PATH=str(binary) + os.pathsep + base['PATH'])
        fake = binary / 'pandoc'
        fake.write_text('#!/bin/sh\nprintf "deliberate warning\\nsecond line, unterminated" >&2\nexec ' +
                        shlex.quote(shutil.which('pandoc')) + ' "$@"\n')
        fake.chmod(0o755)
        result = run(name, env=environment)
        assert result.returncode == 0 and not result.stdout, result
        assert result.stderr == f'[{name}] deliberate warning\n[{name}] second line, unterminated\n', result
        assert stat.S_IMODE(output.stat().st_mode) == 0o644 and 'value' in output.read_text()
        checks += 1

        # A failing Pandoc: its partial output is not published, the other files of the run still are; status 1.
        fake.write_text('#!/bin/sh\ncat >/dev/null\nprintf "partial output\\n"\n'
                        'case "$*" in *title=doc/keep.py*) printf "deliberate failure\\n" >&2; exit 7;; esac\n'
                        'printf "%s\\n" "$@"\n')
        output.write_text('previous complete preview')
        output.chmod(0o600)
        result = run('_site/doc/fence.py', name, '_site/doc/fence.js', env=environment)
        assert result.returncode == 1 and not result.stdout, result
        assert plain(result.stderr) == f'[{name}] deliberate failure\n' + red(f'Source-code preview failed: {name}'), result
        assert output.read_text() == 'previous complete preview' and stat.S_IMODE(output.stat().st_mode) == 0o600
        # (the stand-in printed its arguments: exactly the old pipeline's)
        assert (here / '_site/doc/fence.js.html').read_text().splitlines() == [
            'partial output', '--from=markdown+smart', '--preserve-tabs', '--write=html5', '--standalone',
            f'--template={root}/template/pandoc/sourcecode.html5', '--metadata', 'title=doc/fence.js'], \
            (here / '_site/doc/fence.js.html').read_text()
        assert (here / '_site/doc/fence.py.html').read_text().endswith('title=doc/fence.py\n')
        assert not leftovers(), leftovers()
        fake.unlink()
        checks += 1

        # No Pandoc at all.
        empty = here / 'empty-bin'
        empty.mkdir()
        result = run(name, env=dict(base, PATH=str(empty)))
        assert result.returncode == 1 and result.stderr.startswith(f'[{name}] ') and \
            plain(result.stderr).endswith(red(f'Source-code preview failed: {name}')), result
        assert output.read_text() == 'previous complete preview' and not leftovers()
        checks += 1

        # The preview cannot be replaced (it is a directory), or its directory cannot be written.
        blocked = fixtures / 'blocked.py'
        blocked.write_text('value = 1\n')
        (fixtures / 'blocked.py.html').mkdir()
        result = run('_site/doc/blocked.py')
        assert result.returncode == 1 and plain(result.stderr).endswith(red('Source-code preview failed: _site/doc/blocked.py'))
        assert (fixtures / 'blocked.py.html').is_dir() and not leftovers(), result
        if os.geteuid() != 0:
            locked = here / '_site/locked'
            locked.mkdir()
            (locked / 'x.py').write_text('value = 1\n')
            locked.chmod(0o555)
            try:
                result = run('_site/locked/x.py')
            finally:
                locked.chmod(0o755)
            assert result.returncode == 1 and 'Permission denied' in result.stderr, result
            assert [p.name for p in locked.iterdir()] == ['x.py']
        checks += 2

        # A preview which is a symlink is replaced by a file (as `mv` did), with the mode of what it pointed to.
        elsewhere = fixtures / 'elsewhere.html'
        elsewhere.write_text('linked')
        elsewhere.chmod(0o604)
        (fixtures / 'link.py').write_text('value = 1\n')
        (fixtures / 'link.py.html').symlink_to('elsewhere.html')
        assert run('_site/doc/link.py').returncode == 0
        assert not (fixtures / 'link.py.html').is_symlink() and elsewhere.read_text() == 'linked'
        assert stat.S_IMODE((fixtures / 'link.py.html').stat().st_mode) == 0o604
        checks += 1

        # Invalid UTF-8 anywhere in the file (also beyond the 2000 lines previewed, or cut off at the end), & no file.
        for contents, kind in ((b'invalid \xff bytes\n', 'charset='), (b'x\n' * 3000 + b'\xff\n', 'charset='),
                               (b'cut off \xe9\x9b', 'charset='), (None, 'No such file')):
            output.write_text('previous complete preview')
            if contents is None:
                (here / name).unlink()
            else:
                (here / name).write_bytes(contents)
            result = run(name)
            assert result.returncode == 1 and not result.stdout, result
            assert plain(result.stderr).startswith(f'\033[41;97mNon-UTF-8 or unreadable input: {name} (') and \
                kind in plain(result.stderr) and plain(result.stderr).count('\n') == 1, result
            assert output.read_text() == 'previous complete preview'
            assert not leftovers()
            checks += 1
    return checks


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--root', type=Path, default=Path(__file__).resolve().parents[2])
    parser.add_argument('--verbose', action='store_true')
    args = parser.parse_args()
    try:
        count = check(args.root.resolve())
    except (AssertionError, OSError, subprocess.SubprocessError) as error:
        print(f'Source preview regression failure: {error}', file=sys.stderr)
        return 1
    if args.verbose:
        print(f'Source preview: {count} publishing and reader cases passed.')
    return 0


if __name__ == '__main__':
    sys.exit(main())
