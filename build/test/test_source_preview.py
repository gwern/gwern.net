#!/usr/bin/env python3
"""Exercise sync.sh's real source-preview function with Pandoc; quiet on success."""

import argparse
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
    source = (root / 'build/sync.sh').read_text()
    matches = re.findall(r'^    syntaxHighlight \(\) \{\n[\s\S]*?^    \}', source, re.MULTILINE)
    assert len(matches) == 1, 'Expected exactly one production syntaxHighlight definition'
    command = 'set -e\nred () { printf "%s\\n" "$*" >&2; }\n' + matches[0] + '\nsyntaxHighlight "$@"\n'
    checks = 0
    with tempfile.TemporaryDirectory(prefix='gwern-source-preview-') as temporary:
        here = Path(temporary)
        (here / 'static').symlink_to(root, target_is_directory=True)
        fixtures = here / '_site/doc'
        fixtures.mkdir(parents=True)

        def run(filename, env=None):
            return subprocess.run(['bash', '-c', command, 'source-preview-test', filename],
                                  cwd=here, env=env, capture_output=True, text=True, check=False)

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
            parsed = PreviewHTML(output)
            assert len(parsed.code) == 1, (name, parsed.code)
            assert parsed.code[0] in (payload, payload.removesuffix('\n')), (name, repr(parsed.code[0]))
            assert 'script' not in parsed.tags and 'strong' not in parsed.tags, name
            assert not parsed.links, (name, parsed.links)
            if extension == 'md.txt':
                assert 'markdown' in parsed.code_classes[0].lower(), parsed.code_classes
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
        fenced = subprocess.run([sys.executable, str(root / 'build/source-code-markdown.py'),
                                 str(code_input), '', '2000', '/doc/reader.txt'],
                                capture_output=True, check=True).stdout
        ast = json.loads(subprocess.run(['pandoc', '--from=markdown+smart', '--preserve-tabs', '--to=json'],
                                        input=fenced, capture_output=True, check=True).stdout)
        assert ast['blocks'] == [{'t': 'CodeBlock', 'c': [['', [], []], code_input.read_text()]}], ast['blocks']
        checks += 1

        # Failure of any producer/filter must leave an existing preview unchanged and no temporary file.
        name = '_site/doc/keep.py'
        (here / name).write_text('value = 1\n')
        output = here / (name + '.html')
        binary = here / 'bin'
        binary.mkdir()
        environment = dict(os.environ, PATH=str(binary) + os.pathsep + os.environ['PATH'])
        fake = binary / 'pandoc'
        fake.write_text('#!/bin/sh\nprintf "deliberate warning\\n" >&2\nexec ' +
                        shlex.quote(shutil.which('pandoc')) + ' "$@"\n')
        fake.chmod(0o755)
        result = run(name, environment)
        assert result.returncode == 0 and not result.stdout, result
        assert result.stderr == f'[{name}] deliberate warning\n', result
        fake.unlink()
        checks += 1
        for failing in ('python3', 'pandoc', 'sed', 'chmod', 'mv'):
            output.write_text('previous complete preview')
            fake = binary / failing
            partial = 'printf "partial output\\n"\n' if failing in ('python3', 'pandoc', 'sed') else ''
            fake.write_text('#!/bin/sh\n' + partial + 'printf "deliberate failure\\n" >&2\nexit 7\n')
            fake.chmod(0o755)
            result = run(name, environment)
            assert result.returncode != 0, result
            if failing in ('python3', 'pandoc', 'sed'):
                assert 'Source-code preview failed' in result.stderr, result
            assert 'deliberate failure' in result.stderr, result
            assert not result.stdout, result
            assert output.read_text() == 'previous complete preview'
            assert not list(fixtures.glob('.source-preview.*'))
            fake.unlink()
            checks += 1

        for contents in (b'invalid \xff bytes\n', None):
            output.write_text('previous complete preview')
            if contents is None:
                (here / name).unlink()
            else:
                (here / name).write_bytes(contents)
            result = run(name)
            assert result.returncode != 0 and 'Non-UTF-8 or unreadable input' in result.stderr, result
            assert output.read_text() == 'previous complete preview'
            assert not list(fixtures.glob('.source-preview.*'))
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
        print(f'Source preview: {count} production-function and reader cases passed.')
    return 0


if __name__ == '__main__':
    sys.exit(main())
