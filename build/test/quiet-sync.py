#!/usr/bin/env python3
"""Test sync.sh's actual regression commands and wrap without running a build.

Uses a fake compiler, so GHC and site content are unnecessary. Quiet on success;
--verbose prints a summary, and --root selects another static checkout.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import re
import shlex
import subprocess
import sys
import tempfile


def require(condition, message):
    if not condition:
        raise ValueError(message)


def check(root):
    source = (root / 'build/sync.sh').read_text()
    helpers = (root / 'build/bash.sh').read_text()
    matches = re.findall(r'^wrap \(\) \{\n[\s\S]*?^\}', helpers, re.MULTILINE)
    require(len(matches) == 1, 'Expected exactly one production wrap definition')
    wrap = matches[0]
    # Bind each real wrap call to its immediately preceding lambda definition.
    starts = [m.start() for m in re.finditer(r'^[ \t]*λ\s*\(\)\s*\{', source, re.MULTILINE)]
    checks = [(source[max(p for p in starts if p < m.start()):m.start()].strip(), m[1])
              for m in re.finditer(r'^[ \t]*wrap λ "([^"\n]+)"', source, re.MULTILINE)]
    executions = [(command, label) for command, label in checks
                  if re.search(r'\bghc\s', command) and re.search(r'\s-e\s', command)]
    expected_suites = {'AnnotationOfTheDayTest.hs', 'ArchiveScheduleTest.hs', 'TestHost.hs', 'FigureCaptionTest.hs', 'ImageHTMLTest.hs',
                       'ImageDimensionsTest.hs', 'MetadataEditTest.hs', 'GTXShorthandTest.hs', 'TestIdentUniquefy.hs', 'LinkIDBoundaryTest.hs',
                       'TeXLogotypeTest.hs', 'AnnotationBlockTest.hs', 'MetadataFormatTest.hs',
                       'HTMLParagraphBoundaryTest.hs', 'FigureCaptionClosureTest.hs', 'DateRangeBoundaryTest.hs',
                       'FallbackLinkIDTest.hs', 'RawInlineBlockTest.hs', 'TitleControlsTest.hs',
                       'BacklinkGraphTest.hs', 'LinkBibliographyTest.hs', 'SimilarRankingsTest.hs'}
    suites = [re.findall(r'([A-Za-z]+\.hs)\b', command) for command, _ in executions]
    require(len(executions) == len(expected_suites) and all(len(files) == 1 for files in suites) and
            {files[0] for files in suites} == expected_suites,
            f'Functionality regression coverage changed: {suites!r}')
    typechecks = [(command, label) for command, label in checks if '-fno-code' in command]
    require(len(typechecks) == 1, 'Expected one standalone Haskell typecheck command')
    require('GenerateDirectoryTest.hs' not in source, 'Stale missing GenerateDirectoryTest reference')
    top_level = {'TestHost.hs', 'TestIdentUniquefy.hs'}
    for name in sorted(expected_suites):
        test = (root / ('build' if name in top_level else 'build/test') / name).read_text()
        require(not re.search(r'\bputStrLn\s+"[^"\n]*\b(?:passed|success)[^"\n]*"', test, re.I),
                f'{name} still prints a success banner')

    with tempfile.TemporaryDirectory(prefix='gwern-quiet-sync-') as temporary:
        here = Path(temporary)
        binary = here / 'bin'
        binary.mkdir()
        fake = binary / 'ghc'
        fake.write_text('''#!/usr/bin/env python3
import json, os, pathlib, sys
args = sys.argv[1:]
with open(os.environ['QUIET_SYNC_LOG'], 'a') as log:
    log.write(json.dumps(args) + '\\n')
required = {'-v0', '-ignore-dot-ghci'} if '-e' in args else {'-v0', '-fno-code'}
files = [arg for arg in args if arg.endswith('.hs')]
if not required.issubset(args) or len(files) != 1 or not pathlib.Path(files[0]).is_file():
    sys.exit('Bad compiler invocation: ' + repr(args))
mode = os.environ['QUIET_SYNC_MODE']
if mode != 'success':
    print('diagnostic-' + mode, file=sys.stdout if mode == 'assertion' else sys.stderr)
sys.exit({'success': 0, 'warning': 0, 'assertion': 7, 'compiler': 8}[mode])
''')
        fake.chmod(0o755)
        fixtures = [f'static/build/{name}' for name in sorted(top_level)] + [f'static/build/test/{name}'
                    for name in sorted(expected_suites - top_level)]
        fixtures.append('static/build/test/odd name [literal]*.hs')
        for name in fixtures:
            path = here / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.touch()
        environment = dict(os.environ, PATH=str(binary) + os.pathsep + os.environ['PATH'], ELAPSED_MIN='999999')
        prelude = 'set -e\n' + wrap + '\nred () { printf "%s\\n" "$*"; }\n'

        # 1 case = 1 shell running 1 production command against the fake compiler, with its own compiler log,
        # so that the ~180 cases can run concurrently.
        def case(arguments):
            number, command, label, mode, status, wrapped = arguments
            compilation = '-fno-code' in command
            log = here / f'compiler-{number}.jsonl'
            log.write_text('')
            invocation = 'wrap λ ' + shlex.quote(label) if wrapped else 'λ'
            result = subprocess.run(['bash', '-c', prelude + command + '\n' + invocation],
                                    cwd=here, env=dict(environment, QUIET_SYNC_MODE=mode, QUIET_SYNC_LOG=str(log)),
                                    text=True, capture_output=True, check=False)
            diagnostic = '' if mode == 'success' else 'diagnostic-' + mode + '\n'
            if compilation:
                diagnostic *= len(fixtures)
            stdout = (f'Begin: {label}\n{diagnostic}End: {label}\n' if diagnostic else '') if wrapped else (
                diagnostic if mode == 'assertion' else '')
            stderr = '' if wrapped or mode == 'assertion' else diagnostic
            require((result.returncode, result.stdout, result.stderr) ==
                    (0 if wrapped else status, stdout, stderr),
                    f'{label} ({mode}, wrapped={wrapped}): '
                    f'exit={result.returncode}, stdout={result.stdout!r}, stderr={result.stderr!r}')
            calls = [json.loads(line) for line in log.read_text().splitlines()]
            if compilation:
                found = [str(Path('static/build') / next(arg for arg in call if arg.endswith('.hs')))
                         for call in calls]
                require(sorted(found) == sorted(fixtures), f'Typecheck discovery mismatch: {found!r}')
            else:
                require(len(calls) == 1, f'{label}: expected one compiler invocation')

        cases = [(command, label, mode, status, wrapped)
                 for command, label in executions + typechecks
                 for mode, status in [('success', 0), ('warning', 0), ('assertion', 7), ('compiler', 8)]
                 for wrapped in ([True] if '-fno-code' in command else [False, True])]
        with ThreadPoolExecutor(max_workers=min(8, os.cpu_count() or 1)) as pool:
            list(pool.map(case, [(number,) + c for number, c in enumerate(cases)]))  # re-raises the first failure
    return len(executions), len(fixtures)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--root', type=Path, default=Path(__file__).resolve().parents[2])
    parser.add_argument('--verbose', action='store_true')
    args = parser.parse_args()
    try:
        suites, files = check(args.root)
    except (OSError, ValueError) as error:
        print(f'Quiet-sync regression failure: {error}', file=sys.stderr)
        return 1
    if args.verbose:
        print(f'Quiet sync: {suites} functionality commands and {files} discovered Haskell files; '
              'success, warning, assertion, and compiler-error cases passed.')
    return 0


if __name__ == '__main__':
    sys.exit(main())
