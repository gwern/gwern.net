#!/usr/bin/env python3
"""Test how sync.sh runs the backend regression tests, without running a build.

sync.sh runs them all through 1 command, build/test/run-tests.sh (compiled Haskell
suites & the Python tests, in parallel), inside its `wrap` reporter. Checked:

- sync.sh has exactly 1 such command, with the flags it relies on, & no test is
  run through the interpreter (`ghc -e`) any more;
- every build/test/*.hs file is listed in 1 of the 2 Cabal test-suites, so a
  new test file cannot be silently left out; & none prints a success banner;
- the real run-tests.sh & the real `wrap`, run against a fake `cabal` & fake
  test binaries: silent & exit 0 on success; on a failing test or a failing
  build, the diagnostic is printed & the exit status is non-zero;
- the standalone typecheck command, against a fake compiler, as before.

Uses fake tools, so GHC and site content are unnecessary. Quiet on success;
--verbose prints a summary, and --root selects another static checkout.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys
import tempfile


def require(condition, message):
    if not condition:
        raise ValueError(message)


FAKE_GHC = '''#!/usr/bin/env python3
import json, os, pathlib, sys
args = sys.argv[1:]
with open(os.environ['QUIET_SYNC_LOG'], 'a') as log:
    log.write(json.dumps(args) + '\\n')
files = [arg for arg in args if arg.endswith('.hs')]
if not {'-v0', '-fno-code'}.issubset(args) or len(files) != 1 or not pathlib.Path(files[0]).is_file():
    sys.exit('Bad compiler invocation: ' + repr(args))
mode = os.environ['QUIET_SYNC_MODE']
if mode != 'success':
    print('diagnostic-' + mode, file=sys.stdout if mode == 'assertion' else sys.stderr)
sys.exit({'success': 0, 'warning': 0, 'assertion': 7, 'compiler': 8}[mode])
'''

# `cabal build …` & `cabal list-bin … test:tests|exe:gw-tools` etc., as run-tests.sh calls them.
FAKE_CABAL = '''#!/usr/bin/env python3
import os, sys
args = sys.argv[1:]
if args[0] == 'build':
    if os.environ['QUIET_SYNC_MODE'] == 'build':
        print('diagnostic-build')
        sys.exit(1)
elif args[0] == 'list-bin':
    print(os.path.join(os.environ['QUIET_SYNC_BIN'], args[-1].split(':', 1)[1]))
else:
    sys.exit('Bad cabal invocation: ' + repr(args))
'''

def unformatted(output):
    """Remove the icon, color & location of the messages of `wrap`."""
    return re.sub(r'^\S+ (Begin|End): \033\[33mWarning \([^()\n]*:\d+\): (.*)\033\[0m$', r'\1: \2', output, flags=re.MULTILINE)


def check(root):
    source = (root / 'build/sync.sh').read_text()
    helpers = (root / 'build/bash.sh').read_text()
    matches = re.findall(r'^yellow \(\) \{\n[\s\S]*?^wrap \(\) \{\n[\s\S]*?^\}', helpers, re.MULTILINE) # `wrap` & the helpers it prints with
    require(len(matches) == 1, 'Expected exactly one production wrap definition')
    wrap = matches[0]
    # Bind each real wrap call to its immediately preceding lambda definition.
    starts = [m.start() for m in re.finditer(r'^[ \t]*λ\s*\(\)\s*\{', source, re.MULTILINE)]
    checks = [(source[max(p for p in starts if p < m.start()):m.start()].strip(), m[1])
              for m in re.finditer(r'^[ \t]*wrap λ \w+ "([^"\n]+)"', source, re.MULTILINE)]

    interpreted = [label for command, label in checks
                   if re.search(r'\bghc\s', command) and re.search(r'\s-e\s', command)]
    require(not interpreted, 'Tests run through the interpreter again (add them to test/tests.hs instead; '
            f'run-tests.sh runs them all): {interpreted!r}')
    runners = [(command, label) for command, label in checks if 'run-tests.sh' in command]
    require(len(runners) == 1, f'Expected exactly one run-tests.sh command, found {len(runners)}')
    runner_command, runner_label = runners[0]
    for flag in ['--dev', '--quiet']:
        require(re.search(r'\s' + flag + r'\b', runner_command), f'run-tests.sh is not called with {flag}')
    require('GenerateDirectoryTest.hs' not in source, 'Stale missing GenerateDirectoryTest reference')

    mains = ['tests.hs', 'tests-threaded.hs']
    listed = [module + '.hs' for name in mains
              for module in re.findall(r'^  [\[,] \("[^"]+", +(\w+)\.main\)', (root / 'build/test' / name).read_text(), re.MULTILINE)]
    files = {path.name for path in (root / 'build/test').glob('*.hs')} - set(mains) - {'PathLiteral.hs'} # (an instance, which tests import)
    require(sorted(listed) == sorted(files), 'build/test/*.hs & the suites listed in tests.hs & tests-threaded.hs differ (an unlisted '
            f'test is never run): only files {sorted(files - set(listed))!r}, only listed {sorted(set(listed) - files)!r}')
    for name in sorted(files):
        test = (root / 'build/test' / name).read_text()
        require(not re.search(r'\bputStrLn\s+"[^"\n]*\b(?:passed|success)[^"\n]*"', test, re.I),
                f'{name} still prints a success banner')

    typechecks = [(command, label) for command, label in checks if '-fno-code' in command]
    require(len(typechecks) == 1, 'Expected one standalone Haskell typecheck command')

    with tempfile.TemporaryDirectory(prefix='gwern-quiet-sync-') as temporary:
        here = Path(temporary)
        binary = here / 'bin'
        binary.mkdir()
        for name, text in [('ghc', FAKE_GHC), ('cabal', FAKE_CABAL)]:
            (binary / name).write_text(text)
            (binary / name).chmod(0o755)
        # The typecheck's fixtures: it must find every Haskell file, however it is named.
        fixtures = ['static/build/Alpha.hs', 'static/build/test/BetaTest.hs', 'static/build/test/odd name [literal]*.hs']
        for name in fixtures:
            path = here / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.touch()
        # The runner's fixtures: the real run-tests.sh, in a miniature checkout with 2 suites & 1 Python test.
        shutil.copy(root / 'build/test/run-tests.sh', here / 'static/build/test/run-tests.sh')
        (here / 'static/build/dist-newstyle').mkdir()
        (here / 'dist-dev').mkdir()
        (here / 'static/build/test/test_gamma.py').write_text(
            'import os, sys\nif os.environ["QUIET_SYNC_MODE"] == "python":\n    sys.exit("diagnostic-python")\n')
        suites = here / 'suites'
        suites.mkdir()
        # A fake program lists its names, & acts as the one it is called by (run-tests.sh links them).
        programs = {'gw-tools': 'lintMarkdown', 'gw-threaded': 'linkExtractor', 'gw-batch': 'checkMetadata',
                    'tests': 'alpha-tests beta-tests', 'tests-threaded': 'test-all'}
        for name, names in programs.items():
            (suites / name).write_text(f'''#!/bin/sh
if [ "$1" = --list ]; then printf '%s\\n' {names}; exit; fi
if [ "$QUIET_SYNC_MODE" = haskell ] && [ "${{0##*/}}" = beta-tests ]; then echo diagnostic-haskell; exit 7; fi
if [ "$QUIET_SYNC_MODE" = printed ] && [ "${{0##*/}}" = test-all ]; then echo 'Error (Test.testAll:1): diagnostic-printed'; fi
''')
            (suites / name).chmod(0o755)

        # The fake failures exercise the runner's log retention. Keep them in
        # this fixture and never write into a calling sync's real report.
        environment = dict(os.environ, PATH=str(binary) + os.pathsep + os.environ['PATH'], ELAPSED_MIN='999999',
                           TMPDIR=str(here), SYNC_DIR='', GWERNNET_TEST_REPORT='',
                           QUIET_SYNC_BIN=str(suites), GWERNNET_DEV_BUILDDIR=str(here / 'dist-dev'))
        prelude = 'set -e\n' + wrap + '\nred () { printf "%s\\n" "$*"; }\n'

        def shell(number, command, label, mode, wrapped):
            log = here / f'compiler-{number}.jsonl'
            log.write_text('')
            invocation = 'wrap λ test ' + shlex.quote(label) if wrapped else 'λ'
            result = subprocess.run(['bash', '-c', prelude + command + '\n' + invocation],
                                    cwd=here, env=dict(environment, QUIET_SYNC_MODE=mode, QUIET_SYNC_LOG=str(log)),
                                    text=True, capture_output=True, check=False)
            return result, [json.loads(line) for line in log.read_text().splitlines()]

        def typecheck_case(arguments):
            number, command, label, mode = arguments
            result, calls = shell(number, command, label, mode, True)
            diagnostic = ('' if mode == 'success' else 'diagnostic-' + mode + '\n') * len(fixtures)
            stdout = f'Begin: {label}\n{diagnostic}End: {label}\n' if diagnostic else ''
            require((result.returncode, unformatted(result.stdout), result.stderr) == (0, stdout, ''),
                    f'{label} ({mode}): exit={result.returncode}, stdout={result.stdout!r}, stderr={result.stderr!r}')
            found = [str(Path('static/build') / next(arg for arg in call if arg.endswith('.hs'))) for call in calls]
            require(sorted(found) == sorted(fixtures), f'Typecheck discovery mismatch: {found!r}')

        # mode → what the output must name when that part fails (nothing at all on success):
        runner_modes = {'success': [], 'haskell': ['beta-tests', 'diagnostic-haskell'],
                        'printed': ['test-all printed errors', 'diagnostic-printed'], # although it exited with 0
                        'python': ['py:test_gamma', 'diagnostic-python'], 'build': ['cabal build', 'diagnostic-build']}

        def runner_case(arguments):
            number, mode, wrapped = arguments
            # (sync.sh leaves out `test-all`, whose output is what 'printed' is about)
            command = runner_command.replace(' --no-testall', '') if mode == 'printed' else runner_command
            result, _ = shell(number, command, runner_label, mode, wrapped)
            where = f'{runner_label} ({mode}, wrapped={wrapped}): exit={result.returncode}, stdout={result.stdout!r}, stderr={result.stderr!r}'
            output = result.stdout + result.stderr
            if mode == 'success':
                require((result.returncode, output) == (0, ''), 'Not silent on success: ' + where)
            else:
                require(result.returncode == (0 if wrapped else 1), 'Wrong exit status on failure: ' + where)
                require('FAILED' in output and all(part in output for part in runner_modes[mode]),
                        'Failure not reported: ' + where)
                require('alpha-tests' not in output, 'A passing test was reported: ' + where)
                if wrapped:
                    require(unformatted(result.stdout).startswith(f'Begin: {runner_label}\n') and
                            unformatted(result.stdout).endswith(f'End: {runner_label}\n'), 'Not wrapped: ' + where)

        typecheck_cases = [(command, label, mode) for command, label in typechecks
                           for mode in ['success', 'warning', 'assertion', 'compiler']]
        runner_cases = [(mode, wrapped) for mode in runner_modes for wrapped in [False, True]]
        with ThreadPoolExecutor(max_workers=min(8, os.cpu_count() or 1)) as pool:  # `list` re-raises the first failure
            list(pool.map(typecheck_case, [(number,) + c for number, c in enumerate(typecheck_cases)]))
            list(pool.map(runner_case, [(100 + number,) + c for number, c in enumerate(runner_cases)]))
    return len(files), len(runner_cases) + len(typecheck_cases)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--root', type=Path, default=Path(__file__).resolve().parents[2])
    parser.add_argument('--verbose', action='store_true')
    args = parser.parse_args()
    try:
        suites, cases = check(args.root)
    except (OSError, ValueError) as error:
        print(f'Quiet-sync regression failure: {error}', file=sys.stderr)
        return 1
    if args.verbose:
        print(f'Quiet sync: {suites} Haskell suites cover build/test/*.hs; {cases} runner & typecheck cases '
              '(success, test failure, build failure, compiler diagnostics) passed.')
    return 0


if __name__ == '__main__':
    sys.exit(main())
