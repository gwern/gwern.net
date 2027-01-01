#!/usr/bin/env python3
# test-isolated.py: run the test suite on HEAD plus only your own changes, whatever else is being edited in the working tree.
# Usage: test-isolated.py [--patch FILE] [--date DATE] [FILE…] [-- RUN-TESTS-OPTION…]
#   FILE…          add the whole current version of these files (new & deleted ones too); with none (& no --patch), test plain HEAD
#   --patch FILE   add a `git diff` ('-' for stdin): for files in which another session has edits too
#   --date DATE    run the tests (not the build) as if at a later date, eg. '+1 year' or '2028-02-29 12:00:00' (see `faketime`)
#                  Haskell only: file timestamps stay real, so Python tests which wait for a file to be a few seconds old hang, & many
#                  run their script in a clean environment, ie. at the real date. `test-all` skips its Wikipedia requests.
#   -- …           options for test/run-tests.sh, eg. `-- --no-testall`; with `-- --quiet`, nothing is printed unless something fails
# Exit status: that of run-tests.sh; 2 = bad arguments, or the changes do not apply to HEAD.
#
# Why this exists: several sessions edit this checkout at once, so a build or test of it can fail (or pass!) because of somebody
# else's half-done edit, and copying files out of it copies those edits too. This prints the files & line counts it is testing:
# check that there are no others. It reads the working tree, but never changes it or its index.
#
# It uses ~/.cache/gwernnet/isolated/ (1.5GB), 1 run at a time: `wiki/static/` is a clone; the rest of `wiki/` links to the live
# ~/wiki/, which `test-all` reads (& so sees unfinished edits of pages & metadata). The 1st build takes ~10 minutes, later ones as
# long as the changes need.
import argparse
import fcntl
import os
import shlex
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent))
from messages import log_error, log_info  # noqa: E402

LIVE = Path(__file__).resolve().parents[1]
ISOLATED = Path(os.environ.get('XDG_CACHE_HOME') or Path.home() / '.cache') / 'gwernnet/isolated'


def git(*arguments, cwd=LIVE, **options):
    return subprocess.run(['git', *arguments], cwd=cwd, check=True, stdout=subprocess.PIPE, **options).stdout


def diff(files):
    """The difference between HEAD & the current version of these files, by way of a temporary index."""
    if not files:
        return b''
    with tempfile.TemporaryDirectory() as temporary:
        environment = dict(os.environ, GIT_INDEX_FILE=f'{temporary}/index')
        git('read-tree', 'HEAD', env=environment)
        git('add', '--', *(os.path.abspath(file) for file in files), env=environment)
        return git('diff', '--cached', '--binary', '--no-ext-diff', '--no-color', 'HEAD', env=environment)


def prepare(head, patches):
    """Make the clone HEAD + the patches, touching only files which differ from the last run, so that builds are incremental."""
    wiki, clone = ISOLATED / 'wiki', ISOLATED / 'wiki/static'
    wiki.mkdir(parents=True, exist_ok=True)
    for entry in wiki.iterdir():
        if entry.is_symlink():
            entry.unlink()
    for entry in LIVE.parent.iterdir():
        if entry.name not in ('static', '.git'):
            (wiki / entry.name).symlink_to(entry)
    if not (clone / '.git').is_dir():
        git('clone', '--quiet', '--shared', '--no-checkout', LIVE, clone)
    git('checkout', '--quiet', '--force', '--detach', head, cwd=clone)
    git('clean', '-ffdxq', cwd=clone)
    for patch in patches:
        if patch.strip():
            git('apply', '--index', '--whitespace=nowarn', '-', cwd=clone, input=patch)
    return clone


def main():
    arguments = sys.argv[1:]
    split = arguments.index('--') if '--' in arguments else len(arguments)
    parser = argparse.ArgumentParser(usage='test-isolated.py [--patch FILE] [--date DATE] [FILE…] [-- RUN-TESTS-OPTION…]')
    parser.add_argument('--patch')
    parser.add_argument('--date')
    parser.add_argument('files', nargs='*')
    options = parser.parse_args(arguments[:split])
    runner = ['--dev', *arguments[split + 1:]]
    quiet = '--quiet' in runner
    environment = dict(os.environ, GWERNNET_DEV_BUILDDIR=str(ISOLATED / 'dist'))
    if options.date:
        if not shutil.which('faketime'):
            log_error('system', '--date needs `faketime`: sudo apt-get install faketime')
            return 2
        environment['GWERNNET_TEST_PREFIX'] = shlex.join(['faketime', options.date])
        runner.append('--no-python')
    ISOLATED.mkdir(parents=True, exist_ok=True)
    with open(ISOLATED / 'lock', 'w') as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            if not quiet:
                log_info('waiting for another isolated test run')
            fcntl.flock(lock, fcntl.LOCK_EX)
        head = git('rev-parse', 'HEAD', text=True).strip()
        try:
            patches = [diff(options.files)]
            if options.patch:
                patches.append(sys.stdin.buffer.read() if options.patch == '-' else Path(options.patch).read_bytes())
            clone = prepare(head, patches)
        except (OSError, subprocess.CalledProcessError) as error:
            log_error('file', 'could not prepare the isolated copy', error)
            return 2
        tested = head, git('diff', '--cached', '--stat', cwd=clone, text=True) or '(none)', f'date: {options.date or "today"}'
        if not quiet:
            log_info('testing HEAD + these changes', *tested)
        status = subprocess.run([clone / 'build/test/run-tests.sh', *runner], cwd=clone, env=environment).returncode
        if quiet and status:
            log_error('test', 'tests failed on HEAD + these changes', *tested)
        return status


if __name__ == '__main__':
    sys.exit(main())
