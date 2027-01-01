#!/usr/bin/env python3
# test-isolated.py: run the test suite on HEAD plus only your own changes, whatever else is being edited in the working tree.
# Usage: test-isolated.py [--patch FILE] [--date DATE] [--live-wiki] [FILE…] [-- RUN-TESTS-OPTION…]
#   FILE…          add the whole current version of these files (new & deleted ones too); with none (& no --patch), test plain HEAD
#   --patch FILE   add a `git diff` ('-' for stdin): for files in which another session has edits too
#   --date DATE    run the tests (not the build) as if at a later date, eg. '+1 year' or '2028-02-29 12:00:00' (see `faketime`)
#                  Needs `faketime` (`sudo apt-get install faketime`). File timestamps stay real, so run-tests.sh skips the Python tests
#                  which wait for a file to be a few seconds old; others run their script in a clean environment, ie. at the real date.
#                  `test-all` skips its Wikipedia requests.
#   --live-wiki    let `test-all` read ~/wiki/ as it is now, not as last committed: for code which goes with uncommitted metadata or tags
#   -- …           options for test/run-tests.sh, eg. `-- --no-testall`; with `-- --quiet`, nothing is printed unless something fails
# Exit status: that of run-tests.sh; 2 = bad arguments, or the changes do not apply to HEAD.
#
# Why this exists: several sessions edit this checkout at once, so a build or test of it can fail (or pass!) because of somebody
# else's half-done edit, and copying files out of it copies those edits too. This prints the files & line counts it is testing:
# check that there are no others. It reads the working tree, but never changes it or its index.
#
# It uses ~/.cache/gwernnet/isolated/ (1.6GB), 1 run at a time: `wiki/static/` is a clone; the rest of `wiki/` is ~/wiki/ as last
# committed, because `test-all` reads the metadata, pages, & tag directories. doc/ is too big to copy, so its unchanged files are
# links; so are files which Git ignores (eg. auto.gtx), for which there is only the live version. The 1st build takes ~10 minutes,
# later ones as long as the changes need.
import argparse
import fcntl
import functools
import io
import os
import shlex
import shutil
import subprocess
import sys
import tarfile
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


def committed_wiki(live, wiki, head):
    """Fill `wiki` with the last commit of `live`."""
    def paths(*arguments):
        environment = dict(os.environ, GIT_OPTIONAL_LOCKS='0')  # do not get in the way of other sessions' commits
        return [path.rstrip('/') for path in git(*arguments, '-z', cwd=live, text=True, env=environment).split('\0') if path]

    def link(path):
        os.symlink(f'{live}/{path}', f'{wiki}/{path}')

    tracked = [path for path in paths('ls-tree', '-r', '--name-only', 'HEAD') if path != 'static']
    changed = set(paths('diff', '--name-only', '--no-renames', 'HEAD'))
    linked = {path for path in tracked if path.startswith('doc/') and path not in changed}
    directories = {os.path.dirname(path) for path in tracked} | {''}
    for directory in directories.copy():
        os.makedirs(wiki / directory, exist_ok=True)
        directories.update(map(str, Path(directory).parents))
    for path in linked:
        link(path)
    archive = git('--literal-pathspecs', 'archive', 'HEAD', '--', *(path for path in tracked if path not in linked), cwd=live)
    with tarfile.open(fileobj=io.BytesIO(archive)) as tar:
        tar.extractall(wiki, filter='tar')

    # Ignored files, by way of the outermost directory which holds no tracked file. Any directory in doc/ is a tag, except for doc/www/, &
    # many hold only a generated (& so ignored) index.md: those which nothing committed uses are new, & belong to somebody's unfinished edit.
    @functools.cache
    def untracked_directory(directory):
        return None if directory in directories else untracked_directory(os.path.dirname(directory)) or directory

    ignored = {untracked_directory(os.path.dirname(path)) or path for path in paths('ls-files', '--others', '--ignored', '--exclude-standard', '--directory')}
    uses = git('show', f'{head}:build/Config/Tags.hs', text=True) + ''.join(
        path.read_text() for path in [*(wiki / 'metadata').glob('*.gtx'), live / 'metadata/auto.gtx'])
    for path in ignored - {'static'}:
        if not path.startswith('doc/') or path.startswith('doc/www') or not (live / path).is_dir() or path.removeprefix('doc/') in uses:
            link(path)


def prepare(head, patches, live_wiki):
    """Make the clone HEAD + the patches, touching only files which differ from the last run, so that builds are incremental."""
    wiki, clone = ISOLATED / 'wiki', ISOLATED / 'wiki/static'
    wiki.mkdir(parents=True, exist_ok=True)
    for entry in wiki.iterdir():
        if entry.is_dir() and not entry.is_symlink():
            if entry.name != 'static':
                shutil.rmtree(entry)  # which removes links, not what they point to
        else:
            entry.unlink()
    if live_wiki:
        for entry in LIVE.parent.iterdir():
            if entry.name not in ('static', '.git'):
                (wiki / entry.name).symlink_to(entry)
    else:
        committed_wiki(LIVE.parent, wiki, head)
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
    parser = argparse.ArgumentParser(usage='test-isolated.py [--patch FILE] [--date DATE] [--live-wiki] [FILE…] [-- RUN-TESTS-OPTION…]')
    parser.add_argument('--patch')
    parser.add_argument('--date')
    parser.add_argument('--live-wiki', action='store_true')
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
            clone = prepare(head, patches, options.live_wiki)
        except (OSError, subprocess.CalledProcessError) as error:
            log_error('file', 'could not prepare the isolated copy', error)
            return 2
        tested = head, git('diff', '--cached', '--stat', cwd=clone, text=True) or '(none)', f'date: {options.date or "today"}'
        if not quiet:
            log_info('testing HEAD + these changes', *tested)
        # The tests inherit the lock: if this is killed, they go on running in the copy.
        status = subprocess.run([clone / 'build/test/run-tests.sh', *runner], cwd=clone, env=environment, pass_fds=[lock.fileno()]).returncode
        if quiet and status:
            log_error('test', 'tests failed on HEAD + these changes', *tested)
        return status


if __name__ == '__main__':
    sys.exit(main())
