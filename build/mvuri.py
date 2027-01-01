#!/usr/bin/python3 -I
"""Move the web page which the browser has just saved into ~/ into the local archive; the backend of `mvuri` in bash.sh.

    mvuri.py PATH    replace (or create) the archived snapshot PATH with the saved page
    mvuri.py URL     insert the saved page as the new local archive of URL

A shortcut for link-archive review: a bad snapshot is opened in the browser, fixed or re-fetched there, saved by
SingleFile into ~/, and `mvuri` then puts that file where the snapshot lives. The saved page is always the *oldest*
regular `~/*.html` (dotfiles included), in case other saves have started in the meantime.

PATH is the snapshot as the browser's location bar or `/metadata/archive.hs` gives it: percent-encoded, with an optional
`file://` prefix & an optional `#fragment` (ignored: a browser visiting `foo.html#id` is visiting `foo.html`). A path
which starts with `doc/` (eg. copied from archive.hs while fixing by hand) is inside ~/wiki. So

    $ mvuri file:///home/gwern/wiki/doc/www/www.patterns.app/d7aaf7b7491492af22c98dae1079fbfa93961b5b.html
    $ mvuri file:///home/gwern/wiki/doc/www/www.patterns.app/d7aaf7b7491492af22c98dae1079fbfa93961b5b.html#toc
    $ mvuri doc/www/www.patterns.app/d7aaf7b7491492af22c98dae1079fbfa93961b5b.html

are all equivalent. The fragment is cut off before decoding, so an encoded `%23` stays part of the filename, and the
decoding is that of URLs (`%41` → `A`), with backslashes & stray `%` left alone.

1. A destination which does not exist is only warned about (the snapshot may be new), but its directory must exist &
   it must not itself be a directory (`mv` would have moved the page *into* it): those are refused before any waiting.
2. The browser may not yet have begun writing the file, so wait (`inotifywait`, re-checking every 2s) until there is
   one. There is no time limit on this wait: Ctrl-C ends it (status 130), with nothing changed.
3. The file may not yet be fully written, so additionally wait until it is (probably) complete: a non-empty regular
   file which is not a symlink, the same in 2 samples 1s apart (size, mtime, inode), not modified for 3s, and ≥10KB
   (most web pages <10KB are broken or error pages). This wait gives up after `$MEDIA_WAIT_TIMEOUT` seconds (60).
   Then the login details of our own accounts are blanked out of it by `strip_login.py`; if that fails, nothing is moved.
4. The page takes the destination's place in a single rename (copied next to it first if ~/ is another filesystem),
   with the permissions of the snapshot it replaces; a new snapshot keeps those the browser gave it.
   If the old snapshot had been split (see #5), its assets, which nothing uses any more, are deleted.
5. EXPERIMENTAL: a large page (≥10MB) is then split back into separate files by `deconstruct_singlefile.php`, to
   avoid strict downloads. That tool works in place (assets go into a directory named after the snapshot, the
   original is kept as `PATH.bak`, and the slimmed page is written over PATH), so it can only run after the move. It
   has succeeded if it exits 0 *and* has rewritten PATH (its own errors are a message & status 0). If it fails, the
   whole page is still a complete snapshot at PATH (put back from `PATH.bak` if PHP died between the 2), possibly
   next to a partial asset directory, and mvuri says so & exits 1: re-run the tool on PATH to finish. A split page
   gets the permissions of the snapshot it replaced as well.
6. Ring the terminal bell, because done.

URL (`http://`/`https://`) is the manual insertion of a page into the local archive as a whole, rather than the
overwriting of an existing snapshot, so the archive database must be updated too. The path is asked of
`linkArchive.py --dry-run URL` (run in ~/wiki) & must be a new `doc/www/DOMAIN/NAME.html`; nothing is ever overwritten.
The move & the database insertion are `_gwern_metadata archive FILE PATH URL` in bash.sh, called as the Bash function
it is, because it shares its compiled Haskell helper (& the cache & lock of that) with `crossref`. This mode does not
wait for the save: it is run by hand, after the page has been saved.

Exit status: 0 done; 1 a tool is missing or failed, the wait for a complete file timed out, or the destination is
unusable; 2 usage, an invalid archive path, or the archive already exists; 3 no saved page in ~/ (URL mode); 130
interrupted; in URL mode otherwise that of `_gwern_metadata`. Diagnostics go to stderr; stdout gets 1 line
(`SAVED (SIZE) → PATH`) & the bell.
"""
import os
import re
import shlex
import shutil
import stat
import subprocess
import sys
import tempfile
import time
import urllib.parse
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from messages import log_error, log_warning  # noqa: E402

HOME = Path.home()
WIKI = HOME / 'wiki'
BUILD = Path(__file__).resolve().parent
MINIMUM = 10 * 1024    # bytes: a saved page smaller than this is not a page
LARGE = 10_000_000     # bytes: a saved page at least this big is split
QUIET = 3              # seconds without modification before a file counts as written
ARCHIVE = re.compile(r'doc/www/(?!\.{1,2}/)[^/]+/[^/]+\.html')


class Failure(Exception):
    def __init__(self, code, message):
        super().__init__(message)
        self.code = code


def oldest():
    """The oldest browser save goes first, even if later downloads have started."""
    saves = [entry for entry in os.scandir(HOME) if entry.name.endswith('.html') and entry.is_file()]
    return min(sorted(saves, key=lambda entry: entry.name), key=lambda entry: entry.stat().st_mtime_ns, default=None)


def destination(argument):
    """The file which an encoded `file://…#id` or `doc/…` argument names."""
    path = urllib.parse.unquote(argument.partition('#')[0].removeprefix('file://'), errors='surrogateescape')
    if not path or '\0' in path:
        raise Failure(2, f'Not a path: {argument!r}')
    return WIKI / path if path.startswith('doc/') else Path(path)


def sample(path):
    """What must stay the same while a file is not being written; None if it is not (yet) a non-empty regular file."""
    try:
        status = path.lstat()
    except OSError:
        return None
    return (status.st_size, status.st_mtime_ns, status.st_ino) if stat.S_ISREG(status.st_mode) and status.st_size else None


def wait_written(path):
    """Wait for a file to become quiescent, because eg. the web browser is still downloading it."""
    limit = os.environ.get('MEDIA_WAIT_TIMEOUT', '60')
    if not re.fullmatch('[1-9][0-9]*', limit):
        raise Failure(1, f'MEDIA_WAIT_TIMEOUT must be a number of seconds, not {limit!r}')
    start, prior = time.monotonic(), None
    while time.monotonic() - start < int(limit):
        now = sample(path)
        if now and now == prior and now[0] >= MINIMUM and int(time.time()) - now[1] // 10**9 >= QUIET:
            return
        prior = now
        time.sleep(1)
    raise Failure(1, f'Timed out waiting for a stable download of {shlex.quote(str(path))}')


def human(size):
    for unit in 'BKMG':
        if size < 1024 or unit == 'G':
            return f'{size:.0f}{unit}' if unit == 'B' else f'{size:.1f}{unit}'
        size /= 1024


def publish(source, target):
    """Put `source` in the place of `target` in 1 rename, with the mode of the file it replaces (if any)."""
    mode = stat.S_IMODE(target.stat().st_mode) if target.exists() else None
    if mode is not None:
        os.chmod(source, mode)
    if source.stat().st_dev == target.parent.stat().st_dev:
        os.replace(source, target)
        return mode
    handle, name = tempfile.mkstemp(prefix='.', suffix='.mvuri-tmp', dir=target.parent)
    try:
        with os.fdopen(handle, 'wb') as output, source.open('rb') as page:
            shutil.copyfileobj(page, output)
            output.flush()
            os.fsync(output.fileno())
        shutil.copystat(source, name)
        os.replace(name, target)
    finally:
        Path(name).unlink(missing_ok=True)
    source.unlink()
    return mode


def remove_assets(target):
    """Delete the assets of the split snapshot which was just replaced: a saved page is self-contained, so nothing uses
    them now, and they would be mixed up with the assets of a new split. Any other file or directory is left alone."""
    assets = target.with_suffix('')
    if not re.fullmatch(r'[0-9a-f]{40}\.html', target.name) or assets.is_symlink() or not assets.is_dir():
        return
    for path in assets.iterdir():
        if path.name.startswith(f'{assets.name}-asset-') and path.is_file():
            path.unlink()
    try:
        assets.rmdir()
    except OSError:
        log_warning('file', 'directory has files other than the assets of the old snapshot; not deleted', str(assets))


def strip_login(page):
    """Blank our own accounts (embedded YouTube players etc) out of a page saved from a logged-in browser, before it can be published."""
    try:
        code = subprocess.run([sys.executable, BUILD / 'strip_login.py', page], stdout=subprocess.DEVNULL).returncode
    except OSError as error:
        code = error.strerror
    if code:
        raise Failure(1, f'strip_login.py failed ({code}): {page} not moved.')


def split(target, size, mode):
    """Split a large page into separate files, in place; a failure leaves the whole page at `target`."""
    backup, whole = target.with_name(target.name + '.bak'), sample(target)
    try:
        code = subprocess.run(['php', BUILD / 'deconstruct_singlefile.php', target]).returncode
    except OSError as error:
        code = f'not run ({error.strerror})'
    if code == 0 and sample(target) not in (None, whole):  # (its own errors are a message & status 0, with nothing done)
        if mode is not None:
            os.chmod(target, mode)
        return
    if not sample(target) and backup.is_file() and backup.stat().st_size == size:
        os.replace(backup, target)
    state = 'is the whole, unsplit page' if sample(target) == whole else 'may be incomplete'
    raise Failure(1, f'deconstruct_singlefile.php failed ({code}): {target} {state}; re-run it to split.')


def replace(argument):
    if not shutil.which('inotifywait'):
        raise Failure(1, "inotifywait could not be found. Please install 'inotify-tools' package.")
    target = destination(argument)
    if target.is_dir() or not target.parent.is_dir():
        raise Failure(1, f'Destination {target} is a directory, or is in a directory which does not exist.')
    if not target.is_file():
        log_warning('file', 'destination does not exist', str(target))
    while not (saved := oldest()):
        if subprocess.run(['inotifywait', '--quiet', '--event', 'create', '--event', 'moved_to', '--timeout', '2', HOME],
                          stdout=subprocess.DEVNULL).returncode not in (0, 2):
            raise Failure(1, 'inotifywait failed.')
    source = Path(saved.path)
    wait_written(source)
    strip_login(source)
    size = source.stat().st_size
    print(f'\033[1m{source} ({human(size)}) → {target}\033[0m', flush=True)
    mode = publish(source, target)
    remove_assets(target)
    if size >= LARGE:
        split(target, size, mode)
    print('\a', end='', flush=True)  # ring bell because done


def insert(url):
    try:
        asked = subprocess.run(['linkArchive.py', '--dry-run', url], cwd=WIKI, stdout=subprocess.PIPE, text=True)
    except OSError as error:
        raise Failure(1, f'linkArchive.py: {error.strerror}') from error
    if asked.returncode:
        raise Failure(1, f'linkArchive.py --dry-run failed ({asked.returncode}).')
    if not ARCHIVE.fullmatch(asked.stdout):
        raise Failure(2, f'Invalid or existing archive path: {asked.stdout}')
    if os.path.lexists(WIKI / asked.stdout):
        raise Failure(2, f'Refusing to overwrite existing {asked.stdout} for {url}. Do it manually if intended.')
    if not (saved := oldest()):
        raise Failure(3, f'No freshly-saved HTML file found in $HOME to move to {asked.stdout}.')
    strip_login(saved.path)
    return subprocess.run(['bash', '-c', '. "$1" && shift && _gwern_metadata archive "$@"', '_', BUILD / 'bash.sh',
                           saved.path, asked.stdout, url]).returncode


def main(arguments):
    if len(arguments) != 1 or not arguments[0]:
        print('Usage: mvuri [file://]PATH[#ID] | mvuri URL', file=sys.stderr)
        return 2
    try:
        if re.match('https?://', arguments[0]):
            return insert(arguments[0])
        replace(arguments[0])
    except Failure as failure:
        log_error('file', 'failed', failure)
        return failure.code
    except OSError as error:
        log_error('file', 'failed', error)
        return 1
    except KeyboardInterrupt:
        print(file=sys.stderr)
        return 130
    return 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
