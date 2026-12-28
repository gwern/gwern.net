#!/usr/bin/python3 -I
"""doc-preview: generate HTML previews of document types (like MS Word) with LibreOffice; called by sync.sh.

    doc-preview.py [--embed-images] [--jobs N] [--timeout SECONDS] [--grace SECONDS] EXTENSION...
    doc-preview.py [--embed-images] [--jobs N] [--timeout SECONDS] [--grace SECONDS] FILE...
    doc-preview.py --render-to DIR …    convert ahead of time into DIR, publishing nothing
    doc-preview.py --rendered DIR …     publish, using any still-valid conversion from `--render-to`

For some document types, Pandoc doesn't support them, or syntax-highlighting wouldn't be too useful for preview
popups. So we use LibreOffice to convert them to HTML: `doc/foo.docx` → `_site/doc/foo.docx.html`.
<https://en.wikipedia.org/wiki/LibreOffice#Supported_file_formats>

Run from the wiki root; all paths are relative to the working directory. If the first argument is an existing file,
the arguments are files (relative paths without `..`); otherwise they are extensions, and every regular file under
`./doc/` named `*.EXTENSION` is converted (case-sensitively, not following symlinks; the equivalent of
`find ./doc/ -type f -name "*.EXT"`). Up to N conversions (default: the number of usable cores) run at once.

`--embed-images` converts with `html:HTML:EmbedImages` instead of `html`. Documents (doc, docx) are converted with
embedded images; spreadsheets (csv, ods, xls, xlsx) without. HACK: LibreOffice for some reason fails if you specify
'HTML:EmbedImages' on a spreadsheet file, even though that obviously can't be a problem (it works fine on other
documents, and spreadsheets don't have images to embed, so why is it a fatal error‽), and also LibreOffice lies
about the error, exiting with success, so you can't simply try a second time with `EmbedImages` removed...

Each file:

1. is skipped, without running anything, if `_site/FILE.html` already exists (a cache hit, also when LibreOffice
   would fail on it);
2. is converted by `libreoffice --headless --convert-to …` inside a work directory `.libreoffice.XXXXXX`, created in
   the output directory (so publishing is a same-filesystem link) and removed however the conversion ends. Both the
   profile (`-env:UserInstallation`) and the `--outdir` are private to the conversion: concurrent same-stem inputs
   (`a.doc` & `a.docx`) must not share LibreOffice's extension-stripped output filename (`a.html`) or reuse stale
   HTML, and a shared profile makes concurrent LibreOffices hand their work to each other or fail on its lock;
3. must yield a non-empty regular `STEM.html` and exit status 0, within the time limit (default 5 minutes);
   otherwise 'LibreOffice conversion failed or produced no HTML: FILE' & LibreOffice's output are printed, and
   nothing is published;
4. has its 'sidecars' published: any other file LibreOffice wrote. Non-embedded spreadsheet images retain their
   relative filenames (`STEM_html_….png`), so they must sit next to the HTML under those names. Identical existing
   sidecars are reused, but an unrelated existing file of that name is never overwritten: that is a 'LibreOffice
   sidecar collision', an error, checked for all sidecars before any is published and again for each as it is
   published (another conversion may have published that name after the first check);
5. has its HTML published last, also without replacing anything ('LibreOffice HTML publication failed' if something
   appeared there meanwhile), so that an existing preview is always a complete one. Sidecars published before a
   later step failed are left where they are (stray images, which the next run reuses as identical): a concurrent
   same-stem conversion may already have found one identical to its own and be relying on it.

Publishing is `link()` + `unlink()`, which is atomic and fails if the name exists. (The Bash original used
`mv --no-clobber`, which some GNU coreutils versions (eg. 9.4) make exit 1 & print 'not replacing' when the
destination already exists, where others skip silently, so its status had to be second-guessed by looking at both
names afterwards.) The published files keep the permissions LibreOffice gave them (ie. the caller's umask), not the
0700 of the work directory; sync.sh makes `_site` world-readable later, and its rsync skips dotfiles, so a leaked
work directory would not be uploaded.

LibreOffice (a launcher which spawns `soffice.bin`) runs in its own session, with its output in a log file. On the
time limit (`--timeout`, default 300s), or when this script gets SIGHUP/SIGINT/SIGTERM, its whole process group is
sent SIGTERM, and the launcher given a grace period (`--grace`, default 10s) to exit. In every case, also after a
normal exit, whatever is left of the group is then sent SIGKILL, so that nothing can be still writing into a work
directory which is being removed. After a signal no further conversions are started, and the work directories are
removed before exiting.

sync.sh converts ahead of time, while Hakyll compiles: `--render-to DIR` leaves the output of each conversion (HTML &
sidecars) in `DIR/HASH/`, where HASH covers the filename, its contents, & `--embed-images`. `--rendered DIR` then takes
step 2's output from there if the hash of the document as it is *now* matches, else it runs LibreOffice as usual; steps
1 & 3--5 do not change. Failures of `--render-to` are not printed, as the publishing run will repeat & report them. DIR
is for 1 sync: the hash does not cover the LibreOffice version.

Messages go to stderr, 1 block per failed file; nothing is printed on success. A failure does not stop the other
files. Exit status: 0 if every file was converted or already had a preview; 1 if any failed (or on a usage error:
2); 129/130/143 after SIGHUP/SIGINT/SIGTERM. (sync.sh, under `set -e`, stops on a failed document run in the
foreground, and ignores the status of the spreadsheet run, which it starts in the background & reaps with a bare
`wait`: there the messages are the report.)

Requires: libreoffice.
"""
import argparse
import contextlib
import filecmp
import hashlib
import os
import shutil
import signal
import stat
import subprocess
import sys
import tempfile
import threading
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

STOP = threading.Event()  # set by a signal: the workers kill their LibreOffice & clean up
SIGNALS = []
PRINTING = threading.Lock()


class Failure(Exception):
    pass


class Interrupted(Exception):
    pass


def discover(extensions):
    def refuse(error):
        raise error
    suffixes = tuple('.' + extension for extension in extensions)
    return sorted(os.path.join(folder, name) for folder, _, names in os.walk('./doc/', onerror=refuse)
                  for name in names
                  if name.endswith(suffixes) and stat.S_ISREG(os.lstat(os.path.join(folder, name)).st_mode))


def exited(process, seconds, interruptible=True):
    """Wait for the launcher to exit, *without* reaping it: as a zombie it keeps its PID, which is the ID of the
    process group, so a later `killpg` cannot hit an unrelated process."""
    deadline = time.monotonic() + seconds
    while os.waitid(os.P_PID, process.pid, os.WEXITED | os.WNOHANG | os.WNOWAIT) is None:
        if (interruptible and STOP.is_set()) or time.monotonic() >= deadline:
            return False
        time.sleep(0.05)
    return True


def office(command, log, limit, grace):
    """Run LibreOffice in its own process group; its exit status, or None if it had to be stopped."""
    with open(log, 'wb') as output:
        process = subprocess.Popen(command, stdin=subprocess.DEVNULL, stdout=output, stderr=subprocess.STDOUT,
                                   start_new_session=True)
    finished = exited(process, limit)
    if not finished:
        with contextlib.suppress(ProcessLookupError):
            os.killpg(process.pid, signal.SIGTERM)
        exited(process, grace, interruptible=False)
    with contextlib.suppress(ProcessLookupError):
        os.killpg(process.pid, signal.SIGKILL)
    status = process.wait()
    if STOP.is_set():
        raise Interrupted
    return status if finished else None


def same(one, other):
    return os.path.isfile(one) and os.path.isfile(other) and filecmp.cmp(one, other, shallow=False)


def publish(source, destination):
    """Move `source` to `destination` (same directory tree), atomically, failing if that name exists."""
    if os.path.isdir(source) and not os.path.islink(source):  # (cannot be linked; LibreOffice is not known to make any)
        if os.path.lexists(destination):
            raise FileExistsError(destination)
        os.rename(source, destination)
    else:
        os.link(source, destination, follow_symlinks=False)
        os.unlink(source)


def key(file, embed):
    name = f'{os.path.normpath(file)}\0{embed}\0'
    return hashlib.sha256(os.fsencode(name) + Path(file).read_bytes()).hexdigest()


def generate(file, embed, work, limit, grace):
    """Run LibreOffice in the directory `work`; its output directory & the HTML in it."""
    output, log = work / 'output', work / 'conversion.log'
    output.mkdir()
    generated = output / (os.path.splitext(os.path.basename(file))[0] + '.html')
    command = ['libreoffice', '--headless', '--norestore', '--nologo', '--nofirststartwizard',
               '--convert-to', 'html:HTML:EmbedImages' if embed else 'html',
               f'-env:UserInstallation={(work / "profile").as_uri()}', '--outdir', str(output),
               './' + file if file.startswith('-') else file]  # not an option
    status = office(command, log, limit, grace)
    if status != 0 or generated.is_symlink() or not generated.is_file() or not generated.stat().st_size:
        raise Failure(f'LibreOffice conversion failed or produced no HTML: {file}\n'
                      + log.read_text(errors='replace')
                      + (f'(stopped after the time limit of {limit:g}s)\n' if status is None else ''))
    return output, generated


def convert_ahead(file, embed, directory, limit=300, grace=10):
    name = key(file, embed)  # before LibreOffice reads it: if it is edited meanwhile, the hash will not match later
    work = Path(tempfile.mkdtemp(prefix='.libreoffice.', dir=os.path.realpath(directory)))
    try:
        output, _ = generate(file, embed, work, limit, grace)
        output.rename(work.parent / name)
    finally:
        shutil.rmtree(work, ignore_errors=True)


def convert(file, embed, limit=300, grace=10, rendered=None):
    target = f'_site/{file}.html'
    if os.path.isfile(target):
        return
    os.makedirs(os.path.dirname(target), exist_ok=True)
    outdir = os.path.realpath(os.path.dirname(target))
    target = os.path.join(outdir, os.path.basename(target))
    work = Path(tempfile.mkdtemp(prefix='.libreoffice.', dir=outdir))
    try:
        ahead = Path(rendered, key(file, embed)) if rendered else None
        if ahead and ahead.is_dir():
            output = work / 'output'
            shutil.copytree(ahead, output)
            generated = output / (os.path.splitext(os.path.basename(file))[0] + '.html')
        else:
            output, generated = generate(file, embed, work, limit, grace)
        sidecars = [(artifact, os.path.join(outdir, artifact.name))
                    for artifact in sorted(output.iterdir()) if artifact != generated]
        for artifact, destination in sidecars:
            if os.path.lexists(destination) and not same(artifact, destination):
                raise Failure(f'LibreOffice sidecar collision: {destination} ({file})')
        for artifact, destination in sidecars:
            try:
                publish(artifact, destination)
            except FileExistsError:  # identical, or another conversion published this name after the preflight
                if not same(artifact, destination):
                    raise Failure(f'LibreOffice sidecar collision: {destination} ({file})') from None
            except OSError as error:
                raise Failure(f'{error}\nLibreOffice sidecar publication failed: {destination}') from None
        try:
            publish(generated, target)
        except OSError as error:
            raise Failure(f'{error}\nLibreOffice HTML publication failed: {file}') from None
    finally:
        shutil.rmtree(work, ignore_errors=True)


def job(file, options):
    """True: converted or cached; False: failed (reported); None: interrupted."""
    if STOP.is_set():
        return None
    try:
        if options.render_to:
            convert_ahead(file, options.embed_images, options.render_to, options.timeout, options.grace)
        else:
            convert(file, options.embed_images, options.timeout, options.grace, options.rendered)
        return True
    except Interrupted:
        return None
    except (Failure, OSError) as failure:
        if options.render_to:  # the publishing run will report it
            return False
        with PRINTING:  # 1 write per file, so that concurrent reports do not interleave
            sys.stderr.write(f'{failure}'.rstrip('\n') + '\n')
            sys.stderr.flush()
        return False


def main():
    parser = argparse.ArgumentParser(usage='%(prog)s [--embed-images] [--render-to DIR | --rendered DIR] [--jobs N] [--timeout SECONDS] [--grace SECONDS] EXTENSION... | FILE...',
                                     description='Convert documents under ./doc/ to HTML previews in _site/ with LibreOffice.')
    parser.add_argument('--embed-images', action='store_true')
    parser.add_argument('--jobs', type=int, default=len(os.sched_getaffinity(0)))
    parser.add_argument('--timeout', type=float, default=300)
    parser.add_argument('--grace', type=float, default=10)
    ahead = parser.add_mutually_exclusive_group()
    ahead.add_argument('--render-to', metavar='DIR')
    ahead.add_argument('--rendered', metavar='DIR')
    parser.add_argument('targets', nargs='+')
    options = parser.parse_args()
    if options.jobs < 1 or options.timeout <= 0 or options.grace < 0:
        parser.error('--jobs and --timeout must be positive, --grace not negative')
    if options.render_to and not os.path.isdir(options.render_to):
        parser.error(f'not a directory: {options.render_to}')
    if not shutil.which('libreoffice'):
        sys.exit('required command not found: libreoffice')
    if os.path.isfile(options.targets[0]):
        files = options.targets
        for file in files:
            if not os.path.isfile(file) or os.path.isabs(file) or '..' in Path(file).parts:
                sys.exit(f'Not a file below the working directory (the preview would not be in _site/): {file}')
    else:
        try:
            files = discover(options.targets)
        except OSError as error:
            sys.exit(f'Cannot list ./doc/ (run from the wiki root): {error}')
    for number in (signal.SIGHUP, signal.SIGINT, signal.SIGTERM):
        signal.signal(number, lambda number, _frame: (SIGNALS.append(number), STOP.set()))
    with ThreadPoolExecutor(options.jobs) as pool:
        results = list(pool.map(lambda file: job(file, options), files))
    if SIGNALS:
        sys.exit(128 + SIGNALS[0])
    sys.exit(0 if all(results) else 1)


if __name__ == '__main__':
    main()
