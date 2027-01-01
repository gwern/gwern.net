#!/usr/bin/python3 -I
"""Move a Gwern.net file & update everything which refers to it; the backend of 3 shell functions in bash.sh.

    gwmv.py mv OLD [NEW]       gwmv                  move 1 file (NEW may be a directory to move it into)
    gwmv.py mv --batch TSV     gwmv --batch          move many files in 1 pass: a file of `OLD<TAB>NEW` lines
    gwmv.py dir OLD NEW        gwmvdir               move every file of a directory (except `index.md`), then remove it
    gwmv.py png-check PNG...   png2JPGQualityCheck   print the PNGs which should be JPGs

Paths are site paths (`/doc/foo.pdf`, `https://gwern.net/doc/foo.pdf`), paths relative to the current directory
(to ~/wiki when outside it), or filenames inside ~/wiki. `gwmv doc/foo.png`, with no NEW, means `doc/foo.jpg`:
a PNG → JPG move re-encodes the file (`convert` + `compressJPG`), keeping its git history by `git mv`-ing the PNG
to the new name & then overwriting it with the JPG.

A move is a transaction in 3 phases, each step echoed to stderr as it runs (`+ …`):

1. Checks, changing nothing: the paths; that OLD is tracked by git; that the redirect file & tools exist; `gwsed
   --wait` (earlier background rewrites finished cleanly); and the PNG → JPG conversion, done & verified in full
   (1 opaque frame, non-empty JPEG) before anything moves.
2. Local changes, undone again if any of them fails: `git mv`; the JPG written over the moved PNG; existing nginx
   redirects whose target is OLD (lines like `"~^/inbound$" "/old";` in ~/wiki/static/nginx/redirect/*.conf)
   retargeted to NEW, and any redirect from NEW (left by an earlier move away) dropped; and the rule `"~^OLD.*$" "NEW";` (OLD regex-escaped) appended to `move.conf`.
3. Changes which cannot be undone: the upload of NEW to the server (rsync, in the background) & the site-wide
   rewrite `GWSED_SYNC=1 gwsed OLD NEW`; then the annotation fragments of OLD are deleted, by exact URL-encoded
   name (`metadata/annotation/%2Fdoc%2Ffoo.pdf.{html,json}` & `…%2Fdoc%2Ffoo.pdf%23*.{html,json}`: moving `2.jpg` must not
   delete the fragments of every `…2.jpg`).

The redirect comes before the rewrite, not after as it used to: it is a local edit which can still be rolled
back with the `git mv`, and gwsed does not search `*.conf`, so neither can interfere with the other. More
importantly, a failed gwsed may already have rewritten any number of files (its exit status does not say), so
there is no safe undo at that point: moving the file back would break every reference already rewritten. With the
redirect in place the half-done state is still a working site (old references redirect, new ones resolve), and
gwmv stops there, saying what was done & what remains. A failed upload is only a warning, as the next sync uploads
the file anyway.

`--batch` (2026-12-31) is for reorganizing tags: `gwmv` in a loop searches & rewrites the whole site once per file, so
agents moving hundreds of files wrote their own movers instead. It differs from a loop in that:
- each line has 2 full site paths (`/doc/a/x.pdf<TAB>/doc/b/x.pdf`), so that the list means the same anywhere;
- every problem in the list is reported, & nothing is moved if there are any. Target directories must already exist;
- files which git ignores (eg. `foo.mp4-poster.jpg`) are moved too. A file whose name extends that of a moved file
  must be in the list: its links & redirect would otherwise be changed as if it had moved. For the same reason,
  longer paths go first, in the rewrite & in `move.conf` (nginx uses the first regex which matches);
- it does not convert PNGs, & does not upload: the next sync does that.

Only 1 move runs at a time: `mv`, `--batch` & `dir` hold a lock (`flock` on the redirect directory, so there is no lock
file) from the first check to the end, & later ones wait. Otherwise 2 simultaneous moves could each write back the
redirects without the other's, or an undo could erase them. The lock does not cover other editors of those files. Agents
working in parallel should each write a list; then 1 merges them & runs `--batch`.

`png-check` prints each argument which is a single-frame, fully opaque PNG that at JPEG quality 15 (to make any
artifacts show up clearly) is ≥30% smaller and still has a PSNR >31dB: photographs are surprisingly often saved
as PNGs, and the JPG is often a third of the size. It converts nothing; sync.sh feeds its output to `gwmv`.
A JPG has neither transparency nor animation, so such PNGs are never candidates, however well their flattened
first frame compresses. (Not `identify -ping`, which does not read the pixels & reports every image as opaque;
nor ImageMagick's frame count alone, which is 1 for an animated PNG.)

Exit status of `mv`: 0 moved; 1 gwsed failed, or the redirect file or a tool is missing, or an I/O error; 2 usage;
3 OLD is a directory, is not tracked by git, or `git mv` failed; 4 OLD not found; 5 NEW exists; 6 the PNG cannot
be a JPG; 7 the directory of NEW does not exist; 8 a path is outside ~/wiki, has characters unsafe in a redirect,
or (when run outside ~/wiki) is relative & also exists in the current directory, so OLD is ambiguous.
`dir`: the same per file, and 1 for a bad directory pair. `png-check`: always 0.

TODO: handle pages/essays, not just files? see </static/build/rename.hs> for a sketch.
Markdown pages (`.md`), whether essays or transcripts under /doc/, are only half-handled.
We move `foo.md` & redirect `/…/foo.md`, but readers & links use the extensionless URL `/…/foo`, which is left
broken (404) & unrewritten. Doing it naively, `gwsed /doc/a/foo /doc/b/foo` (ie. a blind `stringReplace`), is wrong:
 - prefixes: `/doc/a/foo` is a substring of `/doc/a/foo-2`, `/doc/a/foo.pdf`, `/doc/a/foobar.jpg`, `/doc/a/foo/` (a
   same-named directory/tag) etc., which would be silently corrupted; the match must end at a URL boundary
   (`"`, `)`, `]`, `#`, `?`, whitespace, `'`, `>`, end of line), & must keep any `#anchor` suffix;
 - other spellings: the full `https://gwern.net/doc/a/foo`, the URL-encoded `%2Fdoc%2Fa%2Ffoo` in caches &
   `metadata/annotation/` filenames (whose annotations should be moved or regenerated, not just deleted), and GTX keys;
 - redirects: the `move.conf` entry needs `"~^/doc/a/foo(?:[?#].*)?$"`, not `"~^/doc/a/foo.*$"` as used for files,
   because `.*` would also capture `/doc/a/foo-2`; and existing redirects whose *target* is `/doc/a/foo` or
   `/doc/a/foo#id` must be retargeted too (the current target rewrite matches only the exact `"/old";` string);
 - the page's own relative links & `index.md` tag listings may change meaning in its new directory.
(Hit when moving the Eva transcripts in 2026-12; fixed by hand with a boundary-anchored Perl regex.)
"""
import fcntl
import glob
import os
import re
import shlex
import shutil
import struct
import subprocess
import sys
import tempfile
import urllib.parse
from collections import Counter
from pathlib import Path

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from messages import log_error

WIKI = os.path.join(os.path.expanduser('~'), 'wiki')
ROOT = os.path.realpath(WIKI)
REDIRECTS = os.path.join(ROOT, 'static/nginx/redirect')
MOVE_CONF = os.path.join(REDIRECTS, 'move.conf')
SERVER = 'gwern@176.9.41.242:/home/gwern/gwern.net'
INVISIBLE = str.maketrans('', '', '\u2009\u200a\u2060')  # thin space, hair space, word joiner: copy-paste debris
RULES_SIZE = 100_000  # bytes of OLD & NEW per `gwsed --batch`, which passes them on as 1 argument (the kernel's limit: 128KiB)
UNSAFE = re.compile(r'["\\$\x00-\x1f\x7f]')  # would end the quoted nginx string, start a variable, or break gwsed
PSNR_THRESHOLD = 31   # decibels
SIZE_REDUCTION = 30   # %


class Failure(Exception):
    def __init__(self, code, message):
        super().__init__(message)
        self.code = code


def step(text):
    print(f'+ {text}', file=sys.stderr, flush=True)


def run(*argv, **options):
    """Run a command, echoed first as `set -x` used to; returns its exit status."""
    step(shlex.join(argv))
    return subprocess.run(argv, **options).returncode


def git(*arguments):
    return run('git', '--literal-pathspecs', '-C', ROOT, *arguments)


def site_path(argument):
    """The path below ~/wiki, with its leading slash, which an argument names."""
    path = argument.removeprefix('https://gwern.net').translate(INVISIBLE)
    if not path:
        raise Failure(8, f"Not a path: '{argument}'")
    if path.startswith('/') and not path.startswith((WIKI + '/', ROOT + '/')):
        path = WIKI + path
    here = os.path.realpath(os.getcwd())
    real = os.path.realpath(os.path.join(here if (here + '/').startswith(ROOT + '/') else ROOT, path))
    if not real.startswith(ROOT + '/'):
        raise Failure(8, f"'{argument}' is not a path inside {WIKI}.")
    return real[len(ROOT):]


def refuse_ambiguous(old):
    """Outside ~/wiki, refuse a relative `old` which also exists in the current directory: from ~, `doc/foo.pdf`
    could mean ~/doc/foo.pdf, but would move (& upload & redirect) ~/wiki/doc/foo.pdf."""
    here = os.path.realpath(os.getcwd())
    if (here + '/').startswith(ROOT + '/') or os.path.isabs(old):
        return
    local, ours = os.path.join(here, old), os.path.join(ROOT, old)
    if os.path.lexists(local) and os.path.realpath(local) != os.path.realpath(ours):
        raise Failure(8, f"Ambiguous: '{old}' could be {local} or {ours}. gwmv moves only files in {WIKI}: "
                         f"if you mean that one, use its absolute path or run this inside {WIKI}.")


# PNG → JPG

def animated_png(path):
    """Does an `acTL` chunk precede the image data? (ImageMagick reads only the first frame of an APNG.)"""
    with open(path, 'rb') as file:
        if file.read(8) != b'\x89PNG\r\n\x1a\n':
            return False
        while len(header := file.read(8)) == 8:
            length, tag = struct.unpack('>I4s', header)
            if tag in (b'acTL', b'IDAT'):
                return tag == b'acTL'
            file.seek(length + 4, os.SEEK_CUR)
    return False


def jpg_candidate(png):
    """Can a JPG hold this image at all: exactly 1 frame & no transparency?"""
    try:
        if animated_png(png):
            return False
    except OSError:
        return False
    described = subprocess.run(['identify', '-format', '%n %[opaque]\n', png], stdin=subprocess.DEVNULL,
                               stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True, errors='replace')
    return described.stdout.splitlines()[:1] in (['1 True'], ['1 true'])


def better_as_jpg(png):
    handle, jpg = tempfile.mkstemp(suffix='.jpg')
    os.close(handle)
    try:
        if subprocess.run(['convert', png, '-quality', '15%', jpg], stdin=subprocess.DEVNULL).returncode != 0:
            return False
        if not 0 < os.path.getsize(jpg) * 100 <= os.path.getsize(png) * (100 - SIZE_REDUCTION):
            return False
        compared = subprocess.run(['compare', '-metric', 'PSNR', png, jpg, 'null:'], stdin=subprocess.DEVNULL,
                                  stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, errors='replace')
        try:  # '31.4159 (0.314159)'; exit status 1 only means that the images differ, as they must
            return float(compared.stdout.split()[0]) > PSNR_THRESHOLD
        except (IndexError, ValueError):
            return False
    finally:
        os.unlink(jpg)


def png_check(arguments):
    for argument in arguments:
        try:
            png = argument if os.path.isfile(argument) else ROOT + site_path(argument.split('#')[0])
        except Failure:
            continue
        path = os.path.abspath(png)  # ImageMagick would read a relative `-foo.png` as an option
        if jpg_candidate(path) and better_as_jpg(path):
            print(png, flush=True)


def to_jpg(png):
    """The PNG as the bytes of a compressed JPG; nothing is written near the PNG."""
    if not jpg_candidate(png):
        raise Failure(6, f'{png} is animated, transparent or unreadable, so it cannot be a JPG; nothing moved.')
    handle, jpg = tempfile.mkstemp(suffix='.jpg')
    os.close(handle)
    try:
        if run('convert', png, jpg) != 0 or not os.path.getsize(jpg) or run('compressJPG', jpg) != 0:
            raise Failure(6, f'Could not convert {png} to JPG; nothing moved.')
        data = Path(jpg).read_bytes()
        if not data.startswith(b'\xff\xd8'):
            raise Failure(6, f'Converting {png} did not yield a JPEG; nothing moved.')
        return data
    finally:
        os.unlink(jpg)


# The move

def plan(old, new, ignored=False):
    """Check a move of site path `old` to `new` without changing anything; returns the final `new`. `ignored`: allow files which git ignores."""
    if not os.path.isdir(os.path.dirname(ROOT + new)):
        raise Failure(7, f'Target directory {os.path.dirname(WIKI + new)} does not exist. Operation aborted.')
    if os.path.isdir(ROOT + old):
        raise Failure(3, f"The first argument ({old}) is a directory. Please use 'gwmvdir' to rename entire directories.")
    if not os.path.isfile(ROOT + old):
        raise Failure(4, f'File {old} not found in {WIKI}')
    if os.path.isdir(ROOT + new):  # `gwmv doc/psychology/2021-foo.pdf doc/psychology/writing`
        new = f'{new}/{os.path.basename(old)}'
    if os.path.lexists(ROOT + new):
        raise Failure(5, f'Moved-to target file {new} exists! Will not move {old} and overwrite it. '
                         f'If you deliberately want to overwrite {new}, then explicitly delete it first.')
    for path in (old, new):
        if UNSAFE.search(path):
            raise Failure(8, f'{path!r} has a quote, backslash, dollar sign or control character, unsafe in an nginx redirect.')
    listed = subprocess.run(['git', '--literal-pathspecs', '-C', ROOT, 'ls-files', '--error-unmatch', '--', old[1:]],
                            stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    if listed.returncode != 0 and not (ignored and subprocess.run(
            ['git', '-C', ROOT, 'check-ignore', '--quiet', '--', old[1:]], stdin=subprocess.DEVNULL).returncode == 0):
        raise Failure(3, f'{old} is not tracked by git in {WIKI}, so `git mv` cannot move it.')
    if not (os.path.isfile(MOVE_CONF) and os.access(MOVE_CONF, os.W_OK)):
        raise Failure(1, f'{MOVE_CONF} is missing or not writable.')
    for tool in ['git', 'gwsed', 'rsync'] + (['identify', 'convert', 'compressJPG'] if recoded(old, new) else []):
        if not shutil.which(tool):
            raise Failure(1, f'required command not found: {tool}')
    return new


def recoded(old, new):
    return old.endswith('.png') and new.endswith('.jpg')


def regex(path):
    """The path is matched as a regex by nginx: escape '.', '+', '(' etc."""
    return re.sub(r'[][\\.*^$+?(){}|]', r'\\\g<0>', path)


def redirect(moves, undo):
    """nginx: point the existing redirects to each OLD at its NEW (tricky!), drop any from NEW, and redirect OLD itself."""
    targets = {os.fsencode(old): os.fsencode(new) for old, new in moves}
    # A file moved back to a path it once left would be hidden by its own earlier rule, which is a loop once retargeted.
    stale = {os.fsencode(f'"~^{source}') for _, new in moves for source in (regex(new), new)}
    for conf in sorted(glob.glob(os.path.join(glob.escape(REDIRECTS), '*.conf'))):
        data = Path(conf).read_bytes()
        kept = b''.join(line for line in data.splitlines(keepends=True)
                        if not (b'.*$" ' in line and line.partition(b'.*$" ')[0] in stale))
        updated = re.sub(rb'"(/[^"\n]*)";', lambda rule: b'"' + targets.get(rule[1], rule[1]) + b'";', kept)
        if updated != data:
            step(f'retarget the redirects to {summary([old for old, _ in moves])}, and drop any from {summary([new for _, new in moves])}, in {conf}')
            undo.append((f'restore {conf}', lambda conf=conf, data=data: restore(conf, data)))
            Path(conf).write_bytes(updated)
    rules = ''.join(f'"~^{regex(old)}.*$" "{new}";\n' for old, new in moves)
    data = Path(MOVE_CONF).read_bytes()
    step(f'append to {MOVE_CONF}:')
    print(rules if len(moves) == 1 else f'{len(moves)} redirects\n', end='', flush=True)
    undo.append((f'remove the new rules from {MOVE_CONF}', lambda: restore(MOVE_CONF, data)))
    with open(MOVE_CONF, 'ab') as conf:
        conf.write((b'' if not data or data.endswith(b'\n') else b'\n') + os.fsencode(rules))


def summary(paths):
    return paths[0] if len(paths) == 1 else f'{len(paths)} paths'


def restore(path, data):
    if Path(path).read_bytes() != data:  # (a write which failed outright needs no undoing, & may not be repeatable)
        Path(path).write_bytes(data)


def rollback(undo):
    complete = True
    for label, action in reversed(undo):
        step(f'undo: {label}')
        try:
            action()
        except (Failure, OSError) as error:
            complete = False
            log_error('file', 'could not undo', label, error)
    if undo:
        log_error('file', 'failed; every change was undone' if complete else 'failed, and the undo is INCOMPLETE (see above)')


def git_mv(source, target):
    if git('mv', '--', source[1:], target[1:]) != 0:
        raise Failure(3, f'`git mv` of {source} to {target} failed.')


def delete_annotations(old):
    encoded = urllib.parse.quote(old, safe='', errors='surrogateescape')
    fragments = [os.path.join(ROOT, 'metadata/annotation', folder, encoded) for folder in ('', 'backlink', 'similar', 'link-bibliography')]
    for path in [path for fragment in fragments for suffix in ('.html', '.json')
                 for path in [fragment + suffix, *sorted(glob.glob(glob.escape(fragment) + '%23*' + suffix))]]:
        if os.path.lexists(path):
            step(f'rm {shlex.quote(path)}')
            os.unlink(path)


def move(old, new):
    """Move a planned pair; see the module documentation for the phases."""
    if run('gwsed', '--wait') != 0:  # catch earlier background failures before moving the file
        raise Failure(1, '`gwsed --wait` reported failed earlier rewrites; nothing moved.')
    jpg = to_jpg(ROOT + old) if recoded(old, new) else None

    undo = []
    try:
        git_mv(old, new)
        undo.append((f'git mv {new} {old}', lambda: git_mv(new, old)))
        if jpg is not None:
            png = Path(ROOT + new).read_bytes()
            step(f'overwrite {new} with the JPG')
            undo.append((f'restore the PNG data of {new}', lambda: restore(ROOT + new, png)))
            Path(ROOT + new).write_bytes(jpg)  # in place: the file keeps the mode of the PNG
        redirect([(old, new)], undo)
    except BaseException:
        rollback(undo)
        raise

    upload = ['rsync', '--mkpath', '--chmod=a+r', '--quiet', '--', ROOT + new, SERVER + new]
    step(shlex.join(upload) + ' &')
    rsync = subprocess.Popen(upload, stdout=subprocess.DEVNULL)
    try:  # finish the annotation edits before deleting obsolete fragments below
        rewritten = run('gwsed', old, new, env=dict(os.environ, GWSED_SYNC='1'))
    except KeyboardInterrupt:
        rewritten = 130
    uploaded = rsync.wait() == 0
    if not uploaded:
        log_error('web', 'rsync failed? (The next sync will upload it.)', new)
    if rewritten != 0:
        raise Failure(1, f"""gwmv: gwsed failed (exit {rewritten}) & may have rewritten only some files, so nothing was undone.
  Done:     {old} moved to {new} by `git mv`{' & re-encoded as JPG' if jpg is not None else ''}; redirect {old} → {new} added to move.conf, and redirects to {old} retargeted; {new} {'uploaded' if uploaded else 'NOT uploaded'}.
  Not done: references to {old} may remain (they redirect meanwhile); its annotation fragments were not deleted.
  To finish: GWSED_SYNC=1 gwsed {shlex.quote(old)} {shlex.quote(new)} && rm -f ~/wiki/metadata/annotation/{shlex.quote(urllib.parse.quote(old, safe='', errors='surrogateescape'))}{{,%23*}}.{{html,json}}""")
    delete_annotations(old)


def read_batch(tsv):
    """The moves of a list, longer paths before their prefixes, & those of them which git ignores; or a report of every problem."""
    moves, problems = [], []
    for number, line in enumerate(Path(tsv).read_text(errors='surrogateescape').split('\n'), 1):
        if not line:
            continue
        pair = line.split('\t')
        try:
            if len(pair) != 2 or any(not path.startswith('/') or site_path(path) != path for path in pair):
                raise Failure(8, 'not `/doc/old.pdf<TAB>/doc/new.pdf` (2 full site paths)')
            if os.path.isdir(ROOT + pair[1]):
                raise Failure(5, f'{pair[1]} is a directory: give the full new path')
            if recoded(*pair):
                raise Failure(6, '--batch does not convert PNGs: use `gwmv OLD.png NEW.jpg`')
            plan(*pair, ignored=True)
            moves.append(tuple(pair))
        except Failure as failure:
            problems.append(f'line {number}: {failure}')
    olds, news = {old for old, _ in moves}, [new for _, new in moves]
    problems += [f'{path} is moved twice' for path, count in Counter(old for old, _ in moves).items() if count > 1]
    problems += [f'{path} is the target of {count} files' for path, count in Counter(news).items() if count > 1]
    names = {folder: os.listdir(ROOT + folder) for folder in {os.path.dirname(old) for old in olds}}
    for old in sorted(olds):
        folder, name = os.path.split(old)
        problems += [f'{folder}/{other} must be moved along with {old}, whose name it extends' for other in sorted(names[folder])
                     if other.startswith(name) and other != name and f'{folder}/{other}' not in olds]
        problems += [f'{new} contains {old}, so its links would be rewritten twice' for new in news if old in new]
    if problems or not moves:
        raise Failure(1, '\n  '.join([f'{tsv}: nothing moved.'] + (problems or ['The list is empty.'])))
    tracked = subprocess.run(['git', '-C', ROOT, 'ls-files', '-z'], stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, check=True).stdout
    tracked = set(os.fsdecode(tracked).split('\0'))
    return sorted(moves, reverse=True), {old for old in olds if old[1:] not in tracked}


def move_files(moves, ignored, undo):
    """`git mv` (or rename, if ignored) each pair: 1 `git mv` takes ~0.1s in ~/wiki, so files keeping their name go together."""
    groups = {}
    for old, new in moves:
        if old in ignored:
            step(f'mv {shlex.quote(old[1:])} {shlex.quote(new[1:])}')
            os.rename(ROOT + old, ROOT + new)
            undo.append((f'mv {new} {old}', lambda old=old, new=new: os.rename(ROOT + new, ROOT + old)))
        elif os.path.basename(old) == os.path.basename(new):
            groups.setdefault(os.path.dirname(new), []).append((old, new))
        else:
            git_mv(old, new)
            undo.append((f'git mv {new} {old}', lambda old=old, new=new: git_mv(new, old)))
    for folder, group in groups.items():
        for start in range(0, len(group), 200):
            part = group[start:start + 200]
            if git('mv', '--', *[old[1:] for old, _ in part], folder[1:] + '/') != 0:
                raise Failure(3, f'`git mv` of {len(part)} files to {folder} failed.')
            undo.append((f'git mv {len(part)} files back from {folder}',
                         lambda part=part: move_files([(new, old) for old, new in part], set(), [])))


def move_batch(tsv):
    """`move` for a list of pairs, with 1 pass over the redirects & the site; see the module documentation."""
    moves, ignored = read_batch(tsv)
    if run('gwsed', '--wait') != 0:
        raise Failure(1, '`gwsed --wait` reported failed earlier rewrites; nothing moved.')
    undo = []
    try:
        move_files(moves, ignored, undo)
        redirect(moves, undo)
    except BaseException:
        rollback(undo)
        raise

    batches, size = [[]], 0
    for pair in moves:
        length = sum(len(os.fsencode(path)) + 1 for path in pair)
        if size + length > RULES_SIZE:
            batches.append([])
            size = 0
        batches[-1] += pair
        size += length
    for batch in batches:
        step(f'gwsed --batch ({len(batch) // 2} pairs)')
        try:
            rewritten = subprocess.run(['gwsed', '--batch', *batch]).returncode
        except KeyboardInterrupt:
            rewritten = 130
        if rewritten != 0:
            raise Failure(1, f"""gwmv: gwsed failed (exit {rewritten}) & may have rewritten only some files, so nothing was undone.
  Done:     {len(moves)} files moved, with their redirects.
  Not done: references to the old paths may remain (they redirect meanwhile); the old annotation fragments were not deleted.
  To finish the rewrite (repeating it is harmless): grep . {shlex.quote(os.path.abspath(tsv))} | LC_ALL=C sort --reverse | tr '\\t\\n' '\\0\\0' | xargs -0 --max-args=200 gwsed --batch""")
    for old, _ in moves:
        delete_annotations(old)
    print(f'Moved {len(moves)} files. They will be uploaded by the next sync.')


def move_directory(old, new):
    if not os.path.isdir(ROOT + old) or new == old or new.startswith(old + '/'):
        raise Failure(1, f'{old} is not a directory, or {new} is inside it.')
    os.makedirs(ROOT + new, exist_ok=True)
    names = sorted(name for name in os.listdir(ROOT + old)
                   if name != 'index.md' and not name.startswith('.') and os.path.isfile(f'{ROOT}{old}/{name}'))
    moves = [(f'{old}/{name}', plan(f'{old}/{name}', f'{new}/{name}')) for name in names]  # check them all before moving any
    for count, (source, target) in enumerate(moves):
        print(source[1:], flush=True)
        try:
            move(source, target)
        except BaseException:
            log_error('file', f'gwmvdir stopped; {count} of {len(moves)} files were moved before it', source, new)
            raise
    Path(ROOT + old, 'index.md').unlink(missing_ok=True)
    os.rmdir(ROOT + old)


def lock():
    """Wait for any other move to finish; held until this process exits (child processes do not inherit it)."""
    directory = os.open(REDIRECTS, os.O_RDONLY)
    try:
        fcntl.flock(directory, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except BlockingIOError:
        step('waiting for another gwmv to finish')
        fcntl.flock(directory, fcntl.LOCK_EX)


def main(arguments):
    command, arguments = (arguments or [''])[0], arguments[1:]
    if command == 'png-check':
        return png_check(arguments)
    if command == 'mv' and arguments[:1] == ['--batch']:
        if len(arguments) != 2:
            raise Failure(2, 'Usage: gwmv --batch MOVES.tsv (lines of OLD<TAB>NEW)')
        lock()
        return move_batch(arguments[1])
    if command == 'mv' and len(arguments) == 1 and arguments[0].endswith('.png'):
        arguments.append(arguments[0][:-len('.png')] + '.jpg')
    if command not in ('mv', 'dir') or len(arguments) != 2:
        raise Failure(2, f"Need two arguments: OLD file and NEW file! Only got: {' '.join(arguments)}")
    refuse_ambiguous(arguments[0])
    old, new = map(site_path, arguments)
    lock()
    if command == 'dir':
        return move_directory(old, new)
    move(old, plan(old, new))


if __name__ == '__main__':
    try:
        main(sys.argv[1:])
    except (Failure, OSError) as failure:
        log_error('file', 'failed', failure)
        sys.exit(getattr(failure, 'code', 1))
    except KeyboardInterrupt:
        sys.exit(130)
