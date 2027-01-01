#!/usr/bin/python3 -I
"""Tile images into grids with ImageMagick; the backend of the `combine*` shell functions in bash.sh.

    combine.py COMMAND [--reverse] [--small-only] [ARGS...]

COMMAND       bash.sh name            layout
  dsl           combine                 [PATTERN... --] [FILES...]; no pattern: all files in 1 row
  v             combinev / cv           all files in 1 column
  2             combine2 / c2           horizontal pairs
  v2            combinev2 / cv2         vertical pairs
  square        combineSquare           2×2 grids
  v4            combinev4 / cv4         groups of 4 (never leaving 1 over: 5 = 3 + 2), each a column if all its
                                        images are wider than tall, otherwise a 2×2 grid (3 images: blank last cell)
  unstack       combine-unstack         split each 2×2 grid image into its 4 tiles & re-stack them as 1 column
  unstack-last  combine-unstack-last    the same, dropping the 4th tile (assumed blank)
(`combiner`/`cbr`, `combinevr`/`cvr` & `combinev2r`/`cv2r` are `dsl`, `v` & `v2` with `--reverse`.)

PATTERN is a list of tokens: `N`, the Nth image of the current batch (from 1); `_`, a black blank cell (the size
of the first image in its row); `-`, start a new row. Tiles in a row are joined left to right, and rows are
stacked; mismatched sizes are centered on black. Slots may be in any order (`2 1`, `4 1 - 3 2`), but must not
skip a number (`1 3`), because a batch is as many files as the highest slot. The pattern repeats over the files
batch by batch: `1 2 - 3 4` makes a 2×2 grid of every 4 files, `1 2 - 3 _` a grid of every 3. Files left over
from the last incomplete batch are skipped with a message (an error for explicit FILES of `2`/`v2`/`square`).

The first file of each batch is overwritten with the result, in the format of its extension, and the rest of
the batch is deleted. With no FILES, every .jpg/.jpeg/.png/.webp/.avif in the current directory is used, in
version-sort order (not GIFs, which may be animations). `--reverse` reverses the file list. `--small-only`
does nothing (exit 0) if any image has ≥1,296,000 pixels (¼ of a 2880×1800 laptop screen). Every file is first
waited for, up to 50s, until it exists, is non-empty & was last written ≥3s ago, so images still being saved
by a browser are not read half-written.

Exit status: 0 success (or `--small-only` skip); 1 bad arguments or nothing to do; 2 timed out waiting for a
file; 3 ImageMagick failed.
"""
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time

sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
from messages import log_error, log_warning  # noqa: E402

EXTENSIONS = ('.jpg', '.jpeg', '.png', '.webp', '.avif')
SMALL_ONLY_THRESHOLD = 2880 * 1800 // 4
WAIT_TIMEOUT = 50  # seconds, per file
SETTLED = 3        # seconds since the last write
FIXED = {'2': [[1, 2]], 'v2': [[1], [2]], 'square': [[1, 2], [3, 4]]}
COMMANDS = {'dsl', 'v', 'v4', 'unstack', 'unstack-last', *FIXED}


class Failure(Exception):
    def __init__(self, code, message):
        super().__init__(message)
        self.code = code


def im_path(path):
    """ImageMagick would read a relative name like `-negate.png` as an option."""
    return path if os.path.isabs(path) else os.path.join('.', path)


def convert(arguments, target):
    """Run `convert ARGUMENTS`, and replace the target with its output."""
    extension = os.path.splitext(target)[1]
    if not extension:
        raise Failure(1, f"'{target}' has no extension, so the output format is unknown.")
    handle, temporary = tempfile.mkstemp(dir=os.path.dirname(target) or '.', prefix='.combine-', suffix=extension)
    os.close(handle)
    try:
        # `+repage`: a PNG would otherwise keep the page geometry of its first tile, which breaks a later crop.
        if subprocess.run(['convert', *arguments, '+repage', temporary], stdin=subprocess.DEVNULL).returncode != 0:
            raise Failure(3, f"convert failed on '{target}'.")
        shutil.copymode(target, temporary)
        os.replace(temporary, target)
    finally:
        if os.path.exists(temporary):
            os.unlink(temporary)


def size(path):
    result = subprocess.run(['identify', '-ping', '-format', '%w %h\n', im_path(path)],
                            stdin=subprocess.DEVNULL, capture_output=True, text=True)
    try:
        width, height = map(int, result.stdout.split()[:2])
    except ValueError:
        raise Failure(3, f"failed to read dimensions of '{path}'.") from None
    return width, height


def cwd_images():
    names = [os.fsencode(os.path.join('.', entry.name)) for entry in os.scandir('.')
             if entry.is_file(follow_symlinks=False) and entry.name.lower().endswith(EXTENSIONS)]
    # GNU version sort, so the order is the one `ls -v` & the other image tools show.
    ordered = subprocess.run(['sort', '--version-sort', '--zero-terminated'], input=b''.join(n + b'\0' for n in names),
                             stdout=subprocess.PIPE, check=True).stdout
    return [os.fsdecode(name) for name in ordered.split(b'\0') if name]


def wait_ready(path):
    deadline = time.monotonic() + WAIT_TIMEOUT
    while True:
        try:
            status = os.stat(path)
            if status.st_size > 0 and time.time() - status.st_mtime >= SETTLED:
                return
        except OSError:
            pass
        if time.monotonic() >= deadline:
            raise Failure(2, f"timed out waiting for '{path}' to finish being written.")
        time.sleep(1)


def parse_pattern(tokens):
    """['1', '2', '-', '3', '_'] → [[1, 2], [3, None]]"""
    rows = [[]]
    for token in tokens:
        if token == '-':
            if not rows[-1]:
                raise Failure(1, 'empty row in pattern.')
            rows.append([])
        elif token == '_':
            rows[-1].append(None)
        elif re.fullmatch('[0-9]+', token) and int(token) >= 1:
            rows[-1].append(int(token))
        else:
            raise Failure(1, f"invalid pattern token '{token}'.")
    if not rows[-1]:
        raise Failure(1, "pattern cannot end with '-'.")
    slots = {slot for row in rows for slot in row if slot}
    if not slots:
        raise Failure(1, "pattern references no images; use numeric slots as well as '_' blanks.")
    missing = next((i for i in range(1, max(slots)) if i not in slots), None)
    if missing:
        raise Failure(1, f"sparse slot set; missing slot {missing} between 1 and {max(slots)}. Reordering is fine, "
                         "but sparse numbering like '1 3' is ambiguous; use '_' for blanks.")
    return rows


def column(count):
    return [[i] for i in range(1, count + 1)]


def batch_size(rows):
    return max(slot for row in rows for slot in row if slot)


def v4_batches(files):
    while files:
        count = 3 if len(files) == 5 else min(4, len(files))
        yield files[:count]
        files = files[count:]


def v4_rows(batch):
    if len(batch) == 2 or all(width > height for width, height in map(size, batch)):
        return column(len(batch))
    return [[1, 2], [3, 4 if len(batch) == 4 else None]]


def compose(rows, batch):
    """Replace the first file of the batch with the grid, and delete the others."""
    arguments = ['-background', 'black', '-gravity', 'center']
    for row in rows:
        arguments.append('(')
        for slot in row:
            if slot:
                arguments.append(im_path(batch[slot - 1]))
            else:
                arguments += ['-size', '%dx%d' % size(batch[next((s for s in row if s), 1) - 1]), 'xc:black']
        arguments += ['+append', ')']
    convert([*arguments, '-append'], batch[0])
    for path in batch[1:]:
        os.unlink(path)


def tile(rows, files):
    count = batch_size(rows)
    whole = len(files) - len(files) % count
    for start in range(0, whole, count):
        compose(rows, files[start:start + count])
    if whole < len(files):
        print(f"(Skipping {len(files) - whole} leftover image(s): {' '.join(files[whole:])})")
        if not whole:
            raise Failure(1, '')


def unstack(files, drop_last):
    drop = ['-delete', '3'] if drop_last else []
    for path in files:
        convert([im_path(path), '+repage', '-crop', '50%x50%', '+repage', *drop, '-append'], path)


def main(argv):
    if not argv or argv[0] not in COMMANDS:
        print(__doc__, file=sys.stderr)
        raise Failure(1, '')
    command, args = argv[0], argv[1:]
    flags = set()
    while args and args[0] in ('--reverse', '--small-only'):  # flags must come first: later, they are filenames
        flags.add(args.pop(0))
    pattern = []
    if command == 'dsl' and '--' in args:
        pattern, args = args[:args.index('--')], [arg for arg in args[args.index('--') + 1:] if arg != '--']

    files = args or cwd_images()
    if '--reverse' in flags:
        files.reverse()
    if not files:
        raise Failure(1, 'no images found.')
    if command.startswith('unstack'):
        for path in files:
            wait_ready(path)
        return unstack(files, command == 'unstack-last')

    if command in FIXED and args and len(args) % batch_size(FIXED[command]):
        raise Failure(1, f'explicit file count {len(args)} is not a multiple of {batch_size(FIXED[command])}.')
    if len(files) < 2:
        raise Failure(1, '≥2 images required but got 1.')
    if len({os.path.realpath(path) for path in files}) < len(files):
        raise Failure(1, 'the same file was given twice.')
    if pattern:
        rows = parse_pattern(pattern)
    else:
        rows = FIXED.get(command) or (column(len(files)) if command == 'v' else [list(range(1, len(files) + 1))])

    for path in files:
        wait_ready(path)
    if '--small-only' in flags:
        for path in files:
            width, height = size(path)
            if width * height >= SMALL_ONLY_THRESHOLD:
                log_warning('media', f'--small-only: an image is ≥{SMALL_ONLY_THRESHOLD}px; skipping combine', path, f'{width}×{height} ({width * height}px)')
                return
    for batch in v4_batches(files) if command == 'v4' else [files]:
        tile(v4_rows(batch) if command == 'v4' else rows, batch)


if __name__ == '__main__':
    try:
        main(sys.argv[1:])
    except (Failure, OSError) as failure:
        if str(failure):
            log_error('media', 'failed', failure)
        sys.exit(getattr(failure, 'code', 3))
