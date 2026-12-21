#!/usr/bin/python3 -I
"""pdf-append: concatenate files onto a PDF, keeping that PDF's metadata; the backend of `pdf-append` in bash.sh.

    pdf-append TARGET.pdf INPUT...

Concatenate a set of PDFs, and preserve the metadata of the first PDF; this is useful for combining a paper with its
supplement or other related documents, while not erasing the metadata the way naive `pdftk` concatenation would.
Non-PDF inputs are accepted as well, due to their frequency in supplemental files, and converted to PDF first, so
`pdf-append foo.pdf supplement-1.doc supplement-2.pdf` is allowed. Inputs (by extension, any case), and the
converter used (the first one installed):

- PDF (.pdf): as is
- documents (.doc, .docx, .odt): `soffice --convert-to pdf` (what the shell function `doc2pdf` runs), else
  `libreoffice --convert-to pdf:writer_pdf_Export`
- spreadsheets (.xlsx, .xls, .ods, .csv): `libreoffice --convert-to pdf:calc_pdf_Export`
- images (.png, .jpg, .jpeg, .webp, .avif, .gif): `img2pdf`, else ImageMagick `convert`

Arguments are files, or (when no such file exists) site paths as `path2File` reads them: `/doc/foo.pdf`,
`https://gwern.net/doc/foo.pdf#page=2`, or a path relative to ~/wiki.

TARGET is the first part, the source of the metadata, and the output: it is replaced by TARGET + the inputs in
order (`pdftk … cat`), with TARGET's metadata copied onto the result (`exiftool -TagsFromFile`), and `crossref` is
then run on it if installed. The appended originals are soft-deleted: moved into the temporary directory used
(`$TMPDIR/pdf-append-work-*`), which is reported at the end and is *not* removed, so in case of a rare problem they
can be retrieved from there, along with the intermediate converted PDFs (in its `converted/`).

A run is a transaction in 3 phases; messages go to stderr:

1. Checks, running nothing: TARGET is an existing non-empty `.pdf`; every input exists, is non-empty, is of a
   supported type with a converter installed, and is not TARGET itself; pdftk, exiftool & pdfinfo exist.
2. Work, inside the temporary directory only: each conversion (in its own subdirectory, so whatever single PDF the
   converter leaves there is its output, whatever LibreOffice named it); the page count of every part (`pdfinfo`);
   the concatenation; the metadata; and the page count of the result, which must be the sum of the parts.
3. Replacement: the result is copied next to TARGET (so the rename is atomic whatever filesystem $TMPDIR is on) with
   TARGET's permissions & owner, and renamed over it under the directory lock which compress.py also takes---but
   only if TARGET and every input are still the files which were read. Then the originals are moved away.

Any failure in phases 1--2 refuses the *whole* run: nothing is changed and the temporary directory is removed. (An
input which was skipped or could not be converted used to be only a message: the rest were appended, and the
unconverted original was soft-deleted with them, leaving a merged PDF silently missing a part and the part in /tmp.)
After the replacement nothing is undone and the directory is always kept, also on an interrupt; an original which
cannot be moved is a warning, as is a failing `crossref`.

Exit status: 0 appended; 1 usage, a refused check, or a failed tool (nothing changed); 129/130/143 on SIGHUP/
SIGINT/SIGTERM (nothing changed, unless the replacement had already happened, which the messages show).

Requires: pdftk, exiftool, Poppler (pdfinfo); optionally LibreOffice (soffice/libreoffice), img2pdf, ImageMagick.
"""
import contextlib
import os
import re
import shutil
import signal
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import media_safe  # noqa: E402  (`locked`)

WIKI = os.path.join(os.path.expanduser('~'), 'wiki')
USAGE = 'Usage: pdf-append <target_pdf> <input_file_2> [input_file_3 ...]'


def office(export):
    # a private profile, so that a running LibreOffice does not swallow the conversion
    return lambda source, folder, profile: ['--headless', '--invisible', f'-env:UserInstallation={profile.as_uri()}',
                                            '--convert-to', export, '--outdir', str(folder), source]


def image(source, folder, _profile):
    return [source, str(folder / 'image.pdf')]


KINDS = {  # label: (extensions, converters in order of preference)
    'Document': (('.doc', '.docx', '.odt'),
                 (('soffice', office('pdf')), ('libreoffice', office('pdf:writer_pdf_Export')))),
    'Spreadsheet': (('.xlsx', '.xls', '.ods', '.csv'), (('libreoffice', office('pdf:calc_pdf_Export')),)),
    'Image': (('.png', '.jpg', '.jpeg', '.webp', '.avif', '.gif'),
              (('img2pdf', lambda source, folder, _: [source, '-o', str(folder / 'image.pdf')]), ('convert', image))),
}


class Failure(Exception):
    pass


def say(code, message):
    print(f'\033[{code}m{message}\033[0m', file=sys.stderr, flush=True)


def bold(message):
    say(1, message)


def yellow(message):
    say(33, message)


def resolve(argument):
    """`path2File`: an existing file as is; otherwise the file in ~/wiki which a site path or URL names."""
    if os.path.isfile(argument):
        return os.path.abspath(argument)
    path = re.sub(r'^wiki/', '', argument.replace('https://gwern.net', '').split('#')[0])
    if not path:
        raise Failure(f'Error resolving path for argument: {argument!r}')
    if path.startswith('~/'):
        path = path[2:]
    if not path.startswith('/') or path.startswith('/doc/'):
        path = os.path.join(WIKI, path.lstrip('/'))
    return os.path.normpath(path)


def identity(path):
    status = os.stat(path)
    if not stat.S_ISREG(status.st_mode) or not status.st_size:
        raise Failure(f'{path} is empty or not a regular file.')
    return status.st_dev, status.st_ino, status.st_size, status.st_mtime_ns, status.st_ctime_ns


def kind(path):
    extension = os.path.splitext(path)[1].lower()
    return next((label for label, (extensions, _) in KINDS.items() if extension in extensions), None)


def check(target, inputs):
    """Phase 1. Returns the identity of every file, to notice a change before the replacement."""
    if not target.lower().endswith('.pdf'):
        raise Failure(f"The target '{target}' is not a PDF (the result would be a PDF with that name); convert it first.")
    for path in [target, *inputs]:
        if not os.path.isfile(path):
            raise Failure(f"No such file: '{path}'. Nothing changed.")
    snapshots = {path: identity(path) for path in [target, *inputs]}
    for path in inputs:
        if os.path.samefile(path, target):
            raise Failure(f"The input '{path}' is the target itself. Nothing changed.")
        if path.lower().endswith('.pdf'):
            continue
        label = kind(path)
        if label is None:
            raise Failure(f"Unsupported file type: '{path}'. Nothing changed.")
        tools = [tool for tool, _ in KINDS[label][1]]
        if not any(map(shutil.which, tools)):
            raise Failure(f"Cannot convert {label.lower()} '{path}' ({' or '.join(tools)} not found). Nothing changed.")
    for tool in ('pdftk', 'exiftool', 'pdfinfo'):
        if not shutil.which(tool):
            raise Failure(f'required command not found: {tool}')
    if not os.access(os.path.dirname(target), os.W_OK):
        raise Failure(f'The directory of {target} is not writable.')
    return snapshots


def convert(source, folder, profile):
    label = kind(source)
    bold(f'Converting {label}: {source}')
    converters = KINDS[label][1]
    tool, arguments = next(converter for converter in converters if shutil.which(converter[0]))
    if tool != converters[0][0]:
        bold(f' (using {tool} as fallback)')
    folder.mkdir(parents=True)
    result = subprocess.run([tool, *arguments(source, folder, profile)], stdin=subprocess.DEVNULL,
                            stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    shutil.rmtree(profile, ignore_errors=True)
    made = [name for name in os.listdir(folder) if name.lower().endswith('.pdf')]
    if result.returncode != 0 or len(made) != 1:
        output = result.stdout.decode(errors='replace').strip()[-500:]
        raise Failure(f"{tool} conversion failed for: {source} (exit {result.returncode}, {len(made)} PDFs made)"
                      + (f': {output}' if output else ''))
    return str(folder / made[0])


def pages(pdf):
    result = subprocess.run(['pdfinfo', pdf], stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                            stderr=subprocess.PIPE, text=True, errors='replace')
    count = re.search(r'^Pages:\s+(\d+)\s*$', result.stdout, re.M)
    if result.returncode != 0 or not count or int(count[1]) < 1:
        raise Failure(f'Not a readable PDF with pages: {pdf}: {result.stderr.strip()[-300:]}')
    return int(count[1])


def build(target, inputs, work):
    """Phase 2. Returns the finished candidate, inside `work`."""
    parts = [target] + [path if path.lower().endswith('.pdf') else
                        convert(path, work / 'converted' / str(number), work / 'lo-profile')
                        for number, path in enumerate(inputs, 1)]
    expected = sum(map(pages, parts))
    candidate = str(work / 'candidate.pdf')
    bold(f'Concatenating {len(parts)} PDF file(s) into temporary file...')
    if subprocess.run(['pdftk', *parts, 'cat', 'output', candidate], stdin=subprocess.DEVNULL).returncode != 0:
        raise Failure('Error: PDF concatenation failed using pdftk. Nothing changed.')
    bold(f"Preserving metadata from '{target}'...")
    if subprocess.run(['exiftool', '-q', '-q', '-TagsFromFile', target, '-all:all', '--pdf-update:all', candidate,
                       '-overwrite_original'], stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL).returncode != 0:
        raise Failure(f"Error: exiftool failed to copy the metadata of '{target}'; the result would lack it. Nothing changed.")
    actual = pages(candidate)
    if actual != expected:
        raise Failure(f'Error: the concatenated PDF has {actual} pages, not the {expected} of its parts. Nothing changed.')
    return candidate


def replace(candidate, target, snapshots):
    """Phase 3: atomically put a copy of `candidate`, with the mode & owner of `target`, in its place, if nothing changed."""
    handle, temporary = tempfile.mkstemp(prefix='.', suffix='.pdf-append-tmp', dir=os.path.dirname(target))
    try:
        with os.fdopen(handle, 'wb') as output, open(candidate, 'rb') as source:
            shutil.copyfileobj(source, output)
            output.flush()
            os.fsync(output.fileno())
        status = os.stat(target)
        with contextlib.suppress(OSError):
            os.chown(temporary, status.st_uid, status.st_gid)
        os.chmod(temporary, stat.S_IMODE(status.st_mode))
        with media_safe.locked(os.path.dirname(target)):
            for path, before in snapshots.items():
                if not os.path.isfile(path) or identity(path) != before:
                    raise Failure(f'{path} changed while it was being appended; nothing was changed.')
            os.replace(temporary, target)
    finally:
        with contextlib.suppress(FileNotFoundError):
            os.unlink(temporary)


def soft_delete(inputs, work):
    bold(f'Moving original appended source files to {work}...')
    for number, path in enumerate(inputs, 1):
        if not os.path.lexists(path):  # (named twice)
            continue
        kept = work / os.path.basename(path)
        if os.path.lexists(kept):  # the same name from another directory must not overwrite the first
            kept = work / f'{number}-{os.path.basename(path)}'
        try:
            shutil.move(path, kept)
        except OSError as error:
            yellow(f"Warning: Failed to move original file '{path}' to {work}: {error}")
    bold(f'Original appended files and intermediate PDFs are in: {work}')


def main(arguments):
    if len(arguments) < 2:
        raise Failure(USAGE)
    target, *inputs = map(resolve, arguments)
    target = os.path.realpath(target)  # replace the file, not a symlink to it
    snapshots = check(target, inputs)
    work = Path(tempfile.mkdtemp(prefix='pdf-append-work-')).resolve()
    replaced = False
    try:
        candidate = build(target, inputs, work)
        replace(candidate, target, snapshots)
        replaced = True  # from here on the directory holds the only copy of the originals
        bold(f'Successfully updated: {target}')
        os.unlink(candidate)
        soft_delete(inputs, work)
    finally:
        if not replaced:
            shutil.rmtree(work, ignore_errors=True)
    if shutil.which('crossref'):
        bold('Running crossref on final PDF...')
        if subprocess.run(['crossref', target]).returncode != 0:
            yellow(f'Warning: crossref failed on {target}')


def interrupted(number, _frame):
    raise SystemExit(128 + number)


if __name__ == '__main__':
    for number in (signal.SIGHUP, signal.SIGTERM):
        signal.signal(number, interrupted)
    try:
        main(sys.argv[1:])
    except (Failure, OSError) as failure:
        say(41, failure)
        sys.exit(1)
    except KeyboardInterrupt:
        sys.exit(130)
