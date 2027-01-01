#!/usr/bin/python3 -I
"""edit_metadata.py: edit the metadata of a PDF/JPG/PNG with `exiftool`, cleaning it up first; the backend of `e` in bash.sh.

    e FILE [EXIFTOOL-ARGUMENT...]        # e 2000-baz.pdf -Title="Foobar" -Author="A, B"
    e EXIFTOOL-ARGUMENT... FILE          # e -Title="Foobar" 2000-baz.pdf

Did I write `e -Title="Foobar" 2000-baz.pdf` or `e 2000-baz.pdf -Title="Foobar"`? Both work: if the first argument
starts with '-', the file is the last argument, otherwise the first. FILE is a file, or (when no such file exists) a
site path as `path2File` reads them: `/doc/foo.pdf`, `https://gwern.net/doc/foo.pdf#page=2`, or a path relative to
~/wiki. With no exiftool arguments, the metadata is printed (after the cleanup). Anything which exists but is not
named `.pdf`/`.jpg`/`.png` is opened in `emacsclient` instead.

PDF cleanup: strip encryption, run through `pdftk` to render them standard & strip out weirdness, reformat titles:

1. A digitally-signed PDF (`is_signed_pdf` in compress.py) is refused entirely: every step here rewrites the file,
   and any rewrite would invalidate the signature.
2. If `exiftool -Encryption` reports encryption, `pdftk FILE input_pw output` tries to strip it. This pass is
   optional, and its failure is ignored, because the rebuild is checked: a PDF which pdftk cannot decrypt (a user
   password, or AES-256, which pdftk does not support) cannot be rebuilt by it either, and is refused there.
3. Sometimes PDFs are really weird and exiftool will claim to successfully write metadata to them and yet nothing
   will happen. I've found that if you pass them through pdftk first, they seem almost identical but the mysterious
   unwritable behavior stops. So we convert any PDF by default (`pdftk … cat output`). pdftk by default erases all
   metadata, so we need to copy it all to the new PDF (`exiftool -TagsFromFile`). Stop if that fails: `exiftool` can
   silently destroy a page when editing a PDF with a broken xref table which has not been rebuilt.
4. The rebuilt PDF must have the same number of pages (`pdfinfo`) as the original. It then replaces the original
   atomically (`replace` in compress.py: a copy in the same directory, with the original's permissions & owner, is
   renamed over it under the directory lock), but only if the original is still the file which was read.

Steps 2--4 work in a temporary directory, so a failure in any of them leaves the PDF exactly as it was.

Then, for all 3 types: the filename is printed; `exiftool -m -overwrite_original FILE ARGUMENT...` runs on the file
itself; and the title is tidied (getting very tired of these hyphen junk in my titles...): Unicode hyphens '‐' → '-',
leading & trailing spaces and 1 trailing period (& any spaces before it) dropped, '_' → ':' (a colon cannot be typed in many filenames or
forms, so titles arrive with '_' in its place); it is rewritten only if that changed it.

Exit status: 0 edited (or printed); 1 no such file, a refused or failed cleanup (the file is unchanged), or a
missing tool; otherwise the status of the failing `exiftool` (the rebuilt PDF stays) or of `emacsclient`;
129/143 on SIGHUP/SIGTERM, 130 on an interrupt.

Requires: exiftool; for PDFs also pdftk & Poppler (pdfinfo, optionally pdfsig); emacsclient for other files.
"""
import os
import re
import signal
import subprocess
import sys
import tempfile
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import compress  # noqa: E402  (`is_signed_pdf`, `replace`)
import media_safe  # noqa: E402  (`identity`)
import pdf_append  # noqa: E402  (`resolve`, ie. `path2File`; `pages`)


class Failure(Exception):
    pass


def red(message):
    print(f'\033[41;97m{message}\033[0m', file=sys.stderr, flush=True)


def run(*argv, **options):
    """Run a tool on the terminal, as the shell function did; returns its exit status."""
    try:
        return subprocess.run(argv, **options).returncode
    except FileNotFoundError as error:
        raise Failure(f'required command not found: {argv[0]}') from error


def quiet(*argv):
    return run(*argv, stdin=subprocess.DEVNULL) == 0


def encrypted(pdf):
    try:
        return bool(subprocess.run(['exiftool', '-q', '-q', '-Encryption', pdf], stdin=subprocess.DEVNULL,
                                   stdout=subprocess.PIPE).stdout.strip())
    except FileNotFoundError as error:
        raise Failure('required command not found: exiftool') from error


def rebuild(target):
    """Steps 1--4: replace the PDF `target` with a decrypted, pdftk-normalized copy with the same metadata & pages."""
    before = media_safe.identity(target)
    if compress.is_signed_pdf(target):
        raise Failure(f'Refusing to modify digitally-signed PDF (any rewrite would invalidate the signature): {target}')
    if compress.strip_usage_rights(Path(target)):  # a 'Reader-enabled' PDF: void after this edit, so delete it outright
        before = media_safe.identity(target)
    with tempfile.TemporaryDirectory(prefix='edit-metadata-') as work:
        source, decrypted, rebuilt = str(target), os.path.join(work, 'decrypted.pdf'), os.path.join(work, 'rebuilt.pdf')
        if encrypted(source) and quiet('pdftk', source, 'input_pw', 'output', decrypted) and os.path.isfile(decrypted):
            source = decrypted
        refusal = f'Could not rebuild PDF, so not editing it: {target}'
        if not (quiet('pdftk', source, 'cat', 'output', rebuilt)
                and quiet('exiftool', '-overwrite_original', '-TagsFromFile', source, rebuilt)):
            raise Failure(refusal)
        try:
            old, new = pdf_append.pages(str(target)), pdf_append.pages(rebuilt)
        except pdf_append.Failure as failure:
            raise Failure(f'{refusal} ({failure})') from failure
        if old != new:
            raise Failure(f'{refusal} (the rebuilt PDF has {new} pages, not {old})')
        try:
            if media_safe.identity(target) != before:
                raise Failure(f'{target} changed while it was being rebuilt, so not editing it.')
            compress.replace(Path(rebuilt), target, before)  # (checks again, under the directory lock)
        except compress.Failure as failure:
            raise Failure(f'{refusal} ({failure})') from failure


def clean(title):
    title = re.sub(r' +$', '', re.sub(r'^ +', '', title.replace('‐', '-')))
    return re.sub(r'\.$', '', title).rstrip(' ').replace('_', ':')


def tidy_title(path):
    """Returns the exit status of the `exiftool` which rewrote the title, 0 if there was nothing to do."""
    title = subprocess.run(['exiftool', '-s3', '-Title', '--', path], stdin=subprocess.DEVNULL, stdout=subprocess.PIPE
                           ).stdout.decode(errors='surrogateescape').rstrip('\n')
    return run('exiftool', '-overwrite_original', f'-Title={clean(title)}', '--', path) if clean(title) != title else 0


def main(arguments):
    if arguments and arguments[0].startswith('-'):
        *options, given = arguments
    else:
        given, options = (arguments[0] if arguments else ''), arguments[1:]
    try:
        path = pdf_append.resolve(given)
    except pdf_append.Failure:
        path = given
    if not os.path.exists(path):
        raise Failure(f'File does not exist? {path}')
    shown = given if os.path.isfile(given) else path  # as typed, like `path2File`
    kind = os.path.splitext(path)[1].lower()
    if kind not in ('.pdf', '.jpg', '.png'):
        return run('emacsclient', shown)
    real = os.path.realpath(path)  # replace the file, not a symlink to it
    if kind == '.pdf':
        rebuild(Path(real))
    edit = real if os.path.islink(path) else shown
    if edit.startswith('-'):
        edit = './' + edit
    print(shown, flush=True)
    return run('exiftool', '-m', '-overwrite_original', edit, *options) or tidy_title(edit)


def interrupted(number, _frame):
    raise SystemExit(128 + number)


if __name__ == '__main__':
    for number in (signal.SIGHUP, signal.SIGTERM):
        signal.signal(number, interrupted)
    try:
        sys.exit(main(sys.argv[1:]))
    except (Failure, ValueError, OSError) as failure:
        red(failure)
        sys.exit(1)
    except KeyboardInterrupt:
        sys.exit(130)
