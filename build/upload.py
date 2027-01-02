#!/usr/bin/python3 -I
"""upload: convenience script for uploading PDFs, images, and other files to Gwern.net. Handles naming & reformatting.
Author: Gwern Branwen
Date: 2021-01-01
License: CC-0

Upload files to Gwern.net conveniently, either temporary working files or permanent additions.

    $ upload file                    # temporary documents are uploaded to /doc/www/misc/$file, and deleted after 90 days.
    $ upload file directory-name     # uploaded to /doc/$directory-name/$file if that is a directory, otherwise the tag rewrite system (`guessTag`) guesses
    $ upload 1994-benter.pdf statistics/decision   # uploads to `/doc/statistics/decision/1994-benter.pdf`
    $ upload benter1994.pdf decision # uploads as `/doc/statistics/decision/1994-benter.pdf`

If the last argument is not a file, it is the directory, and every other argument is uploaded to it; if it is a
file (or empty), they are all temporary uploads. A batch stops at the first file which is refused: the files
after it are not touched (and are listed), and that failure is the exit status. (Permanent files are processed &
transferred in the background, in parallel, so a failure there is only known at the end & does not stop the files
after it.)

Files receive standard optimization, reformatting, compression, metadata-scrubbing etc. This will rename to be
globally-unique (and verify pre-existing extension usage), reformat, run PDFs through `ocrmypdf` (via the
`compressPDF` wrapper, to JBIG2-compress, OCR, and convert to PDF/A), and `git add` new files (or if too large to
be safe to version-control, add them to `.gitignore` instead). They are then opened in a web browser to verify
they uploaded, have permissions, and render.

Each file is handled in 3 phases:

1. Checks & naming, which change nothing. The final name is computed from the original one in one go, instead of
   by a chain of renames in the source directory, and the file keeps its original name & place until it moves
   into the wiki, so a refusal here leaves everything as it was. This phase is serial, in the order given,
   because each name must be unique among the files already in the wiki, including the ones just before it:

   - the name is lowercased (ASCII letters of the filename, never of its directory); `.jpeg` → `.jpg` ('.jpeg'
     is common, eg. Twitter & Signal, but forbidden for consistency) & `.yml` → `.yaml`.
   - `.ogg` → `.mp3`: Apple still does not consistently support Ogg/Vorbis, which is why OGG is banned from
     Gwern.net. This comes before the extension check, which a first-ever `.ogg` would fail simply because the
     source extension is intentionally transient. Its tags & cover art are kept.
   - the extension must already be in use somewhere in ~/wiki (`.git` & `metadata/annotation` aside); if not,
     it is likely erroneous in some way and we bail out to the user, who adds the first such file by hand to
     verify that it is a new but valid extension.
     TODO: allow an override `--force` option: for large files, we have no easy way to 'manually' add files.
   - `.md` → `.md.txt`: we don't want to try to compile random Markdown snippets, so they become static assets.
   - `.webp` → `.png`: we avoid WebP as still too exotic; a WebP could be converted to PNG or JPG, depending on
     what it encoded, but since we check elsewhere for PNGs that should be JPG, we default to PNG to be safe.
   - PDFs which are so corrupt that `pdfinfo` cannot open them are refused (`compressPDF` failures do not tell
     us this, as `ocrmypdf` rejects many valid PDFs); so are XZ archives which fail `xz --test`.
   - temporary uploads keep whatever name the browser/OS/app gave them (eg. 'ChatGPT Image Sep 25, 2026,
     03_27_09 PM (2).png'), so whitespace & punctuation are replaced with hyphens to get a filename/URL that
     needs no escaping (non-Latin letters are preserved); and they are prefixed with today's date unless they
     start with one already: timestamps are useful, but it's annoying to add the date manually. We can't assume
     that a regular file was created 'today' because it is usually a historical paper or something, but
     temporary files are almost always just-created, and even if not, it's useful to know *when* it was uploaded.
   - permanent uploads named like 'benter1994.pdf' (Libgen) or 'deutsch-1991.pdf' become '1994-benter.pdf'.
   - a permanent upload whose exact target path already exists is refused, and its `crossref` metadata printed:
     a collision at this specific path is likely a true duplicate upload attempt rather than just a filename
     coincidence, so we deliberately do NOT auto-rename, and require manual intervention.
   - otherwise the name is made globally unique, due to repetition of surnames. eg. I go to do `upload
     2023-liu.pdf economics`, and it turns out `/doc/psychology/2023-liu.pdf` already exists... as do
     `/doc/biology/2023-liu-2.pdf`, `/doc/biology/2023-liu-3.pdf` and `/doc/technology/2023-liu-4.pdf`. (Liu is
     an *extremely* common Asian surname.) So we try the numeric suffixes 2–99 and take the first free one, here
     `2023-liu-5.pdf`. (One fresh `rg --files` walk of ~/wiki finds the name and all its numbered alternatives;
     only numbered alternatives may ignore infrastructure, `static/`, and temporary files, `doc/www/`.)
   - a different filename does not mean a different document: a PDF whose DOI or title is already annotated
     under another name (a hosted copy, or an external link the hosted copy should replace) is refused by
     `gtx-duplicate-check.py`. This must block rather than warn, because warnings are lost in batch uploads.
     Override with `UPLOAD_ALLOW_DUPLICATE=1 upload …`.

2. Local changes. OGG & WebP are converted into a scratch directory (the original is deleted only once the
   result is in the wiki). Temporary uploads: JPG/PNGs are stripped of potentially dangerous metadata
   (`exiftool`) after building any rotation or non-sRGB color profile into the pixels, and text is folded at 80 columns to avoid unreadably-long lines ('prettier' is not installed and
   I don't like Pandoc's default formatting choices), both in place, before the move. The file then moves to its
   final name in `doc/www/misc/` or `doc/DIR/`, never over an existing file. Permanent uploads are then
   processed there, each in its own thread, so a batch takes about as long as its slowest file instead of the sum
   (OCRing a 500-page PDF takes minutes, while the files queued behind it used to wait). At most `$UPLOAD_JOBS`
   files (default: half the cores, as `ocrmypdf` itself uses several) are processed at once; `git add` &
   `.gitignore` edits take turns, as git has 1 index lock. The tools' output is not buffered, so the lines of
   concurrent files interleave:

   - new PNGs & high-quality JPGs get the image pass normally scheduled by sync.sh (`COMPRESS_NEW=1 compressPNG`
     or `compressJPG`) before the first `git add`, so even an unsuccessful trial needs only one Git blob.
   - PDFs: `pdf-proquest.py --fix` deletes ProQuest/UMI cover pages; `pdf-metadata-checker.py --fix --missing` (before anything reads the metadata) also warns if there is no
     Title, Author, or publication date; `crossref` prints the annotation
     metadata, in the background for speed but in one piece so that it can be copy-pasted; and `compressPDF`
     runs ocrmypdf to try to shrink the PDF w/JBIG2, convert it to PDF/A for archival longevity, and generally
     ensure its validity. Its failure is only a warning: sometimes valid PDFs error out in `ocrmypdf`.
   - MP4s are recompressed if poorly-bitrated (publisher supplementary materials, iPhone footage, etc.):
     `compressVideo` keeps the original if the savings are below its threshold, which is a success; a failure
     means a corrupt video or a crash, so it is not uploaded, and is moved back to where it came from.
   - a ≥7MB HTML page is converted to Gwtar for lazy-loading efficiency (see </gwtar>): "foo.html" →
     "foo.gwtar.html".
   - Large-file strategy: naively checking in large files like multi-gigabyte `.pkl` files is a recipe for
     degrading the git repo. However, we do not *really* need to track their histories (as they are usually
     WORM/archival files), we have plenty of disk space & bandwidth on the dedicated server, and we want to
     otherwise treat large files identically to smaller ones in terms of hosting on Gwern.net, including in
     tag-directories, file icons, and so on. So git-annex or git-lfs is overkill. Instead, we simply make
     heavier use of `.gitignore`: a file over 200MB is ignored by a file-specific line, documented by a comment
     (date, size, SHA-1, HEAD) to look at usage later & make it easy to roll back or switch to an alternative.
     (TODO: maybe lower this to 100MB to mirror Github's longstanding, and much copied, blob-filesize limit?)

3. The transfer, which for permanent uploads follows processing in the same background thread: `rsync`
   (retried verbosely); the SHA-256 of the local file is compared with the server's, computed over SSH, to rule
   out corruption in transit (the path is sent as one NUL-terminated argument on stdin, so the remote shell only
   sees a fixed command, even for apostrophes and newlines); the CloudFlare cache is expired (any possible 404s
   from a previous failure); the URL is checked to be downloadable (retrying, as expiration is not instant); and
   `/path URL` is printed. Small files are opened in the browser: Firefox, but only if it is already running. We
   don't want to boot up a fresh FF session just to look at an upload (FF was presumably killed or shut down for
   a reason, like OOMing!), so otherwise a 'temporary' browser like Chromium. At the end all transfers are
   waited for, each failed one is reported, and the exit status is nonzero. A failed transfer leaves the file in
   the wiki: the next site sync uploads a permanent file, but skips `doc/www/misc/` & only warns that it is missing.

`cloudflare-expire` exists only as a shell function in bash.sh (with the API token in the environment), so it
is run through `bash -c`; `png2JPGQualityCheck` is `gwmv.py png-check`.

Exit status: 0; 1 an argument is not a non-empty file, or an I/O error; 2 missing tools; 3 unused extension;
4 & 9 could not move the file into the wiki (temporary & permanent); 5 no unique name; 7 OGG/WebP conversion
failed; 8 no such directory or tag; 10 the target exists; 12 SHA-256 mismatch; 13 corrupt XZ; 14 `compressVideo`
failed; 15 `git add` failed (uploaded anyway); 16 unreadable PDF; 17 already annotated, or uploaded but not
downloadable; 18 `exiftool` or `fold` failed; 19 `rsync` failed; 130 interrupted.
"""
import datetime
import hashlib
import io
import os
import re
import shutil
import subprocess
import sys
import tempfile
import threading
import time
import unicodedata

sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
from messages import log_error, log_warning  # noqa: E402

WIKI = os.path.join(os.path.expanduser('~'), 'wiki')
BUILD = os.path.join(WIKI, 'static/build')
HOST = 'gwern@176.9.41.242'
REMOTE = '/home/gwern/gwern.net'
SITE = 'https://gwern.net'
TEMPORARY = 'doc/www/misc'
LARGE = 200_000_000  # bytes: above this, `.gitignore` instead of `git add`, and no browser preview
GWTAR = 7_000_000    # bytes: from this, an HTML page becomes a Gwtar
TOOLS = ['firefox', 'chromium', 'exiftool', 'fold', 'rsync', 'curl', 'git', 'compressPDF', 'convert', 'locate',
         'pdfinfo', 'ssh', 'xz', 'rg', 'bash']
PNG_EXEMPT = '2025-05-03-gwern-gpto3-demotivationalposter-heraclitus-youcanneverreproducethesamebugtwice.png'
LOCK = threading.Lock()
GIT = threading.Lock()  # 1 `git add` or `.gitignore` edit at a time: concurrent ones fail on `index.lock`
JOBS = threading.BoundedSemaphore(max(1, int(os.environ.get('UPLOAD_JOBS') or (os.cpu_count() or 2) // 2)))  # files processed at once


class Failure(Exception):
    def __init__(self, code, message):
        super().__init__(message)
        self.code = code


def say(text=''):
    with LOCK:
        print(text, flush=True)


def bold(message):
    say(f'\033[1m{message}\033[0m')


def run(*argv, **options):
    """The exit status of a command (127 if it cannot be started)."""
    try:
        return subprocess.run(argv, stdin=subprocess.DEVNULL, **options).returncode
    except OSError:
        return 127


def output(*argv, **options):
    try:
        done = subprocess.run(argv, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, text=True, errors='replace', **options)
    except OSError:
        return 127, ''
    return done.returncode, done.stdout


def size(count):
    """`numfmt --to=iec-i --suffix=B`: 3 significant digits at most, rounded up."""
    if count < 1024:
        return f'{count}B'
    for power, unit in enumerate(['KiB', 'MiB', 'GiB', 'TiB', 'PiB'], 1):
        tenths = -(-count * 10 // 1024 ** power)
        if tenths < 100:
            return f'{tenths / 10:.1f}{unit}'
        if tenths <= 10230 or unit == 'PiB':
            return f'{-(-tenths // 10)}{unit}'


# Phase 1: names & checks

def lowered(name):
    name = re.sub('[A-Z]+', lambda match: match[0].lower(), name)
    return re.sub(r'\.yml$', '.yaml', re.sub(r'\.jpeg$', '.jpg', name))


def sanitized(name):
    name = ''.join(c if unicodedata.category(c)[0] in 'LMN' or c in '_.~-' else '-' for c in name)
    return re.sub(r'-+(?=\.)', '', re.sub('-+', '-', name)).strip('-')


def stamped(name, today):
    return name if re.match('20[1-9][0-9]-[0-9][0-9]-[0-9][0-9]', name) else f'{today}-{name}'


def swapped(name):
    """'benter1994.pdf' → '1994-benter.pdf'"""
    match = re.fullmatch('([a-z-]+)([0-9]{4})[.]pdf', name)
    return f"{match[2]}-{match[1].strip('-')}.pdf" if match and match[1].strip('-') else name


def extension_used(extension, known={}):
    """Does any file of the wiki have this extension? A single example is enough; whole trees are pruned."""
    if extension not in known:
        known[extension] = False
        for folder, folders, files in os.walk(WIKI):
            folders[:] = [name for name in folders if name != '.git' and not (name == 'annotation' and folder.endswith('/metadata'))]
            if any(name.lower().endswith('.' + extension) for name in files):
                known[extension] = True
                break
    return known[extension]


def unique(name, source, folder):
    """The name, or its first numbered alternative (`foo-2.pdf` … `foo-99.pdf`) which no file of the wiki has."""
    stem, extension = name.rsplit('.', 1)
    literal = lambda text: re.sub(r'[][?*!,{}\\]', r'\\\g<0>', text)  # quote the name before adding our own glob syntax
    try:
        found = subprocess.run(['rg', '--no-config', '--files', '--hidden', '--no-ignore', '--threads', '8', '--null', '-g', literal(name),
                                '-g', f'{literal(stem)}-[0-9]*.{literal(extension)}', '--', WIKI + '/'], stdin=subprocess.DEVNULL, stdout=subprocess.PIPE)
    except OSError as error:
        raise Failure(5, f'Could not check for duplicate filenames: {error}')
    if found.returncode not in (0, 1):
        raise Failure(5, 'Could not check for duplicate filenames.')
    taken, real = set(), os.path.realpath(source)
    for path in map(os.fsdecode, found.stdout.split(b'\0')[:-1]):
        leaf = os.path.basename(path)
        if os.path.realpath(path) == real or (leaf != name and path.startswith((WIKI + '/static/', WIKI + '/doc/www/'))):
            continue
        taken.add(leaf)
    free = lambda leaf: leaf not in taken and (not os.path.lexists(os.path.join(WIKI, folder, leaf))
                                               or os.path.realpath(os.path.join(WIKI, folder, leaf)) == real)
    for candidate in [name] + [f'{stem}-{i}.{extension}' for i in range(2, 100)]:
        if free(candidate):
            return candidate
    raise Failure(5, f"Failed to find a unique filename for '{name}' after 100 attempts.")


def directory_of(tag):
    """`doc/TAG`, or the directory of the tag which `guessTag` makes of a short or partial name."""
    folder = os.path.normpath(os.path.join('doc', tag))
    if os.path.isdir(os.path.join(WIKI, folder)):
        return folder
    status, guess = output('guessTag', tag, cwd=WIKI)
    guess = guess.strip()
    if status != 0 or not guess or not os.path.isdir(os.path.join(WIKI, 'doc', guess)):
        raise Failure(8, f"Directory doc/{tag} (and fallback guess '{guess}') does not exist?")
    bold(f'Directory doc/{tag} does not exist; uploading to the guessed "{guess}" instead…')
    return os.path.normpath(os.path.join('doc', guess))


class Job:
    """1 file: `source` is where it was given; `target`, its path below ~/wiki; `at`, where it is now."""
    def __init__(self, source, name, folder, convert):
        self.source = self.at = source
        self.name, self.folder, self.convert = name, folder, convert
        self.temporary = folder == TEMPORARY
        self.status, self.mode, self.overwrite = 0, os.stat(source).st_mode & 0o7777, False
        self.stop = True  # whether its failure stops the batch: not once it is being processed in the background

    @property
    def target(self):
        return f'{self.folder}/{self.name}'


def plan(argument, folder, today):
    """Check a file & decide its name, changing nothing."""
    source = os.path.abspath(argument)
    if not os.path.isfile(source) or not os.path.getsize(source):
        raise Failure(1, f"'{argument}' is not a file or is empty‽")
    name, convert = lowered(os.path.basename(source)), None
    if name.endswith('.ogg'):
        if not shutil.which('ffmpeg'):
            raise Failure(7, 'ffmpeg is required to convert OGG uploads to MP3.')
        name, convert = name[:-len('.ogg')] + '.mp3', 'ogg'
    extension = name.rpartition('.')[2] if '.' in name else ''
    if not extension or not extension_used(extension):
        raise Failure(3, f"Unsupported file extension '.{extension}' in file '{argument}'?\nThis extension has never been "
                         'used before. Please manually add it, to verify that this is a new but valid extension.')
    if name.endswith('.md'):
        name += '.txt'
    elif name.endswith('.webp'):
        name, convert = name[:-len('.webp')] + '.png', 'webp'
    if name.endswith('.pdf') and run('pdfinfo', '--', source, stdout=subprocess.DEVNULL) != 0:
        raise Failure(16, f"'{argument}' cannot be opened by `pdfinfo` (corrupt, not a PDF, or password-protected?); refusing to upload!")
    if name.endswith('.xz') and run('xz', '--test', '--', source) != 0:
        raise Failure(13, f"'{argument}' failed `xz --test` integrity check; refusing to upload corrupt archive!")
    if folder is None:
        name = stamped(sanitized(name), today)
        # A temporary file uploaded again the same day (usually a corrected version) replaces the earlier one, with a warning.
        if name.startswith(today.isoformat()) and os.path.isfile(old := os.path.join(WIKI, TEMPORARY, name)) and not os.path.islink(old):
            job = Job(source, name, TEMPORARY, convert)
            job.overwrite = not os.path.samefile(old, source)
            return job
        return Job(source, unique(name, source, TEMPORARY), TEMPORARY, convert)
    name = swapped(name)
    if os.path.lexists(os.path.join(WIKI, folder, name)):
        log_error('file', 'this exact path & filename already exists! Will not try to automatically rename & upload, as this may be a duplicate: '
                  'the user must check & rename manually to override', f'~/wiki/{folder}/{name}')
        say()
        run('crossref', f'{folder}/{name}', cwd=WIKI)  # print out the metadata for the user to sanity-check & modify
        raise Failure(10, f"'{argument}' was not uploaded or changed.")
    job = Job(source, unique(name, source, folder), folder, convert)
    if job.name.endswith('.pdf') and not os.environ.get('UPLOAD_ALLOW_DUPLICATE'):
        status, duplicates = output(os.path.join(BUILD, 'gtx-duplicate-check.py'), source, '/' + job.target)
        if status == 3:
            raise Failure(17, f"'{argument}' looks like a document which is already annotated; not uploading:\n{duplicates.rstrip()}\n"
                              "If it is already hosted, delete this copy; if it is an external link, upload with "
                              "'UPLOAD_ALLOW_DUPLICATE=1' & then 'gwsed' the URL to the new path.")
    return job


# Phase 2: local changes

def converted(job, scratch):
    """The OGG as an MP3, or the WebP as a PNG, in the scratch directory; the original is left alone."""
    result = os.path.join(scratch, job.name)
    if job.convert == 'ogg':
        status = run('ffmpeg', '-nostdin', '-hide_banner', '-loglevel', 'error', '-i', job.source, '-map_metadata', '0:s:a:0',  # (an OGG's tags are on its audio stream)
                     '-codec:a', 'libmp3lame', '-q:a', '2', '-codec:v', 'copy', '-metadata:s:v', 'comment=Cover (front)',
                     '-id3v2_version', '3', result)
    else:
        status = run('convert', job.source, result)
    if status != 0 or not os.path.isfile(result) or not os.path.getsize(result):  # (an animated WebP yields several PNGs, none of this name)
        raise Failure(7, f"Failed to convert '{job.source}' to {'MP3' if job.convert == 'ogg' else 'PNG'}; it was not uploaded or changed.")
    bold(f"Converted {'OGG to MP3 for Apple compatibility' if job.convert == 'ogg' else 'WebP to PNG'}: {job.name}")
    return result


def fold(path):
    """Rewrap text in place, keeping its permissions; the file is replaced only by a complete result."""
    handle, folded = tempfile.mkstemp(dir=os.path.dirname(path), prefix='.upload-')
    try:
        with os.fdopen(handle, 'wb') as file:
            status = run('fold', '--spaces', '--width=80', '--', path, stdout=file)
        if status != 0 or not os.path.getsize(folded):
            raise Failure(18, f"`fold` failed on '{path}'; it was not uploaded or changed.")
        shutil.copymode(path, folded)
        os.replace(folded, path)
    finally:
        if os.path.lexists(folded):
            os.unlink(folded)


def flatten(path, result):
    """Build an image's rotation tag & color profile into its pixels, writing it to `result`, so that it looks right without
    any metadata. Returns whether there was anything to do: an upright sRGB image is not re-encoded."""
    from PIL import Image, ImageCms, ImageOps, JpegImagePlugin
    with Image.open(path) as image:
        kind = 'JPEG' if image.format == 'MPO' else image.format  # `MPO`: with an HDR gain map, which is dropped
        profile = image.info.get('icc_profile')
        if profile:
            profile = ImageCms.ImageCmsProfile(io.BytesIO(profile))
            if 'srgb' in ImageCms.getProfileDescription(profile).lower():
                profile = None
        if not profile and image.getexif().get(0x0112, 1) == 1:
            return False
        if kind not in ('JPEG', 'PNG') or (kind == 'PNG' and getattr(image, 'n_frames', 1) > 1) or image.mode.startswith(('I', 'F')):
            raise ValueError(f'unsupported image type ({kind}, {image.mode})')  # animated or 16-bit: would lose data
        # Reuse the JPEG's own quality settings, so that it is neither visibly degraded nor bloated.
        options = dict(qtables=image.quantization, subsampling=JpegImagePlugin.get_sampling(image), optimize=True) if kind == 'JPEG' else {}
        flat = ImageOps.exif_transpose(image)
        if profile:
            if flat.mode in ('P', 'PA', 'LA'):
                flat = flat.convert('RGBA' if 'transparency' in flat.info or flat.mode != 'P' else 'RGB')
            flat = ImageCms.profileToProfile(flat, profile, ImageCms.createProfile('sRGB'), outputMode='RGBA' if flat.mode == 'RGBA' else 'RGB')
            flat.info.pop('icc_profile', None)
        flat.save(result, kind, **options)
    return True


def scrub(path):
    """Strip an image's metadata (GPS, dates, camera etc) in place, without changing how it looks; the file is replaced
    only by a complete result."""
    handle, flat = tempfile.mkstemp(dir=os.path.dirname(path), prefix='.upload-')
    os.close(handle)
    try:
        keep = []
        try:
            changed = flatten(path, flat)
        except Exception as error:  # Pillow raises a wide variety of exceptions
            log_warning('media', 'could not build the rotation & color profile into the pixels; keeping any such tags instead', path, error)
            changed, keep = False, ['--ICC_Profile:All', '-TagsFromFile', '@', '-EXIF:Orientation']
        if run('exiftool', '-overwrite_original', '-All=', *keep, flat if changed else path) != 0:
            raise Failure(18, f"`exiftool` could not strip the metadata of '{path}'; it was not uploaded or changed.")
        if changed:
            shutil.copymode(path, flat)
            os.replace(flat, path)
    finally:
        if os.path.lexists(flat):
            os.unlink(flat)


def install(job, scratch):
    """Convert & clean the file, then move it to its place in the wiki under its final name."""
    work = converted(job, scratch) if job.convert else job.source
    if job.temporary and job.name.endswith(('.jpg', '.png')):  # strip potentially dangerous metadata from scrap images
        scrub(work)
    if job.temporary and job.name.endswith('.txt'):  # format Markdown/text files for more readability
        fold(work)
    destination = os.path.join(WIKI, job.target)
    if not (os.path.lexists(destination) and os.path.samefile(destination, work)):
        if job.overwrite and os.path.isfile(destination) and not os.path.islink(destination):
            log_warning('file', "overwriting today's earlier temporary upload (& its copy on the server; a cached copy may be served for a while)", f'~/wiki/{job.target}')
        elif os.path.lexists(destination):
            raise Failure(10, f"~/wiki/{job.target} has appeared meanwhile; '{job.source}' was not uploaded or renamed.")
        try:
            shutil.move(work, destination)
        except OSError as error:
            raise Failure(4 if job.temporary else 9, f"Could not move '{job.source}' to ~/wiki/{job.target} ({error}); it was not uploaded or renamed.")
    job.at = destination
    if job.convert:
        os.unlink(job.source)
    if job.name != os.path.basename(job.source):
        bold(f"File '{job.source}' has been renamed to '{job.name}'")


def crossref(target):
    status, metadata = output('crossref', target, cwd=WIKI)
    if status == 0:
        say(metadata.rstrip('\n'))


def recent(path, days):
    return time.time() - os.path.getmtime(path) < days * 86400


def process(job, background):
    """A permanent upload, now in the wiki: compress it & record it in git or `.gitignore`."""
    target, new = job.target, dict(os.environ, COMPRESS_NEW='1')
    path = lambda: os.path.join(WIKI, job.target)
    readable = lambda: os.chmod(path(), os.stat(path()).st_mode | 0o444)
    if target.endswith('.png') and job.name != PNG_EXEMPT and recent(path(), 3):
        if run('compressPNG', target, cwd=WIKI, env=new) != 0:
            log_warning('media', 'compressPNG failed', target)
    elif (target.endswith('.jpg') and recent(path(), 31)
          and re.fullmatch('6[6-9]|[7-9][0-9]|100', output('identify', '-ping', '-format', '%Q', target, cwd=WIKI, stderr=subprocess.DEVNULL)[1])):
        if run('compressJPG', target, cwd=WIKI, env=new) != 0:
            log_warning('media', 'compressJPG failed', target)
    readable()
    if target.endswith('.pdf'):
        if run(os.path.join(BUILD, 'pdf-proquest.py'), '--fix', target, cwd=WIKI) != 0:
            log_warning('media', 'ProQuest cover pages or stamps (above), which must be removed by hand', target)
        if run(os.path.join(BUILD, 'pdf-metadata-checker.py'), '--fix', '--missing', target, cwd=WIKI) != 0:
            log_warning('media', "missing or misencoded metadata (above), which must be fixed by hand & the file uploaded again, eg.",
                        f"e -Title='…' -Author='…' -XMP-dc:Date='YYYY-MM-DD' '{target}'")
        background(lambda: crossref(target))
        if (status := run('compressPDF', target, cwd=WIKI)) != 0:
            log_warning('media', f'`compressPDF` failed (exit {status}); uploading it uncompressed', target)
        readable()
    if target.endswith('.mp4'):
        bold('Possibly recompressing video file…')
        if (status := run('compressVideo', target, cwd=WIKI, env=new)) != 0:
            where = f"it is still at ~/wiki/{target}, as '{job.source}' exists again"
            if not os.path.lexists(job.source):
                shutil.move(path(), job.source)
                os.chmod(job.source, job.mode)
                job.at, where = job.source, f"moved it back to '{job.source}'"
            raise Failure(14, f"`compressVideo` failed on '{target}' (exit {status}); not uploading: {where}.")
        readable()
    if target.endswith('.html') and os.path.getsize(path()) >= GWTAR:
        bold(f'Large HTML ({size(os.path.getsize(path()))}), converting to gwtar...')
        gwtar = job.name[:-len('.html')] + '.gwtar.html'
        created = run('php', os.path.join(BUILD, 'deconstruct_singlefile.php'), '--create-gwtar', target, cwd=WIKI) == 0
        if created and os.path.isfile(os.path.join(WIKI, job.folder, gwtar)):
            os.unlink(path())
            job.name, job.at = gwtar, os.path.join(WIKI, job.folder, gwtar)
            bold(f'Created: /{job.target}')
        else:
            log_warning('file', 'Gwtar creation failed; keeping original HTML', target)
    target, job.bytes = job.target, os.path.getsize(path())
    with GIT:
        ignored = run('git', 'check-ignore', '--quiet', '--', target, cwd=WIKI) == 0
        if job.bytes > LARGE:
            if not ignored:  # document every file ignored this way
                sha1 = hashlib.sha1()
                with open(path(), 'rb') as file:
                    while block := file.read(1 << 20):
                        sha1.update(block)
                head = output('git', 'rev-parse', 'HEAD', cwd=WIKI)[1].strip()
                with open(os.path.join(WIKI, '.gitignore'), 'a+b') as gitignore:
                    gitignore.seek(0)
                    gitignore.write(os.fsencode(('' if gitignore.read()[-1:] in (b'', b'\n') else '\n') + f'# {datetime.date.today()} Large-file '
                                                f'ignored: {size(job.bytes)} {sha1.hexdigest()}  {target} ({head}):\n{target}\n'))
            bold(f"{'Large file is already covered by' if ignored else 'Added large file to'} '.gitignore': /{target} (size: {size(job.bytes)})")
        elif ignored:
            bold(f"Not adding to git, as it is covered by '.gitignore': /{target}")
        elif (status := run('git', 'add', '--', target, cwd=WIKI)) != 0:
            log_error('file', f'`git add` failed (exit {status}); uploading anyway, but must be added by hand', target)
            job.status = 15


# Phase 3: the transfer

def sha256(path):
    digest = hashlib.sha256()
    with open(path, 'rb') as file:
        while block := file.read(1 << 20):
            digest.update(block)
    return digest.hexdigest()


def verify(path, remote):
    """Compare the local SHA-256 with the hash of the uploaded file, computed on the server."""
    local = sha256(path)
    try:
        ssh = subprocess.run(['ssh', HOST, 'xargs -0 -r sha256sum --'], input=os.fsencode(remote) + b'\0', stdout=subprocess.PIPE)
    except OSError as error:
        raise Failure(12, f"SHA-256 verification FAILED for '{path}' and '{remote}': {error}")
    if ssh.returncode != 0:
        raise Failure(12, f"SHA-256 verification FAILED for '{path}' and '{remote}'!")
    # GNU sha256sum prefixes escaped filenames with a backslash.
    hashed = (ssh.stdout.decode(errors='replace').removeprefix('\\').split(' ') or [''])[0].strip()
    if not hashed:
        raise Failure(12, f"SHA-256 verification FAILED: could not hash remote file '{remote}'!")
    if hashed != local:
        raise Failure(12, f"SHA-256 MISMATCH after upload of '{path}'‽ Possible corruption in transit!\n  local:  {local}\n  remote: {hashed}")
    bold(f'SHA-256 verified ({local})')


def browse(browser, url):
    if browser:
        try:
            subprocess.Popen([browser, url], stdin=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        except OSError:
            pass


def transfer(job, browser):
    target, url = job.target, f'{SITE}/{job.target}'
    rsync = ['rsync', '--chmod=a+r'] + ([] if job.temporary else ['--mkpath'])
    remote = [target, f'{HOST}:{REMOTE}/{job.folder}/']
    if run(*rsync, '--quiet', *remote, cwd=WIKI) != 0 and (status := run(*rsync, '--verbose', *remote, cwd=WIKI)) != 0:
        raise Failure(19, f'`rsync` of /{target} failed (exit {status}); it is in ~/wiki/{job.folder}/ but NOT on the server.')
    verify(os.path.join(WIKI, target), f'{REMOTE}/{target}')
    if job.temporary:
        say(url)
        return browse(browser, url)
    small = job.bytes <= LARGE
    # expire any possible 404s from previous failure or similar cache staleness, before checking the URL:
    if small and run('bash', '-c', '. "$1"; shift; cloudflare-expire "$@"', '_', os.path.join(BUILD, 'bash.sh'), target,
                     cwd=WIKI, stdout=subprocess.DEVNULL) != 0:
        log_warning('web', 'Cloudflare cache expiration failed', target)
    # verify it's downloadable (retrying, as cache expiration is not instant):
    if run('curl', '--head', '--fail', '--silent', '--show-error', '--retry', '3', '--retry-delay', '5', '--retry-all-errors', url,
           stdout=subprocess.DEVNULL) != 0:
        raise Failure(17, f'uploaded, but not downloadable: {url}')
    say(f'\n/{target} {url}')
    if not small:
        return bold(f'File is too large to preview in browser ({size(job.bytes)}). Access directly at {url}')
    if target.endswith('.png'):
        run('/usr/bin/python3', '-I', '-B', os.path.join(BUILD, 'gwmv.py'), 'png-check', os.path.join(WIKI, target))
    browse(browser, url)


def guarded(job, action):
    """Run a step of a job; a failure is reported & becomes the job's status."""
    try:
        action()
    except Exception as failure:
        log_error('file', 'failed' if isinstance(failure, (Failure, OSError)) else 'internal error', failure if isinstance(failure, (Failure, OSError)) else repr(failure))
        code = getattr(failure, 'code', 1)
        if job.at != job.source and code not in (12, 14, 17, 19):
            log_warning('file', f"'{job.source}' is now at", job.at)
        if job.at != job.source and code != 14:
            log_error('web', f'upload FAILED (exit {code})', f'/{job.target}')
        job.status = job.status or code


def upload(argument, folder, browser, scratch, threads):
    """Phase 1 of a file & its move into the wiki, then (in the background if permanent) its processing & transfer;
    returns its job, or a status."""
    locate = None
    try:  # show similarly-named files, as 1 block instead of at random moments
        locate = subprocess.Popen(['locate', '--', lowered(os.path.basename(argument))], stdin=subprocess.DEVNULL,
                                  stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True, errors='replace')
    except OSError:
        pass
    try:
        job = plan(argument, folder, datetime.date.today())
    except (Failure, OSError) as failure:
        log_error('file', 'failed', failure)
        return getattr(failure, 'code', 1)
    finally:
        if locate:
            try:
                found = locate.communicate(timeout=15)[0].rstrip('\n')
            except subprocess.TimeoutExpired:
                locate.kill()
                found = locate.communicate()[0].rstrip('\n')
            if found:
                say(found)

    def background(action):  # (also called from the background threads themselves: start before listing, as
        thread = threading.Thread(target=action)  # `threads[-1]` could be another's, and an unstarted thread cannot be joined)
        thread.start()
        threads.append(thread)

    def steps():
        install(job, scratch)
        if job.temporary:
            bold(f'Uploading: {job.name} ({size(os.path.getsize(job.at))})')
            return transfer(job, browser)

        job.stop = False  # from here on, a failure is only known at the end, and must not stop the batch at random

        def rest():
            with JOBS:
                process(job, background)
            bold(f'Uploading: /{job.target} ({size(job.bytes)})')
            transfer(job, browser)
        background(lambda: guarded(job, rest))
    guarded(job, steps)
    return job


def main(arguments):
    folder = None
    if arguments and not os.path.isfile(arguments[-1]):
        folder, arguments = arguments[-1] or None, arguments[:-1]
    if not arguments:
        raise Failure(1, f"'{folder or ''}' is not a file or is empty‽")
    if missing := [tool for tool in TOOLS if not shutil.which(tool)]:
        raise Failure(2, f"Missing required tools: {', '.join(missing)}")
    if folder is not None:
        folder = directory_of(folder)
    # Firefox is the default browser, but we only want to use FF if it is already running.
    browser = 'firefox' if output('pgrep', 'firefox')[1].strip() else next(filter(shutil.which, ['chromium', 'google-chrome', 'brave-browser']), None)
    results, threads, interrupted = [], [], False
    with tempfile.TemporaryDirectory(prefix='upload-') as scratch:
        try:
            for i, argument in enumerate(arguments):
                results.append((argument, result := upload(argument, folder, browser, scratch, threads)))
                if (result if isinstance(result, int) else result.stop and result.status) and arguments[i + 1:]:
                    log_error('file', 'stopping at the first failure; not uploaded or changed', ', '.join(arguments[i + 1:]))
                    break
        except KeyboardInterrupt:
            interrupted = True
        # Wait for the background processing, transfers & metadata, but not for a freshly-launched browser, which would
        # block until closed. (Threads started meanwhile by the ones waited for are appended, and so waited for too.)
        for thread in threads:
            thread.join()
    statuses = [(argument, result if isinstance(result, int) else result.status) for argument, result in results]
    failed = [f'{argument} (exit {status})' for argument, status in statuses if status]
    if failed and len(arguments) > 1:
        log_error('file', f'{len(failed)} of {len(results)} attempted uploads failed', ', '.join(failed))
    return 130 if interrupted else next((status for _, status in statuses if status), 0)


if __name__ == '__main__':
    try:
        sys.exit(main(sys.argv[1:]))
    except Failure as failure:
        log_error('file', 'failed', failure)
        sys.exit(failure.code)
    except KeyboardInterrupt:
        sys.exit(130)
