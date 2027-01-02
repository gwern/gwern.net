#!/usr/bin/env python3
"""compress.py: compress JPG/PNG/GIF/PDF files in place, if the savings are worthwhile.
Author: Gwern Branwen
Date: 2013-01-01 (as the Bash scripts `compressPNG`/`compressJPG`/`compressPDF`/`compressGIF`; one Python module since 2026-12-20)
License: CC-0

The implementation of the commands `compressJPG`, `compressPNG`, `compressGIF` & `compressPDF` (thin launchers next to
this file; `compressVideo` is separate). All 4 do the same thing with a different encoder:

1. *Preflight*, before any file is modified: every named file must exist, be named for its type, & hold that type of
   data. Both the name & the content must agree: a wrong-type argument is an error (a typo, or the wrong tool), & a
   file whose extension lies about its content should be renamed deliberately, not silently converted or renamed here.
   With explicit arguments any failure is fatal & nothing is changed. Files found by extension (no arguments: every
   file of the type in the current directory), or passed with `--skip-invalid` (for batch callers handing over a `find`
   listing), are instead skipped with a warning.
2. Normalize the extension ('.JPG'/'.jpeg' → '.jpg' etc), never overwriting another file.
3. Skip a file already recorded as compressed (see `compression_cache.py`; `--new` or `COMPRESS_NEW=1` writes such
   records during ingestion, otherwise they are only read; `COMPRESS_RETRY=1` ignores them).
4. Encode a private *snapshot* of the file into a candidate, in a temporary directory.
5. *Gate*: the candidate must be a valid file of the same type, dimensions & frame count, and enough smaller. (A PDF must
   keep its page count, page appearance, link destinations and clickable areas.)
6. *Replace* the original atomically, keeping its permissions, and only if it is still the file which was read:
   a file edited meanwhile (eg. an `exiftool` metadata fix during a long OCR run) is left alone, not overwritten.

    compressJPG [--new] [--force] [--skip-invalid] [FILE...]   # jpegtran + `mogrify -quality 60`; replace if >1.2× smaller
    compressPNG [--new] [--skip-invalid] [FILE|DIRECTORY...]   # pngnq (256 colors) + optipng; replace if ≥10% smaller
    compressGIF [--new] [--skip-invalid] [FILE...]             # gifsicle; replace if ≥10% smaller
    compressPDF [FILE...]                                      # deskew, then ocrmypdf (JBIG2, OCR); replace if >1.5× or ≥10MB smaller, or if OCR adds enough text

Deliberately left alone, because the encoder would silently destroy something: animated PNGs (pngnq keeps only the
first frame), JPEGs with data after the image (Motion Photos, stereo pairs: the re-encode keeps only the primary image),
and digitally-signed PDFs (any rewrite invalidates the signature). The exception is a JPEG with an HDR gain map & nothing
else ('Ultra HDR', eg. Pixel photos): the primary image is compressed & the gain map carried over (see `gain_map`).

Exit status: 0 if every file was compressed or deliberately left alone; 1 on an invalid argument or a failed encode;
2 if an extension could not be normalized; 3 (compressJPG) if a file embeds GPS coordinates, or (compressPDF) if a
download stamp could not be safely removed. compressPDF tries every file & returns the status of the last failure,
which for a failed `ocrmypdf` is its own exit status.

Requires: Python 3 with Pillow, file, exiftool; jpegtran & ImageMagick; pngnq & optipng; gifsicle; ocrmypdf (with
JBIG2), Poppler (pdfinfo, pdftotext, pdftoppm, pdfsig); pikepdf & NumPy (`deskew-pdf.py`, `strip-pdf-stamp.py`).
"""
import collections
import concurrent.futures
import contextlib
import mmap
import os
import re
import shutil
import stat
import struct
import subprocess
import sys
import tempfile
import unicodedata
from pathlib import Path

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from messages import log_error, log_warning

sys.path.insert(0, str(Path(__file__).resolve().parent))
import compression_cache as cache  # noqa: E402
import media_safe  # noqa: E402  (`identity` & `locked`)

BUILD = Path(__file__).resolve().parent


class Skip(Exception):
    """The file is deliberately left alone. Not a failure."""


class Failure(Exception):
    """The file could not be compressed; it is unchanged."""
    def __init__(self, message, status=1):
        super().__init__(message)
        self.status = status


def green(message):
    print(f"\033[32m{message}\033[0m", flush=True)


def run(*argv, ok=(0,), **options):
    """Run a tool quietly; raise `Failure` (with its output) on a missing tool or an unexpected exit status."""
    argv = [str(a) for a in argv]
    try:
        result = subprocess.run(argv, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, **options)
    except FileNotFoundError as error:
        raise Failure(f"required command not found: {argv[0]}") from error
    if result.returncode not in ok:
        tool = next(a for a in argv if a not in ("nice", "-n", "19", "20"))
        raise Failure(f"{tool} failed (exit {result.returncode}): {result.stdout.decode(errors='replace').strip()[-500:]}")
    return result


def mime(path):
    return run("file", "--brief", "--mime-type", "--", path).stdout.decode(errors="replace").strip()


def probe(path, kind):
    """`(width, height, frames)` from the headers (nothing is decoded, so there is no size limit to trip over)."""
    try:
        from PIL import Image
    except ImportError as error:
        raise Failure("Pillow is required (python3-pil)") from error
    limit, Image.MAX_IMAGE_PIXELS = Image.MAX_IMAGE_PIXELS, None
    try:
        with Image.open(path) as image:
            # Pillow calls a JPEG with an MPF index of further images (eg. a Pixel's HDR gain map) `MPO`; see `gain_map`.
            if ("JPEG" if image.format == "MPO" else image.format) != KINDS[kind].pillow:
                raise Failure(f"not {KINDS[kind].pillow} data: {path}")
            return (*image.size, getattr(image, "n_frames", 1))
    except Failure:
        raise
    except Exception as error:  # Pillow raises a wide variety of exceptions on malformed files
        raise Failure(f"unreadable {KINDS[kind].pillow}: {path}: {error}") from error
    finally:
        Image.MAX_IMAGE_PIXELS = limit


def replace(candidate, target, before):
    """Atomically replace `target` with a copy of `candidate`, keeping the target's permissions & owner, but only if
    `target` is still the file whose identity was `before`."""
    handle, name = tempfile.mkstemp(prefix=".", suffix=".compress-tmp", dir=target.parent)
    temporary = Path(name)
    try:
        with os.fdopen(handle, "wb") as output, candidate.open("rb") as source:
            shutil.copyfileobj(source, output)
            output.flush()
            os.fsync(output.fileno())
        for attribute in os.listxattr(candidate):  # (the PDF completion record)
            with contextlib.suppress(OSError):
                os.setxattr(temporary, attribute, os.getxattr(candidate, attribute))
        status = target.stat()
        with contextlib.suppress(OSError):
            os.chown(temporary, status.st_uid, status.st_gid)
        os.chmod(temporary, stat.S_IMODE(status.st_mode))
        with media_safe.locked(target.parent):
            if media_safe.identity(target) != before:
                raise Failure(f"{target} changed while it was being compressed; leaving the new version alone.")
            os.replace(temporary, target)
    except (OSError, ValueError) as error:
        raise Failure(f"could not replace {target}: {error}") from error
    finally:
        temporary.unlink(missing_ok=True)


def normalize(path, extension, pattern):
    """Rename eg. 'x.JPEG' → 'x.jpg', never overwriting an existing file."""
    target = path.with_name(re.sub(pattern, extension, path.name, flags=re.I))
    if target == path:
        return path
    try:
        os.link(path, target)  # atomic & fails if the target exists
        path.unlink()
    except OSError as error:
        raise Failure(f"could not safely rename {path} to {target}: {error.strerror}", 2) from error
    return target


@contextlib.contextmanager
def snapshot(path, extension):
    """A private copy of `path` in a temporary directory, with the identity of the file it was copied from."""
    try:
        before = media_safe.identity(path)
        with tempfile.TemporaryDirectory(prefix="compress-") as folder:
            copy = Path(folder) / ("original" + extension)
            shutil.copyfile(path, copy)
            if media_safe.identity(path) != before:
                raise Failure(f"{path} changed while it was being read; skipped.")
            yield before, copy
    except (OSError, ValueError) as error:
        raise Failure(f"{path}: {error}") from error


# The encoders: each takes the snapshot & returns the candidate (in the same temporary directory).

def encode_jpg(source):
    candidate = source.with_name("candidate.jpg")
    # NOTE: `-copy all` keeps EXIF (capture date, camera, orientation, GPS); `mogrify -quality` also preserves it. (GPS
    # coordinates are refused in the preflight unless `--force`.) Stripping it (`-copy none`) silently destroyed the
    # dates of archived photos.
    run("jpegtran", "-copy", "all", "-progressive", "-optimize", "-outfile", candidate, source)
    run("mogrify", "-quality", "60", candidate)
    return candidate


def encode_png(source):
    # A mix of lossless then lossy optimization. (pngnq writes 'NAME-nq8.png' next to its input; it cannot be trusted
    # to overwrite in place, as on Ubuntu it was buggy & would simply delete the file.)
    candidate = source.with_name(source.stem + "-nq8.png")
    run("nice", "-n", "19", "pngnq", "-v", "-s1", source)
    if not candidate.is_file() or not candidate.stat().st_size:
        raise Failure("pngnq wrote no output")
    run("nice", "-n", "19", "optipng", "-fix", "-o9", candidate)
    return candidate


def encode_gif(source):
    candidate = source.with_name("candidate.gif")
    with candidate.open("wb") as output:
        try:
            status = subprocess.run(["gifsicle", "--colors=256", "--optimize=3", str(source)], stdin=subprocess.DEVNULL,
                                    stdout=output, stderr=subprocess.DEVNULL).returncode
        except FileNotFoundError as error:
            raise Failure("required command not found: gifsicle") from error
    if status:
        raise Failure(f"gifsicle failed (exit {status})")
    return candidate


def jpeg_trailer(path):
    """Does a JPEG carry more than its primary image? (A Motion Photo's video or other data appended after the
    end-of-image marker, or a Multi-Picture Format index of further images such as an HDR gain map.)"""
    data = path.read_bytes()
    if not data.rstrip(b"\0\r\n ").endswith(b"\xff\xd9"):
        return "data after the end of the image"
    position = 2
    while position + 4 <= len(data) and data[position] == 0xff and (0xe0 <= data[position + 1] <= 0xef or data[position + 1] == 0xfe):
        if data[position + 1] == 0xe2 and data.startswith(b"MPF\0", position + 4):
            return "multiple pictures (MPF)"
        position += 2 + int.from_bytes(data[position + 2:position + 4], "big")
    return ""


def jpeg_header(data):
    """The segments of a JPEG before its first scan, as `[(marker, offset, bytes)]`, & the offset of that scan."""
    segments, position = [], 2
    if data[:2] != b"\xff\xd8":
        raise ValueError("no start of image")
    while data[position + 1] != 0xda:
        end = position + 2 + int.from_bytes(data[position + 2:position + 4], "big")
        if data[position] != 0xff or end < position + 4 or end >= len(data):
            raise ValueError("malformed segment")
        segments.append((data[position + 1], position, data[position:end]))
        position = end
    return segments, position


def gain_map(data):
    """The HDR gain map of an 'Ultra HDR' JPEG, as `(gain map, MPF segment, byte order, offset in it of the picture table)`;
    or None for any other layout, however slightly different, as it could not be safely rewritten.
    Such a file is an ordinary JPEG + a small 2nd JPEG saying how much an HDR screen should brighten each area, which is
    located by the Multi-Picture Format (CIPA DC-007) index in an APP2 segment of the 1st: a TIFF directory whose tag
    0xB002 is a table of (attributes, size, offset, dependents) per picture, with offsets relative to the TIFF header.
    <https://developer.android.com/media/platform/hdr-image-format>"""
    try:
        indexes = [(at, segment) for marker, at, segment in jpeg_header(data)[0]
                   if marker == 0xe2 and segment.startswith(b"MPF\0", 4)]
        (at, segment), = indexes
        order = {b"II": "<", b"MM": ">"}[segment[8:10]]
        directory = 8 + struct.unpack_from(order + "I", segment, 12)[0]
        tags = [struct.unpack_from(order + "HHII", segment, directory + 2 + 12 * i)
                for i in range(struct.unpack_from(order + "H", segment, directory)[0])]
        (length, table), = [(count, 8 + value) for tag, _, count, value in tags if tag == 0xb002]
        if length != 32:  # exactly 2 pictures
            return None
        _, _, first, _, _, _, size, offset, _, _ = struct.unpack_from(order + "IIIHHIIIHH", segment, table)
        start = at + 8 + offset
        extra = data[start:]
        # The size recorded for the 1st picture is not checked: Pixels add a C2PA segment without updating it.
        if first or offset == 0 or len(extra) != size or not extra.endswith(b"\xff\xd9") or data[start - 2:start] != b"\xff\xd9":
            return None
        header = b"".join(part for _, _, part in jpeg_header(extra)[0])
        if b"http://ns.adobe.com/hdr-gain-map/" not in header and b"urn:iso:std:iso:ts:21496" not in header:
            return None
        return extra, segment, order, table
    except (ValueError, LookupError, struct.error):
        return None


def attach_gain_map(source, candidate):
    """Give a re-encoded primary image the original's metadata & gain map, & update the index to the new positions."""
    original, encoded = source.read_bytes(), candidate.read_bytes()
    extra, index, order, table = gain_map(original)
    try:
        segments, scan = jpeg_header(encoded)
    except (ValueError, LookupError) as error:
        raise Failure(f"unreadable compression output: {error}") from error

    def is_metadata(marker):
        return 0xe0 <= marker <= 0xef or marker == 0xfe
    # JFIF (APP0) & Adobe (APP14) describe how the pixels were encoded, so they must come from the encoder; the rest is the
    # original's, except for C2PA 'Content Credentials' (APP11), a signature of the exact file which any edit invalidates.
    coding = (0xe0, 0xee)
    head = [part for marker, _, part in segments if marker in coding]
    head += [part for marker, _, part in jpeg_header(original)[0] if is_metadata(marker) and marker not in (*coding, 0xeb)]
    body = b"".join(part for marker, _, part in segments if not is_metadata(marker)) + encoded[scan:]
    size = 2 + sum(map(len, head)) + len(body)
    at = 2 + sum(map(len, head[:head.index(index)]))
    updated = bytearray(index)
    struct.pack_into(order + "I", updated, table + 4, size)
    struct.pack_into(order + "I", updated, table + 24, size - (at + 8))
    head[head.index(index)] = bytes(updated)
    candidate.write_bytes(b"\xff\xd8" + b"".join(head) + body + extra)
    if (result := gain_map(candidate.read_bytes())) is None or result[0] != extra:
        raise Failure("the HDR gain map did not survive compression")


class Kind:
    def __init__(self, name, extension, pattern, content, pillow, jobs, encode, worthwhile):
        self.name, self.extension, self.pattern, self.content, self.pillow = name, extension, pattern, content, pillow
        self.jobs, self.encode, self.worthwhile = jobs, encode, worthwhile


KINDS = {
    "jpg": Kind("compressJPG", ".jpg", r"\.jpe?g$", "image/jpeg", "JPEG", 4, encode_jpg, lambda old, new: old * 5 > new * 6),
    "png": Kind("compressPNG", ".png", r"\.png$", "image/png", "PNG", 14, encode_png, lambda old, new: new * 10 <= old * 9),
    "gif": Kind("compressGIF", ".gif", r"\.gif$", "image/gif", "GIF", os.cpu_count() or 1, encode_gif,
                lambda old, new: old - new >= old // 10),
    "pdf": Kind("compressPDF", ".pdf", r"\.pdf$", "application/pdf", "PDF", 1, None, None),
}


def compress_image(kind, path):
    """Compress 1 preflighted JPG/PNG/GIF. Raises `Skip` or `Failure` if it was left as it is."""
    tool = KINDS[kind]
    path = normalize(path, tool.extension, tool.pattern)
    token = cache.quietly("check", path)
    if token == "hit":
        # An earlier standalone run may not have done Gwtar's JPEG trial.
        if kind == "png" and os.getenv("COMPRESS_PNG_TRIAL") == "1" and os.getenv("COMPRESS_NEW") == "1":
            cache.quietly("upgrade", path)
        return
    with snapshot(path, tool.extension) as (before, source):
        geometry = probe(source, kind)
        if kind == "png" and geometry[2] > 1:
            raise Skip(f"{path} is an animated PNG, which pngnq would reduce to its first frame; leaving it alone.")
        hdr = kind == "jpg" and gain_map(source.read_bytes()) is not None
        if kind == "jpg" and not hdr and (extra := jpeg_trailer(source)):
            raise Skip(f"{path} holds {extra}, which re-encoding would drop; leaving it alone.")
        old = source.stat().st_size
        candidate = tool.encode(source)
        if hdr:
            attach_gain_map(source, candidate)
        new = candidate.stat().st_size if candidate.is_file() else 0
        if not new:
            raise Failure(f"empty compression output for {path}")
        if probe(candidate, kind) != geometry:
            raise Failure(f"compressing {path} changed its dimensions or frame count; leaving it alone.")
        if kind == "jpg":
            print(f"{path} : from {old} to {new} ({old / new:.2f})", flush=True)
        if tool.worthwhile(old, new):
            if token:
                cache.quietly("output", candidate, token)
            replace(candidate, path, before)
            if kind == "gif":
                print(f"Optimized {path}", flush=True)
        else:
            if token:
                cache.quietly("record", path, token)
            if kind == "jpg":
                green("(Keeping the original JPEG data because savings were insufficient.)")
            elif kind == "png":
                green(f"Savings below 10% ({old} → {new}). Keeping the original PNG data for {path}.")


# PDFs

def is_signed_pdf(path):
    """Digitally-signed PDFs (eg. Docusign/Adobe Sign) must be left exactly as received: any rewrite by
    ocrmypdf/Ghostscript/exiftool invalidates the embedded signature. A real signature always has an uncompressed
    `/ByteRange` entry; `pdfsig` (Poppler) is a second opinion which also catches oddly-serialized ones. Empty,
    not-yet-signed signature form fields do not count. (Same test as `is_signed_pdf` in bash.sh.)"""
    with path.open("rb") as file, mmap.mmap(file.fileno(), 0, access=mmap.ACCESS_READ) as data:
        byterange = data.find(b"/ByteRange") >= 0
        if shutil.which("pdfsig"):
            report = subprocess.run(["pdfsig", "-nocert", str(path)], stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                                    stderr=subprocess.STDOUT).stdout.decode(errors="replace")
            lines = report.splitlines()
            if sum(line.startswith("Signature #") for line in lines) > sum("is not signed" in line for line in lines):
                return True
            # A `/ByteRange` with no signature according to `pdfsig` is an Adobe 'usage rights' signature (`/Perms /UR3`,
            # 'Reader-enabled' PDFs), which signs nothing a reader cares about; only trust that when `pdfsig` positively
            # reports there are no signatures:
            if byterange and "does not contain any signatures" in report and re.search(rb"/UR3? *(<<|[0-9]+ +[0-9]+ +R)", data):
                return False
        return byterange


def strip_usage_rights(path):
    """Delete an Adobe 'usage rights' signature (`/Perms /UR3`, 'Reader-enabled' PDFs) from `path`, if it has one & is not
    genuinely signed. Such a signature only unlocks form-saving in old Adobe Readers, but it looks like a real one to every
    `/ByteRange` test, & is void anyway after any edit. Returns whether the file was replaced; never raises: a PDF which
    `qpdf` cannot rewrite with the same pages & text is left alone."""
    with path.open("rb") as file, mmap.mmap(file.fileno(), 0, access=mmap.ACCESS_READ) as data:
        if data.find(b"/ByteRange") < 0:
            return False
    if is_signed_pdf(path) or not shutil.which("qpdf"):
        return False

    def text(pdf):
        return subprocess.run(["pdftotext", str(pdf), "-"], stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                              stderr=subprocess.DEVNULL).stdout
    before = media_safe.identity(path)
    with tempfile.TemporaryDirectory(prefix="strip-usage-rights-") as work:
        stripped = Path(work) / "stripped.pdf"
        status = subprocess.run(["qpdf", "--remove-restrictions", "--", str(path), str(stripped)], stdin=subprocess.DEVNULL,
                                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL).returncode
        if status not in (0, 3) or not stripped.is_file() or b"/ByteRange" in stripped.read_bytes():
            return False
        if pdf_info(stripped).get("Pages") != pdf_info(path).get("Pages") or text(stripped) != text(path):
            return False
        try:
            replace(stripped, path, before)
        except Failure:
            return False
    print(f"Removed usage-rights signature: {path}", flush=True)
    return True


def pdf_info(path):
    """`pdfinfo`'s fields, or {} if it cannot read the PDF."""
    result = subprocess.run(["pdfinfo", str(path)], stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
                            env=dict(os.environ, LC_ALL="C"))
    if result.returncode:
        return {}
    return dict(re.split(r":\s*", line, maxsplit=1) for line in result.stdout.decode(errors="replace").splitlines() if ":" in line)


def pdf_words(path):
    """'Words' = non-whitespace characters / 5, not a word count: Chinese/Japanese text has no spaces, so a born-digital
    CJK PDF would count as nearly textless (eg. 64 'words' a page for a full page of Japanese) and get needlessly
    re-OCRed in English."""
    text = subprocess.run(["pdftotext", str(path), "-"], stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                          stderr=subprocess.DEVNULL).stdout.decode(errors="replace")
    return len("".join(text.split())) // 5


def lost_text(old, new):
    """How many of the letters & digits in the original's text layer the rewritten PDF lacks. The rewrite can break a
    font's ligatures (2026-maltese.pdf: 'efficacy' → 'efÏcacy', 'affirm' → 'afÏrm'), which neither the page count nor
    the rendered pages show, and which spoils search & copy-paste. Counted as a multiset after NFKC (so 'ﬁ' = 'fi'),
    because reordered lines & changed whitespace are harmless, and `--skip-text` OCR only ever adds text."""
    def letters(pdf):
        text = subprocess.run(["pdftotext", str(pdf), "-"], stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                              stderr=subprocess.DEVNULL).stdout.decode(errors="replace")
        return collections.Counter(c for c in unicodedata.normalize("NFKC", text) if c.isalnum())
    return sum((letters(old) - letters(new)).values())


def worth_text(words, new_words, old, new):
    """Has OCR added enough text to justify the bytes? Any gain justifies ≤10%; >1,000 words (a scan, or a run of scanned
    pages, which was not searchable before) justify ≤30% or ≤100KB. (OCR costs ~13 bytes a word, however small the PDF.)"""
    gained = new_words - words
    return new > 4096 and (gained > 0 and new * 10 <= old * 11 or gained > 1000 and (new * 10 <= old * 13 or new - old <= 100_000))


def page_grids(path):
    """Render each page, as it is displayed, at 256px, and yield its darkness averaged over 8×8px cells (~32 to a side)."""
    from PIL import Image, ImageChops
    with subprocess.Popen(["nice", "pdftoppm", "-cropbox", "-gray", "-scale-to", "256", str(path)], stdin=subprocess.DEVNULL,
                          stdout=subprocess.PIPE, stderr=subprocess.DEVNULL) as renderer:
        while renderer.stdout.readline():  # 'P5', '193 256', '255', pixels
            width, height = map(int, renderer.stdout.readline().split())
            renderer.stdout.readline()
            yield ImageChops.invert(Image.frombytes("L", (width, height), renderer.stdout.read(width * height))).reduce(8)


def changed_page(old, new):
    """The number of the first page which looks different in the PDF `new`: part of it was lost, blackened, inverted, or turned; else None.
    Each cell is compared with the 3×3 cells around it, so small shifts are ignored. In 102 PDFs (629 pages) which were OCRed correctly,
    only 1 page, with a black scan edge which was straightened (which is done before this check), was >32; blank & half-missing pages all are."""
    from PIL import ImageChops, ImageFilter
    news = page_grids(new)
    for number, before in enumerate(page_grids(old), 1):
        after = next(news, None)
        if after is None or abs(after.width - before.width) > 1 or abs(after.height - before.height) > 1:
            return number
        after = after.resize(before.size)
        excess = [ImageChops.subtract(a, b.filter(ImageFilter.MaxFilter(3))) for a, b in ((before, after), (after, before))]
        if any(cells.getextrema()[1] > 32 for cells in excess) or sum(cell > 12 for cells in excess for cell in cells.getdata()) >= 20:
            return number
    return None


def compress_pdf(path):
    """Compress 1 PDF. Returns an exit status (0: compressed or deliberately left alone)."""
    if not path.is_file():
        raise Failure(f"file does not exist: '{path}'")
    # Only PDFs: `ocrmypdf` also accepts images & would silently convert one into a PDF. Go by content, not just name:
    if not re.search(r"\.pdf$", path.name, re.I):
        raise Failure(f"not named '.pdf': '{path}'")
    with path.open("rb") as file:
        if b"%PDF-" not in file.read(1024):
            raise Failure(f"not a PDF (no '%PDF-' header): '{path}'")
    if is_signed_pdf(path):
        raise Skip(f"Skipping digitally-signed PDF (compression would invalidate the signature): {path}")
    path = normalize(path, ".pdf", r"\.pdf$")  # only case variants of the extension ('.PDF', '.Pdf')
    strip_usage_rights(path)  # (even if there turn out to be no size savings)

    # Delete recognized publisher download stamps, even if there turn out to be no size savings. Stop on a failed
    # integrity check (exit 3). This is before the cache check, because stamped PDFs may already be recorded as
    # compressed. Standalone read-only inventory: `strip-pdf-stamp.py --check *.pdf`.
    stripper = BUILD / "strip-pdf-stamp.py"
    if stripper.is_file():
        result = subprocess.run([sys.executable, "-I", str(stripper), "--", str(path)], stdin=subprocess.DEVNULL,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        report = result.stdout.decode(errors="replace").strip()
        if result.returncode == 3:
            raise Failure(f"refusing to compress: {report.splitlines()[-1] if report else path}", 3)
        if result.returncode:
            log_warning('media', "could not check for download stamps", path, report.splitlines()[-1] if report else '')
        elif report:
            print(report, flush=True)

    token = cache.quietly("check", path)
    if token == "hit":
        return
    # Straighten tilted scans, as a tilt scrambles the word order of the OCR text. This is lossless (the images are not
    # re-encoded), so it is kept even if there turn out to be no size savings; & it is before the OCR, which it improves.
    # Read-only inventory: `deskew-pdf.py --check *.pdf`.
    deskewer = BUILD / "deskew-pdf.py"
    if deskewer.is_file():
        result = subprocess.run([sys.executable, "-I", str(deskewer), "--", str(path)], stdin=subprocess.DEVNULL,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        report = result.stdout.decode(errors="replace").strip()
        if result.returncode:
            log_warning('media', "could not check for tilted pages", path, report.splitlines()[-1] if report else '')
        elif report:
            print(report, flush=True)
            token = cache.quietly("check", path)  # it is a new file
    with snapshot(path, ".pdf") as (before, source):
        candidate = source.with_name("candidate.pdf")
        info = pdf_info(source)
        pages = int(info["Pages"]) if info.get("Pages", "").isdigit() and int(info["Pages"]) >= 1 else 0
        if not pages:  # unreadable by Poppler: still try, but record nothing
            pages, token = 1, ""
        # Ghostscript's PDF/A conversion can fail on tagged Oxford articles and
        # discard named destinations. Keep ordinary PDF output in those cases.
        import pdf_fragments
        tagged_oup = info.get("Creator") == "OUP" and info.get("Tagged") == "yes"
        try:
            protected = pdf_fragments.referenced_names(path, source)
            links, prepared, pdfa = pdf_fragments.prepare_links(source, not (protected or tagged_oup))
        except pdf_fragments.PDF_ERRORS as error:
            raise Failure(f"{path}: cannot check PDF destinations: {error}") from error
        options = [] if pdfa else ["--output-type", "pdf"]
        # The timeout scales with length: a flat 10 minutes silently failed on book-length scans (OCR runs ~1–5s/page/core).
        timeout = f"{600 + 10 * pages}s"

        def ocrmypdf(mode):
            return subprocess.run(["nice", "-n", "20", "timeout", timeout, "ocrmypdf", mode, *options, "--optimize", "3",
                                   "--jbig2-lossy", str(source if options else prepared), str(candidate)], stdin=subprocess.DEVNULL,
                                  stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL).returncode

        def install(kept_text=True):
            if pdf_info(candidate).get("Pages") != str(pages):
                raise Failure(f"the compressed {path} does not have the original's {pages} pages; leaving it unchanged.")
            if page := changed_page(source, candidate):
                raise Failure(f"page {page} of the compressed {path} does not look like the original's; leaving it unchanged.")
            if kept_text and (lost := lost_text(source, candidate)):  # (`--redo-ocr` replaces a bad text layer on purpose)
                raise Skip(f"Not replacing {path}: the compressed version has lost {lost} letters of its text layer (broken ligatures?)")
            # copy over all the metadata that ocrmypdf/Ghostscript erases by default
            # <https://ocrmypdf.readthedocs.io/en/latest/introduction.html#limitations>; without it, do not replace:
            run("exiftool", "-overwrite_original", "-TagsFromFile", source, candidate)
            try:
                pdf_fragments.check_replacement(candidate, protected)
                pdf_fragments.check_links(candidate, links)
            except pdf_fragments.PDF_ERRORS as error:
                raise Failure(f"{path}: {error}; leaving original unchanged") from error
            if token:
                cache.quietly("output", candidate, token)
            replace(candidate, path, before)

        status = ocrmypdf("--skip-text")
        if status == 124:
            raise Skip(f"Warning: ocrmypdf timed out after {timeout} on {path} ({pages} pages); leaving it unchanged.")
        if status:
            raise Failure(f"ocrmypdf failed (exit {status}) on {path}; leaving it unchanged.", status)
        old, new = source.stat().st_size, candidate.stat().st_size
        if new < 4096:
            raise Failure(f"compressed PDF size is {new}! ({path})")
        print(f"{path} : from {old} to {new} ({old / new:.2f})", flush=True)
        # Replace the original if the compressed version is >1.5× smaller, *or* if it saves ≥10MB outright: on a very
        # large scan (eg. a 265MB, 4,000-page court file → 187MB), a ratio below 1.5× is still a large absolute saving.
        # Even if not, `--skip-text` has also OCRed any pages without text, which may be worth keeping.
        words, new_words = pdf_words(source), pdf_words(candidate)
        keep = old > new * 1.5 or old - new >= 10_000_000 or new_words - words > 1000 and worth_text(words, new_words, old, new)
        # But we *redo* OCR on PDFs which (still) have no or suspiciously little text (<50 words per page on average): scans
        # carrying an old garbage OCR layer, or whose only text is a stamp, or 'text' which is really drawn outlines.
        # NOTE: not `--force-ocr`: that rasterizes every page, turning born-digital vector text & art into bitmaps.
        # `--redo-ocr` replaces only the invisible OCR layer and leaves visible content (vector text, images) as it was.
        # And the result must earn its place: see `worth_text`.
        current = new_words if keep else words
        if current // pages >= 50:
            if keep:
                install()
            elif token:
                cache.quietly("record", path, token)
            return
        print(f"Redoing OCR: {path} : {current} words / {pages} pages = {current // pages} per page", flush=True)
        first = candidate.rename(candidate.with_name("first.pdf"))
        def redo():
            status = ocrmypdf("--redo-ocr")
            return (status, pdf_words(candidate), candidate.stat().st_size) if not status else (status, 0, 0)

        status, new_words, new = redo()
        if new_words - current > 1000 and not worth_text(words, new_words, old, new) and not options:
            # The text cannot be to blame: Ghostscript's PDF/A conversion re-encodes some JBIG2 scans as CCITT, doubling them.
            options += ["--output-type", "pdf"]
            status, new_words, new = redo()
        if new_words > current and worth_text(words, new_words, old, new):
            sample = subprocess.run(["pdftotext", str(candidate), "-"], stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                                    stderr=subprocess.DEVNULL).stdout.decode(errors="replace").splitlines()[:10]
            print("\n".join(["----", *sample, "----"]), flush=True)
            install(kept_text=False)
        elif keep:  # smaller, at least
            first.replace(candidate)
            install()
        elif status:
            raise Skip(f"Not replacing {path} (redo OCR exited {status})")
        else:
            if token and new > 4096:
                cache.quietly("record", path, token)
            raise Skip(f"Not replacing {path} (words {words} → {new_words}; size {old} → {new})")


# Command line

def natural(name):
    return [int(part) if part.isdigit() else part for part in re.split(r"(\d+)", name)]


def implied(kind):
    """Every file of this type in the current directory."""
    pattern = re.compile(KINDS[kind].pattern, re.I)
    return sorted((f"./{entry.name}" for entry in os.scandir(".")
                   if entry.is_file(follow_symlinks=False) and pattern.search(entry.name)), key=natural)


def gps_files(files):
    """Which of these embed GPS coordinates? We preserve all EXIF metadata, which includes any GPS coordinates a phone
    camera embedded; a compressed image is usually about to be published, which would leak a location. So embedded
    coordinates are a fatal error, checked for all files before any is modified, unless `--force` is passed (eg. for a
    private photo archive, where the coordinates are wanted)."""
    paths = [f"./{file}" if file.startswith("-") else file for file in files]  # not to be parsed as exiftool options
    # ExifTool returns 2 when no files meet the condition. Other errors are fatal.
    result = subprocess.run(["exiftool", "-quiet", "-quiet", "-m", "-if", "$GPSLatitude or $GPSLongitude or $GPSPosition",
                             "-printFormat", "$Directory/$FileName", *paths],
                            stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL)
    if result.returncode not in (0, 2):
        raise OSError(f"exiftool exited {result.returncode}")
    return result.stdout.decode(errors="replace").strip()


def preflight(kind, files, lenient):
    """The files which exist, are named for this type & hold it; exits 1 on an invalid one unless `lenient`."""
    tool, keep, bad = KINDS[kind], [], False
    for file in files:
        if kind == "png" and os.path.isdir(file):
            keep.append(file)
            continue
        if not os.path.isfile(file):
            problem = "no such file"
        elif not re.search(tool.pattern, file, re.I):
            problem = f"not named '{tool.extension}'" + ("/'.jpeg'" if kind == "jpg" else "")
        elif (content := mime(file)) != tool.content:
            problem = f"not {tool.pillow} data (file reports: {content})"
        else:
            keep.append(file)
            continue
        if lenient:
            log_warning('media', f"{tool.name}: skipping: {problem}", str(file))
        else:
            log_error('media', f"{tool.name}: {problem}", str(file))
            bad = True
    if bad:
        log_error('media', "no files changed")
        sys.exit(1)
    return keep


def attempt(function, *arguments):
    """Run a per-file function, report how it ended, & return its exit status."""
    try:
        function(*arguments)
    except Skip as skip:
        print(skip, file=sys.stderr, flush=True)
    except Failure as failure:
        log_error('media', "compression failed", failure)
        return failure.status
    return 0


def directory_png(file):
    """A PNG found by searching a directory argument has not been preflighted: skip anything which is not PNG data."""
    content = mime(file)
    if content == "image/jpeg":
        raise Skip(f"Warning: compressPNG: skipping {file}: JPEG data in a file named '.png'; rename it to '.jpg' & use compressJPG.")
    if content != "image/png":
        raise Skip(f"File {file} is neither PNG nor JPEG data (file reports: {content}). Skipping.")
    compress_image("png", Path(file))


def main(kind, arguments):
    tool = KINDS[kind]
    flags = {"--new", "--skip-invalid"} | ({"--force"} if kind == "jpg" else set())
    if kind == "pdf":
        flags = set()
    options = {argument for argument in arguments if argument in flags}
    files = [argument for argument in arguments if argument not in flags]
    if "--new" in options:
        os.environ["COMPRESS_NEW"] = "1"
    lenient = "--skip-invalid" in options
    if not files:
        if lenient:  # a batch caller whose listing came up empty wants nothing done, not the current directory compressed
            return 0
        files, lenient = implied(kind), True
        if files or kind in ("jpg", "png"):
            (print if kind == "pdf" else green)(f"Attempting to use implied arguments: {' '.join(files)}")
        if not files and kind == "pdf":
            log_error('file', "no arguments, and no PDFs in the current directory")
            return 1

    if kind == "pdf":  # each PDF stands alone, so that one bad PDF does not stop the rest
        status = 0
        for file in files:
            status = attempt(compress_pdf, Path(file)) or status
        return status

    files = preflight(kind, files, lenient)
    if not files:
        return 0
    if kind == "jpg" and "--force" not in options:
        try:
            located = gps_files(files)
        except OSError as error:
            log_error('system', f"could not complete GPS check ({error}); install 'exiftool', or pass '--force' to skip the check. No files changed.")
            return 3
        if located:
            log_error('media', "embedded GPS coordinates found; refusing to compress anything. Strip them with `exiftool -overwrite_original '-gps*=' FILE`, or pass '--force' to keep them", located)
            return 3

    work = []
    for file in files:
        if os.path.isdir(file):
            found = sorted(str(Path(folder) / name) for folder, _, names in os.walk(file) for name in names
                           if re.search(tool.pattern, name, re.I) and os.path.isfile(Path(folder) / name))
            work += [(directory_png, found_file) for found_file in found]
        else:
            work.append((compress_image, kind, Path(file)))
    # Only overlap independent inputs. Repeated names, links or competing normalizations (photo.jpeg and photo.jpg)
    # are done serially, in order. Comparing basenames also catches paths through aliased parent directories.
    names = [str(job[-1]) for job in work]
    stems = [re.sub(tool.pattern, "", os.path.basename(name), flags=re.I) for name in names]
    serial = len(set(stems)) < len(stems) or any(os.path.islink(name) for name in names)
    status = 0
    with concurrent.futures.ThreadPoolExecutor(max_workers=1 if serial else tool.jobs) as pool:
        for result in pool.map(lambda job: attempt(*job), work):
            status = status or result
    return status
