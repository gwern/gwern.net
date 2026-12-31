#!/usr/bin/env python3
"""Straighten the tilted pages of scanned PDFs, losslessly. CC0.

  deskew-pdf.py --check *.pdf    # read-only: list the tilted pages
  deskew-pdf.py scan.pdf         # in place, also used by compressPDF

A tilt of even 0.4 degrees is enough for `pdftotext` & copy-paste to scramble the word order of the OCR text.
Unlike `ocrmypdf --deskew`, which resamples every page, this only adds a rotation to the page's drawing instructions:
the scanned image is stored unchanged, and any existing OCR text turns with it. Run it *before* OCR.

Only touch pages which show nothing but scanned images (& invisible OCR text): a born-digital page is never tilted.
The tilt is where the horizontal ink profile is sharpest; both halves of the page must agree on it, so that pictures,
handwriting, warped pages & vertical text are left alone. A page is made larger if straightening would cut off ink.
The result is rendered & measured again before the original is replaced. Skip encrypted & digitally signed files.
"""
import argparse
import math
import os
import re
import runpy
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import numpy as np
import pikepdf
from PIL import Image

MIN, MAX = 0.25, 4.0        # degrees: smaller tilts are harmless; larger ones are probably not a tilt
GAIN = 1.15                 # how much sharper the lines must get
AGREE = 0.3                 # degrees by which the left & right, or top & bottom, halves may differ
PIXELS = 1100               # longest side of the page as rendered for measurement
INK = (1500, 0.35)          # fewest dark pixels, & largest dark fraction, of a page of text
CHUNK = 12                  # pages rendered per `pdftoppm`
PAINT = {"f", "F", "f*", "B", "B*", "b", "b*", "S", "s", "sh", "INLINE IMAGE"}
SHOW = {"Tj", "TJ", "'", '"'}
STAMP = runpy.run_path(str(Path(__file__).resolve().with_name("strip-pdf-stamp.py")), run_name="strip_pdf_stamp")
signed, checked_pages, metadata_bytes = STAMP["signed"], STAMP["checked_pages"], STAMP["metadata_bytes"]


class NotScan(Exception):
    """The page shows something other than scanned images, or cannot be understood."""


def is_scan(page):
    """Does the page show only images, covering most of it? Text or lines under an opaque full-page image do not show."""
    left, bottom, right, top = (float(x) for x in page.cropbox)
    area = (right - left) * (top - bottom)
    state = {"visible": False, "boxes": []}

    def walk(stream, resources, ctm, depth):
        if depth > 5:
            raise NotScan
        mode, saved = 0, []
        for operands, operator in pikepdf.parse_content_stream(stream):
            op = str(operator)
            if op == "q":
                saved.append((ctm, mode))
            elif op == "Q":
                if not saved:
                    raise NotScan  # would also undo our rotation
                ctm, mode = saved.pop()
            elif op == "cm":
                ctm = pikepdf.Matrix(*(float(x) for x in operands)) @ ctm
            elif op == "Tr":
                mode = int(operands[0])
            elif op in SHOW and mode not in (3, 7) or op in PAINT:
                state["visible"] = True
            elif op == "Do":
                item = resources.get("/XObject", {}).get(str(operands[0]))
                if item is None:
                    raise NotScan
                if item.get("/Subtype") == "/Form":
                    inner = pikepdf.Matrix(*(float(x) for x in item.get("/Matrix", [1, 0, 0, 1, 0, 0])))
                    walk(item, item.get("/Resources", resources), inner @ ctm, depth + 1)
                else:
                    corners = [ctm.transform(corner) for corner in ((0, 0), (0, 1), (1, 0), (1, 1))]
                    x0, x1 = (f(max(left, min(right, float(c[0]))) for c in corners) for f in (min, max))
                    y0, y1 = (f(max(bottom, min(top, float(c[1]))) for c in corners) for f in (min, max))
                    state["boxes"].append((x1 - x0) * (y1 - y0))
                    if state["boxes"][-1] >= 0.9 * area and not item.get("/ImageMask") and "/SMask" not in item and "/Mask" not in item:
                        state["visible"] = False
    try:
        walk(page, page.resources, pikepdf.Matrix(), 0)
    except (NotScan, pikepdf.PdfError, ValueError, TypeError, IndexError, AttributeError):
        return False
    return not state["visible"] and sum(state["boxes"]) >= 0.5 * area


def render(path, numbers):
    """Yield (page number, darkness mask) for these pages."""
    with tempfile.TemporaryDirectory(prefix="deskew-") as work:
        runs = []
        for n in sorted(numbers):
            if runs and n == runs[-1][-1] + 1 and len(runs[-1]) < CHUNK:
                runs[-1].append(n)
            else:
                runs.append([n])

        def one(run):
            stem = f"{work}/{run[0]}"
            subprocess.run(["nice", "pdftoppm", "-gray", "-cropbox", "-scale-to", str(PIXELS), "-f", str(run[0]), "-l", str(run[-1]),
                            str(path), stem], stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                           check=True, timeout=600)
            found = []
            for file in Path(work).glob(f"{run[0]}-*.pgm"):
                with Image.open(file) as image:
                    gray = np.asarray(image.convert("L")).astype(np.int16)
                file.unlink()
                paper, black = np.median(gray), np.percentile(gray, 0.5)
                found.append((int(re.search(r"-(\d+)\.pgm$", file.name)[1]), gray < (paper + black) / 2))
            return found
        with ThreadPoolExecutor(min(6, os.cpu_count() or 1)) as pool:
            for found in pool.map(one, runs):
                yield from found


def sharpness(x, y, degrees):
    line = y - x * math.tan(math.radians(degrees))
    profile = np.bincount((line - line.min()).astype(np.int64)).astype(float)
    return float((np.diff(profile) ** 2).sum())


def best(x, y, centre, span, step):
    angles = np.arange(centre - span, centre + span + step / 2, step)
    scores = [sharpness(x, y, angle) for angle in angles]
    return float(angles[int(np.argmax(scores))]), max(scores)


def tilt(ink):
    """Degrees by which the lines of text sink to the right, or 0 if there is no clear answer."""
    height, width = ink.shape
    edge = (slice(int(height * .03), int(height * .97)), slice(int(width * .04), int(width * .96)))  # dark scan borders
    y, x = np.nonzero(ink[edge])
    if len(y) < INK[0] or len(y) > INK[1] * ink.size:
        return 0.0
    y = y + np.random.default_rng(0).random(len(y))  # else whole pixels favor exactly 0 degrees
    angle, _ = best(x, y, 0, MAX + 1, 0.25)
    angle, score = best(x, y, angle, 0.25, 0.05)
    if not MIN <= abs(angle) <= MAX or score < GAIN * sharpness(x, y, 0):
        return 0.0
    for part, middle in ((x, np.median(x)), (y, np.median(y))):
        halves = [best(x[side], y[side], angle, 1, 0.1)[0] for side in (part < middle, part >= middle)]
        if max(abs(half - angle) for half in halves) > AGREE:
            return 0.0
    return angle


def overflow(ink, angle):
    """How far, as a fraction of the longest side, would straightening move ink off the page?"""
    height, width = ink.shape
    y, x = np.nonzero(ink)
    x, y, t = x - width / 2, y - height / 2, math.radians(angle)
    across, down = x * math.cos(t) + y * math.sin(t), y * math.cos(t) - x * math.sin(t)
    return max(0.0, np.abs(across).max() - width / 2 + 1, np.abs(down).max() - height / 2 + 1) / max(height, width)


def straighten(page, angle, spill):
    left, bottom, right, top = (float(x) for x in page.cropbox)
    margin = math.ceil(spill * max(right - left, top - bottom))
    cx, cy, t = (left + right) / 2, (bottom + top) / 2, math.radians(angle)
    c, s = math.cos(t), math.sin(t)
    matrix = pikepdf.Matrix(c, s, -s, c, cx - c * cx + s * cy, cy - s * cx - c * cy)
    page.contents_add(b"q " + b" ".join(b"%.7f" % v for v in matrix.shorthand) + b" cm\n", prepend=True)
    page.contents_add(b"\nQ")

    def turned(values):
        return [v for i in range(0, len(values), 2) for v in matrix.transform((float(values[i]), float(values[i + 1])))]
    for note in page.obj.get("/Annots", []):
        if len(note.get("/QuadPoints", [])) % 8 == 0 and "/QuadPoints" in note:
            note.QuadPoints = pikepdf.Array([round(v, 3) for v in turned(list(note.QuadPoints))])
        if len(note.get("/Rect", [])) == 4:  # keep its size: it is upright either way
            x0, y0, x1, y1 = (float(v) for v in note.Rect)
            dx, dy = (a - b for a, b in zip(matrix.transform(((x0 + x1) / 2, (y0 + y1) / 2)), ((x0 + x1) / 2, (y0 + y1) / 2)))
            note.Rect = pikepdf.Array([round(v, 3) for v in (x0 + dx, y0 + dy, x1 + dx, y1 + dy)])
    if margin:
        boxes = {"/MediaBox": list(page.mediabox)}  # (may be inherited from the page tree)
        boxes.update((name, list(page.obj[name])) for name in ("/CropBox", "/TrimBox", "/BleedBox", "/ArtBox") if name in page.obj)
        if "/CropBox" not in boxes and [float(x) for x in page.cropbox] != [float(x) for x in page.mediabox]:
            boxes["/CropBox"] = list(page.cropbox)
        for name, box in boxes.items():
            page.obj[name] = pikepdf.Array([round(float(v) + d, 4) for v, d in zip(box, (-margin, -margin, margin, margin))])


def measure(path):
    """{page number: (tilt, overflow)} of the pages to straighten."""
    with pikepdf.open(path) as pdf:
        if pdf.is_encrypted or signed(pdf):
            return {}
        scans = [n for n, page in enumerate(checked_pages(pdf), 1) if is_scan(page)]
    found = {}
    for n, ink in render(path, scans):
        if angle := tilt(ink):
            found[n] = angle, overflow(ink, angle), int(ink.sum())
    return found


def process(path, check=False):
    """Straighten a PDF in place. Returns {page number: tilt}."""
    pages = measure(path)
    if check:
        return {n: page[0] for n, page in pages.items()}
    while pages:
        fd, tmp = tempfile.mkstemp(dir=os.path.dirname(os.path.abspath(path)), prefix=".deskew-", suffix=".tmp")
        os.close(fd)
        try:
            before = os.stat(path)
            with pikepdf.open(path) as pdf:
                count, xmp = len(pdf.pages), metadata_bytes(pdf)
                for n, (angle, spill, _) in pages.items():
                    straighten(pdf.pages[n - 1], angle, spill)
                pdf.save(tmp, fix_metadata_version=False)
            with pikepdf.open(tmp, attempt_recovery=False) as saved:
                if sum(1 for _ in checked_pages(saved)) != count or metadata_bytes(saved) != xmp:
                    raise ValueError("page count or XMP metadata changed")
            # Is every page now straight, with its ink still there?
            bad = {n for n, ink in render(tmp, pages) if tilt(ink) or not 0.8 < ink.sum() / pages[n][2] < 1.25}
            if not bad:
                now = os.stat(path)
                if (now.st_ino, now.st_size, now.st_mtime_ns) != (before.st_ino, before.st_size, before.st_mtime_ns):
                    raise ValueError("edited meanwhile; leaving it alone")
                os.chmod(tmp, before.st_mode & 0o7777)
                os.replace(tmp, path)
                break
            pages = {n: page for n, page in pages.items() if n not in bad}
        finally:
            if os.path.exists(tmp):
                os.unlink(tmp)
    return {n: page[0] for n, page in pages.items()}


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--check", action="store_true", help="report tilted pages without modifying files")
    parser.add_argument("files", nargs="+", metavar="PDF")
    args = parser.parse_args()
    status = 0
    for path in args.files:
        try:
            pages = process(path, args.check)
            if pages:
                worst = max(pages, key=lambda n: abs(pages[n]))
                print(f"{'Found' if args.check else 'Straightened'} {len(pages)} tilted page(s): {path} (worst: p. {worst}, "
                      f"{abs(pages[worst]):.2f}°)", flush=True)
        except (OSError, pikepdf.PdfError, ValueError, subprocess.SubprocessError) as e:
            print(f"{path}: {e}", file=sys.stderr)
            status = 1
    return status


if __name__ == "__main__":
    sys.exit(main())
