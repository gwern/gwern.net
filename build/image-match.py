#!/usr/bin/env python3
# License: CC-0
"""Find and verify candidates for a still image. No uploads or archive edits.

  image-match.py saved.jpg original.jpg other-copies/
  image-match.py --duplicates drawings/ scans/ --exclude-findimagedupes
  image-match.py saved.jpg --wiki --details --json
  image-match.py detail.png --wiki --crop --cache ~/.cache/image-match.sqlite
  image-match.py saved.jpg --patreon hausofdecline --month 2023-09

Requires Pillow, NumPy, SciPy; Patreon also uses requests. Scores rank
candidates and are not probabilities. Check the image and the post before crediting a source.
See image-match.md for search coverage, date semantics and examples.
"""

# TODO (2026-12-23): extend `--duplicates` to replace findimagedupes for routine checks of large image collections.
#
# Why: findimagedupes 2.20.1 compares every pair of fingerprints on one core, rewrites its whole database on each `--prune`,
# can hang forever loading a damaged database, and has no memory of reviewed pairs, so the same false positives return.
# `--duplicates` already has a cache, an index instead of all pairs, crops & flips, and a check of the actual pixels.
#
# Steps, in order. 1--4 need no neural net & may be enough:
# 1. Remember decisions: store pairs judged "not duplicates" (by pixel hash, so renames do not matter) & omit them.
#    Design: after review, `--reject report.tsv --cache DB` records each pair whose files both still exist; `--unreject` undoes it.
#    Refuse exact pairs: both sides have the same hash, so rejecting one would hide every later copy of that image.
# 2. Incremental: verify only pairs with a new or changed image. The cache now saves decoding, but every run reverifies all.
#    Design: cache each `verify_pair` result, including failures, by both pixel hashes, flip & settings; commit often, so that an
#    interrupted run resumes. `candidate_pairs` would still scan everything: time it at full scale, & limit it to new images if slow.
# 3. Parallelize decoding & verification, which run one image at a time.
# 4. Local differences: "strong" allows 2% of pixels to differ, enough to hide a changed face or caption. Find the most
#    different block, not just the whole-image average, & demote such pairs to a separate "variant" class.
# 5. Optional: embeddings as a second source of candidates, cached per file & model version. `verify_pair` rejects recolored
#    or watermarked copies, so matches found only by embedding need their own "edited" class, not a looser threshold.
# Then compare with findimagedupes on hand-labeled pairs (false positives & misses), & drop `--exclude-findimagedupes`.
#
# Embeddings should improve recall (heavy edits), not precision: they are trained to ignore small changes. No index is needed:
# at 200,000 images, brute force over all pairs in C on 6 laptop cores took an estimated 1--9 minutes (64--512 int8 dimensions),
# & 200 new images against the rest, ~1 second or less. Decoding & embedding every image once will dominate (not measured).
#
# Candidate model: CopyNCE (Lu et al 2025, ICCV; https://arxiv.org/abs/2602.17484 , https://github.com/eddielyc/CopyNCE )
# - Code & weights are Apache-2.0. Only the 2 base ViT-S/16 224px checkpoints are public (on Google Drive, so keep a copy & its
#   SHA-256): a descriptor (1 vector per image, cosine similarity; use for candidates) & a matcher (scores a pair jointly, so
#   only for reranking a shortlist). Trained on DISC21 with flips, crops, overlays, color changes, blur & recompression.
# - DISC21 results from the paper (micro-AP / recall at 90% precision; SN = score normalization):
#     CopyNCE descriptor 70.5 / 63.6, with SN 72.6 / 68.4; matcher 83.5 / 75.4
#     SSCD ResNet-50     61.5 / 38.3, with SN 72.5 / 63.1 (Pizzi et al 2022; repository archived 2023)
#   SN needs embeddings of a background image set; try a fixed sample of the collection. Skip the matcher's "local crop
#   ensembling": 260x the cost.
# - WARNING: the README says the released models may miss "straightforward cases of direct image copying" or "recall strange false
#   positives", & calls fine-tuning "highly necessary" before real use. So never let it replace the exact & pixel checks.
# - Fine-tuning (untested) looks feasible on a laptop CPU, as ViT-S is only 22M parameters (87MB). Measured with random weights,
#   PyTorch, 6 threads, power-saver mode & a heavily loaded machine: ~3 images/second to embed (18 hours per 200,000; should be
#   much faster when idle), & training costs ~5x embedding per image view. So 20,000 images x 2 views x 3 epochs = ~3 full
#   embedding runs. Their own recipe assumes DISC21 & 8 A100s, but a mostly static collection may be trained on directly:
#   positives = synthetic edits of our own images; hard negatives = the pairs rejected in step 1. Remove exact & "strong" duplicates
#   first, or they become false negatives; hold out reviewed pairs for evaluation; re-embed everything after each new version.
# - No published results on illustrations or line art, & none found on similar-but-distinct pairs beyond DISC21/NDEC photos.
# - requirements.txt pins PyTorch 2.1 & Python 3.8-era packages; inference should need only the ViT code. Load the pickled
#   checkpoint with `torch.load(..., weights_only=True)`, then export to ONNX to avoid needing PyTorch at runtime.
# Test SSCD (`sscd_disc_mixup`, 512 dimensions, cosine >0.75 = 90% precision on DISC21) beside it as the baseline; adopt neither
# unless it finds real duplicates which steps 1--4 miss.

import argparse
import base64
import csv
import datetime
import hashlib
import io
import json
import os
import re
import sqlite3
import subprocess
import sys
import warnings
from dataclasses import dataclass
from functools import cached_property
from pathlib import Path
from urllib.parse import unquote, urlsplit

import numpy as np
from PIL import Image, ImageOps
from scipy.ndimage import gaussian_filter

warnings.simplefilter("error", Image.DecompressionBombWarning)
ERRORS = (OSError, ValueError, SyntaxError, Image.DecompressionBombError, Image.DecompressionBombWarning)
EXTENSIONS = {".jpg", ".jpeg", ".png", ".gif", ".webp", ".bmp", ".tif", ".tiff"}
SIDE = 192
SKETCH = 32


def size_for(size, limit):
    return tuple(max(1, round(k * limit / max(size))) for k in size)


def raster(source, sketch=False):
    with Image.open(source) as im:
        if getattr(im, "is_animated", False) or getattr(im, "n_frames", 1) > 1:
            raise ValueError("not a single still image")
        if im.width * im.height > 60_000_000:
            raise ValueError("over 60 megapixels")
        if sketch:
            im.draft("L", (48, 48))
        im = ImageOps.exif_transpose(im)
        if im.mode == "RGBA" or (im.mode == "L" and "transparency" not in im.info):
            return im
        return im.convert("RGBA")


def grey(im, size):
    small = im.resize(size, Image.Resampling.LANCZOS)
    if small.mode == "RGBA":
        white = Image.new("RGBA", size, "white")
        small = Image.alpha_composite(white, small).convert("L")
    return np.asarray(small, dtype=np.uint8)


def pixel_hash(im):
    # Use the same displayed RGBA8 representation for RGB and greyscale files.
    h = hashlib.sha256()
    for top in range(0, im.height, 256):
        strip = im.crop((0, top, im.width, min(im.height, top + 256)))
        h.update(strip.convert("RGBA").tobytes())
    return h.digest()


def file_hash(path):
    with path.open("rb") as f:
        return hashlib.file_digest(f, "sha256").digest()


def unit(arr):
    a = np.asarray(arr, float)
    centered = a - a.mean()
    norm = np.sqrt(np.sum(centered * centered))
    return centered / norm if norm > 1e-7 else None


def correlation(a, b):
    if a is None or b is None:
        return None
    return min(1.0, max(-1.0, float(np.sum(a * b))))


def scales(a):
    for sigma in (0, 0.6, 1, 1.7, 2.5, 3.5, 4.5, 6, 8, 10, 14, 17, 20, 24, 30, 36):
        yield sigma, unit(gaussian_filter(a, sigma, mode="nearest") if sigma else a)


def box_sum(integral, h, w):
    return (integral[h:, w:] - integral[:-h, w:]) - (integral[h:, :-w] - integral[:-h, :-w])


def integral(a):
    return np.pad(a.cumsum(0).cumsum(1), ((1, 0), (1, 0)))


def crop_search(needle, haystack):
    """Sliding normalized cross-correlation on an aspect-preserving pyramid."""
    from scipy.signal import fftconvolve

    # Low-pass both before searching a small grid to limit aliasing.
    src = Image.fromarray(gaussian_filter(needle.astype(float), 1.5).astype("uint8"))
    target = Image.fromarray(gaussian_filter(haystack.astype(float), 1.5).astype("uint8"))
    target.thumbnail((112, 112), Image.Resampling.LANCZOS)
    scene = np.asarray(target, dtype=float)
    H, W = scene.shape
    w, h = src.size
    largest = min(W / w, H / h)
    smallest = np.sqrt(0.20 * H * W / (h * w))
    if smallest > largest:
        return None
    sums, squares = integral(scene), integral(scene * scene)
    shapes = {(round(w * k), round(h * k)) for k in np.geomspace(largest, smallest, 24)}
    best = None
    for x, y in sorted(shapes, reverse=True):
        if min(x, y) < 12 or x * y > 0.98 * W * H:
            continue
        template = unit(src.resize((x, y), Image.Resampling.LANCZOS))
        if template is None:
            continue
        variance = box_sum(squares, y, x) - box_sum(sums, y, x) ** 2 / (x * y)
        numerator = fftconvolve(scene, template[::-1, ::-1], mode="valid")
        scores = numerator / np.sqrt(np.maximum(variance, 1.0))
        j, i = np.unravel_index(scores.argmax(), scores.shape)
        score = float(scores[j, i])
        if best is None or score > best[0]:
            best = (min(1.0, score), [round(float(n), 5) for n in (i / W, j / H, (i + x) / W, (j + y) / H)])
    return best


@dataclass
class Reference:
    path: Path
    size: tuple
    digest: bytes
    pixels: bytes
    sample: np.ndarray

    @cached_property
    def base(self):
        return unit(self.sample)

    @cached_property
    def versions(self):
        return list(scales(self.sample))[1:]

    @classmethod
    def read(cls, path):
        im = raster(path)
        sample = grey(im, size_for(im.size, SIDE)).astype(float)
        return cls(path, im.size, file_hash(path), pixel_hash(im), sample)

    def compare(self, path, crop=False, remote=None, blur=False):
        """The optional remote tuple is (preview bytes, original size, post)."""
        if remote:
            preview, dimensions, post = remote
            im = raster(io.BytesIO(preview))
        else:
            im = raster(path)
            dimensions, post = im.size, {}
        w, h = dimensions
        row = {
            "score": None,
            "comparison": "no-contrast",
            "dimensions": f"{w}x{h}",
            "published_at": post.get("published_at") or "",
            "title": post.get("title") or "",
            "source": str(path),
            "raw_score": None,
        }
        if remote:
            row["preview_size"] = f"{im.width}x{im.height}"
        if not remote and im.size == self.size:
            if file_hash(path) == self.digest:
                return dict(row, score=1.0, comparison="same-bytes", raw_score=1.0)
            if pixel_hash(im) == self.pixels:
                return dict(row, score=1.0, comparison="same-pixels", raw_score=1.0)
        sample = grey(im, self.sample.shape[::-1]).astype(float)
        u = unit(sample)
        raw = correlation(self.base, u)
        if raw is None:
            return row
        score, kind, extra = raw, "scaled", {}
        for sigma, a in self.versions if remote or blur else []:
            r = correlation(a, u)
            if r is not None and r > score:
                score, kind, extra = (r, "blurred", {"sigma": sigma, "blurred_side": "query"})
        # Handle a blurry query too. Patreon previews are the low-detail side.
        if not remote and blur and raw < 0.985:
            for sigma, a in scales(sample):
                r = correlation(self.base, a)
                if r is not None and r > score:
                    score, kind, extra = (r, "blurred", {"sigma": sigma, "blurred_side": "candidate"})
        if crop and raw < 0.995:
            native = grey(im, size_for(im.size, SIDE))
            for side, small, large in [("candidate", self.sample, native), ("query", native, self.sample)]:
                best = crop_search(small, large)
                if best and best[0] > score:
                    score, kind = best[0], "crop"
                    extra = {"crop_in": side, "box": best[1]}
        return dict(row, comparison=kind, score=round(score, 6), raw_score=round(raw, 6), **extra)


def cache_key(path):
    st = path.stat()
    return (str(path), st.st_dev, st.st_ino, st.st_size, st.st_mtime_ns, st.st_ctime_ns)


def open_cache(path):
    if path.is_symlink() or (path.exists() and not path.is_file()):
        raise ValueError("cache must be a regular SQLite file")
    if not path.exists():
        path.touch(mode=0o600, exist_ok=False)
    db = sqlite3.connect(path, timeout=15)
    try:
        tables = {r[0] for r in db.execute("SELECT name FROM sqlite_master WHERE type='table'")}
        if tables - {"sketch_v1", "batch_v1"}:
            raise ValueError("use a dedicated image-match cache")
        return db
    except Exception:
        db.close()
        raise


def sketch_bytes(path, db):
    # Key only the derived thumbnail. Every finalist is decoded from its original.
    if db is not None:
        key = cache_key(path)
        hit = db.execute(
            "SELECT pixels FROM sketch_v1 WHERE path=? AND dev=? AND inode=? AND size=? AND mtime=? AND ctime=?",
            key,
        ).fetchone()
        if hit and isinstance(hit[0], bytes) and len(hit[0]) == SKETCH**2:
            return hit[0]
    pixels = grey(raster(path, sketch=True), (SKETCH, SKETCH)).tobytes()
    if db is not None:
        db.execute("INSERT OR REPLACE INTO sketch_v1 VALUES (?,?,?,?,?,?,?)", (*key, pixels))
    return pixels


def live_original(root, name):
    url = unquote(name)
    if not url.startswith("/doc/") or url.startswith("/doc/www/") or ".." in url.split("/"):
        return None
    path = root / url[1:]
    if not path.is_file() or path.is_symlink() or not path.resolve().is_relative_to(root / "doc"):
        return None
    return path


def wiki_files(ref, args, problems):
    folder = args.root / "metadata/thumbnail/256px"
    if not folder.is_dir():
        raise ValueError(f"no thumbnail directory at {folder}")
    paths, blobs = [], []
    stale = 0
    db = None
    try:
        if args.cache:
            db = open_cache(args.cache)
            db.execute(
                "CREATE TABLE IF NOT EXISTS sketch_v1 (path TEXT PRIMARY KEY, dev INTEGER, "
                "inode INTEGER, size INTEGER, mtime INTEGER, ctime INTEGER, pixels BLOB)"
            )
        for thumb in sorted(folder.iterdir()):
            if not thumb.name.lower().startswith("%2fdoc%2f") or thumb.is_symlink() or not thumb.is_file():
                continue
            try:
                original = live_original(args.root, thumb.name)
                if original is None:
                    stale += 1
                    continue
                if original == ref.path:
                    continue
                blobs.append(sketch_bytes(thumb, db))
                paths.append(original)
            except ERRORS as exc:
                problems.append(f"{thumb.name}: {exc}")
        if db is not None:
            db.commit()
    finally:
        if db is not None:
            db.close()
    if not paths:
        print("wiki: no live /doc/ candidates", file=sys.stderr)
        return []
    # Search both unblurred and softened references. Keep memory bounded per batch.
    a = np.asarray(Image.fromarray(ref.sample.astype("uint8")).resize((SKETCH, SKETCH)), float)
    filters = [unit(gaussian_filter(a, s, mode="nearest")) for s in ((0, 1, 3) if args.blur else (0,))]
    if filters[0] is None:
        raise ValueError("a flat query cannot rank thumbnails, compare named files instead")
    scores = []
    for start in range(0, len(paths), 512):
        m = np.frombuffer(b"".join(blobs[start : start + 512]), np.uint8).reshape(-1, SKETCH**2).astype(float)
        reverse = np.full(len(m), -1.0)
        if args.blur:
            # The query may itself be a low-detail preview. Smooth candidates too.
            coarse = gaussian_filter(m.reshape(-1, SKETCH, SKETCH), (0, 3, 3), mode="nearest").reshape(m.shape)
            coarse -= coarse.mean(axis=1, keepdims=True)
            coarse /= np.maximum(1e-7, np.sqrt((coarse * coarse).sum(1, keepdims=True)))
            reverse = (coarse * filters[0].ravel()).sum(1)
        m -= m.mean(axis=1, keepdims=True)
        m /= np.maximum(1e-7, np.sqrt((m * m).sum(axis=1, keepdims=True)))
        scores.extend(np.maximum.reduce([reverse] + [(m * f.ravel()).sum(1) for f in filters if f is not None]))
    order = sorted(range(len(paths)), key=lambda i: -scores[i])
    selected = [paths[i] for i in order[: args.shortlist]]
    print(
        f"wiki: {len(paths)} thumbnails, {stale} missing or excluded, {len(selected)} originals shortlisted",
        file=sys.stderr,
    )
    return selected


def months(value):
    def number(s):
        d = datetime.date.fromisoformat(s + "-01")
        return 12 * d.year + d.month - 1

    if not re.fullmatch(r"[0-9]{4}-[0-9]{2}(?::[0-9]{4}-[0-9]{2})?", value):
        raise ValueError("month format must be YYYY-MM or YYYY-MM:YYYY-MM")
    start, _, end = value.partition(":")
    first, last = number(start), number(end or start)
    if not 0 <= last - first < 36:
        raise ValueError("specify 1 to 36 consecutive months in chronological order")
    for n in range(first, last + 1):
        yield f"{n // 12:04d}-{n % 12 + 1:02d}"


def fetch(session, url, **params):
    with session.get(url, params=params, timeout=(6, 20), stream=True, allow_redirects=False) as r:
        if r.status_code != 200:
            raise ValueError(f"{urlsplit(url).hostname} returned HTTP {r.status_code}")
        data = bytearray()
        for chunk in r.iter_content(65536):
            data.extend(chunk)
            if len(data) > 12_000_000:
                raise ValueError("response exceeds 12 MB")
        return data


def posts(session, creator, period):
    if not re.fullmatch(r"[a-zA-Z0-9_.-]+", creator) or creator in (".", ".."):
        raise ValueError("pass a Patreon handle or numeric campaign ID")
    campaign = creator
    if not creator.isdecimal():
        html = fetch(session, f"https://www.patreon.com/{creator}/sitemap")
        ids = set(re.findall(rb'"campaignId"\s*:\s*"?(\d+)', html.replace(b"\\", b"")))
        if len(ids) != 1:
            raise ValueError("ambiguous or missing campaign ID, use the numeric ID")
        campaign = ids.pop().decode()
    for month in months(period):
        params = {
            "filter[campaign_id]": campaign,
            "filter[month]": month,
            "filter[is_draft]": "false",
            "page[count]": 50,
            "fields[post]": "title,url,published_at,image,thumbnail",
            "sort": "-published_at",
        }
        seen, cursors = set(), set()
        while True:
            page = json.loads(fetch(session, "https://www.patreon.com/api/posts", **params))
            for item in page["data"]:
                if item["id"] in seen:
                    raise ValueError("pagination repeated a post")
                seen.add(item["id"])
                a = item["attributes"]
                t = a.get("thumbnail") or a.get("image") or {}
                url = t.get("default") or t.get("url")
                if url and t.get("width") and t.get("height"):
                    yield (int(t["width"]), int(t["height"])), url, a
            paging = page.get("meta", {}).get("pagination", {})
            cursor = (paging.get("cursors") or {}).get("next")
            if not cursor:
                if (paging.get("total") or 0) > len(seen):
                    raise ValueError("incomplete post listing")
                break
            if cursor in cursors:
                raise ValueError("pagination repeated a cursor")
            cursors.add(cursor)
            params["page[cursor]"] = cursor


def remote_matches(ref, args, problems):
    import requests

    count = selected = 0
    with requests.Session() as session:
        session.trust_env = False  # anonymous, ignore .netrc
        for (w, h), url, post in posts(session, args.patreon, args.month):
            count += 1
            if min(w, h) <= 0 or abs(w * ref.size[1] / (h * ref.size[0]) - 1) > args.aspect:
                continue
            selected += 1
            host = urlsplit(url)
            if host.scheme != "https" or not (host.hostname or "").endswith(".patreonusercontent.com"):
                raise ValueError("unexpected public preview host")
            try:
                preview = fetch(session, url)
                yield ref.compare(post["url"], False, (preview, (w, h), post))
            except ERRORS as exc:
                problems.append(f"{post['url']}: preview failed ({type(exc).__name__})")
                if "HTTP 429" in str(exc):
                    break
    print(f"Patreon: {count} previews listed, {selected} within aspect tolerance", file=sys.stderr)


def details(rows, root, problems):
    """Read public attribution fields for finalists. Never merge conflicting sources."""
    local = {r["source"]: r for r in rows if "preview_size" not in r}
    if not local:
        return
    keys = {}
    for path, row in local.items():
        if Path(path).is_relative_to(root / "doc"):
            url = "/" + Path(path).relative_to(root).as_posix()
            row["url"] = url
            keys[url] = row
    try:
        cmd = [
            "exiftool",
            "-j",
            "-G1",
            "-XMP-dc:Title",
            "-XMP-dc:Creator",
            "-EXIF:Artist",
            "-XMP-dc:Date",
            "-XMP-dc:Source",
            "-XMP-dc:Description",
            "--",
        ]
        p = subprocess.run(cmd + list(local), capture_output=True, timeout=60, check=True)
        for fields in json.loads(p.stdout):
            path = fields.pop("SourceFile")
            local[path]["embedded"] = fields
    except (OSError, ValueError, KeyError, subprocess.SubprocessError) as exc:
        problems.append(f"exiftool: {exc}")
    if not keys:
        return
    try:
        cmd = ["gtx-inspect", "--metadata", str(root / "metadata"), *keys]
        p = subprocess.run(cmd, capture_output=True, timeout=120, check=False)
        if p.returncode not in (0, 1):
            raise ValueError(p.stderr.decode(errors="replace")[:240])
        for line in p.stdout.splitlines():
            entry = json.loads(line)
            row = keys[entry["url"]]
            win = entry["winner"]
            row["gtx"] = None if win is None else {k: win[k] for k in ("title", "author", "date", "location")}
        if any("gtx" not in row for row in keys.values()):
            raise ValueError("incomplete response")
    except (OSError, ValueError, KeyError, subprocess.SubprocessError) as exc:
        problems.append(f"gtx-inspect: {exc}")


def local_paths(args, ref, problems):
    for path in args.candidates:
        if path.is_dir():
            for p in sorted(path.iterdir()):
                if (
                    p.suffix.lower() in EXTENSIONS
                    and p.is_file()
                    and not p.is_symlink()
                    and p.resolve() != ref.path
                ):
                    yield p.resolve()
        else:
            yield path.resolve()
    if args.wiki:
        yield from wiki_files(ref, args, problems)


def print_tsv(rows, keys):
    writer = csv.DictWriter(sys.stdout, fieldnames=keys, delimiter="\t", lineterminator="\n")
    writer.writeheader()
    for row in rows:
        writer.writerow(
            {k: json.dumps(v, ensure_ascii=False) if isinstance(v, (list, dict)) else v for k, v in row.items()}
        )


def print_results(rows, args):
    if args.json:
        print(json.dumps(rows, indent=2, ensure_ascii=False, allow_nan=False))
        return
    keys = ["score", "comparison", "dimensions", "published_at", "title", "source", "raw_score"]
    keys += [
        k
        for k in ("sigma", "blurred_side", "crop_in", "box", "preview_size", "url", "embedded", "gtx")
        if any(k in row for row in rows)
    ]
    print_tsv(rows, keys)


# Batch search. Use one representative per decoded image to keep repeated
# logos and exact copies from multiplying the number of expensive comparisons.
@dataclass
class Entry:
    path: Path
    width: int
    height: int
    digest: bytes
    pixels: bytes
    sketch: bytes

    @property
    def dimensions(self):
        return f"{self.width}x{self.height}"


def batch_paths(roots, wiki, problems):
    paths = set()

    def failed(exc):
        problems.append(str(exc))

    for root in roots:
        if root.is_symlink():
            continue
        root = root.resolve()
        if root.is_file():
            paths.add(root)
        elif root.is_dir():
            for base, dirs, files in os.walk(root, onerror=failed):
                if root == wiki and Path(base) == wiki and "www" in dirs:
                    dirs.remove("www")
                for name in files:
                    p = Path(base) / name
                    if p.suffix.lower() in EXTENSIONS and not p.is_symlink() and p.is_file():
                        paths.add(p)
        else:
            problems.append(f"{root}: expected a file or directory")
    return sorted(paths)


def batch_index(paths, cache, problems):
    db = open_cache(cache) if cache else None
    entries = []
    try:
        if db is not None:
            db.execute(
                "CREATE TABLE IF NOT EXISTS batch_v1 (path TEXT PRIMARY KEY, dev INTEGER, inode INTEGER, "
                "size INTEGER, mtime INTEGER, ctime INTEGER, width INTEGER, height INTEGER, "
                "digest BLOB, pixels BLOB, sketch BLOB)"
            )
        for path in paths:
            try:
                if db is not None:
                    key = cache_key(path)
                    hit = db.execute(
                        "SELECT width,height,digest,pixels,sketch FROM batch_v1 "
                        "WHERE path=? AND dev=? AND inode=? AND size=? AND mtime=? AND ctime=?",
                        key,
                    ).fetchone()
                    if hit and all(isinstance(x, bytes) and len(x) == n for x, n in zip(hit[2:], (32, 32, 256))):
                        entries.append(Entry(path, *hit))
                        continue
                im = raster(path)
                pixels = pixel_hash(im)
                # Reduce large originals before the final Lanczos resize.
                small = im.reduce(max(1, min(im.size) // 64))
                data = (*im.size, file_hash(path), pixels, grey(small, (16, 16)).tobytes())
                if db is not None:
                    if cache_key(path) != key:
                        raise ValueError("file changed while indexing")
                    db.execute("INSERT OR REPLACE INTO batch_v1 VALUES (?,?,?,?,?,?,?,?,?,?,?)", (*key, *data))
                    if len(entries) % 512 == 0:
                        db.commit()
                entries.append(Entry(path, *data))
            except ERRORS as exc:
                problems.append(f"{path}: {exc}")
        if db is not None:
            db.commit()
    finally:
        if db is not None:
            db.close()
    return entries


def views(crop):
    """Left, top, width, height in a 16 × 16 sketch. Include one-sided trims."""
    yield 0, 0, 16, 16
    if crop:
        for side in (15.25, 14.5, 13, 12, 11, 10, 9, 8):
            offsets = (0, (16 - side) / 2, 16 - side)
            for x in offsets:
                yield x, 0, side, 16
                yield 0, x, 16, side
                for y in offsets:
                    yield x, y, side, side


def project(sketches, view):
    """Bilinearly sample a window as zero-mean, unit-length 8 × 8 vectors."""
    left, top, w, h = view
    y, x = np.mgrid[:8, :8]
    x = np.clip(left + (x.ravel() + 0.5) * w / 8 - 0.5, 0, 15)
    y = np.clip(top + (y.ravel() + 0.5) * h / 8 - 0.5, 0, 15)
    result = np.zeros((len(sketches), 64), np.float32)
    for i in (np.floor(x), np.floor(x) + 1):
        for j in (np.floor(y), np.floor(y) + 1):
            indices = (np.minimum(j, 15) * 16 + np.minimum(i, 15)).astype(int)
            weights = ((1 - abs(x - i)) * (1 - abs(y - j))).astype("f")
            result += np.take(sketches, indices, axis=1) * weights
    result -= result.mean(axis=1, keepdims=True)
    result /= np.maximum(1e-7, np.linalg.norm(result, axis=1, keepdims=True))
    return result


def signatures(data, bits):
    # Order tests resist changes in brightness and contrast.
    signs = data[:, bits[:16]] > data[:, bits[16:]]
    return np.packbits(signs, axis=1).copy().view(np.uint16).ravel()


def collisions(data, tables):
    """Probe sorted 16-bit signatures without building a pairwise matrix."""
    for bits, order, offsets in tables:
        keys = signatures(data, bits).astype(int)
        start = offsets[keys]
        counts = offsets[keys + 1] - start
        # Flat backgrounds and templates can all land in the same bucket.
        counts[counts > 64] = 0
        source = np.repeat(np.arange(len(data)), counts)
        pos = np.arange(len(source)) + (start - counts.cumsum() + counts)[source]
        yield source, order[pos]


def candidate_pairs(entries, crop, flip):
    n = len(entries)
    if n < 2:
        return
    if n <= 12:
        # Even an unusually positioned crop is worth trying on a handful of files.
        for i in range(n):
            for j in range(i + 1, n):
                for mirror in range(1 + flip):
                    yield i, j, bool(mirror)
        return
    sketches = np.frombuffer(b"".join(e.sketch for e in entries), np.uint8).reshape(n, 256)
    aspects = np.array([e.width / e.height for e in entries])
    whole = project(sketches, (0, 0, 16, 16))
    rng = np.random.default_rng(27182)
    tables = []
    for _ in range(12):
        bits = rng.permutation(64)[:32]
        keys = signatures(whole, bits)
        offsets = np.r_[0, np.bincount(keys, minlength=65536).cumsum()]
        tables.append((bits, keys.argsort(kind="stable"), offsets))
    seen = set()
    for start in range(0, n, 2048):
        block = sketches[start : start + 2048]
        for view in views(crop):
            data = project(block, view)
            for mirror in range(1 + flip):
                if mirror:
                    data = data.reshape(-1, 8, 8)[:, :, ::-1].reshape(-1, 64)
                for a, b in collisions(data, tables):
                    ratio = aspects[a + start] * view[2] / (aspects[b] * view[3])
                    ok = (a + start != b) & (ratio > 0.88) & (ratio < 1.14)
                    a, b = a[ok], b[ok]
                    good = np.einsum("ij,ij->i", data[a], whole[b]) >= 0.93
                    for i, j in zip(a[good] + start, b[good]):
                        key = (min(i, j), max(i, j), bool(mirror))
                        if key not in seen:
                            seen.add(key)
                            yield key


FRAME = (0.0, 0.0, 1.0, 1.0)


def rectangle(size, box):
    return tuple(x * d for x, d in zip(box, size * 2))


def refine_box(scene, target, initial):
    """Fit four edges by weighted least squares, within 3.2% of the coarse match."""
    origin = np.array(initial)
    box = origin.copy()
    for side in (96, 192, 384):
        size = size_for(target.size, side)
        if min(size) < 3:
            continue
        src = scene.resize(size_for(scene.size, side), Image.Resampling.LANCZOS).convert("L")
        dest = np.asarray(target.resize(size, Image.Resampling.LANCZOS).convert("L"), np.float32)
        y, x = np.mgrid[: size[1], : size[0]].astype("f")
        x, y = (x + 0.5) / size[0], (y + 0.5) / size[1]
        for _ in range(6):
            sample = src.transform(
                size, Image.Transform.EXTENT, rectangle(src.size, box), Image.Resampling.BILINEAR
            )
            values = np.asarray(sample, np.float32)
            gy, gx = np.gradient(values)
            residual = dest - values
            residual -= residual.mean()
            # Interpolate the contribution of each edge at each pixel. Downweight
            # large differences so local edits do not drag the rectangle around.
            jac = np.stack([gx * (1 - x), gy * (1 - y), gx * x, gy * y]).reshape(4, -1)
            weighted = jac * np.minimum(1.0, 18 / (abs(residual.ravel()) + 0.01))
            normal = np.einsum("ik,jk->ij", jac, weighted)
            rhs = np.einsum("ik,k->i", weighted, residual.ravel())
            step = np.linalg.solve(normal + 10 * np.eye(4), rhs)
            delta = 0.86 * step * np.tile((box[2:] - box[:2]) / size, 2)
            box = np.clip(np.clip(box + delta, origin - 0.032, origin + 0.032), 0.0, 1.0)
            if max(abs(step)) < 0.012:
                break
    return tuple(float(x) for x in box)


def displayed(im):
    if im.mode == "L":
        return im.convert("RGB")
    white = Image.new("RGB", im.size, "white")
    white.paste(im, mask=im.getchannel("A"))
    return white


def verify_pair(a, b, flip, crop, minimum):
    """Check an indexed pair against the two originals, including color and detail."""
    left, right = raster(a.path), raster(b.path)
    if flip:
        left = left.transpose(Image.Transpose.FLIP_LEFT_RIGHT)
    x = grey(left, size_for(left.size, SIDE))
    y = grey(right, size_for(right.size, SIDE))
    raw = correlation(unit(x), unit(grey(right, x.shape[::-1])))
    if raw is None:
        return None
    # Always check the whole frame. A spurious high crop score can otherwise
    # conceal a better match once we compare the fine detail.
    options = [("a", left, right, FRAME)]
    if crop and raw < 0.995:
        for side, scene, target, large, small in (("a", left, right, x, y), ("b", right, left, y, x)):
            hit = crop_search(small, large)
            if hit and hit[0] > raw and hit[0] >= min(0.92, minimum):
                options.append((side, scene, target, hit[1]))
    best = None
    for side, scene, target, box in options:
        if box == FRAME and raw < min(0.92, minimum):
            continue
        size = size_for(target.size, min(512, max(target.size), max(scene.size)))
        if min(size) < 2:
            continue
        sample = displayed(target.resize(size, Image.Resampling.LANCZOS))
        v = np.asarray(sample.convert("L"), float)
        boxes = [box]
        if crop and min(size) > 24 and (box != FRAME or raw < 0.996):
            reduced = displayed(
                scene.resize(size_for(scene.size, min(640, max(scene.size))), Image.Resampling.LANCZOS)
            )
            boxes.append(refine_box(reduced, sample, box))
        for region in boxes:
            part = displayed(scene.resize(size, Image.Resampling.LANCZOS, box=rectangle(scene.size, region)))
            u = np.asarray(part.convert("L"), float)
            score = correlation(unit(u), unit(v))
            if score is None or score < minimum or (best and score <= best["score"]):
                continue
            edges = correlation(unit(np.gradient(u)), unit(np.gradient(v)))
            diff = np.abs(np.asarray(sample, dtype=np.int16) - np.asarray(part, dtype=np.int16))
            mean = float(diff.mean())
            changed = float((diff.max(axis=2) > 24).mean() * 100)
            if edges is None or edges < 0.85 or mean > 12 or changed > 15:
                continue
            strong = score >= 0.995 and edges >= 0.96 and mean <= 5 and changed <= 2
            area = (region[2] - region[0]) * (region[3] - region[1])
            best = {
                "score": round(score, 6),
                "raw_score": round(raw, 6),
                "comparison": "crop" if area < 0.995 else "scaled",
                "confidence": "strong" if strong else "review",
                "flip_a": flip,
                "crop_in": side if region != FRAME else "",
                "box": [round(v, 6) for v in region],
                "retained_pct": round(100 * area, 3),
                "edges": round(edges, 6),
                "mean_abs_rgb": round(mean, 4),
                "pct_pixels_over_24": round(changed, 3),
            }
    return best


def fingerprint_misses(rows):
    """Request fresh fingerprints of finalists only. Never open the user's database."""
    paths = sorted({os.fsencode(r[k]) for r in rows for k in ("file_a", "file_b")})
    fingerprints = {}
    for start in range(0, len(paths), 128):
        batch = paths[start : start + 128]
        try:
            p = subprocess.run(
                ["findimagedupes", "--null", "--no-compare", "--verbosity=fp", "-"],
                input=b"\0".join(batch) + b"\0",
                capture_output=True,
                check=True,
                timeout=300,
            )
        except (OSError, subprocess.SubprocessError) as exc:
            raise ValueError(f"findimagedupes failed: {exc}") from exc
        # Consume each known path literally, including spaces and embedded newlines.
        data = io.BytesIO(p.stdout)
        for path in batch:
            try:
                digest = base64.b64decode(data.read(44), validate=True)
            except ValueError as exc:
                raise ValueError(f"invalid findimagedupes fingerprint for {os.fsdecode(path)!r}") from exc
            if len(digest) != 32 or data.read(len(path) + 3) != b"  " + path + b"\n":
                raise ValueError(f"missing or invalid findimagedupes result for {os.fsdecode(path)!r}")
            fingerprints[os.fsdecode(path)] = int.from_bytes(digest, "big")
        if data.read():
            raise ValueError("unexpected findimagedupes output")
    for row in rows:
        bits = (fingerprints[row["file_a"]] ^ fingerprints[row["file_b"]]).bit_count()
        if bits > 25:
            yield dict(row, findimagedupes_bits=bits)


def duplicates(args, problems):
    roots = ([args.image] if args.image else []) + args.candidates
    wiki = args.root / "doc" if args.wiki else None
    if wiki:
        roots.append(wiki)
    paths = batch_paths(roots, wiki, problems)
    if args.cache and args.cache.resolve() in paths:
        raise ValueError("cache must be separate from input images")
    entries = batch_index(paths, args.cache, problems)
    rows, unique = [], []
    digests, pixels = {}, {}

    def pair(a, b, hit):
        return dict(
            file_a=str(a.path), file_b=str(b.path), dimensions_a=a.dimensions, dimensions_b=b.dimensions, **hit
        )

    for entry in entries:
        key = (entry.width, entry.height, entry.pixels)
        original = pixels.setdefault(key, entry)
        identical = digests.setdefault(entry.digest, entry)
        if original is entry:
            unique.append(entry)
        else:
            same = identical is not entry
            hit = {
                "comparison": "same-bytes" if same else "same-pixels",
                "confidence": "exact",
                "score": 1.0,
                "raw_score": 1.0,
                "flip_a": False,
                "retained_pct": 100.0,
                "mean_abs_rgb": 0.0,
                "pct_pixels_over_24": 0.0,
            }
            rows.append(pair(identical if same else original, entry, hit))
    print(f"duplicates: {len(entries)} images, {len(unique)} distinct rasters", file=sys.stderr)
    minimum = 0.98 if args.min_score is None else args.min_score
    matches = {}
    for i, j, flip in candidate_pairs(unique, args.crop, args.flip):
        a, b = unique[i], unique[j]
        try:
            hit = verify_pair(a, b, flip, args.crop, minimum)
        except ERRORS as exc:
            problems.append(f"{a.path} and {b.path}: {exc}")
            continue
        old = matches.get((i, j))
        if hit and (
            not old
            or (hit["confidence"] == "strong", hit["score"]) > (old["confidence"] == "strong", old["score"])
        ):
            matches[i, j] = pair(a, b, hit)
    rows.extend(matches.values())
    if args.exclude_findimagedupes:
        rows = list(fingerprint_misses(rows))
    priority = {"exact": 0, "strong": 1, "review": 2}
    rows.sort(key=lambda r: (priority[r["confidence"]], -r["score"], r["file_a"], r["file_b"]))
    return rows[: args.limit] if args.limit else rows


def print_pairs(rows, args):
    if args.json:
        print(json.dumps(rows, indent=2, ensure_ascii=False, allow_nan=False))
        return
    fields = [
        "confidence",
        "comparison",
        "score",
        "file_a",
        "file_b",
        "dimensions_a",
        "dimensions_b",
        "flip_a",
        "crop_in",
        "box",
        "retained_pct",
        "raw_score",
        "edges",
        "mean_abs_rgb",
        "pct_pixels_over_24",
    ]
    if args.exclude_findimagedupes:
        fields.append("findimagedupes_bits")
    print_tsv(rows, fields)


def main():
    cli = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    cli.add_argument("image", type=Path, nargs="?")
    cli.add_argument("candidates", nargs="*", type=Path, help="files or directories (recursive in batch mode)")
    cli.add_argument(
        "--wiki", action="store_true", help="search /doc/ thumbnails or index originals in batch mode"
    )
    cli.add_argument("--root", type=Path, default=Path.home() / "wiki", help="wiki checkout, default ~/wiki")
    cli.add_argument("--cache", type=Path, help="optional private SQLite index outside the checkout")
    cli.add_argument(
        "--duplicates", action="store_true", help="compare local files and recursive directories as a batch"
    )
    cli.add_argument(
        "--exclude-findimagedupes",
        action="store_true",
        help="omit pairs within findimagedupes' default 25-bit distance",
    )
    cli.add_argument(
        "--no-flip", action="store_false", dest="flip", help="disable horizontal reflections in batch mode"
    )
    cli.add_argument("--shortlist", type=int, default=16, help="verify this many wiki originals (16)")
    cli.add_argument(
        "--details", action="store_true", help="inspect local finalists with exiftool and gtx-inspect"
    )
    cli.add_argument(
        "--blur", action="store_true", help="try strong blur on local comparisons (automatic for Patreon)"
    )
    cli.add_argument(
        "--crop", action=argparse.BooleanOptionalAction, help="try rectangular crops (default on for --duplicates)"
    )
    cli.add_argument("--patreon", help="creator handle or numeric campaign ID")
    cli.add_argument("--month", help="YYYY-MM or inclusive YYYY-MM:YYYY-MM")
    cli.add_argument(
        "--limit", type=int, help="number of results, 0 for all (single default 5, batch default all)"
    )
    cli.add_argument("--min-score", type=float, help="omit weaker or unscorable candidates")
    cli.add_argument("--aspect", type=float, default=0.02, help="relative aspect tolerance for Patreon")
    cli.add_argument("--json", action="store_true")
    args = cli.parse_intermixed_args()
    args.root = args.root.resolve()
    if args.limit is None:
        args.limit = 0 if args.duplicates else 5
    if args.crop is None:
        args.crop = args.duplicates
    if args.limit < 0 or not 0 <= args.aspect <= 1 or args.shortlist < 1:
        cli.error("expected nonnegative limit, positive shortlist and aspect between 0 and 1")
    if args.min_score is not None and not -1 <= args.min_score <= 1:
        cli.error("min-score must be between -1 and 1")
    if args.cache and (not (args.wiki or args.duplicates) or args.cache.resolve().is_relative_to(args.root)):
        cli.error("--cache requires --wiki or --duplicates and a destination outside the wiki")
    problems = []
    if args.duplicates:
        if args.patreon or args.month or args.blur or args.details:
            cli.error("--duplicates is local and incompatible with --patreon, --month, --blur and --details")
        if not (args.image or args.wiki):
            cli.error("--duplicates needs files, directories or --wiki")
        rows = duplicates(args, problems)
        print_pairs(rows, args)
    else:
        if args.exclude_findimagedupes or not args.flip:
            cli.error("--exclude-findimagedupes and --no-flip require --duplicates")
        if (
            not args.image
            or bool(args.patreon) != bool(args.month)
            or not (args.candidates or args.patreon or args.wiki)
        ):
            cli.error("supply a query and candidates, --wiki, or both --patreon and --month")
        rows = single_image(args, cli, problems)
        print_results(rows, args)
    for msg in problems:
        print(f"image-match: {msg}", file=sys.stderr)
    if problems:
        return 2
    return 0 if rows else 1


def single_image(args, cli, problems):
    if args.month:
        list(months(args.month))  # validate before networking
    if not args.image.is_file():
        cli.error("query must be a regular file")
    ref = Reference.read(args.image.resolve())
    rows = []
    for path in dict.fromkeys(local_paths(args, ref, problems)):
        try:
            if not path.is_file():
                raise ValueError("expected a regular file")
            rows.append(ref.compare(path, crop=args.crop, blur=args.blur))
        except ERRORS as exc:
            problems.append(f"{path}: {exc}")
    if args.patreon:
        try:
            rows.extend(remote_matches(ref, args, problems))
        except (ImportError, OSError, ValueError, KeyError, TypeError, AttributeError) as exc:
            problems.append(f"Patreon: {exc}")
    if args.min_score is not None:
        rows = [r for r in rows if r["score"] is not None and r["score"] >= args.min_score]
    exact = {"same-bytes": 2, "same-pixels": 1}
    rows.sort(
        key=lambda r: (-exact.get(r["comparison"], 0), -r["score"] if r["score"] is not None else 2, r["source"])
    )
    if args.limit:
        rows = rows[: args.limit]
    if args.details:
        details(rows, args.root, problems)
    return rows


if __name__ == "__main__":
    try:
        sys.exit(main())
    except ERRORS + (sqlite3.Error,) as exc:
        print(f"image-match: {exc}", file=sys.stderr)
        sys.exit(2)
