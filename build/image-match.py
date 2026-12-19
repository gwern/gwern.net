#!/usr/bin/env python3
# License: CC-0
"""Find and verify candidates for a still image. No uploads or archive edits.

  image-match.py saved.jpg original.jpg other-copies/
  image-match.py saved.jpg --wiki --details --json
  image-match.py detail.png --wiki --crop --cache ~/.cache/image-match.sqlite
  image-match.py saved.jpg --patreon hausofdecline --month 2023-09

Requires Pillow, NumPy, SciPy; Patreon also uses requests. Scores rank
candidates and are not probabilities. Check the image and the post before crediting a source.
See image-match.md for search coverage, date semantics and examples.
"""

import argparse
import datetime
import hashlib
import io
import json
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
                score, kind, extra = r, "blurred", {"sigma": sigma, "blurred_side": "query"}
        # Handle a blurry query too. Patreon previews are the low-detail side.
        if not remote and blur and raw < 0.985:
            for sigma, a in scales(sample):
                r = correlation(self.base, a)
                if r is not None and r > score:
                    score, kind, extra = r, "blurred", {"sigma": sigma, "blurred_side": "candidate"}
        if crop and raw < 0.995:
            native = grey(im, size_for(im.size, SIDE))
            for side, small, large in [("candidate", self.sample, native), ("query", native, self.sample)]:
                best = crop_search(small, large)
                if best and best[0] > score:
                    score, kind = best[0], "crop"
                    extra = {"crop_in": side, "box": best[1]}
        return dict(row, comparison=kind, score=round(score, 6), raw_score=round(raw, 6), **extra)


def sketch_bytes(path, db):
    # Key only the derived thumbnail. Every finalist is decoded from its original.
    if db is not None:
        st = path.stat()
        key = (str(path), st.st_dev, st.st_ino, st.st_size, st.st_mtime_ns, st.st_ctime_ns)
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
            if args.cache.is_symlink() or (args.cache.exists() and not args.cache.is_file()):
                raise ValueError("cache must be a regular SQLite file")
            if not args.cache.exists():
                args.cache.touch(mode=0o600, exist_ok=False)
            db = sqlite3.connect(args.cache, timeout=15)
            tables = {r[0] for r in db.execute("SELECT name FROM sqlite_master WHERE type='table'")}
            if tables - {"sketch_v1"}:
                raise ValueError("use a dedicated image-match cache")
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
    print("\t".join(keys))

    def field(x):
        if isinstance(x, (list, dict)):
            return json.dumps(x, ensure_ascii=False)
        return "" if x is None else " ".join(str(x).split())

    for row in rows:
        print("\t".join(field(row.get(k)) for k in keys))


def main():
    cli = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    cli.add_argument("image", type=Path)
    cli.add_argument("candidates", nargs="*", type=Path, help="files or nonrecursive directories")
    cli.add_argument("--wiki", action="store_true", help="search live /doc/ thumbnails under --root")
    cli.add_argument("--root", type=Path, default=Path.home() / "wiki", help="wiki checkout, default ~/wiki")
    cli.add_argument("--cache", type=Path, help="optional private SQLite thumbnail cache outside the checkout")
    cli.add_argument("--shortlist", type=int, default=16, help="verify this many wiki originals (16)")
    cli.add_argument(
        "--details", action="store_true", help="inspect local finalists with exiftool and gtx-inspect"
    )
    cli.add_argument(
        "--blur", action="store_true", help="try strong blur on local comparisons (automatic for Patreon)"
    )
    cli.add_argument("--crop", action="store_true", help="also try substantial rectangular crops in local files")
    cli.add_argument("--patreon", help="creator handle or numeric campaign ID")
    cli.add_argument("--month", help="YYYY-MM or inclusive YYYY-MM:YYYY-MM")
    cli.add_argument("--limit", type=int, default=5, help="number of results, 0 for all verified candidates")
    cli.add_argument("--min-score", type=float, help="omit weaker or unscorable candidates")
    cli.add_argument("--aspect", type=float, default=0.02, help="relative aspect tolerance for Patreon")
    cli.add_argument("--json", action="store_true")
    args = cli.parse_intermixed_args()
    args.root = args.root.resolve()
    if bool(args.patreon) != bool(args.month) or not (args.candidates or args.patreon or args.wiki):
        cli.error("supply candidates, --wiki, or both --patreon and --month")
    if args.limit < 0 or not 0 <= args.aspect <= 1 or args.shortlist < 1:
        cli.error("expected nonnegative limit, positive shortlist and aspect between 0 and 1")
    if args.min_score is not None and not -1 <= args.min_score <= 1:
        cli.error("min-score must be between -1 and 1")
    if args.cache and (not args.wiki or args.cache.resolve().is_relative_to(args.root)):
        cli.error("--cache requires --wiki and a destination outside the wiki")
    if args.month:
        list(months(args.month))  # validate before networking
    if not args.image.is_file():
        cli.error("query must be a regular file")
    ref = Reference.read(args.image.resolve())
    problems, rows = [], []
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
    print_results(rows, args)
    for msg in problems:
        print(f"image-match: {msg}", file=sys.stderr)
    if problems:
        return 2
    return 0 if rows else 1


if __name__ == "__main__":
    try:
        sys.exit(main())
    except ERRORS + (sqlite3.Error,) as exc:
        print(f"image-match: {exc}", file=sys.stderr)
        sys.exit(2)
