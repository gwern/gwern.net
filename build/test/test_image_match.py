# License: CC-0
"""Offline regressions for image-match.py. Run from static/ with python3 -B build/test/test_image_match.py."""

import base64
import contextlib
import csv
import io
import json
import os
import runpy
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch
from urllib.parse import quote

import numpy as np
from PIL import Image, PngImagePlugin
from scipy.ndimage import gaussian_filter

SCRIPT = Path(__file__).resolve().parents[1] / "image-match.py"
m = runpy.run_path(str(SCRIPT))


class MatchTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.tmp = Path(tmp.name)
        self.image = self.tmp / "drawing.png"
        rng = np.random.default_rng(44)
        pattern = gaussian_filter(rng.normal(size=(240, 216)), 4)
        self.data = ((pattern - pattern.min()) / np.ptp(pattern) * 255).astype("uint8")
        Image.fromarray(self.data).save(self.image)
        self.ref = m["Reference"].read(self.image)

    def invoke(self, *argv):
        stdout, stderr = io.StringIO(), io.StringIO()
        with (
            patch.object(sys, "argv", [str(SCRIPT), str(self.image), "--json", *map(str, argv)]),
            contextlib.redirect_stdout(stdout),
            contextlib.redirect_stderr(stderr),
        ):
            code = m["main"]()
        return code, json.loads(stdout.getvalue()), stderr.getvalue()

    def test_bytes_pixels_and_resize(self):
        tag = PngImagePlugin.PngInfo()
        tag.add_text("Title", "New title")
        tagged, small = self.tmp / "tag.png", self.tmp / "small.jpg"
        Image.fromarray(self.data).save(tagged, pnginfo=tag)
        Image.fromarray(self.data).resize((108, 120)).save(small, quality=85)
        status, rows, _ = self.invoke(small, tagged, self.image, tagged)
        self.assertEqual(status, 0)
        self.assertEqual([r["comparison"] for r in rows], ["same-bytes", "same-pixels", "scaled"])
        self.assertGreater(rows[-1]["score"], 0.99)

    def test_no_false_identity_on_flat_images(self):
        a, b = self.tmp / "a.png", self.tmp / "b.png"
        Image.new("RGB", (48, 48), "red").save(a)
        Image.new("RGB", (48, 48), "blue").save(b)
        self.assertIsNone(m["Reference"].read(a).compare(b)["score"])
        self.assertEqual(self.invoke(a, "--min-score", 0.99)[:2], (1, []))

    def test_directory_and_bad_candidate(self):
        bad = self.tmp / "bad.jpg"
        bad.write_bytes(b"not a JPEG")
        other = self.tmp / "other.png"
        other.write_bytes(self.image.read_bytes())
        code, rows, errors = self.invoke(self.tmp)
        self.assertEqual(code, 2)
        self.assertIn("bad.jpg", errors)
        self.assertEqual([r["source"] for r in rows], [str(other)])

    def test_crops_in_both_directions(self):
        part = self.tmp / "part.png"
        Image.fromarray(self.data[48:216, 27:189]).save(part)
        for a, b, side in [(part, self.image, "candidate"), (self.image, part, "query")]:
            hit = m["Reference"].read(a).compare(b, crop=True)
            self.assertEqual(hit["crop_in"], side)
            np.testing.assert_allclose(hit["box"], [0.125, 0.2, 0.875, 0.9], atol=0.04)

    def test_recursive_batch_groups_overlap_and_errors(self):
        nested = self.tmp / "subdir"
        nested.mkdir()
        copy = nested / "a copy.png"
        copy.write_bytes(self.image.read_bytes())
        (nested / "link.png").symlink_to(copy)
        (nested / "loop").symlink_to(self.tmp)
        (nested / "ignored.txt").write_text("text")
        tags = PngImagePlugin.PngInfo()
        tags.add_text("title", "Different encoding")
        Image.fromarray(self.data).save(nested / "tag.png", pnginfo=tags)
        code, rows, _ = self.invoke("--duplicates", self.tmp, copy, nested)
        self.assertEqual(code, 0)
        self.assertEqual([r["comparison"] for r in rows], ["same-bytes", "same-pixels"])
        self.assertEqual([r["file_a"] for r in rows], [str(self.image)] * 2)
        self.assertEqual(len(self.invoke("--duplicates", self.tmp, "--limit", 1)[1]), 1)
        (nested / "bad.jpg").write_bytes(b"broken")
        code, partial, err = self.invoke("--duplicates", self.tmp)
        self.assertEqual(code, 2)
        self.assertIn("bad.jpg", err)
        self.assertEqual(partial, rows)

    def test_batch_crops_flips_and_color(self):
        other = self.tmp / "part.png"
        Image.fromarray(self.data[48:216, 27:189][:, ::-1]).save(other)
        code, rows, _ = self.invoke("--duplicates", other)
        self.assertEqual(code, 0)
        self.assertEqual(len(rows), 1)
        hit = rows[0]
        self.assertTrue(hit["flip_a"])
        self.assertEqual(hit["crop_in"], "a")
        self.assertEqual(hit["comparison"], "crop")
        self.assertGreater(hit["score"], 0.99)
        self.assertGreater(hit["edges"], 0.95)
        self.assertLess(hit["mean_abs_rgb"], 5)
        np.testing.assert_allclose(hit["box"], [0.125, 0.2, 0.875, 0.9], atol=0.01)
        for opt in ("--no-flip", "--no-crop"):
            self.assertEqual(self.invoke("--duplicates", other, opt)[:2], (1, []))
        # A strong brightness correlation alone cannot establish identity.
        tinted = np.repeat(self.data[:, :, None], 3, axis=2)
        tinted[:, :, 0] = 0
        Image.fromarray(tinted).save(other)
        self.assertEqual(self.invoke("--duplicates", other)[:2], (1, []))

    def test_indexed_batch_with_more_than_twelve_distinct_images(self):
        rng = np.random.default_rng(78)
        for i in range(12):
            Image.fromarray(rng.integers(0, 256, (80, 80), dtype=np.uint8)).save(self.tmp / f"noise{i}.png")
        Image.fromarray(self.data[:, ::-1]).save(self.tmp / "mirror.png")
        Image.fromarray(self.data[:165]).save(self.tmp / "crop.png")
        code, rows, _ = self.invoke("--duplicates", self.tmp)
        self.assertEqual(code, 0)
        self.assertTrue(any(r["comparison"] == "crop" and r["crop_in"] == "b" for r in rows))
        self.assertTrue(any(r["flip_a"] and r["comparison"] == "scaled" for r in rows))
        self.assertEqual(len({(r["file_a"], r["file_b"]) for r in rows}), len(rows))

    def test_batch_cache_and_flat_images(self):
        cache = self.tmp / "batch.sqlite"
        paths = [self.tmp / f"flat{i}.png" for i in range(7)]
        for p in paths:
            Image.new("L", (30, 30), 150).save(p)
        cmd = ("--duplicates", self.tmp, "--cache", cache)
        rows = self.invoke(*cmd)[1]
        self.assertEqual(len(rows), 6)
        self.assertEqual(cache.stat().st_mode & 0o777, 0o600)
        self.assertEqual(self.invoke(*cmd)[1], rows)
        paths[0].unlink()
        Image.new("L", (30, 30), 100).save(paths[1])
        self.assertEqual(len(self.invoke(*cmd)[1]), 4)
        with self.assertRaisesRegex(ValueError, "separate"):
            self.invoke("--duplicates", self.tmp, "--cache", self.image)

    def test_batch_wiki_originals_and_tsv_paths(self):
        (self.tmp / "doc/www").mkdir(parents=True)
        for name in ("a  file.png", "b\tfile.png", "www/skip.png"):
            (self.tmp / "doc" / name).write_bytes(self.image.read_bytes())
        out = io.StringIO()
        argv = [str(SCRIPT), "--duplicates", "--wiki", "--root", str(self.tmp)]
        with (
            patch.object(sys, "argv", argv),
            contextlib.redirect_stdout(out),
            contextlib.redirect_stderr(io.StringIO()),
        ):
            self.assertEqual(m["main"](), 0)
        rows = list(csv.DictReader(io.StringIO(out.getvalue()), delimiter="\t"))
        self.assertEqual(len(rows), 1)
        self.assertEqual(Path(rows[0]["file_a"]).name, "a  file.png")
        self.assertEqual(Path(rows[0]["file_b"]).name, "b\tfile.png")

    def test_tsv_round_trips_sources_and_metadata(self):
        names = ["a  file.png", "a file.png", 'b\t"quoted".png', "c\nfile.png", "d\rfile.png"]
        paths = [str(self.tmp / name) for name in names]
        tags = {"Title": 'A  "title"\nwith a tab\t'}
        args = SimpleNamespace(json=False, exclude_findimagedupes=False)
        for printer, key in [("print_results", "source"), ("print_pairs", "file_a")]:
            with self.subTest(printer=printer):
                out = io.StringIO(newline="")
                with contextlib.redirect_stdout(out):
                    fields = {"embedded": tags} if key == "source" else {"file_b": str(self.image)}
                    m[printer]([{key: p, **fields} for p in paths], args)
                out.seek(0)
                rows = list(csv.DictReader(out, delimiter="\t"))
                self.assertEqual([row[key] for row in rows], paths)
                if key == "source":
                    self.assertEqual(json.loads(rows[0]["embedded"]), tags)

    def test_findimagedupes_boundary_and_failure(self):
        a, b, c = "a file", "b\nfile", "c  file"
        rows = [{"file_a": a, "file_b": b}, {"file_a": a, "file_b": c}]

        def record(path, count):
            data = ((1 << count) - 1).to_bytes(32, "big")
            return base64.b64encode(data) + b"  " + os.fsencode(path) + b"\n"

        with patch("subprocess.run") as run:
            run.return_value.stdout = record(a, 0) + record(b, 25) + record(c, 26)
            self.assertEqual(list(m["fingerprint_misses"](rows)), [dict(rows[1], findimagedupes_bits=26)])
            self.assertEqual(run.call_args.kwargs["input"], b"a file\0b\nfile\0c  file\0")
            self.assertNotIn("--fp", run.call_args.args[0])
            run.return_value.stdout = record(a, 0)
            with self.assertRaisesRegex(ValueError, "findimagedupes"):
                list(m["fingerprint_misses"](rows))
            run.return_value.stdout = b"malformed!"
            with self.assertRaisesRegex(ValueError, "findimagedupes"):
                list(m["fingerprint_misses"](rows))
            run.side_effect = FileNotFoundError()
            with self.assertRaisesRegex(ValueError, "findimagedupes"):
                list(m["fingerprint_misses"](rows))

    def test_batch_exclusion_is_optional(self):
        copy = self.tmp / "second.png"
        copy.write_bytes(self.image.read_bytes())
        with patch("subprocess.run") as run:
            self.assertEqual(self.invoke("--duplicates", copy)[0], 0)
            run.assert_not_called()
            run.return_value.stdout = b"".join(
                base64.b64encode(bytes(32)) + b"  " + os.fsencode(p) + b"\n" for p in [self.image, copy]
            )
            self.assertEqual(self.invoke("--duplicates", copy, "--exclude-findimagedupes")[:2], (1, []))

    def test_batch_rejects_network_and_single_query_flags(self):
        for args in [
            ("--duplicates", "--patreon", "someone", "--month", "2023-09"),
            ("--duplicates", "--details"),
            ("--exclude-findimagedupes", self.tmp),
        ]:
            with self.assertRaises(SystemExit) as exc:
                self.invoke(*args)
            self.assertEqual(exc.exception.code, 2)

    def test_blur_is_opt_in_and_remote_keeps_post_date(self):
        preview = self.tmp / "preview.png"
        Image.fromarray(gaussian_filter(self.data.astype(float), 10).astype("uint8")).save(preview)
        self.assertEqual(self.ref.compare(preview)["comparison"], "scaled")
        self.assertEqual(self.ref.compare(preview, blur=True)["blurred_side"], "query")
        self.assertEqual(m["Reference"].read(preview).compare(self.image, blur=True)["blurred_side"], "candidate")
        post = {"title": "Test", "published_at": "2023-09-10T05:20:13Z"}
        hit = self.ref.compare("https://example.org/", remote=(preview.read_bytes(), (864, 960), post))
        self.assertEqual(hit["dimensions"], "864x960")
        self.assertEqual(hit["preview_size"], "216x240")
        self.assertEqual(hit["published_at"], post["published_at"])
        self.assertGreater(hit["score"], 0.98)

    def test_wiki_rechecks_original_and_invalidates_cache(self):
        root = self.tmp / "wiki"
        folder = root / "metadata/thumbnail/256px"
        folder.mkdir(parents=True)
        (root / "doc").mkdir()
        (root / "doc/www").mkdir()
        cache = self.tmp / "index.sqlite"
        other = root / "doc/other.png"
        Image.fromarray(255 - self.data).save(other)

        def thumb(url):
            return folder / quote(url, safe="")

        for url in ["/doc/other.png", "/doc/stale.png", "/doc/www/archive.png", "/doc/../private.png"]:
            thumb(url).write_bytes(self.image.read_bytes())
        (root / "private.png").write_bytes(self.image.read_bytes())
        (root / "doc/www/archive.png").write_bytes(self.image.read_bytes())
        cmd = ("--wiki", "--root", root, "--cache", cache, "--shortlist", "1")
        code, rows, _ = self.invoke(*cmd)
        self.assertEqual(code, 0)
        self.assertLess(rows[0]["score"], -0.99)
        last = root / "doc/new.png"
        last.write_bytes(self.image.read_bytes())
        thumb("/doc/new.png").write_bytes(other.read_bytes())
        self.assertEqual(self.invoke(*cmd)[1][0]["source"], str(other))
        thumb("/doc/new.png").write_bytes(self.image.read_bytes())
        thumb("/doc/other.png").write_bytes(other.read_bytes())
        self.assertEqual(self.invoke(*cmd)[1][0]["source"], str(last))
        self.assertEqual(self.invoke(*cmd)[1][0]["comparison"], "same-bytes")

    def test_details_do_not_merge_or_overwrite(self):
        row = {"source": str(self.tmp / "doc/example.png")}
        file_tags = [{"SourceFile": row["source"], "XMP-dc:Title": "Original"}]
        meta = {
            "url": "/doc/example.png",
            "winner": {"title": "Reviewed", "date": "2001", "author": "A", "location": {"source": "me.gtx"}},
        }
        problems = []
        with patch("subprocess.run") as run:
            run.side_effect = [
                type("Result", (), {"stdout": json.dumps(x).encode(), "returncode": 0}) for x in (file_tags, meta)
            ]
            m["details"]([row], self.tmp, problems)
        self.assertEqual(problems, [])
        self.assertEqual(row["gtx"]["title"], "Reviewed")
        self.assertEqual(row["embedded"]["XMP-dc:Title"], "Original")

    def test_dates_and_repeated_pages(self):
        months = m["months"]
        self.assertEqual(list(months("2023-12:2024-02")), ["2023-12", "2024-01", "2024-02"])
        for bad in ("2020-13", "2022-03:2022-01", "2023-06:", "2000-01:2024-01"):
            with self.assertRaises(ValueError):
                list(months(bad))
        page = {"data": [], "meta": {"pagination": {"cursors": {"next": "stuck"}}}}
        with (
            patch.dict(m["posts"].__globals__, {"fetch": lambda *a, **kw: json.dumps(page)}),
            self.assertRaisesRegex(ValueError, "repeated a cursor"),
        ):
            list(m["posts"](None, "1234", "2023-12"))


if __name__ == "__main__":
    unittest.main()
