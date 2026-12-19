# License: CC-0
"""Offline regressions for image-match.py. Run from static/ with python3 -B build/test/test_image_match.py."""

import contextlib
import io
import json
import runpy
import sys
import tempfile
import unittest
from pathlib import Path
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
