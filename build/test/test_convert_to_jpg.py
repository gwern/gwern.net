#!/usr/bin/env python3
"""Run the real `convertToJPG` on generated images: what is converted, and what must be left alone."""

import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

from PIL import Image


BUILD = Path(__file__).resolve().parents[1]
SCRIPT = BUILD / "convertToJPG"
REQUIRED = ["convert", "identify", "parallel", "file", "img2webp", "pngcheck", "djpeg"]


def run(*args, cwd=None, env=None):
    environment = {"HOME": os.environ["HOME"], "PATH": os.environ["PATH"]}  # like cron: no `N`, no `SHELL`
    environment.update(env or {})
    return subprocess.run([str(SCRIPT), *map(str, args)], cwd=cwd, env=environment,
                          capture_output=True, text=True, timeout=120)


def magick(*args):
    subprocess.run(["convert", *map(str, args)], check=True, capture_output=True)


def mime(path):
    return subprocess.run(["file", "--brief", "--mime-type", "--", str(path)],
                          check=True, capture_output=True, text=True).stdout.strip()


@unittest.skipUnless(all(shutil.which(cmd) for cmd in REQUIRED), "needs " + ", ".join(REQUIRED))
class ConvertToJPGTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.dir = Path(self.tmp.name)
        self.addCleanup(self.tmp.cleanup)

    def still(self, name):
        """A photograph-like image, which is much smaller as a JPG (unlike a flat color, or a dithered color GIF)."""
        path = self.dir / name
        path.parent.mkdir(parents=True, exist_ok=True)
        magick("-size", "128x128", "-seed", "1", "plasma:fractal", "-colorspace", "Gray", "-define", "webp:lossless=true", path)
        return path

    def flat(self, name, color="red"):
        path = self.dir / name
        magick("-size", "16x16", f"xc:{color}", path)
        return path

    def assert_converted(self, original, target=None):
        target = target or original.with_suffix(".jpg")
        self.assertFalse(original.exists(), f"{original} should have been deleted")
        self.assertEqual(mime(target), "image/jpeg")

    def assert_untouched(self, original, before):
        self.assertEqual(original.read_bytes(), before)
        self.assertFalse(original.with_suffix(".jpg").exists())

    def test_directories_are_converted_recursively_and_silently(self):
        originals = [self.still("a.png"), self.still("sub/b.gif"), self.still("sub/deep/c.webp"),
                     self.still("UPPER.PNG"), self.still("with space & 'quote'.png"), self.still("-dash.png"),
                     self.still("frame[0].png"), self.still("two.dots.png")]
        other = self.dir / "notes.txt"
        other.write_text("not an image")
        result = run(self.dir)
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, "", ""))
        for original in originals:
            self.assert_converted(original)
        self.assertEqual(other.read_text(), "not an image")

    def test_file_arguments_and_implied_current_directory(self):
        first, second = self.still("first.png"), self.still("second.gif")
        nested = self.still("sub/nested.png")
        self.assertEqual(run(first).returncode, 0)
        self.assert_converted(first)
        self.assertEqual(run(cwd=self.dir).returncode, 0)
        self.assert_converted(second)
        self.assertTrue(nested.exists(), "implied arguments are not recursive")

    def test_transparency_is_preserved(self):
        clear = self.still("clear.png")
        magick(clear, "-alpha", "set", "-channel", "A", "-evaluate", "set", "50%", clear)
        before = clear.read_bytes()
        result = run("--verbose", clear)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("preserved animation or transparency", result.stdout)
        self.assert_untouched(clear, before)

    def test_inadequate_savings_keep_the_original(self):
        flat, photo = self.flat("flat.png"), self.still("photo.png")
        before = {path: path.read_bytes() for path in (flat, photo)}
        result = run("--verbose", flat)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("preserved source, saving below 10%", result.stdout)
        result = run("--verbose", photo, env={"MIN_JPEG_SAVINGS": "99"})
        self.assertIn("preserved source, saving below 99%", result.stdout)
        for path, data in before.items():
            self.assert_untouched(path, data)

    def test_permissions_and_mtime_are_inherited(self):
        original = self.still("old.png")
        os.chmod(original, 0o640)
        os.utime(original, (1_000_000_000, 1_000_000_000))
        self.assertEqual(run(original).returncode, 0)
        stat = original.with_suffix(".jpg").stat()
        self.assertEqual((stat.st_mode & 0o777, int(stat.st_mtime)), (0o640, 1_000_000_000))

    def test_animations_are_skipped(self):
        frames = [self.flat("frame-1.png", "red"), self.flat("frame-2.png", "blue")]
        gif, webp, apng = self.dir / "anim.gif", self.dir / "anim.webp", self.dir / "anim.png"
        magick("-delay", "10", *frames, gif)
        subprocess.run(["img2webp", "-o", str(webp), *map(str, frames)], check=True, capture_output=True)
        # ImageMagick decodes an APNG as 1 frame, so only Pillow reveals the animation
        with Image.open(frames[0]) as first, Image.open(frames[1]) as second:
            first.convert("RGB").save(apng, save_all=True, append_images=[second.convert("RGB")])
        self.assertIn(b"acTL", apng.read_bytes())
        for frame in frames:
            frame.unlink()
        before = {path: path.read_bytes() for path in (gif, webp, apng)}
        result = run("--verbose", self.dir)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.count("preserved animation or transparency"), 3, result.stdout)
        for path, data in before.items():
            self.assert_untouched(path, data)
        self.assertEqual(sorted(p.name for p in self.dir.iterdir()), ["anim.gif", "anim.png", "anim.webp"])

    def test_existing_jpg_is_never_overwritten(self):
        original, other = self.still("taken.png"), self.still("free.png")
        existing = self.dir / "taken.jpg"
        existing.write_text("precious")
        result = run(self.dir)
        self.assertEqual(result.returncode, 6)
        self.assertIn(f"target exists {existing}", result.stderr)
        self.assertIn("1 of 2 file(s)", result.stderr)
        self.assertTrue(original.exists())
        self.assertEqual(existing.read_text(), "precious")
        self.assert_converted(other)  # one failure does not stop the rest

    def test_content_decides_not_extension(self):
        misnamed_jpeg = self.dir / "really-jpeg.png"
        magick("-size", "16x16", "xc:green", "jpeg:" + str(misnamed_jpeg))
        jpeg_bytes = misnamed_jpeg.read_bytes()
        misnamed_png = self.dir / "really-png.gif"
        self.still("photo.png").rename(misnamed_png)
        garbage = self.dir / "garbage.png"
        garbage.write_text("<html>404 Not Found</html>")
        truncated = self.dir / "truncated.png"
        truncated.write_bytes(self.still("whole.png").read_bytes()[:60])
        result = run(self.dir)
        self.assertEqual(result.returncode, 6)
        self.assertEqual(misnamed_jpeg.with_suffix(".jpg").read_bytes(), jpeg_bytes, "renamed, not re-encoded")
        self.assertFalse(misnamed_jpeg.exists())
        self.assert_converted(misnamed_png)
        self.assert_untouched(garbage, b"<html>404 Not Found</html>")
        self.assertTrue(truncated.exists())
        self.assertFalse(truncated.with_suffix(".jpg").exists())
        self.assertIn("2 of 5 file(s)", result.stderr)

    def test_dry_run_changes_nothing(self):
        original = self.still("keep.png")
        before = original.read_bytes()
        result = run("--dry-run", self.dir)
        self.assertEqual(result.returncode, 0)
        self.assertIn(f"Preview {original}  convert to {original.with_suffix('.jpg')}", result.stdout)
        self.assert_untouched(original, before)

    def test_bad_invocations_fail_before_touching_anything(self):
        original = self.still("keep.png")
        before = original.read_bytes()
        for args, env, code in [(["--bogus", self.dir], {}, 2),
                                ([self.dir], {"N": "many"}, 3),
                                ([self.dir], {"QUALITY": "101"}, 4),
                                ([self.dir, self.dir / "missing"], {}, 5)]:
            with self.subTest(args=args, env=env):
                result = run(*args, env=env)
                self.assertEqual(result.returncode, code)
                self.assertNotEqual(result.stderr, "")
                self.assert_untouched(original, before)

    def test_nothing_to_do_is_silent_success(self):
        result = run(self.dir)
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, "", ""))

    def test_no_temporary_files_are_left_behind(self):
        scratch = self.dir / "scratch"
        scratch.mkdir()
        images = self.dir / "images"
        self.still("images/good.png")
        (images / "bad.png").write_bytes(self.still("images/whole.png").read_bytes()[:60])
        run(images, env={"TMPDIR": str(scratch)})
        self.assertEqual(list(scratch.iterdir()), [])


if __name__ == "__main__":
    unittest.main()
