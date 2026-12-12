#!/usr/bin/env python3
"""Run the real `convertToJPG` on generated images: what is converted, and what must be left alone."""

import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest


BUILD = Path(__file__).resolve().parents[1]
SCRIPT = BUILD / "convertToJPG"
REQUIRED = ["convert", "identify", "parallel", "file", "img2webp"]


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


def pixel(path):
    return subprocess.run(["convert", str(path), "-format", "%[pixel:p{0,0}]", "info:"],
                          check=True, capture_output=True, text=True).stdout.strip()


@unittest.skipUnless(all(shutil.which(cmd) for cmd in REQUIRED), "needs ImageMagick, GNU parallel, file, img2webp")
class ConvertToJPGTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.dir = Path(self.tmp.name)
        self.addCleanup(self.tmp.cleanup)

    def still(self, name, color="red"):
        path = self.dir / name
        path.parent.mkdir(parents=True, exist_ok=True)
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

    def test_transparency_becomes_the_background_color(self):
        clear = self.dir / "clear.png"
        magick("-size", "16x16", "xc:none", clear)
        self.assertEqual(run(clear).returncode, 0)
        self.assertEqual(pixel(clear.with_suffix(".jpg")), "gray(0)")
        clear_white = self.dir / "white.png"
        magick("-size", "16x16", "xc:none", clear_white)
        self.assertEqual(run(clear_white, env={"BACKGROUND": "white"}).returncode, 0)
        self.assertEqual(pixel(clear_white.with_suffix(".jpg")), "gray(255)")

    def test_permissions_and_mtime_are_inherited(self):
        original = self.still("old.png")
        os.chmod(original, 0o640)
        os.utime(original, (1_000_000_000, 1_000_000_000))
        self.assertEqual(run(original).returncode, 0)
        stat = original.with_suffix(".jpg").stat()
        self.assertEqual((stat.st_mode & 0o777, int(stat.st_mtime)), (0o640, 1_000_000_000))

    def test_animations_are_skipped(self):
        frames = [self.still("frame-1.png", "red"), self.still("frame-2.png", "blue")]
        gif, webp, apng = self.dir / "anim.gif", self.dir / "anim.webp", self.dir / "anim.png"
        magick("-delay", "10", *frames, gif)
        subprocess.run(["img2webp", "-o", str(webp), *map(str, frames)], check=True, capture_output=True)
        # a minimal APNG marker: ImageMagick decodes this as 1 frame, so only the 'acTL' chunk reveals it
        data = frames[0].read_bytes()
        apng.write_bytes(data[:33] + b"\x00\x00\x00\x08acTL" + b"\x00" * 12 + data[33:])
        for frame in frames:
            frame.unlink()
        before = {path: path.read_bytes() for path in (gif, webp, apng)}
        result = run("--verbose", self.dir)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.count("Skipping animation"), 3, result.stdout)
        for path, data in before.items():
            self.assert_untouched(path, data)
        self.assertEqual(sorted(p.name for p in self.dir.iterdir()), ["anim.gif", "anim.png", "anim.webp"])

    def test_existing_jpg_is_never_overwritten(self):
        original, other = self.still("taken.png"), self.still("free.png")
        existing = self.dir / "taken.jpg"
        existing.write_text("precious")
        result = run(self.dir)
        self.assertEqual(result.returncode, 6)
        self.assertIn("refusing to overwrite", result.stderr)
        self.assertIn("1 of 2 file(s)", result.stderr)
        self.assertTrue(original.exists())
        self.assertEqual(existing.read_text(), "precious")
        self.assert_converted(other)  # one failure does not stop the rest

    def test_content_decides_not_extension(self):
        misnamed_jpeg = self.dir / "really-jpeg.png"
        magick("-size", "16x16", "xc:green", "jpeg:" + str(misnamed_jpeg))
        jpeg_bytes = misnamed_jpeg.read_bytes()
        misnamed_png = self.dir / "really-png.gif"
        magick("-size", "16x16", "xc:green", "png:" + str(misnamed_png))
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
        self.assertIn("Would convert:", result.stdout)
        self.assert_untouched(original, before)

    def test_bad_invocations_fail_before_touching_anything(self):
        original = self.still("keep.png")
        before = original.read_bytes()
        for args, env, code in [(["--bogus", self.dir], {}, 1),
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
