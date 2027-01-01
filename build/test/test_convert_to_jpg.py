#!/usr/bin/env python3
"""Run the real `convertToJPG` on generated images: what is converted, and what must be left alone."""

import os
from pathlib import Path
import shutil
import signal
import struct
import subprocess
import tempfile
import time
import unittest
import zlib

from PIL import Image, ImageCms


BUILD = Path(__file__).resolve().parents[1]
SCRIPT = BUILD / "convertToJPG"
REQUIRED = ["convert", "file", "img2webp", "pngcheck", "djpeg", "ionice"]


def run(*args, cwd=None, env=None):
    environment = {"HOME": os.environ["HOME"], "PATH": os.environ["PATH"]}  # like cron: no `N`, no `SHELL`
    environment.update(env or {})
    return subprocess.run([str(SCRIPT), *map(os.fspath, args)], cwd=cwd, env=environment,
                          capture_output=True, text=True, errors="surrogateescape", timeout=120)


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

    def stub(self, name, body):
        """A stand-in for a tool on a private PATH; `$REAL` is the tool it shadows."""
        folder = self.dir / "stubs"
        folder.mkdir(exist_ok=True)
        (folder / name).write_text(f"#!/bin/sh\nREAL={shutil.which(name)}\n{body}\n")
        (folder / name).chmod(0o755)
        return {"PATH": f"{folder}:{os.environ['PATH']}"}

    def leftovers(self):
        return [path for path in self.dir.rglob(".jpg-*")]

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
        self.assertRegex(result.stdout, r"preserved source, has transparency \(min alpha (49|50)%\)")
        self.assert_untouched(clear, before)

    def test_invisible_transparency_is_ignored(self):
        for alpha, converted in [(254, True), (250, True), (249, False), (0, False)]:
            with self.subTest(alpha=alpha):
                original = self.still(f"alpha-{alpha}.png")
                magick(original, "-depth", "8", original)  # Pillow would clip 16-bit grayscale to white
                with Image.open(original) as im:
                    im = im.convert("RGBA")
                r, g, b, _ = im.getpixel((5, 5))
                im.putpixel((5, 5), (r, g, b, alpha))  # 1 pixel is enough to make `%[opaque]` false
                im.save(original)
                before = original.read_bytes()
                result = run("--verbose", original)
                self.assertEqual((result.returncode, result.stderr), (0, ""))
                if converted:
                    self.assert_converted(original)
                else:
                    self.assertIn("has transparency", result.stdout)
                    self.assert_untouched(original, before)

    def add_chunks(self, path, *chunks):
        """Insert chunks straight after IHDR."""
        blocks = b"".join(struct.pack(">I", len(data)) + tag + data + struct.pack(">I", zlib.crc32(tag + data))
                          for tag, data in chunks)
        old = path.read_bytes()
        path.write_bytes(old[:33] + blocks + old[33:])

    def test_harmless_bad_chunks_are_dropped(self):
        profile = (b"iCCP", b"x\0\0" + zlib.compress(ImageCms.ImageCmsProfile(ImageCms.createProfile("sRGB")).tobytes()))
        year0, p3, pq = (b"tIME", bytes.fromhex("00000101000000")), (b"cICP", b"\x0c\x0d\0\1"), (b"cICP", b"\x09\x10\0\1")
        for name, chunks, fixed in [("year0", [year0], True), ("p3", [profile, p3], True),
                                    ("p3-alone", [p3], False), ("hdr", [profile, pq], False)]:
            with self.subTest(name):
                original = self.still(name + ".png")
                magick(original, "-strip", "-colorspace", "sRGB", "-type", "TrueColor", "-define", "png:exclude-chunks=all", original)
                self.add_chunks(original, *chunks)
                before = original.read_bytes()
                result = run("--dry-run", original)
                self.assertEqual(result.returncode, 0 if fixed else 6, result.stderr)
                self.assert_untouched(original, before)
                result = run(original)
                self.assertEqual(result.returncode, 0 if fixed else 6, result.stderr)
                if fixed:
                    self.assert_converted(original)
                else:
                    self.assert_untouched(original, before)

    def test_repaired_png_which_stays_a_png(self):
        clean = self.still("clear.png")
        magick(clean, "-strip", "-alpha", "set", "-channel", "A", "-evaluate", "set", "50%", "-define", "png:exclude-chunks=all", clean)
        before = clean.read_bytes()
        self.add_chunks(clean, (b"tIME", bytes.fromhex("00000101000000")))
        os.utime(clean, (10**9, 10**9))
        self.assertEqual(run(clean).returncode, 0)
        self.assert_untouched(clean, before)
        self.assertEqual(clean.stat().st_mtime, 10**9)
        self.assertEqual(list(self.dir.iterdir()), [clean])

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
        self.assertEqual(result.stdout.count("preserved source, animated (2 frames)"), 3, result.stdout)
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
                                ([self.dir, "-"], {}, 2),
                                ([self.dir], {"N": "many"}, 3),
                                ([self.dir], {"N": "0"}, 3),
                                ([self.dir], {"N": "-1"}, 3),
                                ([self.dir], {"N": "2.5"}, 3),
                                ([self.dir], {"N": " 2"}, 3),
                                ([self.dir], {"N": "٣"}, 3),  # a digit to `int()`, but not a number of jobs
                                ([self.dir], {"QUALITY": "101"}, 4),
                                ([self.dir], {"QUALITY": "0"}, 4),
                                ([self.dir], {"QUALITY": "9_5"}, 4),
                                ([self.dir], {"MIN_JPEG_SAVINGS": "100"}, 4),
                                ([self.dir], {"MIN_JPEG_SAVINGS": "ten"}, 4),
                                ([self.dir, self.dir / "missing"], {}, 5),
                                ([self.dir, ""], {}, 5)]:
            with self.subTest(args=args, env=env):
                result = run(*args, env=env)
                self.assertEqual(result.returncode, code)
                self.assertNotEqual(result.stderr, "")
                self.assert_untouched(original, before)

    def test_settings_are_taken_from_the_environment(self):
        original = self.still("many.png")
        result = run("--verbose", original, env={"N": "64", "QUALITY": "090", "MIN_JPEG_SAVINGS": ""})
        self.assertEqual((result.returncode, result.stderr), (0, ""))
        self.assert_converted(original)
        self.assertIn("Done: 1 file(s) processed.", result.stdout)

    def test_help_changes_nothing(self):
        original = self.still("keep.png")
        result = run("--help", "--bogus", cwd=self.dir)
        self.assertEqual((result.returncode, result.stdout), (0, ""))
        self.assertIn("Usage:\n  convertToJPG [--dry-run] [--verbose] [--] [FILE|DIRECTORY]…", result.stderr)
        self.assertTrue(original.exists())

    def test_strange_names_are_files_not_options(self):
        names = ["-dash.png", "--verbose", "new\nline.png", " leading space.png", "@at.png", "colon:png:x.png",
                 os.fsdecode(b"latin-\xe9.png")]
        originals = [self.still("first.png").rename(self.dir / name) for name in names]
        result = run("--verbose", "--", *names, cwd=self.dir)
        self.assertEqual((result.returncode, result.stderr), (0, ""))
        for original in originals:
            self.assert_converted(original)
            self.assertIn(f"{original.name}  convert to {original.with_suffix('.jpg')}\n", result.stdout)
        again = [self.still("first.png").rename(self.dir / name) for name in ["-x.png", "new\nline 2.png"]]
        self.assertEqual(run(cwd=self.dir).returncode, 0)  # found, not named
        for original in again:
            self.assert_converted(original)

    def test_messages_follow_the_order_of_the_arguments(self):
        for name in ["a10.png", "a2.png", "a1.png", "sub/b.png", "sub/a.png", "z.png"]:
            self.still(name)
        explicit = self.still("explicit.gif")
        result = run("--verbose", cwd=self.dir, env={"N": "4"})
        lines = result.stdout.splitlines()
        self.assertIn("implied arguments: ./a1.png ./a2.png ./a10.png ./explicit.gif ./z.png", lines[0])
        self.assertEqual([line.split("  ")[0] for line in lines[1:-1]], ["a1.png", "a2.png", "a10.png", "explicit.gif", "z.png"])
        for name in ["a10.png", "a2.png", "a1.png", "sub/b.png", "sub/a.png", "z.png"]:
            self.still("tree/" + name)
        explicit, tree = self.still("tree/explicit.gif"), self.dir / "tree"
        result = run("--dry-run", explicit, tree, env={"N": "4"})
        self.assertEqual([line.split("  ")[0] for line in result.stdout.splitlines()],
                         [f"Preview {tree / name}" for name in ["explicit.gif", "a1.png", "a10.png", "a2.png", "sub/a.png",
                                                                "sub/b.png", "z.png"]])  # each file once

    def test_a_file_named_twice_is_converted_once(self):
        original = self.still("sub/twice.png")
        result = run("--verbose", self.dir, original, self.dir / "sub", self.dir / "sub" / ".." / "sub" / "twice.png")
        self.assertEqual((result.returncode, result.stderr), (0, ""))
        self.assertIn("Done: 1 file(s) processed.", result.stdout)
        self.assert_converted(original)

    def test_symlinks_are_not_followed_inside_a_directory(self):
        outside = tempfile.TemporaryDirectory()
        self.addCleanup(outside.cleanup)
        elsewhere = Path(outside.name) / "elsewhere"
        elsewhere.mkdir()
        target = self.still("target.png").rename(elsewhere / "target.png")
        inside = self.still("tree/inside.png")
        (self.dir / "tree" / "folder").symlink_to(elsewhere)
        (self.dir / "tree" / "file.png").symlink_to(target)
        (self.dir / "tree" / "directory.png").mkdir()
        self.assertEqual(run(self.dir / "tree").returncode, 0)
        self.assert_converted(inside)
        self.assertTrue(target.exists())
        (self.dir / "link").symlink_to(elsewhere)  # but a directory argument is searched, even through a symlink
        self.assertEqual(run(self.dir / "link").returncode, 0)
        self.assert_converted(target)
        target = self.still("target.png").rename(elsewhere / "target.png")
        result = run(self.dir / "tree" / "file.png")  # and an explicit symlink is refused, not silently skipped
        self.assertEqual(result.returncode, 6)
        self.assertIn("symlink or non-regular file", result.stderr)

    @unittest.skipIf(os.geteuid() == 0, "root can read anything")
    def test_unreadable_directory_is_reported_and_the_rest_converted(self):
        good, hidden = self.still("tree/good.png"), self.still("tree/locked/hidden.png")
        (self.dir / "tree" / "locked").chmod(0)
        self.addCleanup((self.dir / "tree" / "locked").chmod, 0o755)
        result = run("--verbose", self.dir / "tree")
        self.assertEqual(result.returncode, 5)
        self.assertRegex(result.stderr, rf'cannot search:\S* "{self.dir / "tree" / "locked"}: Permission denied"')
        self.assertNotIn("Done", result.stdout)
        self.assert_converted(good)
        (self.dir / "tree" / "locked").chmod(0o755)
        self.assertTrue(hidden.exists())

    def test_every_failure_is_counted_and_none_stops_the_others(self):
        for i in range(130):
            (self.dir / f"bad-{i}.png").write_text("<html>404 Not Found</html>")
        good = [self.still("good-0.png")]
        good += [Path(shutil.copy(good[0], self.dir / f"good-{i}.png")) for i in range(1, 6)]
        result = run(self.dir, env={"N": "8"})
        self.assertEqual(result.returncode, 6)
        self.assertIn("130 of 136 file(s) could not be converted", result.stderr)
        self.assertEqual(result.stderr.count("unsupported image content text/html"), 130)
        for original in good:
            self.assert_converted(original)

    def test_a_crashed_worker_costs_only_its_own_file(self):
        env = self.stub("file", 'for last; do :; done\ncase "$last" in */killer-*) kill -KILL "$PPID"; sleep 1 ;; esac\n'
                                'exec "$REAL" "$@"')
        self.still("images/good-0.png")
        images = self.dir / "images"
        good = [images / "good-0.png"] + [Path(shutil.copy(images / "good-0.png", images / f"good-{i}.png")) for i in range(1, 12)]
        killers = [Path(shutil.copy(good[0], images / f"killer-{i}.png")) for i in range(3)]
        for jobs in ("4", "1"):
            with self.subTest(jobs=jobs):
                result = run(images, env={**env, "N": jobs})
                self.assertEqual(result.returncode, 6, result.stderr)
                self.assertIn("3 of ", result.stderr)
                for killer in killers:
                    self.assertIn(f"{killer}  worker process died", result.stderr)
                    self.assertTrue(killer.exists())
                for original in good:
                    self.assert_converted(original)
                    original.with_suffix(".jpg").unlink()
                    shutil.copy(killers[0], original)
                self.assertEqual(self.leftovers(), [])

    def test_workers_run_at_idle_priority(self):
        log = self.dir / "priority.log"
        env = self.stub("file", f'echo "$(nice) $(ionice -p $$)" >> {log}\nexec "$REAL" "$@"')
        self.still("images/a.png"), self.still("images/b.png")
        self.assertEqual(run(self.dir / "images", env=env).returncode, 0)
        self.assertEqual(set(log.read_text().splitlines()), {"19 idle"})

    def test_missing_dependencies_are_all_named_before_touching_anything(self):
        original = self.still("keep.png")
        before = original.read_bytes()
        tools = self.dir / "tools"
        tools.mkdir()
        for name in ("convert", "file", "ionice"):
            (tools / name).symlink_to(shutil.which(name))
        result = run(original, env={"PATH": str(tools)})
        self.assertEqual(result.returncode, 2)
        self.assertRegex(result.stderr, r'missing required commands:\S* "djpeg pngcheck"')
        self.assert_untouched(original, before)
        result = run(original, env=self.stub("ionice", "echo denied >&2; exit 1"))
        self.assertEqual(result.returncode, 2)
        self.assertRegex(result.stderr, r'could not set idle I/O priority:\S* "denied"')
        self.assert_untouched(original, before)

    def test_interruption_finishes_the_files_in_hand_and_starts_no_more(self):
        marker = self.dir / "started"
        env = self.stub("convert", f'case "$*" in *-quality*) echo x >> {marker}; sleep 2 ;; esac\nexec "$REAL" "$@"')
        for signum, status in ((signal.SIGTERM, 143), (signal.SIGINT, 130)):
            with self.subTest(signal=signum):
                marker.unlink(missing_ok=True)
                images = self.dir / f"images-{status}"
                first = self.still(images / "a-0.png")
                originals = [first] + [Path(shutil.copy(first, images / f"a-{i}.png")) for i in range(1, 8)]
                process = subprocess.Popen([str(SCRIPT), str(images)], stderr=subprocess.PIPE, text=True,
                                           env={"HOME": os.environ["HOME"], "N": "2", **env}, start_new_session=True)
                for _ in range(200):
                    if marker.exists() and len(marker.read_text()) >= 4:
                        break
                    time.sleep(0.05)
                else:
                    process.kill()
                    self.fail("no conversion was started")
                if signum == signal.SIGINT:
                    os.killpg(process.pid, signum)  # like ^C: every process in the foreground group
                else:
                    process.send_signal(signum)
                stderr = process.communicate(timeout=60)[1]
                self.assertEqual((process.returncode, stderr), (status, ""))
                self.assertEqual(len([path for path in originals if not path.exists()]), 2, "the 2 files in hand, and no others")
                for path in originals:
                    self.assertNotEqual(path.exists(), path.with_suffix(".jpg").exists(), "exactly 1 of original & JPG")
                self.assertEqual(self.leftovers(), [])


if __name__ == "__main__":
    unittest.main()
