#!/usr/bin/env python3
"""Run the real `combine.py` (the backend of bash.sh's `combine*` functions) with ImageMagick on generated images."""

import importlib.util
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import time
import unittest
from unittest.mock import patch

from PIL import Image


SCRIPT = Path(__file__).resolve().parents[1] / "combine.py"
SPEC = importlib.util.spec_from_file_location("combine", SCRIPT)
MODULE = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(MODULE)
COLORS = {"red": (255, 0, 0), "lime": (0, 255, 0), "blue": (0, 0, 255), "white": (255, 255, 255),
          "yellow": (255, 255, 0), "cyan": (0, 255, 255), "black": (0, 0, 0)}
WIDE, TALL = (30, 20), (20, 30)


@unittest.skipUnless(all(shutil.which(cmd) for cmd in ["convert", "identify", "sort"]), "needs ImageMagick")
class CombineTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.dir = Path(self.tmp.name)
        self.addCleanup(self.tmp.cleanup)

    def run_combine(self, *args, status=0, settle=True):
        if settle:  # as if everything was written a minute ago, so that the download guard does not wait
            for entry in os.scandir(self.dir):
                os.utime(entry.path, (time.time() - 60,) * 2, follow_symlinks=False)
        result = subprocess.run([str(SCRIPT), *map(str, args)], cwd=self.dir, capture_output=True, text=True,
                                timeout=120, env={"HOME": str(self.dir), "PATH": os.environ["PATH"]})
        self.assertEqual(result.returncode, status, result.stdout + result.stderr)
        return result

    def image(self, name, color="red", size=WIDE):
        subprocess.run(["convert", "-size", "%dx%d" % size, f"xc:{color}", f"./{name}"], cwd=self.dir, check=True)
        return self.dir / name

    def images(self, *colors, size=WIDE, extension="png"):
        return [self.image(f"{index}-{color}.{extension}", color, size) for index, color in enumerate(colors, 1)]

    def assert_tiles(self, path, size, tiles):
        """`tiles`: {(x, y): color}, with (x, y) the top-left corner of a tile, sampled 5px inside."""
        with Image.open(path) as image:
            self.assertEqual(image.size, size)
            self.assertEqual(image.info.get("page", (0, 0)), (0, 0))
            rgb = image.convert("RGB")
            for corner, color in tiles.items():
                actual = rgb.getpixel((corner[0] + 5, corner[1] + 5))
                self.assertTrue(all(abs(x - y) <= 8 for x, y in zip(actual, COLORS[color])),  # lossy JPG/WebP/AVIF
                                f"{path.name} tile {corner}: {actual} is not {color}")

    def assert_only(self, *paths):
        self.assertEqual(sorted(os.listdir(self.dir)), sorted(Path(path).name for path in paths))

    def test_row_of_all_files_is_the_default_layout(self):
        a, b, c = self.images("red", "lime", "blue")
        a.chmod(0o640)
        self.assertEqual(self.run_combine("dsl", a.name, b.name, c.name).stdout, "")
        self.assert_tiles(a, (90, 20), {(0, 0): "red", (30, 0): "lime", (60, 0): "blue"})
        self.assert_only(a)
        self.assertEqual(a.stat().st_mode & 0o777, 0o640)
        d, e = self.images("white", "yellow", extension="jpg")
        self.run_combine("dsl", "--", e, d)
        self.assert_only(a, e)
        with Image.open(e) as image:
            self.assertEqual((image.format, image.size), ("JPEG", (60, 20)))

    def test_pattern_batches_permutes_and_blanks(self):
        files = self.images("red", "lime", "blue", "white", "yellow", "cyan")
        self.run_combine("dsl", "2", "1", "-", "_", "3", "--", *(f.name for f in files))
        self.assert_tiles(files[0], (60, 40), {(0, 0): "lime", (30, 0): "red", (0, 20): "black", (30, 20): "blue"})
        self.assert_tiles(files[3], (60, 40), {(0, 0): "yellow", (30, 0): "white", (0, 20): "black", (30, 20): "cyan"})
        self.assert_only(files[0], files[3])

    def test_mismatched_sizes_are_centered_on_black(self):
        big, small = self.image("big.png", "red", (30, 30)), self.image("small.png", "lime", (10, 10))
        self.run_combine("dsl", big.name, small.name)
        self.assert_tiles(big, (40, 30), {(0, 0): "red", (27, -4): "black", (27, 7): "lime", (27, 20): "black"})

    def test_current_directory_is_version_sorted_and_leftovers_are_skipped(self):
        two, ten, one = self.image("img2.png", "lime"), self.image("img10.PNG", "blue"), self.image("img1.jpeg", "red")
        ignored = [self.image("animation.gif"), self.dir / "notes.txt", self.dir / "link.png", self.dir / "sub.png"]
        ignored[1].write_text("not an image")
        ignored[2].symlink_to(two)
        ignored[3].mkdir()
        result = self.run_combine("v2")
        self.assertEqual(result.stdout, "(Skipping 1 leftover image(s): ./img10.PNG)\n")
        self.assert_tiles(one, (30, 40), {(0, 0): "red", (0, 20): "lime"})
        self.assert_only(one, ten, *ignored)
        self.run_combine("2", "--reverse")
        self.assert_tiles(ten, (60, 40), {(0, 10): "blue", (30, 0): "red", (30, 20): "lime"})
        self.assert_only(ten, *ignored)

    def test_fixed_layouts_and_reversal(self):
        for command, flags, size, tiles in [
                ("v", [], (30, 80), {(0, 0): "red", (0, 20): "lime", (0, 40): "blue", (0, 60): "white"}),
                ("v", ["--reverse"], (30, 80), {(0, 0): "white", (0, 20): "blue", (0, 40): "lime", (0, 60): "red"}),
                ("dsl", ["--reverse"], (120, 20), {(0, 0): "white", (30, 0): "blue", (60, 0): "lime", (90, 0): "red"}),
                ("square", [], (60, 40), {(0, 0): "red", (30, 0): "lime", (0, 20): "blue", (30, 20): "white"})]:
            with self.subTest(command=command, flags=flags):
                files = self.images("red", "lime", "blue", "white")
                self.run_combine(command, *flags, *(f.name for f in files))
                output = files[-1 if flags else 0]
                self.assert_tiles(output, size, tiles)
                self.assert_only(output)
                output.unlink()
        files = self.images("red", "lime", "blue", "white")
        self.run_combine("2", *files)
        self.assert_tiles(files[0], (60, 20), {(0, 0): "red", (30, 0): "lime"})
        self.assert_tiles(files[2], (60, 20), {(0, 0): "blue", (30, 0): "white"})
        self.run_combine("v2", "--reverse", "--small-only", files[0], files[2])
        self.assert_tiles(files[2], (60, 40), {(0, 0): "blue", (30, 0): "white", (0, 20): "red", (30, 20): "lime"})
        self.assert_only(files[2])

    def test_v4_chooses_the_layout_of_each_batch(self):
        tall = self.images("red", "lime", "blue", "white", "yellow", size=TALL)
        self.run_combine("v4")  # 5 = 3 + 2, not 4 + 1
        self.assert_tiles(tall[0], (40, 60), {(0, 0): "red", (20, 0): "lime", (0, 30): "blue", (20, 30): "black"})
        self.assert_tiles(tall[3], (20, 60), {(0, 0): "white", (0, 30): "yellow"})
        self.assert_only(tall[0], tall[3])
        for size, expected, tiles in [
                (WIDE, (30, 80), {(0, 0): "red", (0, 20): "lime", (0, 40): "blue", (0, 60): "white"}),
                (TALL, (40, 60), {(0, 0): "red", (20, 0): "lime", (0, 30): "blue", (20, 30): "white"})]:
            files = self.images("red", "lime", "blue", "white", size=size, extension="webp")
            self.run_combine("v4", *files)
            self.assert_tiles(files[0], expected, tiles)
        wide = self.images("red", "lime", "blue", extension="avif")
        self.image("2-lime.avif", "lime", (20, 20))  # 1 image which is not wider than tall: a grid, not a column
        self.run_combine("v4", *wide)
        self.assertEqual(MODULE.size(str(wide[0])), (60, 40))  # (Pillow does not read AVIF)

    def test_small_only_skips_everything_if_any_image_is_big(self):
        small, big = self.image("small.png"), self.image("big.png", "blue", (1200, 1080))
        before = small.read_bytes()
        for command in ["dsl", "v", "2", "v2", "v4"]:
            result = self.run_combine(command, "--small-only", small.name, big.name)
            self.assertRegex(result.stderr, r'an image is ≥1296000px; skipping combine:\S*\n  "big.png"\n  "1200×1080 \(1296000px\)"')
            self.assertEqual(small.read_bytes(), before)
        nearly = self.image("nearly.png", "lime", (1200, 1079))
        self.run_combine("dsl", "--small-only", small.name, nearly.name)
        self.assert_tiles(small, (1230, 1079), {(0, 530): "red", (30, 0): "lime"})
        self.assert_only(small, big)
        big.write_text("not an image")
        tiny = self.image("tiny.png")
        result = self.run_combine("dsl", "--small-only", tiny.name, big.name, status=3)
        self.assertIn("failed to read dimensions of 'big.png'", result.stderr)
        self.assert_only(small, big, tiny)

    def test_unstack_inverts_a_grid(self):
        for command, size, tiles in [
                ("unstack", (30, 80), {(0, 0): "red", (0, 20): "lime", (0, 40): "blue", (0, 60): "white"}),
                ("unstack-last", (30, 60), {(0, 0): "red", (0, 20): "lime", (0, 40): "blue"})]:
            for extension in ["png", "jpg"]:
                with self.subTest(command=command, extension=extension):
                    files = self.images("red", "lime", "blue", "white", extension=extension)
                    self.run_combine("square", *files)
                    self.run_combine(command)
                    self.assert_tiles(files[0], size, tiles)
                    self.assert_only(files[0])
                    files[0].unlink()
        # a grid made by the old Bash `combine`: a PNG which kept its first tile's page geometry
        files = self.images("red", "lime", "blue", "white")
        old = self.dir / "old.png"
        subprocess.run(["convert", "(", *files[:2], "+append", ")", "(", *files[2:], "+append", ")", "-append", old], check=True)
        with Image.open(old) as image:
            self.assertEqual((image.size, image.info.get("page")), ((60, 40), None))
        self.run_combine("unstack", old)
        self.assert_tiles(old, (30, 80), {(0, 0): "red", (0, 20): "lime", (0, 40): "blue", (0, 60): "white"})

    def test_awkward_filenames(self):
        names = ["-negate.png", "with space & 'quote'.png", "frame[0].png", "star*.png", "x:y.png", "é.png"]
        for name, color in zip(names, ["red", "lime", "blue", "white", "yellow", "cyan"]):
            self.image(name, color)
        self.run_combine("dsl", "1", "2", "3", "-", "4", "5", "6", "--", *names)
        self.assert_tiles(self.dir / names[0], (90, 40), {(0, 0): "red", (30, 0): "lime", (60, 0): "blue",
                                                          (0, 20): "white", (30, 20): "yellow", (60, 20): "cyan"})
        self.assert_only(names[0])
        self.run_combine("unstack-last", names[0])
        self.assert_tiles(self.dir / names[0], (45, 60), {(0, 0): "red", (0, 20): "lime", (0, 40): "white"})

    def test_errors_leave_the_inputs_alone(self):
        files = self.images("red", "lime", "blue")
        names = [f.name for f in files]
        bare = self.image("bare.png").rename(self.dir / "bare")
        text = self.dir / "text.png"
        text.write_text("not an image")
        before = {path: path.read_bytes() for path in [*files, bare, text]}
        for status, message, args in [
                (1, "≥2 images required but got 1", ["dsl", names[0]]),
                (1, "≥2 images required but got 1", ["v4", names[0]]),
                (1, "explicit file count 3 is not a multiple of 2", ["2", *names]),
                (1, "explicit file count 3 is not a multiple of 2", ["v2", "--reverse", *names]),
                (1, "explicit file count 3 is not a multiple of 4", ["square", *names]),
                (1, "sparse slot set; missing slot 2 between 1 and 3", ["dsl", "1", "3", "--", *names]),
                (1, "pattern cannot end with '-'", ["dsl", "1", "2", "-", "--", *names]),
                (1, "empty row in pattern", ["dsl", "1", "-", "-", "2", "--", *names]),
                (1, "empty row in pattern", ["dsl", "-", "1", "--", *names]),
                (1, "invalid pattern token '0'", ["dsl", "0", "1", "--", *names]),
                (1, "invalid pattern token 'x.png'", ["dsl", "1", "x.png", "--", *names]),
                (1, "pattern references no images", ["dsl", "_", "_", "--", *names]),
                (1, "the same file was given twice", ["dsl", names[0], f"./{names[0]}"]),
                (1, "'bare' has no extension", ["dsl", "bare", names[0]]),
                (1, "", ["dsl", "1", "2", "3", "4", "--", *names]),
                (1, "combine.py COMMAND", ["horizontal", *names]),
                (1, "combine.py COMMAND", []),
                (3, "convert failed on '1-red.png'", ["dsl", names[0], "text.png"]),
                (3, "convert failed on 'text.png'", ["unstack", "text.png", names[0]])]:
            with self.subTest(args=args):
                self.assertIn(message, self.run_combine(*args, status=status).stderr)
                self.assertEqual({path: path.read_bytes() for path in before}, before)
                self.assert_only(*before)
        self.assertEqual(self.run_combine("dsl", "1", "2", "3", "4", "--", *names, status=1).stdout,
                         f"(Skipping 3 leftover image(s): {' '.join(names)})\n")
        empty = self.dir / "empty"
        empty.mkdir()
        for command in ["dsl", "v", "2", "v4", "unstack"]:
            result = subprocess.run([str(SCRIPT), command], cwd=empty, capture_output=True, text=True, timeout=120)
            self.assertEqual((result.returncode, result.stdout), (1, ""))
            self.assertIn("no images found", result.stderr)

    def test_files_still_being_written_are_waited_for(self):
        a, b = self.image("a.png", "red"), self.image("b.png", "lime")
        start = time.monotonic()
        self.run_combine("v", a.name, b.name, settle=False)
        self.assertGreaterEqual(time.monotonic() - start, 2)
        self.assert_tiles(a, (30, 40), {(0, 0): "red", (0, 20): "lime"})
        (self.dir / "empty.png").touch()
        for path in [a, self.dir / "empty.png"]:
            os.utime(path, (time.time() - 60,) * 2)
        with patch.object(MODULE, "WAIT_TIMEOUT", 1):
            for name in ["missing.png", "empty.png"]:
                with self.assertRaisesRegex(MODULE.Failure, f"timed out waiting for '.*{name}'") as caught:
                    MODULE.main(["dsl", str(a), str(self.dir / name)])
                self.assertEqual(caught.exception.code, 2)
        self.assertTrue(a.exists())

    def test_pattern_parser_and_v4_batching(self):
        self.assertEqual(MODULE.parse_pattern("4 1 - 3 2 _".split()), [[4, 1], [3, 2, None]])
        self.assertEqual([[len(batch) for batch in MODULE.v4_batches(list(range(count)))] for count in range(2, 11)],
                         [[2], [3], [4], [3, 2], [4, 2], [4, 3], [4, 4], [4, 3, 2], [4, 4, 2]])


if __name__ == "__main__":
    unittest.main()
