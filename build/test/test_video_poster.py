#!/usr/bin/env python3
"""Exercise video-poster.py with the real ffmpeg on generated clips in a temporary tree: both posters, the
short-video fallbacks, the caption, and that a failure neither stops the other videos nor leaves a file. CC0."""
import importlib.util
import json
import os
from fractions import Fraction
from pathlib import Path
import subprocess
import tempfile
import unittest

from PIL import Image

BUILD = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location("video_poster", BUILD / "video-poster.py")
poster = importlib.util.module_from_spec(spec)
spec.loader.exec_module(poster)

FONT = "Font: IBM-Plex-Mono-Bold\n" in subprocess.run(["convert", "-list", "font"], capture_output=True, text=True).stdout
# Stand-ins which run the real tool: `convert` records the caption (& copes with a machine lacking the font);
# `ffmpeg` fails on a video named 'broken', after writing part of its output.
CONVERT = """#!/usr/bin/env python3
import os, sys
os.environ["PATH"] = os.environ["PATH"].split(os.pathsep, 1)[1]
arguments = sys.argv[1:]
with open(os.environ["HOME"] + "/captions", "a") as log:
    log.write(arguments[-2] + "\\n")
if os.environ.get("FAIL_CONVERT"):
    sys.exit(1)
if os.environ.get("NO_FONT"):
    position = arguments.index("-font")
    del arguments[position:position + 2]
os.execvp("convert", ["convert", *arguments])
"""
FFMPEG = """#!/usr/bin/env python3
import os, sys
os.environ["PATH"] = os.environ["PATH"].split(os.pathsep, 1)[1]
if any("broken" in argument for argument in sys.argv[1:-1]):
    with open(sys.argv[-1], "wb") as partial:
        partial.write(b"\\xff\\xd8partial")
    sys.exit(1)
os.execvp("ffmpeg", sys.argv)
"""
INFO = {"duration": Fraction(65), "width": 1280, "height": 720, "codec": "h264", "bitrate": "1550000", "rate": "30/1", "sound": True}


def caption(name="./doc/x.mp4", size=12 << 20, **fields):
    return poster.caption(name, dict(INFO, **fields), size)


class VideoPosterTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.home = Path(temp.name)
        self.root, self.tools, self.scratch = self.home / "wiki", self.home / "bin", self.home / "tmp"
        for folder in (self.root, self.tools, self.scratch):
            folder.mkdir()
        for name, body in (("convert", CONVERT), ("ffmpeg", FFMPEG)):
            (self.tools / name).write_text(body)
            (self.tools / name).chmod(0o700)
        # (an interactive shell's exported functions would shadow the tools in any Bash child)
        self.env = {key: value for key, value in os.environ.items() if not key.startswith("BASH_FUNC_")}
        self.env.update(PATH=str(self.tools) + os.pathsep + os.environ["PATH"], HOME=str(self.home), TMPDIR=str(self.scratch))
        if not FONT:
            self.env["NO_FONT"] = "1"

    def clip(self, name, seconds, size="320x240", rate=30, codec=("-c:v", "libx264", "-pix_fmt", "yuv420p"), sound=False):
        path = self.root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        audio = ["-f", "lavfi", "-i", f"sine=d={seconds}", "-c:a", "aac", "-shortest"] if sound else []
        subprocess.run(["ffmpeg", "-v", "error", "-y", "-f", "lavfi", "-i", f"testsrc=d={seconds}:s={size}:r={rate}",
                        *audio, *codec, str(path)], check=True, stdin=subprocess.DEVNULL, timeout=60)
        return path

    def run_tool(self, *args, status=0, **env):
        p = subprocess.run([BUILD / "video-poster.py", *args], cwd=self.root, env=dict(self.env, **env),
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, status, p)
        self.assertNotIn("Traceback", p.stderr)
        self.assertEqual(list(self.scratch.iterdir()), [])  # no temporary directory left
        self.assertEqual([f for f in self.root.rglob("*") if f.name.endswith(".poster-tmp")], [])
        return p.stdout + p.stderr

    def images(self):
        """{relative name: (width, height)} of every poster, each of which must be a complete JPEG."""
        found = {}
        for path in sorted(self.root.rglob("*-poster*.jpg")):
            with Image.open(path) as image:
                image.load()
                self.assertEqual(image.format, "JPEG")
                found[str(path.relative_to(self.root))] = image.size
        return found

    def captions(self):
        log = self.home / "captions"
        return log.read_text().splitlines() if log.exists() else []

    def test_filmstrips(self):
        video = self.clip("a.mp4", 3, sound=True)
        self.clip("sub/b c.webm", 2, "200x120", 60, ("-c:v", "libvpx-vp9", "-b:v", "200k"))
        self.clip("doc/www/site/skipped.mp4", 0.2)
        self.clip("not-a-video.mkv", 0.2)
        (self.root / "link.mp4").symlink_to(video)
        self.run_tool("2")
        # 3×3 cells of ⅓ size + 2px grid lines; 5×5 cells 350px wide + 3px grid lines, under a 60px caption bar
        self.assertEqual(self.images(), {"a.mp4-poster.jpg": (322, 244), "a.mp4-poster-large.jpg": (1762, 1382),
                                         "sub/b c.webm-poster.jpg": (202, 124), "sub/b c.webm-poster-large.jpg": (1762, 1122)})
        first, second = sorted(self.captions())
        self.assertRegex(first, rf"^/a\.mp4  \|  3s  \|  sound  \|  320×240  \|  {video.stat().st_size // 1024}KB  \|  H\.264  \|  0\.\dMbps$")
        self.assertRegex(second, r"^/sub/b c\.webm  \|  2s  \|  no sound  \|  200×120  \|  \d+KB  \|  VP9  \|  0\.\dMbps  \|  60fps$")
        self.assertEqual((self.root / "a.mp4-poster.jpg").stat().st_mode & 0o777, 0o666 & ~self.umask())

        # an existing poster is never redone, whatever it holds; only the missing one is made
        before = {path: path.stat().st_mtime_ns for path in self.root.rglob("*-poster*.jpg")}
        (self.root / "a.mp4-poster-large.jpg").unlink()
        (self.root / "sub/b c.webm-poster.jpg").write_text("placeholder")
        output = self.run_tool()
        self.assertNotIn("b c.webm", output)
        self.assertEqual((self.root / "sub/b c.webm-poster.jpg").read_text(), "placeholder")
        self.assertEqual(len(self.captions()), 3)
        self.assertEqual(before[self.root / "a.mp4-poster.jpg"], (self.root / "a.mp4-poster.jpg").stat().st_mtime_ns)
        self.assertEqual(self.run_tool(), "")

    def umask(self):
        mask = os.umask(0)
        os.umask(mask)
        return mask

    def test_short_videos(self):
        self.clip("instant.mp4", 0.4, "160x120", 25)  # ≤0.5s: both posters are the first frame
        self.clip("brief.avi", 0.8, "160x90", 25, ("-c:v", "mpeg4"))  # ≤1s: 3×3 grid, but a single large frame
        self.clip("it's 100%w \\n.mp4", 0.4, "160x120", 25)  # nothing in a name is expanded by the tools
        self.run_tool()
        self.assertEqual(self.images(), {"instant.mp4-poster.jpg": (160, 120), "instant.mp4-poster-large.jpg": (1750, 1370),
                                         "brief.avi-poster.jpg": (163, 94), "brief.avi-poster-large.jpg": (1750, 1040),
                                         "it's 100%w \\n.mp4-poster.jpg": (160, 120),
                                         "it's 100%w \\n.mp4-poster-large.jpg": (1750, 1370)})
        self.assertRegex(sorted(self.captions())[0], r"^/brief\.avi  \|  0s  \|  no sound  \|  160×90  \|  \d+KB  \|  mpeg4  \|  \d\.\dMbps$")
        self.assertTrue(sorted(self.captions())[2].startswith("/it's 100%%w \\\\n.mp4  |  "))

    def test_caption(self):
        self.assertEqual(caption(), "/doc/x.mp4  |  1:05  |  sound  |  1280×720  |  12MB  |  H.264  |  1.5Mbps")
        for seconds, text in (("0.9", "0s"), ("59.999", "59s"), ("60", "1:00"), ("3725.5", "62:05")):
            self.assertEqual(caption(duration=Fraction(seconds)).split("  |  ")[1], text)
        self.assertEqual(caption(duration=None, sound=False).split("  |  ")[1:3], ["?", "no sound"])
        # whole units: truncated to 1 decimal, then rounded half-to-even, as the Bash `bc` + `printf '%.0f'` did
        for size, text in ((0, "0KB"), (1023, "0KB"), (2047, "1KB"), ((1 << 20) - 1, "1023KB"), (1 << 20, "1MB"),
                           (int(1.49 * 2**20), "1MB"), (3 << 19, "2MB"), (5 << 19, "2MB"), (7 << 19, "4MB"),
                           ((1 << 30) - 1, "1024MB"), (1 << 30, "1GB"), (3 << 29, "2GB"), (5 << 29, "2GB"), (40 << 30, "40GB")):
            self.assertEqual(poster.file_size(size), text, size)
        for bitrate, text in (("0", "0.0Mbps"), ("99999", "0.0Mbps"), ("1999999", "1.9Mbps"), ("25000000", "25.0Mbps")):
            self.assertEqual(caption(bitrate=bitrate).split("  |  ")[6], text)
        for rate, text in (("48/1", "48fps"), ("60000/1001", "59fps"), ("120/1", "120fps")):
            self.assertEqual(caption(rate=rate).split("  |  ")[7], text)
        for rate in ("30/1", "48000/1001", "0/0", ""):
            self.assertEqual(len(caption(rate=rate).split("  |  ")), 7, rate)
        # a missing bit-rate drops its own field only
        self.assertEqual(caption(bitrate="", rate="60/1").split("  |  ")[5:], ["H.264", "60fps"])
        for codec, text in (("h264", "H.264"), ("avc1", "H.264"), ("hevc", "H.265"), ("h265", "H.265"), ("vp8", "VP8"),
                            ("vp9", "VP9"), ("av1", "AV1"), ("mpeg4", "mpeg4"), ("", "")):
            self.assertEqual(caption(codec=codec).split("  |  ")[5], text)
        # paths over 80 characters keep their last 77
        self.assertEqual(caption("./" + "d" * 75 + ".mp4").split("  |  ")[0], "/" + "d" * 75 + ".mp4")
        self.assertEqual(caption("./" + "d" * 80 + "/é.mp4").split("  |  ")[0], "..." + "d" * 71 + "/é.mp4")

    def test_probe(self):
        report = {"format": {"duration": "2.500000"},  # no bit-rate; the audio stream first
                  "streams": [{"codec_type": "audio", "codec_name": "aac", "r_frame_rate": "0/0"},
                              {"codec_type": "video", "codec_name": "vp9", "width": 64, "height": 48, "r_frame_rate": "50/1"}]}
        original = poster.run
        self.addCleanup(setattr, poster, "run", original)
        poster.run = lambda *argv: json.dumps(report).encode()
        self.assertEqual(poster.probe("x"), {"duration": Fraction(5, 2), "width": 64, "height": 48, "codec": "vp9",
                                             "bitrate": "", "rate": "50/1", "sound": True})
        self.assertEqual(poster.caption("./x", poster.probe("x"), 0), "/x  |  2s  |  sound  |  64×48  |  0KB  |  VP9  |  50fps")
        report = {"format": {"duration": "N/A"}, "streams": []}
        self.assertEqual(poster.probe("x")["duration"], None)
        # `fps=` samples: N⁄duration, truncated to 6 decimals
        self.assertEqual([poster.sampling(10, Fraction(3)), poster.sampling(26, Fraction("65.5")), poster.sampling(10, None)],
                         ["fps=3.333333,", "fps=0.396946,", ""])

    def test_failures(self):
        self.clip("a/good.mp4", 2, "64x48", 10)
        (self.root / "bad.mp4").write_text("not a video")
        (self.root / "empty.webm").touch()
        self.clip("broken.mp4", 2, "64x48", 10)
        output = self.run_tool("3", status=1)
        self.assertEqual(sorted(self.images()), ["a/good.mp4-poster-large.jpg", "a/good.mp4-poster.jpg"])
        for name in ("./bad.mp4", "./empty.webm"):
            self.assertEqual(output.count(f"Could not generate filmstrip posters for {name}: ffprobe failed"), 1)
        self.assertEqual(output.count("poster for ./broken.mp4: ffmpeg failed"), 2)  # the 2nd poster is still attempted
        self.assertNotIn("Could not", "".join(line for line in output.splitlines() if "good.mp4" in line))

        # `convert` fails: the small poster is unaffected, and no large one is left
        self.clip("c.mp4", 2, "64x48", 10)
        output = self.run_tool(status=1, FAIL_CONVERT="1")
        self.assertIn("Could not generate large filmstrip poster for ./c.mp4: convert failed", output)
        self.assertEqual([name for name in self.images() if name.startswith("c.")], ["c.mp4-poster.jpg"])

    def test_compression_failure(self):
        # A poster which could not be compressed is kept (it is complete), and reported.
        (self.tools / "jpegtran").write_text("#!/bin/sh\nexit 1\n")
        (self.tools / "jpegtran").chmod(0o700)
        self.clip("a.mp4", 2, "64x48", 10)
        output = self.run_tool(status=1)
        self.assertEqual(output.count("Could not compress"), 2)
        self.assertEqual(sorted(self.images()), ["a.mp4-poster-large.jpg", "a.mp4-poster.jpg"])
        (self.tools / "jpegtran").unlink()
        self.assertEqual(self.run_tool(), "")

    def test_usage(self):
        for arguments in (["0"], ["x"], ["2", "3"]):
            self.assertIn("Usage", self.run_tool(*arguments, status=2))


if __name__ == "__main__":
    unittest.main()
