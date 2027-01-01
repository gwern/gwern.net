#!/usr/bin/env python3
"""compressVideo on tiny generated clips, with the real ffmpeg/ffprobe/libx265. No archive access. CC0."""
from pathlib import Path
import json
import os
import shutil
import signal
import subprocess
import tempfile
import time
import unittest

BUILD = Path(__file__).resolve().parents[1]
TOOL = BUILD / "compressVideo"
FFMPEG = shutil.which("ffmpeg")
SOURCE = ["-f", "lavfi", "-i", "testsrc2=size=64x64:rate=10:duration=1"]
TONE = ["-f", "lavfi", "-i", "sine=duration=1"]
H264 = ["-c:v", "libx264", "-qp", "0", "-pix_fmt", "yuv444p"]  # lossless & untagged: recompression saves ~45%
# (A filter, because FFmpeg 8 ignores `-color_primaries` & `-color_trc` as output options here.)
PAL = ["-vf", "setparams=colorspace=bt470bg:color_primaries=bt470bg:color_trc=bt470bg"]
HLG = ["-vf", "setparams=colorspace=bt2020nc:color_primaries=bt2020:color_trc=arib-std-b67"]
# Between the tool and FFmpeg: log each encode's CRF, & inject the faults a real run only meets rarely.
WRAPPER = r"""#!/bin/bash
args=("$@")
if [[ " $* " != *" libx265 "* ]]; then exec "$REAL_FFMPEG" "$@"; fi
while [[ $1 != -crf ]]; do shift; done
echo "$2" >> "$HOME/encodes"
if [[ -n ${FAIL:-} ]]; then exit 1; fi
if [[ -n ${HANG:-} ]]; then touch "$HOME/hanging"; exec sleep 60; fi
if [[ -n ${FEWER:-} ]]; then args=("${args[@]:0:${#args[@]}-1}" -frames:v 5 "${args[-1]}"); fi
"$REAL_FFMPEG" "${args[@]}" 2>/dev/null || exit
if [[ -n ${MODIFY:-} ]]; then printf x >> "$MODIFY"; fi
"""


def streams(path):
    out = subprocess.run(["ffprobe", "-v", "error", "-show_streams", "-of", "json", path],
                         stdout=subprocess.PIPE, check=True).stdout
    return json.loads(out)["streams"]


def video(path):
    v = streams(path)[0]
    return v["codec_name"], v["codec_tag_string"]


def colors(path):
    v = streams(path)[0]
    return v.get("color_space"), v.get("color_primaries"), v.get("color_transfer")


@unittest.skipUnless(FFMPEG and shutil.which("ffprobe"), "needs ffmpeg & ffprobe")
class CompressVideo(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.clips = Path(tempfile.mkdtemp(prefix="compressVideo clips "))
        cls.addClassCleanup(shutil.rmtree, cls.clips)
        (cls.clips / "s.srt").write_text("1\n00:00:00,000 --> 00:00:01,000\nhello\n")
        x265 = ["-c:v", "libx265", "-x265-params", "log-level=none"]
        for name, args in {
                "h264.mp4": [*SOURCE, *TONE, *H264, "-c:a", "aac", "-shortest"],
                "pal.mp4": [*SOURCE, *H264, "-pix_fmt", "yuv420p", *PAL],
                "hev1.mp4": [*SOURCE, *TONE, *x265, "-tag:v", "hev1", "-c:a", "libmp3lame", "-shortest"],
                "hvc1.mp4": [*SOURCE, *x265, "-tag:v", "hvc1"],
                "audio2.mp4": [*SOURCE, *TONE, *H264, "-map", "0:v", "-map", "1:a", "-map", "1:a", "-c:a", "aac", "-shortest"],
                "subtitle.mp4": [*SOURCE, "-i", "s.srt", *H264, "-c:s", "mov_text"],
                "timecode.mp4": [*SOURCE, *H264, "-timecode", "01:00:00:00"],
                "hlg.mp4": [*SOURCE, *x265, "-pix_fmt", "yuv420p10le", *HLG]}.items():
            subprocess.run([FFMPEG, "-nostdin", "-v", "error", *args, name], cwd=cls.clips, check=True)

    def setUp(self):
        self.home = Path(tempfile.mkdtemp(prefix="compressVideo test "))
        self.addCleanup(shutil.rmtree, self.home)
        tools = self.home / "bin"
        tools.mkdir()
        (tools / "ffmpeg").write_text(WRAPPER)
        (tools / "ffmpeg").chmod(0o700)
        self.dir = self.home / "work dir"
        self.dir.mkdir()
        self.env = dict(PATH=f"{tools}{os.pathsep}{os.environ['PATH']}", HOME=str(self.home), TMPDIR=str(self.home),
                        REAL_FFMPEG=FFMPEG, COMPRESS_DEBUG="1", MIN_SSIM="0.9")

    def clip(self, name, to=None):
        return Path(shutil.copy(self.clips / name, self.dir / (to or name)))

    def run_tool(self, *args, status=0, cwd=None, **env):
        p = subprocess.run([TOOL, *args], cwd=cwd or self.dir, env=dict(self.env, **env), stdin=subprocess.DEVNULL,
                           stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, timeout=120)
        self.assertEqual(p.returncode, status, p)
        self.assertNotIn("Traceback", p.stderr)
        return p.stdout + p.stderr

    def files(self):
        return sorted(p.name for p in self.dir.iterdir())

    def encodes(self):
        log = self.home / "encodes"
        return log.read_text().split() if log.exists() else []

    def test_replacement(self):
        path = self.clip("h264.mp4")
        path.chmod(0o640)
        os.utime(path, (1e9, 1e9))
        size = path.stat().st_size
        out = self.run_tool("h264.mp4")
        self.assertRegex(out, r"% reduction; CRF 26; SSIM 0\.\d+; 10 frames")
        self.assertEqual(video(path), ("hevc", "hvc1"))
        self.assertEqual([s["codec_name"] for s in streams(path)], ["hevc", "aac"])
        self.assertEqual(colors(path), ("bt709",) * 3)  # the default for an untagged source
        self.assertLess(path.stat().st_size, size * 0.8)
        self.assertEqual(path.stat().st_mode & 0o777, 0o640)
        self.assertGreater(path.stat().st_mtime, 2e9 - 1e9)  # mode kept, timestamp new
        self.assertEqual(self.files(), ["h264.mp4"])
        self.assertIn("Already HEVC/hvc1 SDR; skipping", self.run_tool("h264.mp4"))
        self.assertEqual(self.encodes(), ["26"])

    def test_preflight(self):
        good, junk = self.clip("h264.mp4"), self.dir / "junk.mp4"
        junk.write_text("not a video")
        self.clip("h264.mp4", "movie.mkv")
        before = good.read_bytes()
        for bad, why in (("missing.mp4", "no such file"), ("junk.mp4", "not MP4 data"), ("movie.mkv", "not named '.mp4'")):
            out = self.run_tool("h264.mp4", bad, status=1)
            self.assertIn(why, out)
            self.assertIn("no files changed", out)
        self.assertEqual((good.read_bytes(), self.encodes()), (before, []))
        # Without arguments, the same junk is only skipped; non-MP4 names are not considered at all.
        out = self.run_tool()
        self.assertIn("implied arguments: ./h264.mp4 ./junk.mp4", out)
        self.assertRegex(out, r'Warning \(compressVideo.main:\d+\): skipping: not MP4 data .*"./junk.mp4"')
        self.assertEqual(video(good), ("hevc", "hvc1"))
        self.assertEqual(video(self.dir / "movie.mkv"), ("h264", "avc1"))
        junk.unlink()
        good.unlink()
        (self.dir / "movie.mkv").unlink()
        self.assertIn("no arguments, and no MP4s", self.run_tool(status=2))

    def test_settings(self):  # fix 1
        path = self.clip("h264.mp4")
        before = path.read_bytes()
        for name, value in (("CRF", "high"), ("CRF", "24.5"), ("CRF", "52"), ("SIZE_REDUCTION_THRESHOLD", "20%"),
                            ("MIN_SSIM", "97"), ("MIN_SSIM", "nan"), ("MAX_DURATION_DRIFT", "-1"), ("AUDIO_BITRATE", "loud")):
            out = self.run_tool("h264.mp4", status=2, **{name: value})
            self.assertRegex(out, rf'invalid {name}; no files changed.*"{value}"')
        self.assertEqual((path.read_bytes(), self.encodes()), (before, []))
        self.run_tool("h264.mp4", CRF="", SIZE_REDUCTION_THRESHOLD="10.5", MIN_SSIM="0", MAX_DURATION_DRIFT="1e-1")
        self.assertEqual(self.encodes(), ["26"])  # empty means the default, as in Bash

    def test_hevc(self):
        hvc1, hev1 = self.clip("hvc1.mp4"), self.clip("hev1.mp4")
        before = hvc1.read_bytes()
        frames = subprocess.run([FFMPEG, "-v", "error", "-i", hev1, "-map", "0:v", "-c", "copy", "-f", "md5", "-"],
                                stdout=subprocess.PIPE, check=True).stdout
        out = self.run_tool("hvc1.mp4", "hev1.mp4")
        self.assertIn("Already HEVC/hvc1 SDR; skipping", out)
        self.assertIn("transcoding audio 'mp3' → AAC", out)
        self.assertEqual(hvc1.read_bytes(), before)
        self.assertEqual([(s["codec_name"], s["codec_tag_string"]) for s in streams(hev1)], [("hevc", "hvc1"), ("aac", "mp4a")])
        self.assertEqual(subprocess.run([FFMPEG, "-v", "error", "-i", hev1, "-map", "0:v", "-c", "copy", "-f", "md5", "-"],
                                        stdout=subprocess.PIPE, check=True).stdout, frames)  # video packets copied
        self.assertEqual(self.encodes(), [])
        self.assertIn("Keeping HDR or HEVC source in local mode", self.run_tool("hvc1.mp4", COMPRESS_VIDEO_LOCAL="1", FORCE="1"))
        # FORCE re-encodes even HEVC/hvc1; a second generation of this clip saves too little, so it is kept.
        self.assertIn("below threshold 20%; keeping original", self.run_tool("hvc1.mp4", FORCE="1"))
        self.assertEqual((hvc1.read_bytes(), self.encodes(), self.files()), (before, ["26"], ["hev1.mp4", "hvc1.mp4"]))

    def test_gates(self):
        path = self.clip("h264.mp4")
        before = path.read_bytes()
        self.assertIn("below threshold 60%", self.run_tool("h264.mp4", SIZE_REDUCTION_THRESHOLD="60"))
        out = self.run_tool("h264.mp4", MIN_SSIM="0.99999", SIZE_REDUCTION_THRESHOLD="-1000")
        self.assertIn("at CRF 18 is below 0.99999", out)
        self.assertRegex(out, r'not recompressed:\S* "h264.mp4"')
        self.assertEqual(self.encodes(), ["26", "26", "22", "18"])
        self.assertIn("not recompressed", self.run_tool("h264.mp4", CRF="3", MIN_SSIM="0.99999", SIZE_REDUCTION_THRESHOLD="-1000"))
        self.assertEqual(self.encodes()[4:], ["3"])  # no negative CRF
        self.assertIn("frame count changed (10 → 5); keeping original", self.run_tool("h264.mp4", FEWER="1"))
        self.assertIn("ffmpeg failed; keeping original", self.run_tool("h264.mp4", status=1, FAIL="1"))
        self.assertEqual((path.read_bytes(), self.files()), (before, ["h264.mp4"]))

    def test_completion_record(self):
        if not shutil.which("exiftool"):
            self.skipTest("needs exiftool")
        path = self.clip("h264.mp4")
        self.assertIn("below threshold", self.run_tool("--new", "h264.mp4", SIZE_REDUCTION_THRESHOLD="60"))
        self.assertEqual(video(path), ("h264", "avc1"))
        self.assertIn("Already tried with these settings", self.run_tool("h264.mp4", SIZE_REDUCTION_THRESHOLD="60"))
        self.assertEqual(self.encodes(), ["26"])
        self.assertIn("below threshold", self.run_tool("h264.mp4", SIZE_REDUCTION_THRESHOLD="60", FORCE="1"))
        # Other settings are another trial, & its output is marked as done under them.
        self.run_tool("h264.mp4", COMPRESS_NEW="1")
        self.assertEqual((video(path), self.files()), (("hevc", "hvc1"), ["h264.mp4"]))
        check = subprocess.run(["python3", "-I", BUILD / "compression_cache.py", "check", path], stdout=subprocess.PIPE,
                               env=dict(self.env, CRF="26", AUDIO_BITRATE="128k", SIZE_REDUCTION_THRESHOLD="20",
                                        MAX_DURATION_DRIFT="0.2"))
        self.assertEqual(check.stdout.strip(), b"hit")

    def test_extra_streams(self):  # fix 2
        for name, what in (("audio2.mp4", "2 audio"), ("subtitle.mp4", "1 subtitle")):
            path = self.clip(name)
            before = path.read_bytes()
            self.assertIn(f"streams which would be lost ({what}); keeping original", self.run_tool(name))
            self.assertEqual(path.read_bytes(), before)
        self.assertEqual(self.encodes(), [])
        # The import helper's mode maps every stream, so nothing is lost there.
        self.run_tool("audio2.mp4", COMPRESS_VIDEO_LOCAL="1")
        self.assertEqual([s["codec_name"] for s in streams(self.dir / "audio2.mp4")], ["hevc", "aac", "aac"])
        # A timecode track is not content.
        path = self.clip("timecode.mp4")
        self.assertEqual([s["codec_type"] for s in streams(path)], ["video", "data"])
        self.run_tool("timecode.mp4")
        self.assertEqual([s["codec_name"] for s in streams(path)], ["hevc"])

    def test_color(self):  # fix 3
        pal = self.clip("pal.mp4")
        tags = colors(pal)
        self.assertEqual(tags, ("bt470bg",) * 3)  # (matrix, primaries, transfer)
        self.run_tool("pal.mp4")
        self.assertEqual((video(pal), colors(pal)), (("hevc", "hvc1"), tags))
        # HDR is tone-mapped to BT.709, & replaced whatever the saving.
        hlg = self.clip("hlg.mp4")
        out = self.run_tool("hlg.mp4", SIZE_REDUCTION_THRESHOLD="99")
        self.assertIn("HDR detected (color_transfer=arib-std-b67)", out)
        self.assertIn("SSIM n/a", out)
        self.assertEqual((colors(hlg), streams(hlg)[0]["pix_fmt"]), (("bt709",) * 3, "yuv420p"))

    def test_extension_and_paths(self):
        upper = self.clip("h264.mp4", "Movie.MP4")
        self.assertIn("Normalized extension: Movie.mp4", self.run_tool("Movie.MP4"))
        self.assertEqual((self.files(), video(self.dir / "Movie.mp4")), (["Movie.mp4"], ("hevc", "hvc1")))
        upper = self.clip("h264.mp4", "Movie.MP4")
        self.assertRegex(self.run_tool("Movie.MP4", status=1), r'destination already exists:\S* "Movie.mp4"')
        self.assertEqual(video(upper), ("h264", "avc1"))
        # `path2File`: wiki-relative paths & Gwern.net URLs name files under ~/wiki/ (here a temporary $HOME).
        doc = self.home / "wiki" / "doc" / "x"
        doc.mkdir(parents=True)
        for name, arg in (("a.mp4", "https://gwern.net/doc/x/a.mp4#t=5"), ("b.mp4", "/doc/x/b.mp4"),
                          ("c.mp4", "doc/x/c.mp4"), ("-d.mp4", "-d.mp4")):
            shutil.copy(self.clips / "h264.mp4", doc / name)
            self.run_tool(arg, cwd=doc if arg == name else self.home)
            self.assertEqual(video(doc / name), ("hevc", "hvc1"))
        self.assertRegex(self.run_tool("/doc/x/e.mp4", status=1), rf'no such file:\S* "{self.home}/wiki/doc/x/e.mp4"')

    def test_source_changed(self):  # fix 4
        path = self.clip("h264.mp4")
        before = path.read_bytes()
        out = self.run_tool("h264.mp4", status=1, MODIFY=str(path))
        self.assertRegex(out, r'source changed during encoding; not replacing it:\S* "h264.mp4"')
        self.assertEqual((path.read_bytes(), self.files()), (before + b"x", ["h264.mp4"]))

    def test_interrupt(self):
        path = self.clip("h264.mp4")
        before = path.read_bytes()
        for number in (signal.SIGTERM, signal.SIGINT):
            p = subprocess.Popen([TOOL, "h264.mp4"], cwd=self.dir, env=dict(self.env, HANG="1"), stdin=subprocess.DEVNULL,
                                 stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)
            for _ in range(600):
                if (self.home / "hanging").exists():
                    break
                time.sleep(0.05)
            self.assertEqual(len(self.files()), 2)  # the encode's temp file
            p.send_signal(number)
            self.assertEqual((p.wait(timeout=30), p.stderr.read()), (128 + number, b""))
            p.stderr.close()
            (self.home / "hanging").unlink()
            self.assertEqual((path.read_bytes(), self.files()), (before, ["h264.mp4"]))


if __name__ == "__main__":
    unittest.main()
