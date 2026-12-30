#!/usr/bin/env python3
"""Run gwmv.py (`gwmv`, `gwmvdir`, `png2JPGQualityCheck`) in a temporary HOME with a scratch wiki repository
& stand-ins for gwsed, rsync & compressJPG: nothing touches the real ~/wiki or the server. CC0."""
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import unittest

from PIL import Image, ImageFilter

BUILD = Path(__file__).resolve().parents[1]
WRAPPERS = "\n".join(line for line in (BUILD / "bash.sh").read_text().splitlines()
                     if re.match(r"(_gwmv|gwmv|gwmvdir|png2JPGQualityCheck) *\(\) +\{", line))


class GwmvTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.home = Path(temp.name)
        self.wiki = self.home / "wiki"
        self.conf = self.wiki / "static/nginx/redirect"
        self.fragments = self.wiki / "metadata/annotation"
        for folder in [self.conf, self.fragments, self.wiki / "doc/sub", self.home / "bin", self.home / "tmp"]:
            folder.mkdir(parents=True)
        (self.wiki / "static/build").symlink_to(BUILD)  # where the bash.sh wrappers look for gwmv.py
        (self.conf / "move.conf").write_text('"~^/doc/z\\.pdf.*$" "/doc/a.pdf";\n')
        (self.conf / "broken.conf").write_text('"~^/x$" "/doc/a.pdf";\n"~^/y$" "/doc/a.pdf.html";\n')
        (self.wiki / "doc/a.pdf").write_text("pdf")
        (self.wiki / "doc/untracked.pdf").write_text("pdf")
        Image.effect_noise((128, 128), 60).filter(ImageFilter.GaussianBlur(6)).convert("RGB").save(self.wiki / "doc/photo.png")
        # No inherited variables: exported shell functions (`BASH_FUNC_gwsed%%` etc.) would shadow the stand-ins.
        self.env = dict(HOME=temp.name, PATH=f"{self.home / 'bin'}{os.pathsep}{os.environ['PATH']}", TMPDIR=str(self.home / "tmp"),
                        GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1")
        self.stub("gwsed", r"""
            echo "gwsed ${GWSED_SYNC:-0} $*" >> "$HOME/log"
            if [[ $1 == --wait ]]; then
                if [[ -n ${LOCK_CONF:-} ]]; then chmod a-w "$HOME/wiki/static/nginx/redirect/move.conf"; fi
                exit "${WAIT_STATUS:-0}"
            fi
            exit "${REWRITE_STATUS:-0}" """)
        self.stub("rsync", 'echo "rsync $*" >> "$HOME/log"; exit "${RSYNC_STATUS:-0}"')
        self.stub("compressJPG", 'echo "compressJPG" >> "$HOME/log"; exit "${COMPRESS_STATUS:-0}"')
        self.stub("git", f'if [[ -n ${{GIT_MV_FAILS:-}} && " $* " == *" mv "* ]]; then exit 1; fi; exec {shutil.which("git")} "$@"')
        self.git("init", "--quiet")
        self.git("add", "doc/a.pdf", "doc/photo.png")
        self.git("-c", "user.name=t", "-c", "user.email=t@example.com", "commit", "--quiet", "--message=fixture")

    def stub(self, name, body):
        tool = self.home / "bin" / name
        tool.write_text("#!/bin/bash\n" + body + "\n")
        tool.chmod(0o700)

    def git(self, *args):
        return subprocess.run(["git", *args], cwd=self.wiki, env=self.env, check=True, capture_output=True, text=True).stdout

    def gwmv(self, *args, status=0, cwd=None, command="mv", **env):
        p = subprocess.run(["/usr/bin/python3", "-I", "-B", BUILD / "gwmv.py", command, *args], cwd=cwd or self.wiki,
                           env=dict(self.env, **env), capture_output=True, text=True, timeout=60)
        self.assertEqual(p.returncode, status, p)
        self.assertNotIn("Traceback", p.stderr)
        return p

    def log(self):
        log = self.home / "log"
        return log.read_text().splitlines() if log.exists() else []

    def state(self):
        """Everything a move may change, except the log."""
        files = {str(p.relative_to(self.wiki)): p.read_bytes() for p in sorted(self.wiki.rglob("*"))
                 if p.is_file() and ".git" not in p.parts and "build" not in p.parts}
        return files, self.git("status", "--porcelain")

    def test_refusals(self):
        (self.wiki / "doc/b.pdf").write_text("other")
        before = self.state()
        for status, args in [(2, []), (2, ["doc/a.pdf"]), (2, ["doc/a.pdf", "doc/c.pdf", "doc/d.pdf"]),
                             (8, ["doc/a.pdf", "../outside.pdf"]), (8, ["doc/a.pdf", 'doc/"c".pdf']), (8, ["doc/a.pdf", "doc/$c.pdf"]),
                             (7, ["doc/a.pdf", "doc/missing/c.pdf"]), (3, ["doc/sub", "doc/sub2"]), (4, ["doc/none.pdf", "doc/c.pdf"]),
                             (5, ["doc/a.pdf", "doc/b.pdf"]), (3, ["doc/untracked.pdf", "doc/c.pdf"])]:
            with self.subTest(args=args):
                self.gwmv(*args, status=status)
        self.assertEqual(self.log(), [])  # all refused before even `gwsed --wait`
        self.gwmv("doc/a.pdf", "doc/c.pdf", status=1, WAIT_STATUS="1")
        (self.conf / "move.conf").rename(self.conf / "move.away")
        self.gwmv("doc/a.pdf", "doc/c.pdf", status=1)
        (self.conf / "move.away").rename(self.conf / "move.conf")
        self.assertEqual(self.log(), ["gwsed 0 --wait"])
        self.assertEqual(self.state(), before)

    def test_ambiguous_outside_wiki(self):
        (self.home / "doc").mkdir()
        (self.home / "doc/a.pdf").write_text("private")
        before = self.state()
        for command, args in [("mv", ["doc/a.pdf", "doc/b.pdf"]), ("mv", ["./doc/a.pdf", "/doc/b.pdf"]), ("dir", ["doc", "doc2"])]:
            with self.subTest(command=command, args=args):
                self.assertIn("Ambiguous", self.gwmv(*args, status=8, cwd=self.home, command=command).stderr)
        self.assertEqual(self.log(), [])
        self.assertEqual(self.state(), before)
        # only OLD matters: ~/doc existing does not make the target ambiguous; nor does an absolute OLD
        self.gwmv("/doc/a.pdf", "doc/b.pdf", cwd=self.home)
        self.gwmv("doc/b.pdf", "doc/sub", cwd=self.home)
        self.assertTrue((self.wiki / "doc/sub/b.pdf").exists())
        self.assertEqual((self.home / "doc/a.pdf").read_text(), "private")

    def assertMoveLog(self, log, old, new, *, converted=False):
        # Only the upload and synchronous rewrite overlap. Check both exact
        # invocations, including multiplicity, without assuming who logs first.
        self.assertEqual(log[:-2], ["gwsed 0 --wait"] + (["compressJPG"] if converted else []))
        self.assertCountEqual(log[-2:], [
            f"gwsed 1 {old} {new}",
            f"rsync --mkpath --chmod=a+r --quiet -- {self.wiki}{new} gwern@176.9.41.242:/home/gwern/gwern.net{new}"])

    def test_move(self):
        for folder in ["backlink", "similar", "link-bibliography"]:
            (self.fragments / folder).mkdir()
            (self.fragments / folder / "%2Fdoc%2Fa.pdf.html").touch()
        for name in ["%2Fdoc%2Fa.pdf.html", "%2Fdoc%2Fa.pdf%23page%3D2.html",  # the file's own fragments
                     "%2Fdoc%2Fsub%2Fa.pdf.html", "%2Fdoc%2Fxa.pdf.html", "%2Fdoc%2Fa.pdfx.html", "%2Fdoc%2Fa.pdf.html%23x.html",
                     "%2Fdoc%2Fa.pdf.json", "%2Fdoc%2Fa.pdf%23page%3D2.json", "%2Fdoc%2Fa.pdfx.json"]:
            (self.fragments / name).touch()
        p = self.gwmv("doc/a.pdf", "doc/b.pdf")
        self.assertFalse((self.wiki / "doc/a.pdf").exists())
        self.assertEqual((self.wiki / "doc/b.pdf").read_text(), "pdf")
        self.assertEqual(self.git("status", "--porcelain", "--untracked-files=no"), "R  doc/a.pdf -> doc/b.pdf\n")
        self.assertMoveLog(self.log(), "/doc/a.pdf", "/doc/b.pdf")
        rule = '"~^/doc/a\\.pdf.*$" "/doc/b.pdf";'
        self.assertEqual(p.stdout, rule + "\n")
        # the redirect which pointed at the old path now points at the new one; its own rule follows
        self.assertEqual((self.conf / "move.conf").read_text(), '"~^/doc/z\\.pdf.*$" "/doc/b.pdf";\n' + rule + "\n")
        self.assertEqual((self.conf / "broken.conf").read_text(), '"~^/x$" "/doc/b.pdf";\n"~^/y$" "/doc/a.pdf.html";\n')
        self.assertEqual([f for f in self.fragments.glob("*/*")], [])
        self.assertEqual(sorted(f.name for f in self.fragments.iterdir() if f.is_file()),
                         ["%2Fdoc%2Fa.pdf.html%23x.html", "%2Fdoc%2Fa.pdfx.html", "%2Fdoc%2Fa.pdfx.json", "%2Fdoc%2Fsub%2Fa.pdf.html", "%2Fdoc%2Fxa.pdf.html"])
        # The parent trace records launch order, independently of child scheduling.
        steps = ["+ gwsed --wait", "+ git ", "+ rsync ", "+ gwsed /doc/a.pdf /doc/b.pdf", "+ rm "]
        positions = [p.stderr.index(step) for step in steps]
        self.assertEqual(positions, sorted(positions))

    def test_paths(self):
        # into a directory, by URL (with pasted invisible spaces); then by a relative path from a subdirectory, with regex metacharacters
        self.gwmv("https://gwern.net/doc/a.pdf\u2009\u2060", "/doc/sub/")
        self.assertTrue((self.wiki / "doc/sub/a.pdf").exists())
        self.gwmv("sub/a.pdf", "it's a+b [1] (c).pdf", cwd=self.wiki / "doc")
        self.assertTrue((self.wiki / "doc/it's a+b [1] (c).pdf").exists())
        self.gwmv(str(self.wiki / "doc/it's a+b [1] (c).pdf"), "/doc/a.pdf", cwd=self.home)
        # each later move retargets the earlier rules; moving back to /doc/a.pdf drops the rule which redirected it away
        self.assertEqual((self.conf / "move.conf").read_text().splitlines(), [
            '"~^/doc/z\\.pdf.*$" "/doc/a.pdf";', '"~^/doc/sub/a\\.pdf.*$" "/doc/a.pdf";',
            '"~^/doc/it\'s a\\+b \\[1\\] \\(c\\)\\.pdf.*$" "/doc/a.pdf";'])
        self.assertMoveLog(self.log()[-3:], "/doc/it's a+b [1] (c).pdf", "/doc/a.pdf")

    def test_png_to_jpg(self):
        png = self.wiki / "doc/photo.png"
        png.chmod(0o640)
        self.gwmv("doc/photo.png")
        jpg = self.wiki / "doc/photo.jpg"
        self.assertFalse(png.exists())
        self.assertEqual(jpg.read_bytes()[:3], b"\xff\xd8\xff")
        self.assertEqual(jpg.stat().st_mode & 0o777, 0o640)
        self.assertEqual(self.git("status", "--porcelain", "--untracked-files=no"), "RM doc/photo.png -> doc/photo.jpg\n")
        log = self.log()
        self.assertMoveLog(log, "/doc/photo.png", "/doc/photo.jpg", converted=True)
        # Exercise the opposite interleaving deterministically too.
        self.assertMoveLog(log[:-2] + log[-2:][::-1], "/doc/photo.png", "/doc/photo.jpg", converted=True)
        self.assertEqual(list((self.home / "tmp").iterdir()), [])

    def test_png_refused(self):
        photo = Image.open(self.wiki / "doc/photo.png")
        photo.save(self.wiki / "doc/animated.png", save_all=True, append_images=[Image.new("RGB", photo.size, "red")])
        clear = photo.convert("RGBA")
        clear.putalpha(Image.linear_gradient("L").resize(photo.size))
        clear.save(self.wiki / "doc/clear.png")
        self.git("add", "doc/animated.png", "doc/clear.png")
        before = self.state()
        for name in ["animated", "clear"]:
            self.assertIn("nothing moved", self.gwmv(f"doc/{name}.png", status=6).stderr)
        self.assertIn("nothing moved", self.gwmv("doc/photo.png", status=6, COMPRESS_STATUS="1").stderr)
        self.assertEqual(self.state(), before)
        self.assertNotIn("rsync", " ".join(self.log()))
        self.assertEqual(list((self.home / "tmp").iterdir()), [])

    def test_rollback(self):
        before = self.state()
        self.assertIn("`git mv` of /doc/a.pdf to /doc/b.pdf failed", self.gwmv("doc/a.pdf", "doc/b.pdf", status=3, GIT_MV_FAILS="1").stderr)
        self.assertEqual(self.state(), before)
        # `move.conf` becomes read-only after the checks: the `git mv`, the JPG & the retargeted redirect are all undone
        for args in [["doc/a.pdf", "doc/b.pdf"], ["doc/photo.png"]]:
            p = self.gwmv(*args, status=1, LOCK_CONF="1")
            self.assertIn("every change was undone", p.stderr)
            (self.conf / "move.conf").chmod(0o600)
            self.assertEqual(self.state(), before)
        self.assertEqual([line for line in self.log() if not line.startswith(("gwsed 0 --wait", "compressJPG"))], [])

    def test_rewrite_failure(self):
        # gwsed may have rewritten some files: the move stands, with its redirect, and the report says what is left
        (self.fragments / "%2Fdoc%2Fa.pdf.html").touch()
        p = self.gwmv("doc/a.pdf", "doc/b.pdf", status=1, REWRITE_STATUS="1")
        self.assertTrue((self.wiki / "doc/b.pdf").exists())
        self.assertIn('"~^/doc/a\\.pdf.*$" "/doc/b.pdf";', (self.conf / "move.conf").read_text())
        self.assertTrue((self.fragments / "%2Fdoc%2Fa.pdf.html").exists())
        for text in ["nothing was undone", "Not done: references to /doc/a.pdf may remain", "GWSED_SYNC=1 gwsed /doc/a.pdf /doc/b.pdf"]:
            self.assertIn(text, p.stderr)

    def test_upload_failure(self):
        self.assertIn('rsync failed? (The next sync will upload it.):\033[0m "/doc/b.pdf"', self.gwmv("doc/a.pdf", "doc/b.pdf", RSYNC_STATUS="1").stderr)

    def test_directory(self):
        old = self.wiki / "doc/old"
        old.mkdir()
        for name in ["index.md", "index.md.bak", "it's [1].pdf"]:
            (old / name).touch()
        self.git("add", "doc/old/index.md", "doc/old/index.md.bak")
        before = self.state()
        for args in [["/doc/old"], ["/doc/old", "/doc/old/inner"], ["/doc/a.pdf", "/doc/new"]]:
            self.gwmv(*args, command="dir", status=2 if len(args) == 1 else 1)
        self.gwmv("/doc/old", "/doc/new folder", command="dir", status=3)  # 1 untracked file: none is moved
        self.assertEqual(self.state(), before)
        self.git("add", "doc/old")
        p = self.gwmv("/doc/old", "/doc/new folder", command="dir")
        self.assertFalse(old.exists())
        self.assertEqual(sorted(f.name for f in (self.wiki / "doc/new folder").iterdir()), ["index.md.bak", "it's [1].pdf"])
        self.assertEqual(p.stdout.splitlines()[::2], ["doc/old/index.md.bak", "doc/old/it's [1].pdf"])

    def test_png_check(self):
        doc = self.wiki / "doc"
        photo = Image.open(doc / "photo.png")
        Image.effect_noise(photo.size, 60).convert("RGB").save(doc / "noise.png")  # compresses badly: PSNR ≈ 15dB
        photo.save(doc / "animated.png", save_all=True, append_images=[Image.new("RGB", photo.size, "red")])
        clear = photo.convert("RGBA")
        clear.putalpha(Image.linear_gradient("L").resize(photo.size))
        clear.save(doc / "clear.png")
        names = ["doc/noise.png", "doc/photo.png", "doc/animated.png", "doc/clear.png", "doc/none.png", "doc/a.pdf"]
        self.assertEqual(self.gwmv(*names, command="png-check").stdout, "doc/photo.png\n")
        self.assertEqual(self.gwmv("/doc/photo.png#x", "https://gwern.net/doc/noise.png", command="png-check", cwd=self.home).stdout,
                         f"{self.wiki}/doc/photo.png\n")
        self.assertEqual(list((self.home / "tmp").iterdir()), [])
        # the thresholds, with stand-ins: >31dB, and ≥30% smaller
        size = (doc / "photo.png").stat().st_size
        self.stub("convert", 'head --bytes="$JPG" /dev/zero > "${!#}"')
        self.stub("compare", 'echo "$PSNR (0.3)" >&2; exit 1')
        for psnr, jpg, candidate in [("31.01", size * 7 // 10, True), ("31", size // 2, False), ("40", size * 7 // 10 + 1, False),
                                     ("40", 0, False), ("inf", 1, True), ("compare: error", 1, False)]:
            with self.subTest(psnr=psnr, jpg=jpg):
                output = self.gwmv("doc/photo.png", command="png-check", PSNR=psnr, JPG=str(jpg)).stdout
                self.assertEqual(output, "doc/photo.png\n" if candidate else "")

    @unittest.skipUnless(shutil.which("parallel"), "GNU parallel is not installed")
    def test_wrappers(self):
        # the interactive names, and `png2JPGQualityCheck` as the exported function which sync.sh runs under `parallel`
        script = WRAPPERS + r"""
            export -f _gwmv png2JPGQualityCheck
            [[ $(echo doc/photo.png | parallel png2JPGQualityCheck) == doc/photo.png ]]
            gwmv doc/a.pdf doc/sub && gwmvdir doc/sub doc/moved
            if gwmv doc/a.pdf; then exit 1; else [[ $? == 2 ]]; fi"""
        p = subprocess.run(["bash", "-ec", script], cwd=self.wiki, env=self.env, capture_output=True, text=True, timeout=60)
        self.assertEqual(p.returncode, 0, p)
        self.assertTrue((self.wiki / "doc/moved/a.pdf").exists())


if __name__ == "__main__":
    unittest.main()
