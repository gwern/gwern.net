#!/usr/bin/env python3
"""Run upload.py (`upload`) in a temporary HOME with a scratch wiki repository, a directory standing in for the
server & stand-ins on PATH for every tool which converts, compresses, transfers or displays: nothing touches the
real ~/wiki, the network or the server. CC0."""
import datetime
import hashlib
import importlib.util
import os
import re
from pathlib import Path
import shutil
import subprocess
import tempfile
import time
import unittest

from PIL import Image, ImageCms

BUILD = Path(__file__).resolve().parents[1]
TODAY = datetime.date.today().isoformat()
LOG = 'echo "${0##*/} $*" >> "$HOME/log"\n'
STUBS = {
    # the server is $HOME/server; `rsync` copies into it, `ssh` hashes there the path it reads (NUL-terminated) from stdin
    "rsync": LOG + r"""
        source="${*: -2:1}"; target="${!#}"
        if [[ -n ${RSYNC_FAILS:-} && $source == *"$RSYNC_FAILS"* ]]; then exit 23; fi
        [[ $target == gwern@176.9.41.242:/home/gwern/gwern.net/* ]] || exit 2
        target="$HOME/server/${target#gwern@176.9.41.242:/home/gwern/gwern.net/}"
        mkdir --parents "$target" && cp --sparse=always -- "$source" "$target" || exit 1
        if [[ -n ${CORRUPT:-} && $source == *"$CORRUPT"* ]]; then echo changed >> "$target/${source##*/}"; fi""",
    "ssh": r"""
        [[ $# == 2 && $1 == gwern@176.9.41.242 && $2 == "xargs -0 -r sha256sum --" ]] || exit 2
        IFS= read -r -d '' path || exit 2
        [[ $path == /home/gwern/gwern.net/* ]] || exit 2
        printf '%s\0' "$HOME/server/${path#/home/gwern/gwern.net/}" | sh -c "$2" || exit 1
        exit "${SSH_STATUS:-0}" """,
    "curl": LOG + 'exit "${CURL_STATUS:-0}"',
    "git": f'if [[ -n ${{GIT_ADD_FAILS:-}} && " $* " == *" add "* ]]; then exit 1; fi; exec {shutil.which("git")} "$@"',
    "fold": f'if [[ -n ${{FOLD_FAILS:-}} ]]; then echo partial; exit 1; fi; exec {shutil.which("fold")} "$@"',
    "firefox": LOG, "chromium": LOG, "locate": 'echo "located $2"',
    "pgrep": 'if [[ -n ${FIREFOX_RUNNING:-} ]]; then echo 123; else exit 1; fi',
    "exiftool": LOG + 'exit "${EXIFTOOL_STATUS:-0}"',
    "pdfinfo": 'if grep --quiet CORRUPT -- "${!#}"; then exit 1; fi',
    "xz": 'if grep --quiet CORRUPT -- "${!#}"; then exit 1; fi',
    "compressPDF": LOG + 'if [[ -n ${COMPRESS_SLEEP:-} ]]; then sleep "$COMPRESS_SLEEP"; echo "compressed $*" >> "$HOME/log"; fi; exit "${COMPRESS_STATUS:-0}"',
    "compressPNG": 'echo "compressPNG ${COMPRESS_NEW:-0} $*" >> "$HOME/log"',
    "compressJPG": 'echo "compressJPG ${COMPRESS_NEW:-0} $*" >> "$HOME/log"',
    "compressVideo": 'echo "compressVideo ${COMPRESS_NEW:-0} $*" >> "$HOME/log"; exit "${VIDEO_STATUS:-0}"',
    "convert": 'if [[ -n ${CONVERT_FAILS:-} ]]; then exit 1; fi; if [[ -z ${CONVERT_ANIMATED:-} ]]; then echo PNG > "$2"; fi',
    "ffmpeg": 'if [[ -n ${FFMPEG_FAILS:-} ]]; then echo partial > "${!#}"; exit 1; fi; echo MP3 > "${!#}"',
    "identify": 'printf %s "${JPG_QUALITY:-90}"',
    "php": LOG + 'if [[ -n ${PHP_FAILS:-} ]]; then exit 1; fi; cp --sparse=always -- "$3" "${3%.html}.gwtar.html"',
    "guessTag": 'case $1 in decision) printf statistics/decision;; blank) ;; *) echo "no such tag" >&2; exit 1;; esac',
    "crossref": 'echo "crossref-metadata $1"',
}
BUILD_STUBS = {  # ~/wiki/static/build/
    "bash.sh": 'cloudflare-expire () { echo "cloudflare-expire $*" >> "$HOME/log"; return "${CLOUDFLARE_STATUS:-0}"; }',
    "gtx-duplicate-check.py": '#!/bin/bash\n' + LOG + 'if grep --quiet DUPLICATE -- "$1"; then echo "/doc/other.pdf (DOI)"; exit 3; fi',
    "pdf-metadata-checker.py": '#!/bin/bash\n' + LOG,
    "pdf-proquest.py": '#!/bin/bash\n' + LOG,
    "gwmv.py": 'import os, sys\nopen(os.path.expanduser("~/log"), "a").write("gwmv.py " + " ".join(sys.argv[1:]) + "\\n")',
}


class UploadTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.home = Path(temp.name)
        self.wiki, self.dl, self.server = self.home / "wiki", self.home / "dl", self.home / "server"
        self.misc = self.wiki / "doc/www/misc"
        for folder in [self.misc, self.wiki / "doc/ai", self.wiki / "doc/statistics/decision", self.wiki / "static/build",
                       self.dl, self.server, self.home / "bin", self.home / "tmp"]:
            folder.mkdir(parents=True)
        for extension in ["pdf", "png", "jpg", "txt", "md", "mp3", "mp4", "html", "webp", "xz", "pkl"]:  # the extensions in use
            (self.wiki / f"doc/seed.{extension}").write_text("seed")
        for name, body in STUBS.items():
            self.stub(self.home / "bin" / name, "#!/bin/bash\n" + body)
        for name, body in BUILD_STUBS.items():
            self.stub(self.wiki / "static/build" / name, body)
        # No inherited variables: exported shell functions (`BASH_FUNC_cloudflare-expire%%` etc.) would shadow the stand-ins.
        self.env = dict(HOME=temp.name, PATH=f"{self.home / 'bin'}{os.pathsep}{os.environ['PATH']}", TMPDIR=str(self.home / "tmp"),
                        GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1")
        self.git("init", "--quiet")
        self.git("add", "doc", "static")
        self.git("-c", "user.name=t", "-c", "user.email=t@example.com", "commit", "--quiet", "--message=fixture")

    def stub(self, path, body):
        path.write_text(body + "\n")
        path.chmod(0o700)

    def git(self, *args):
        return subprocess.run(["git", *args], cwd=self.wiki, env=self.env, check=True, capture_output=True, text=True).stdout

    def file(self, name, data="data", folder=None):
        path = (folder or self.dl) / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(data)
        return path

    def upload(self, *args, status=0, **env):
        p = subprocess.run(["/usr/bin/python3", "-I", "-B", BUILD / "upload.py", *map(str, args)], cwd=self.dl, env=dict(self.env, **env),
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, status, p)
        self.assertNotIn("Traceback", p.stderr)
        self.assertNotIn("internal error", p.stderr)
        self.assertEqual(list((self.home / "tmp").iterdir()), [])  # the scratch directory is gone
        return p

    def log(self, wait=None):
        """The stand-ins' command lines; a browser is not waited for by `upload`, so its line may take a moment."""
        log, deadline = self.home / "log", time.time() + 10
        while wait and time.time() < deadline and not (log.exists() and wait in log.read_text()):
            time.sleep(0.05)
        return log.read_text().splitlines() if log.exists() else []

    def state(self):
        """Every file (name, mode & data) outside `.git`, and what git thinks of them."""
        files = {str(p.relative_to(self.home)): (p.stat().st_mode, p.read_bytes()) for p in sorted(self.home.rglob("*"))
                 if p.is_file() and ".git" not in p.parts and p != self.home / "log"}
        return files, self.git("status", "--porcelain")

    def same(self, local, remote):
        self.assertEqual(hashlib.sha256(local.read_bytes()).digest(), hashlib.sha256((self.server / remote).read_bytes()).digest())

    def test_temporary(self):
        self.file("Chat Image Sep 25, 2026, 03_27_09 PM (2).PNG")
        name = f"{TODAY}-chat-image-sep-25-2026-03_27_09-pm-2.png"
        p = self.upload("Chat Image Sep 25, 2026, 03_27_09 PM (2).PNG")
        self.assertEqual(list(self.dl.iterdir()), [])
        self.same(self.misc / name, f"doc/www/misc/{name}")
        self.assertIn(f"https://gwern.net/doc/www/misc/{name}\n", p.stdout)
        self.assertIn("SHA-256 verified", p.stdout)
        self.assertIn("located chat image", p.stdout)
        log = self.log(wait="chromium")
        self.assertEqual(log[0], f"exiftool -overwrite_original -All= --ICC_Profile:All -TagsFromFile @ -EXIF:Orientation {self.dl}/Chat Image Sep 25, 2026, 03_27_09 PM (2).PNG")
        self.assertEqual(log[1], f"rsync --chmod=a+r --quiet doc/www/misc/{name} gwern@176.9.41.242:/home/gwern/gwern.net/doc/www/misc/")
        self.assertEqual(log[2:], [f"chromium https://gwern.net/doc/www/misc/{name}"])  # no CloudFlare, curl or compression
        self.assertEqual(self.git("status", "--porcelain", "--untracked-files=no"), "")  # and no `git add`

    def test_temporary_image(self):
        # Private metadata is stripped, but the picture must look the same without it: its rotation & colors become pixels.
        self.stub(self.home / "bin/exiftool", f'#!/bin/bash\nexec {shutil.which("exiftool")} "$@"')
        # a profile which swaps red & green (sRGB's, with those 2 tags exchanged), so that applying it is unmistakable
        profile = ImageCms.ImageCmsProfile(ImageCms.createProfile("sRGB")).tobytes()
        profile = profile.replace(b"rXYZ", b"tmp_", 1).replace(b"gXYZ", b"rXYZ", 1).replace(b"tmp_", b"gXYZ", 1)
        profile = profile.replace("sRGB".encode("utf-16-be"), "swap".encode("utf-16-be"))
        exif = Image.Exif()
        exif[0x0110], exif[0x0112] = "SecretCamera", 6  # model; rotate 90° clockwise to display
        exif.get_ifd(0x8825)[1] = "N"  # GPS
        picture = Image.new("RGB", (64, 32), (200, 0, 0))
        picture.paste((0, 0, 200), (0, 0, 32, 32))  # blue on the left, so on top once rotated

        def result(name, **options):
            picture.save(self.dl / name, **options)
            before = (self.dl / name).read_bytes()
            self.upload(name)
            path = self.misc / f"{TODAY}-{name}"
            self.assertNotIn(b"SecretCamera", path.read_bytes())
            with Image.open(path) as image:
                self.assertEqual((dict(image.getexif()), image.info.get("icc_profile")), ({}, None))
                return before, path.read_bytes(), image.convert("RGB")
        for name, options in [("a.jpg", dict(quality=90)), ("a.png", {})]:
            _, _, image = result(name, exif=exif, icc_profile=profile, **options)
            self.assertEqual(image.size, (32, 64))
            (r, g, b), top = image.getpixel((16, 48)), image.getpixel((16, 16))
            self.assertTrue(g > 180 and r < 30 and b < 30 and top[2] > 180, (r, g, b, top))
        # Upright & sRGB already: the pixels are not re-encoded
        exif[0x0112] = 1
        before, after, _ = result("b.jpg", exif=exif, quality=90)
        self.assertEqual(after[after.index(b"\xff\xdb"):], before[before.index(b"\xff\xdb"):])

    def test_temporary_text(self):
        # Markdown becomes `.md.txt`, folded in place without losing its permissions or leaving a temporary file behind
        note = self.file("Notes.MD", "word " * 60 + "\n")
        note.chmod(0o640)
        self.file("2021-05-06-dated.txt", "short\n")
        self.upload("Notes.MD", "2021-05-06-dated.txt", "", FIREFOX_RUNNING="1")  # an empty directory means temporary
        folded = self.misc / f"{TODAY}-notes.md.txt"
        self.assertEqual(folded.read_text().replace("\n", ""), "word " * 60)
        self.assertLessEqual(max(map(len, folded.read_text().splitlines())), 80)
        self.assertEqual(folded.stat().st_mode & 0o777, 0o640)
        self.assertTrue((self.misc / "2021-05-06-dated.txt").exists())  # already dated
        self.assertEqual(list(self.dl.iterdir()), [])
        self.assertIn("firefox https://gwern.net/doc/www/misc/2021-05-06-dated.txt", self.log(wait="dated.txt"))
        # a second upload of the same name on the same day replaces the first, with a warning
        self.file("notes.md", "other\n")
        self.assertIn("overwriting today's earlier temporary upload", self.upload("notes.md").stderr)
        self.assertEqual(folded.read_text(), "other\n")
        # a temporary file which is already in place (eg. after a failed transfer) is uploaded as it is
        self.upload(folded)
        self.assertEqual(sorted(f.name for f in self.misc.iterdir()), ["2021-05-06-dated.txt", f"{TODAY}-notes.md.txt"])

    def test_permanent(self):
        self.file("Benter1994.PDF", folder=self.dl / "Mixed Case")
        p = self.upload("Mixed Case/Benter1994.PDF", "decision")  # a short tag, which `guessTag` expands
        target = "doc/statistics/decision/1994-benter.pdf"
        self.assertEqual(list((self.dl / "Mixed Case").iterdir()), [])
        self.same(self.wiki / target, target)
        self.assertIn(f"\n/{target} https://gwern.net/{target}\n", p.stdout)
        self.assertIn(f"crossref-metadata {target}\n", p.stdout)
        self.assertIn('uploading to the guessed "statistics/decision"', p.stdout)
        self.assertEqual(self.git("status", "--porcelain"), f"A  {target}\n")
        self.assertTrue((self.wiki / target).stat().st_mode & 0o004)
        self.assertEqual(self.log(wait="chromium"), [
            f"gtx-duplicate-check.py {self.dl}/Mixed Case/Benter1994.PDF /{target}", f"pdf-proquest.py --fix {target}", f"pdf-metadata-checker.py --fix --missing {target}",
            f"compressPDF {target}", f"rsync --chmod=a+r --mkpath --quiet {target} gwern@176.9.41.242:/home/gwern/gwern.net/doc/statistics/decision/",
            f"cloudflare-expire {target}", "curl --head --fail --silent --show-error --retry 3 --retry-delay 5 --retry-all-errors "
            f"https://gwern.net/{target}", f"chromium https://gwern.net/{target}"])

    def test_refusals(self):
        # every refusal happens before anything is renamed, converted, moved or uploaded
        self.file("empty.pdf", "")
        self.file("data.zzz")
        self.file("noextension")
        self.file("corrupt.pdf", "CORRUPT")
        self.file("corrupt.tar.xz", "CORRUPT")
        self.file("Paper2020.pdf")
        self.file("2020-paper.pdf", "existing", self.wiki / "doc/ai")
        self.file("Duplicate.pdf", "DUPLICATE")
        self.file("Picture.webp")
        self.file("Sound.OGG")
        self.file("Photo.JPEG")
        self.file("Notes.txt", "text\n")
        self.file("2023-wu.pdf")
        for name in ["2023-wu.pdf"] + [f"2023-wu-{i}.pdf" for i in range(2, 100)]:
            self.file(name, folder=self.wiki / "doc/statistics")
        before = self.state()
        for status, args, env in [
                (1, [], {}), (1, ["missing.pdf"], {}), (1, ["empty.pdf"], {}), (1, ["empty.pdf", "ai"], {}), (1, ["missing.pdf", "data.zzz", "ai"], {}),
                (2, ["data.zzz"], dict(PATH=str(self.home / "bin"))), (3, ["data.zzz"], {}), (3, ["noextension", "ai"], {}),
                (16, ["corrupt.pdf"], {}), (16, ["corrupt.pdf", "ai"], {}), (13, ["corrupt.tar.xz", "ai"], {}),
                (8, ["Paper2020.pdf", "nonexistent"], {}), (8, ["Paper2020.pdf", "blank"], {}),  # an empty guess is not a temporary upload
                (10, ["Paper2020.pdf", "ai"], {}), (17, ["Duplicate.pdf", "ai"], {}), (5, ["2023-wu.pdf", "ai"], {}),
                (7, ["Picture.webp", "ai"], dict(CONVERT_FAILS="1")), (7, ["Picture.webp"], dict(CONVERT_ANIMATED="1")),
                (7, ["Sound.OGG", "ai"], dict(FFMPEG_FAILS="1")), (18, ["Photo.JPEG"], dict(EXIFTOOL_STATUS="1")),
                (18, ["Notes.txt"], dict(FOLD_FAILS="1"))]:
            with self.subTest(status=status, args=args):
                p = self.upload(*args, status=status, **env)
                self.assertTrue(p.stderr.strip())
                self.assertEqual(self.state(), before)
        self.assertIn("rg", self.upload("data.zzz", status=2, PATH=str(self.home / "bin")).stderr)
        self.assertIn("crossref-metadata doc/ai/2020-paper.pdf", self.upload("Paper2020.pdf", "ai", status=10).stdout)
        self.assertIn("/doc/other.pdf (DOI)", self.upload("Duplicate.pdf", "ai", status=17).stderr)
        self.assertEqual([line for line in self.log() if line.startswith(("rsync", "curl", "chromium", "compress"))], [])
        self.upload("Duplicate.pdf", "ai", UPLOAD_ALLOW_DUPLICATE="1")
        self.same(self.wiki / "doc/ai/duplicate.pdf", "doc/ai/duplicate.pdf")

    def test_names(self):
        # numbered alternatives: static/ & doc/www/ do not reserve a number, but they do reserve the exact name
        for folder in ["doc/ai", "doc/www/x", "static"]:
            self.file("2023-liu.pdf", folder=self.wiki / folder)
        self.file("2023-liu-2.pdf", folder=self.wiki / "doc/ai")
        self.file("2023-liu-3.pdf", folder=self.wiki / "static")
        self.file("2023-liu-4.pdf", folder=self.wiki / "doc/www/x")
        self.file("2023-Liu.pdf", "new")
        self.file("only-temporary.pdf", folder=self.misc)
        self.file("only-temporary.pdf", "new")
        self.file("Deutsch-1991.pdf")
        self.file("foo2-bar2020.pdf")
        self.file("Config.YML")
        self.file("o'brien $1 [a].JPEG")
        self.file("config.yaml", folder=self.wiki / "doc")
        p = self.upload("2023-Liu.pdf", "only-temporary.pdf", "Deutsch-1991.pdf", "foo2-bar2020.pdf", "Config.YML", "o'brien $1 [a].JPEG",
                        "statistics/decision/", JPG_QUALITY="50")
        names = ["2023-liu-3.pdf", "only-temporary-2.pdf", "1991-deutsch.pdf", "foo2-bar2020.pdf", "config-2.yaml", "o'brien $1 [a].jpg"]
        self.assertEqual(sorted(f.name for f in (self.wiki / "doc/statistics/decision").iterdir()), sorted(names))
        self.assertEqual((self.wiki / "doc/statistics/decision/2023-liu-3.pdf").read_text(), "new")
        for name in names:
            self.same(self.wiki / "doc/statistics/decision" / name, f"doc/statistics/decision/{name}")
            self.assertIn(f"/doc/statistics/decision/{name} https://gwern.net/doc/statistics/decision/{name}\n", p.stdout)
        self.assertEqual(list(self.dl.iterdir()), [])
        self.assertNotIn("compressJPG", " ".join(self.log()))  # quality 50 is not worth recompressing

    def test_conversions(self):
        self.file("Picture.WEBP")
        self.file("Sound.ogg")
        self.file("photo.jpg")
        self.file("drawing.png")
        self.upload("Picture.WEBP", "Sound.ogg", "photo.jpg", "drawing.png", "ai")
        self.assertEqual((self.wiki / "doc/ai/picture.png").read_text(), "PNG\n")
        self.assertEqual((self.wiki / "doc/ai/sound.mp3").read_text(), "MP3\n")
        self.assertEqual(list(self.dl.iterdir()), [])  # the originals are deleted once their conversions are in the wiki
        log = self.log(wait="drawing.png")
        for line in ["compressPNG 1 doc/ai/picture.png", "compressJPG 1 doc/ai/photo.jpg", "compressPNG 1 doc/ai/drawing.png",
                     f"gwmv.py png-check {self.wiki}/doc/ai/drawing.png"]:
            self.assertIn(line, log)
        self.assertEqual(self.git("status", "--porcelain"), "".join(f"A  doc/ai/{n}\n" for n in ["drawing.png", "photo.jpg", "picture.png", "sound.mp3"]))

    def test_ogg_keeps_tags(self):
        (self.home / "bin/ffmpeg").unlink()  # the real one
        tags = dict(title="Song & Dance", artist="鷺巣詩郎", album="Album", genre="Jazz", date="2014-12-24")
        subprocess.run(["ffmpeg", "-v", "error", "-f", "lavfi", "-i", "sine=duration=1", "-codec:a", "libvorbis",
                        *(x for k, v in tags.items() for x in ("-metadata:s:a:0", f"{k}={v}")), self.dl / "sound.ogg"], check=True)
        self.upload("sound.ogg", "ai")
        mp3 = self.wiki / "doc/ai/sound.mp3"
        lines = subprocess.run(["ffprobe", "-v", "error", "-show_entries", "format_tags", "-of", "default=noprint_wrappers=1", mp3],
                               check=True, capture_output=True, text=True).stdout.splitlines()
        for key, value in tags.items():
            self.assertIn(f"TAG:{key}={value}", lines)

    def test_verification(self):
        # the remote path reaches the server's `sha256sum` intact, whatever is in it
        for name in ["o'brien 1.pdf", 'copy "2" $5.pdf', "line\nbreak\\file.pdf"]:
            self.file(name)
            self.upload(name, "ai", status=12, SSH_STATUS="1")
            self.assertFalse((self.dl / name).exists())  # it is in the wiki, where the retry finds it
            (self.server / "doc/ai" / name).unlink()
            self.upload(self.wiki / "doc/ai" / name, "ai", status=10)
            (self.wiki / "doc/ai" / name).rename(self.dl / name)
            self.upload(name, "ai")
            self.same(self.wiki / "doc/ai" / name, f"doc/ai/{name}")
        self.file("changed.pdf")
        self.file("temporary.txt", "text\n")
        self.file("fine.pdf")
        p = self.upload("changed.pdf", "fine.pdf", "ai", status=12, CORRUPT="changed")
        for text in ["SHA-256 MISMATCH after upload", "  local:  " + hashlib.sha256(b"data").hexdigest(),
                     "  remote: " + hashlib.sha256(b"datachanged\n").hexdigest(), "upload FAILED (exit 12)",
                     "1 of 2 attempted uploads failed", "changed.pdf (exit 12)"]:
            self.assertIn(text, p.stderr)
        self.assertNotIn("fine.pdf", p.stderr)
        self.assertNotIn("https://gwern.net/doc/ai/changed.pdf", p.stdout + " ".join(self.log(wait="chromium https://gwern.net/doc/ai/fine.pdf")))
        self.assertIn("MISMATCH", self.upload("temporary.txt", status=12, CORRUPT="temporary").stderr)

    def test_batch_failures(self):
        # a batch stops at the first refused file; a background transfer's failure is only known at the end, & stops nothing
        for name in ["a.pdf", "b.pdf", "c.pdf"]:
            self.file(name)
        self.file("bad.pdf", "CORRUPT")
        p = self.upload("a.pdf", "b.pdf", "bad.pdf", "c.pdf", "ai", status=19, RSYNC_FAILS="b.pdf")
        self.assertEqual(sorted(f.name for f in (self.server / "doc/ai").iterdir()), ["a.pdf"])
        self.assertRegex(p.stderr, r'stopping at the first failure; not uploaded or changed:\S* "c.pdf"')
        self.assertEqual(len(re.findall(r'upload FAILED \(exit 19\):\S* "/doc/ai/b.pdf"', p.stderr)), 1)
        self.assertNotIn("a.pdf", p.stderr)
        self.assertRegex(p.stderr, r'2 of 3 attempted uploads failed:\S* "b.pdf \(exit 19\), bad.pdf \(exit 16\)"')
        self.assertEqual(sorted(f.name for f in self.dl.iterdir()), ["bad.pdf", "c.pdf"])
        self.assertEqual(sum(line.startswith("rsync") and "b.pdf" in line for line in self.log()), 2)  # retried once, verbosely
        self.assertTrue((self.wiki / "doc/ai/b.pdf").exists())  # left for the next sync, and said so
        self.assertIn("NOT on the server", p.stderr)
        # temporary uploads too
        self.file("d.txt", "d\n")
        self.file("e.txt", "e\n")
        self.upload("d.txt", "e.txt", status=19, RSYNC_FAILS="d.txt")
        self.assertFalse((self.server / "doc/www/misc" / f"{TODAY}-e.txt").exists())
        self.assertEqual((self.dl / "e.txt").read_text(), "e\n")
        # the same temporary name again the same day replaces the earlier upload, with a warning
        self.file("h.txt", "first\n")
        self.upload("h.txt")
        self.file("h.txt", "second\n")
        p = self.upload("h.txt")
        self.assertIn("overwriting today's earlier temporary upload", p.stderr)
        self.assertEqual(sorted(f.name for f in self.misc.iterdir() if "h.txt" in f.name), [f"{TODAY}-h.txt"])
        self.assertEqual((self.server / "doc/www/misc" / f"{TODAY}-h.txt").read_text(), "second\n")
        # uploaded, but not served; and a failed `git add` or cache expiry does not stop the upload
        self.file("f.pdf")
        self.assertIn("not downloadable", self.upload("f.pdf", "ai", status=17, CURL_STATUS="22").stderr)
        self.file("g.pdf")
        p = self.upload("g.pdf", "ai", status=15, GIT_ADD_FAILS="1", CLOUDFLARE_STATUS="1", COMPRESS_STATUS="1")
        for text in ["`git add` failed", "Cloudflare cache expiration failed", "`compressPDF` failed (exit 1)"]:
            self.assertIn(text, p.stderr)
        self.same(self.wiki / "doc/ai/g.pdf", "doc/ai/g.pdf")
        self.assertIn("?? doc/ai/g.pdf", self.git("status", "--porcelain"))

    def test_large_file(self):
        big = self.dl / "Weights.PKL"
        with open(big, "wb") as file:
            file.truncate(200_000_001)  # sparse
        (self.wiki / ".gitignore").write_text("*.tmp")  # no final newline
        head = self.git("rev-parse", "HEAD").strip()
        p = self.upload("Weights.PKL", "ai")
        sha1 = hashlib.sha1(b"\0" * 200_000_001).hexdigest()
        self.assertEqual((self.wiki / ".gitignore").read_text(),
                         f"*.tmp\n# {TODAY} Large-file ignored: 191MiB {sha1}  doc/ai/weights.pkl ({head}):\ndoc/ai/weights.pkl\n")
        self.assertEqual(self.git("status", "--porcelain"), "?? .gitignore\n")
        self.assertEqual((self.server / "doc/ai/weights.pkl").stat().st_size, 200_000_001)
        self.assertIn("File is too large to preview in browser (191MiB). Access directly at https://gwern.net/doc/ai/weights.pkl", p.stdout)
        self.assertIn("Added large file to '.gitignore': /doc/ai/weights.pkl", p.stdout)
        time.sleep(0.3)
        self.assertEqual([line.split()[0] for line in self.log()], ["rsync", "curl"])  # neither cache expiry nor browser
        # exactly at the threshold is small; and a small file which `.gitignore` covers is not added either
        with open(self.dl / "edge.pkl", "wb") as file:
            file.truncate(200_000_000)
        self.file("scratch.tmp")
        self.file("seed.tmp", folder=self.wiki / "doc")
        p = self.upload("edge.pkl", "scratch.tmp", "ai")
        self.assertIn("Not adding to git, as it is covered by '.gitignore': /doc/ai/scratch.tmp", p.stdout)
        self.assertEqual(self.git("status", "--porcelain"), "A  doc/ai/edge.pkl\n?? .gitignore\n")
        self.assertEqual((self.wiki / ".gitignore").read_text().count("\n"), 3)

    def test_gwtar(self):
        for name in ["page.html", "kept.html"]:
            with open(self.dl / name, "wb") as file:
                file.truncate(7_000_000)
        self.file("small.html")
        p = self.upload("page.html", "small.html", "ai")
        self.assertEqual(sorted(f.name for f in (self.server / "doc/ai").iterdir()), ["page.gwtar.html", "small.html"])
        self.assertEqual(sorted(f.name for f in (self.wiki / "doc/ai").iterdir()), ["page.gwtar.html", "small.html"])
        self.assertIn("/doc/ai/page.gwtar.html https://gwern.net/doc/ai/page.gwtar.html\n", p.stdout)
        self.assertEqual([line for line in self.log() if line.startswith("php")],
                         [f"php {self.wiki}/static/build/deconstruct_singlefile.php --create-gwtar doc/ai/page.html"])
        self.assertIn("Gwtar creation failed", self.upload("kept.html", "ai", PHP_FAILS="1").stderr)
        self.same(self.wiki / "doc/ai/kept.html", "doc/ai/kept.html")

    def test_video_failure(self):
        # a video which cannot be compressed goes back to where & what it was
        self.file("Clip.MP4")
        self.file("fine.mp4")
        before = self.state()
        p = self.upload("Clip.MP4", "ai", status=14, VIDEO_STATUS="1")
        self.assertIn(f"moved it back to '{self.dl}/Clip.MP4'", p.stderr)
        self.assertEqual(self.state(), before)
        self.assertEqual(self.log(), ["compressVideo 1 doc/ai/clip.mp4"])
        self.upload("Clip.MP4", "fine.mp4", "ai")
        self.assertEqual(sorted(f.name for f in (self.server / "doc/ai").iterdir()), ["clip.mp4", "fine.mp4"])

    def test_parallel(self):
        # permanent files are processed at the same time, not one after another; `git add` still gets every one of them
        names = [f"{letter}.pdf" for letter in "abcdef"]
        for name in names:
            self.file(name)
        self.upload(*names, "ai", COMPRESS_SLEEP="1", UPLOAD_JOBS="6")
        steps = [line.split()[0] for line in self.log() if line.startswith("compress")]
        self.assertEqual(steps, ["compressPDF"] * 6 + ["compressed"] * 6)
        self.assertEqual(self.git("status", "--porcelain"), "".join(f"A  doc/ai/{name}\n" for name in names))
        for name in names:
            self.same(self.wiki / "doc/ai" / name, f"doc/ai/{name}")
        # `$UPLOAD_JOBS` limits how many at once
        (self.home / "log").unlink()
        for name in ["g.pdf", "h.pdf"]:
            self.file(name)
        self.upload("g.pdf", "h.pdf", "ai", COMPRESS_SLEEP="0.3", UPLOAD_JOBS="1")
        self.assertEqual([line.split()[0] for line in self.log() if line.startswith("compress")], ["compressPDF", "compressed"] * 2)
        # a failure while processing is known only at the end, so it does not stop the files after it
        self.file("Clip.MP4")
        self.file("i.pdf")
        p = self.upload("Clip.MP4", "i.pdf", "ai", status=14, VIDEO_STATUS="1")
        self.assertNotIn("stopping at the first failure", p.stderr)
        self.assertTrue((self.dl / "Clip.MP4").exists())
        self.same(self.wiki / "doc/ai/i.pdf", "doc/ai/i.pdf")

    def test_helpers(self):
        spec = importlib.util.spec_from_file_location("upload", BUILD / "upload.py")
        upload = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(upload)
        for count in [0, 1, 1023, 1024, 1025, 10188, 10240, 1047552, 1047553, 1048575, 7_000_000, 200_000_001, 99_999_999_999]:
            numfmt = subprocess.run(["numfmt", "--to=iec-i", "--suffix=B", str(count)], capture_output=True, text=True, check=True)
            self.assertEqual(upload.size(count), numfmt.stdout.strip())
        for name, clean in [("a  b,(c).png", "a-b-c.png"), ("--x--.tar.gz", "x.tar.gz"), ("日本語 メモ.txt", "日本語-メモ.txt"),
                            ("naïve_file~1.pdf", "naïve_file~1.pdf"), ("a\nb\udcff.png", "a-b.png")]:
            self.assertEqual(upload.sanitized(name), clean)
        for name, lower in [("ÉCOLE.JPEG", "École.jpg"), ("A.YML", "a.yaml"), ("jpeg.jpeg.txt", "jpeg.jpeg.txt")]:
            self.assertEqual(upload.lowered(name), lower)
        for name, swap in [("benter1994.pdf", "1994-benter.pdf"), ("smith-jones-2020.pdf", "2020-smith-jones.pdf"), ("-1991.pdf", "-1991.pdf"),
                           ("1994-benter.pdf", "1994-benter.pdf"), ("benter1994.txt", "benter1994.txt"), ("b2b2020.pdf", "b2b2020.pdf")]:
            self.assertEqual(upload.swapped(name), swap)
        self.assertEqual(upload.stamped("2019-01-02-x.png", "2026-01-01"), "2019-01-02-x.png")
        self.assertEqual(upload.stamped("1999-01-02-x.png", "2026-01-01"), "2026-01-01-1999-01-02-x.png")


if __name__ == "__main__":
    unittest.main()
