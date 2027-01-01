#!/usr/bin/env python3
"""Run mvuri.py (`mvuri`) in a temporary HOME with a scratch wiki & stand-ins for php, linkArchive.py & ghc: nothing
touches the real ~/wiki, its archive database, or the compiled-helper cache. `inotifywait` & bash.sh are the real ones. CC0.

This is often run on a very busy machine, where starting Python can take seconds. So never `sleep` & assume that mvuri has got
somewhere, nor limit how long it takes: wait for what it does (`until`), and for a page which must not be moved yet, use one
which can never look finished (`UNFINISHED`)."""
import importlib.util
import os
from pathlib import Path
import signal
import stat
import subprocess
import tempfile
import time
import unittest

BUILD = Path(__file__).resolve().parents[1]
SCRIPT = BUILD / "mvuri.py"
# The wrapper which replaces the Bash function in bash.sh; once it is there, the test reads it from there instead.
PROPOSED = 'mvuri () { /usr/bin/python3 -I -B "$HOME/wiki/static/build/mvuri.py" "$@"; }'
WRAPPER = next((line for line in (BUILD / "bash.sh").read_text().splitlines() if line.startswith("mvuri () { /usr/bin/python3")), PROPOSED)
HASH = "d7aaf7b7491492af22c98dae1079fbfa93961b5b"
PAGE = b"<html>" + b"x" * 11000 + b"</html>\n"
UNFINISHED = -3600  # age of a page modified in the future: never quiet for long enough

PHP = r"""
echo "php $*" >> "$HOME/log"
case ${PHP_MODE:-split} in
    fail)  exit 1 ;;
    error) echo "ERROR: Exiting."; exit 0 ;;                 # the tool's own errors: `die`, status 0, nothing done
    dies)  mv -- "$2" "$2.bak"; exit 255 ;;                  # killed between saving the original & writing the page
    split) mv -- "$2" "$2.bak"; mkdir -p -- "${2%.html}"; (umask 077; echo slim > "$2") ;;
esac"""
LINKARCHIVE = 'echo "linkArchive $PWD $*" >> "$HOME/log"; printf "%s" "$DRY"; exit "${DRY_STATUS:-0}"'
# Stands in for the compiler of bash.sh's `_gwern_metadata`: "builds" the objects it checks for & a helper which logs its arguments.
GHC = r"""
echo ghc >> "$HOME/log"
while (( $# )); do case $1 in -outputdir) out=$2; shift ;; -o) exe=$2; shift ;; esac; shift; done
mkdir -p "$out/Metadata" && touch "$out/Main.o" "$out/LinkArchive.o" "$out/Metadata/Author.o" || exit 1
printf '#!/bin/bash\necho "metadata $*" >> "$HOME/log"; exit "${METADATA_STATUS:-0}"\n' > "$exe" && chmod +x "$exe" """


def module():
    spec = importlib.util.spec_from_file_location("mvuri", SCRIPT)
    loaded = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(loaded)
    return loaded


class MvuriTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.home = Path(temp.name).resolve()
        self.wiki, self.bin = self.home / "wiki", self.home / "bin"
        self.site = self.wiki / "doc/www/www.patterns.app"
        for folder in (self.site, self.bin, self.home / "tmp", self.wiki / "static"):
            folder.mkdir(parents=True)
        (self.wiki / "static/build").symlink_to(BUILD)  # where the bash.sh wrapper & `_gwern_metadata` look
        # No inherited variables: exported shell functions (`BASH_FUNC_red%%` etc.) would shadow bash.sh & the stand-ins.
        self.env = dict(HOME=str(self.home), PATH=f"{self.bin}:/usr/bin:/bin", TMPDIR=str(self.home / "tmp"), MEDIA_WAIT_TIMEOUT="20")
        for name, body in [("php", PHP), ("linkArchive.py", LINKARCHIVE), ("ghc", GHC)]:
            (self.bin / name).write_text("#!/bin/bash\n" + body + "\n")
            (self.bin / name).chmod(0o700)
        self.target = self.site / f"{HASH}.html"
        self.target.write_text("old snapshot")
        self.target.chmod(0o644)

    def save(self, name="Saved Page.html", data=PAGE, age=60, mode=0o600):
        """A page the browser finished saving `age` seconds ago."""
        path, draft = self.home / name, self.home / "tmp/draft"
        draft.write_bytes(data)
        draft.chmod(mode)
        os.utime(draft, (time.time() - age,) * 2)
        return draft.rename(path)  # so that a running mvuri never sees it with another age

    def start(self, *args, **env):
        return subprocess.Popen(["/usr/bin/python3", "-I", "-B", SCRIPT, *args], cwd=self.home, env=self.env | env,
                                stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)

    def until(self, condition):
        deadline = time.monotonic() + 120  # only reached if it never happens
        while not condition():
            self.assertLess(time.monotonic(), deadline, "timed out")
            time.sleep(0.02)

    def watching(self, process):
        """Is it running `inotifywait`, ie. waiting for a page to be saved?"""
        self.assertIsNone(process.poll(), "exited early")
        try:
            children = Path(f"/proc/{process.pid}/task/{process.pid}/children").read_text().split()
            return any(Path(f"/proc/{child}/comm").read_text() == "inotifywait\n" for child in children)
        except OSError:  # the child has just exited
            return False

    def interrupt(self, process):
        process.send_signal(signal.SIGINT)
        out, err = process.communicate(timeout=120)
        self.assertEqual((process.returncode, out, err), (130, "", "\n"))

    def mvuri(self, *args, status=0, **env):
        process = self.start(*args, **env)
        out, err = process.communicate(timeout=120)
        self.assertEqual(process.returncode, status, (out, err))
        self.assertNotIn("Traceback", err)
        return out, err

    def log(self):
        log = self.home / "log"
        return log.read_text().splitlines() if log.exists() else []

    def test_decoding(self):
        decode = module().destination
        home = Path.home()
        for argument, path in [
                (f"file:///w/doc/www/a/{HASH}.html", f"/w/doc/www/a/{HASH}.html"),
                (f"file:///w/doc/www/a/{HASH}.html#toc", f"/w/doc/www/a/{HASH}.html"),
                (f"doc/www/a/{HASH}.html#a#b", str(home / f"wiki/doc/www/a/{HASH}.html")),
                ("file:///w/a%20b%2Fc%C3%A9.html", "/w/a b/cé.html"),
                ("file:///w/a%23b.html#id", "/w/a#b.html"),                  # an encoded `#` is part of the name (was cut off there)
                (r"file:///w/a\x41\n\tb.html", r"/w/a\x41\n\tb.html"),       # backslashes are literal (were escape sequences)
                ("file:///w/100%.html", "/w/100%.html"), ("file:///w/5%zz%2", "/w/5%zz%2"),  # stray `%` (was `\x.`)
                ("relative/x.html", "relative/x.html")]:
            with self.subTest(argument=argument):
                self.assertEqual(str(decode(argument)), path)
        self.assertEqual(os.fsencode(decode("/w/%FF.html")), b"/w/\xff.html")  # not UTF-8: the bytes named
        for size, text in [(0, "0B"), (1023, "1023B"), (11015, "10.8K"), (10_000_000, "9.5M"), (3 * 2**30, "3.0G"), (2**41, "2048.0G")]:
            self.assertEqual(module().human(size), text)

    def test_replace(self):
        newer = self.save("newer.html", b"<html>" + b"n" * 20000, age=30)
        saved = self.save(".Saved Page %41.html", age=90)  # the oldest goes first, dotfile or not
        out, err = self.mvuri(f"file://{self.site}/{HASH}.html#toc")
        self.assertEqual(out, f"\033[1m{saved} (10.8K) → {self.target}\033[0m\n\a")
        self.assertEqual(err, "")
        self.assertEqual(self.target.read_bytes(), PAGE)
        self.assertEqual(stat.S_IMODE(self.target.stat().st_mode), 0o644)  # of the snapshot replaced, not of the browser's file
        self.assertFalse(saved.exists())
        self.assertTrue(newer.exists())
        self.assertEqual(self.log(), [])  # small: not split
        self.assertEqual(sorted(f.name for f in self.site.iterdir()), [self.target.name])
        # the next one, by the path as archive.hs has it, to a snapshot which does not exist yet: warned about, & created as saved
        new = self.site / "new one.html"
        out, err = self.mvuri("doc/www/www.patterns.app/new%20one.html")
        self.assertIn(f"WARNING: destination target {new} does not exist!", err)
        self.assertTrue(out.endswith("\a"))
        self.assertEqual((new.read_bytes()[:10], stat.S_IMODE(new.stat().st_mode)), (b"<html>nnnn", 0o600))
        self.assertFalse(newer.exists())

    def test_login_details_are_blanked(self):
        """A page saved while logged in is cleaned by `strip_login.py` before it is published (or split), in both modes."""
        page = PAGE + b'{"user_display_name":"Jane Doe"}'
        self.save(data=page)
        self.mvuri(f"file://{self.target}")
        self.assertEqual(self.target.read_bytes(), page.replace(b"Jane Doe", b"xxxx xxx"))
        self.save(data=page)
        path = f"doc/www/example.com/{HASH}.html"
        self.mvuri("https://example.com/", DRY=path)
        self.assertEqual((self.wiki / path).read_bytes(), page.replace(b"Jane Doe", b"xxxx xxx"))

    def test_refusals(self):
        saved = self.save(age=UNFINISHED)  # refused before any waiting, which would never end
        (self.site / "folder.html").mkdir()
        for status, args, message in [
                (2, [], "Usage: mvuri"), (2, [""], "Usage: mvuri"), (2, [str(self.target), "extra"], "Usage: mvuri"),
                (2, ["file://#toc"], "Not a path"), (2, ["doc/x%00.html"], "Not a path"),
                (1, ["doc/www/missing/x.html"], "in a directory which does not exist"),
                (1, ["doc/www/www.patterns.app/folder.html"], "is a directory")]:  # `mv` moved the page *into* it
            with self.subTest(args=args):
                out, err = self.mvuri(*args, status=status, MEDIA_WAIT_TIMEOUT="9999")
                self.assertIn(message, err)
                self.assertEqual(out, "")
        out, err = self.mvuri(str(self.target), status=1, PATH=str(self.bin))
        self.assertIn("inotifywait could not be found", err)
        self.assertEqual((saved.read_bytes(), self.target.read_text(), list((self.site / "folder.html").iterdir())), (PAGE, "old snapshot", []))

    def test_incomplete(self):
        for name, data in [("tiny.html", b"<html>Access Denied</html>"), ("empty.html", b"")]:  # <10KB: an error page, not a page
            with self.subTest(name=name):
                saved = self.save(name, data)
                out, err = self.mvuri(str(self.target), status=1, MEDIA_WAIT_TIMEOUT="2")
                self.assertIn(f"Timed out waiting for a stable download of {saved}", err)
                self.assertEqual((out, self.target.read_text(), saved.read_bytes()), ("", "old snapshot", data))
                saved.unlink()
        self.save()
        out, err = self.mvuri(str(self.target), status=1, MEDIA_WAIT_TIMEOUT="soon")
        self.assertIn("MEDIA_WAIT_TIMEOUT", err)
        self.assertEqual(self.target.read_text(), "old snapshot")

    def test_waits(self):
        # nothing saved yet; then a file appears & is still being written; only once it has been quiet for 3s is it moved
        process = self.start(str(self.target), MEDIA_WAIT_TIMEOUT="100")
        self.until(lambda: self.watching(process))
        saved = self.home / "page.html"
        with saved.open("wb") as page:
            for chunk in range(3):
                page.write(PAGE[chunk * 4000:(chunk + 1) * 4000])
                page.flush()
                written = os.fstat(page.fileno()).st_mtime
                time.sleep(0.7)
                content = self.target.read_text()
                if time.time() - written < 2:  # else we were held up for so long that it may rightly have been moved
                    self.assertEqual(content, "old snapshot")
        out, err = process.communicate(timeout=120)
        self.assertEqual((process.returncode, err), (0, ""))
        self.assertGreater(time.time() - written, 2)  # not 3, as mvuri compares whole seconds
        self.assertEqual(self.target.read_bytes(), PAGE)

    def test_interrupt(self):
        process = self.start(str(self.target))
        self.until(lambda: self.watching(process))
        self.interrupt(process)
        # & while waiting for the file to be complete: it stops watching for good once there is a file
        process = self.start(str(self.target), MEDIA_WAIT_TIMEOUT="9999")
        self.until(lambda: self.watching(process))
        saved = self.save(age=UNFINISHED)
        self.until(lambda: not self.watching(process))
        self.interrupt(process)
        self.assertEqual((saved.read_bytes(), self.target.read_text()), (PAGE, "old snapshot"))

    def large(self):
        path = self.save("large.html")
        with path.open("r+b") as page:
            page.truncate(10_000_000)  # sparse
        os.utime(path, (time.time() - 60,) * 2)
        return path

    def test_old_assets(self):
        # The assets of a split snapshot go with it, but nothing else does.
        assets, other = self.site / HASH, self.site / ("0" * 40)
        for directory in [assets, other]:
            directory.mkdir()
            (directory / f"{directory.name}-asset-1.png").write_text("old")
        self.save()
        self.mvuri(str(self.target))
        self.assertEqual((assets.exists(), len(list(other.iterdir()))), (False, 1))
        assets.mkdir()
        for name in [f"{HASH}-asset-1.png", "notes.txt"]:
            (assets / name).write_text("old")
        self.save()
        out, err = self.mvuri(str(self.target))
        self.assertIn("not deleted", err)
        self.assertEqual([f.name for f in assets.iterdir()], ["notes.txt"])

    def test_large_split(self):
        self.target.chmod(0o640)
        self.large()
        out, err = self.mvuri(str(self.target))
        self.assertEqual(self.log(), [f"php {BUILD / 'deconstruct_singlefile.php'} {self.target}"])
        self.assertTrue(out.endswith("\a"))
        self.assertEqual(self.target.read_text(), "slim\n")
        self.assertEqual(stat.S_IMODE(self.target.stat().st_mode), 0o640)  # PHP wrote a new file, with the default mode
        self.assertEqual((self.site / f"{HASH}.html.bak").stat().st_size, 10_000_000)

    def test_large_split_fails(self):
        # However the split fails, the destination is the whole saved page & the failure is reported; no bell.
        for mode in ["fail", "error", "dies"]:
            with self.subTest(mode=mode):
                self.large()
                out, err = self.mvuri(str(self.target), status=1, PHP_MODE=mode)
                self.assertIn("is the whole, unsplit page", err)
                self.assertNotIn("\a", out)
                self.assertEqual(self.target.stat().st_size, 10_000_000)
                self.assertEqual(sorted(f.name for f in self.site.iterdir()), [self.target.name])
        (self.bin / "php").unlink()
        self.large()
        (self.bin / "inotifywait").symlink_to("/usr/bin/inotifywait")
        out, err = self.mvuri(str(self.target), status=1, PATH=str(self.bin))  # (no real php either)
        self.assertIn("not run", err)
        self.assertEqual(self.target.stat().st_size, 10_000_000)
        # an old `.bak` of another size is not mistaken for this page
        (self.bin / "php").write_text('#!/bin/bash\nrm -- "$2"; exit 1\n')
        (self.bin / "php").chmod(0o700)
        backup = self.site / f"{HASH}.html.bak"
        backup.write_text("earlier original")
        self.large()
        out, err = self.mvuri(str(self.target), status=1)
        self.assertIn("may be incomplete", err)
        self.assertEqual((self.target.exists(), backup.read_text()), (False, "earlier original"))

    @unittest.skipUnless(os.path.isdir("/dev/shm") and os.stat("/dev/shm").st_dev != os.stat(tempfile.gettempdir()).st_dev, "needs a 2nd filesystem")
    def test_other_filesystem(self):
        with tempfile.TemporaryDirectory(dir="/dev/shm") as other:
            target = Path(other) / "snapshot.html"
            target.write_text("old snapshot")
            target.chmod(0o604)
            saved = self.save()
            self.mvuri(f"file://{target}")
            self.assertEqual((target.read_bytes(), stat.S_IMODE(target.stat().st_mode)), (PAGE, 0o604))
            self.assertEqual((saved.exists(), os.listdir(other)), (False, ["snapshot.html"]))

    def test_insert(self):
        url, path = "https://example.com/a?b=1&c='d e'#frag", f"doc/www/example.com/{HASH}.html"
        asked = f"linkArchive {self.wiki} --dry-run {url}"
        for status, dry, message, env in [
                (2, f"doc/www/example.com/{HASH}.*", "Invalid or existing archive path", {}),  # some archive of it exists
                (2, "", "Invalid or existing archive path", {}),
                (2, f"doc/www/../{HASH}.html", "Invalid or existing archive path", {}), (2, f"doc/www/a/b/{HASH}.html", "Invalid", {}),
                (2, f"/doc/www/a/{HASH}.html", "Invalid", {}), (2, path + "\n", "Invalid", {}),
                (2, f"doc/www/www.patterns.app/{HASH}.html", "Refusing to overwrite existing", {}),
                (1, path, "linkArchive.py --dry-run failed (99)", dict(DRY_STATUS="99")),
                (3, path, "No freshly-saved HTML file found in $HOME", {})]:
            with self.subTest(dry=dry):
                out, err = self.mvuri(url, status=status, DRY=dry, **env)
                self.assertIn(message, err)
                self.assertEqual(out, "")
        self.assertEqual(self.log(), [asked] * 9)
        (self.home / "log").unlink()

        self.save("second.html", b"second", age=30)
        self.save("first.html", b"first", age=90)  # no waiting & no minimum size in this mode
        self.mvuri(url, DRY=path)
        self.assertEqual((self.wiki / path).read_text(), "first")
        self.assertEqual(self.log(), [asked, "ghc", f"metadata check-archive-url {url}", f"metadata archive {path} {url}"])
        # the helper's status is mvuri's; the compiled helper is reused
        other = f"doc/www/example.com/{'0' * 40}.html"
        self.mvuri("http://example.com/2", status=7, DRY=other, METADATA_STATUS="7")
        self.assertEqual((self.wiki / other).read_text(), "second")
        self.assertEqual(self.log()[4:], [f"linkArchive {self.wiki} --dry-run http://example.com/2", f"metadata archive {other} http://example.com/2"])
        (self.bin / "linkArchive.py").unlink()
        out, err = self.mvuri(url, status=1)
        self.assertIn("linkArchive.py: No such file", err)

    def test_rejected_url_keeps_download(self):
        saved = self.save()
        path = f"doc/www/example.com/{HASH}.html"
        self.mvuri("https://example.com/a?utm_source=x", status=1, DRY=path, METADATA_STATUS="1")
        self.assertTrue(saved.exists())
        self.assertFalse((self.wiki / path).exists())

    def test_bash_wrapper(self):
        saved = self.save()
        run = lambda *args: subprocess.run(["bash", "-c", WRAPPER + '\nmvuri "$@"', "test", *args], cwd=self.home, env=self.env,
                                           capture_output=True, text=True, timeout=60)
        p = run()
        self.assertEqual(p.returncode, 2, p)
        self.assertIn("Usage: mvuri", p.stderr)
        p = run(f"doc/www/www.patterns.app/{HASH}.html#toc")
        self.assertEqual((p.returncode, p.stderr), (0, ""), p)
        self.assertEqual((self.target.read_bytes(), saved.exists()), (PAGE, False))


if __name__ == "__main__":
    unittest.main()
