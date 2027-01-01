#!/usr/bin/env python3
"""Run edit_metadata.py (`e`) in a temporary HOME with stand-in tools, and once with the real ones.

A stand-in 'PDF' is a text file with 1 `page …` line per page (+ marker lines: `ENCRYPTED` can be stripped by `pdftk`,
`USERPW` cannot, `BROKEN` is unreadable); `pdftk … cat` appends `REBUILT`; the title lives in ~/title. Nothing
touches the real ~/wiki. CC0."""
import os
from pathlib import Path
import shutil
import struct
import subprocess
import tempfile
import unittest
import zlib

BUILD = Path(__file__).resolve().parents[1]
# The proposed bash.sh wrapper (bash.sh is integrated separately; this is the text to put there):
WRAPPER = 'e () { /usr/bin/python3 -I -B "$HOME/wiki/static/build/edit_metadata.py" "$@"; }'
STUBS = {
    "pdfinfo": 'if grep -q BROKEN "$1"; then echo "Syntax Error" >&2; exit 1; fi; echo "Pages:           $(grep -c ^page "$1")"',
    "pdftk": r"""
        echo "pdftk $*" >> "$HOME/log"
        case ${PDFTK:-} in
            fail) exit 6;;
            signal) kill -TERM "$PPID"; exec sleep 5;;
        esac
        if grep -q USERPW "$1"; then echo "OWNER OR USER PASSWORD REQUIRED" >&2; exit 1; fi
        if [[ $2 == input_pw ]]; then
            if [[ ${PDFTK:-} == nodecrypt ]]; then exit 1; fi
            grep -v ENCRYPTED "$1" > "${!#}"; exit 0
        fi
        if grep -q ENCRYPTED "$1"; then exit 1; fi
        if [[ ${PDFTK:-} == drop ]]; then sed 1d "$1" > "${!#}"; else cat "$1" > "${!#}"; fi
        echo REBUILT >> "${!#}"
        if [[ ${PDFTK:-} == edit ]]; then echo "edited meanwhile" >> "$1"; fi  # another process, during the run
        """,
    "exiftool": r"""
        echo "exiftool $*" >> "$HOME/log"
        case "$*" in
            "-q -q -Encryption "*) if grep -q 'ENCRYPTED\|USERPW' "$4"; then echo "Encryption  : Standard V2.3"; fi; exit 0;;
            *-TagsFromFile*) if [[ ${EXIFTOOL:-} == copyfail ]]; then exit 8; fi; exit 0;;
            "-s3 -Title -- "*) if [[ -f $HOME/title ]]; then cat "$HOME/title"; fi; exit 0;;
        esac
        if [[ ${EXIFTOOL:-} == fail ]]; then echo "Error: nope" >&2; exit 8; fi
        for a; do if [[ $a == -Title=* ]]; then printf '%s\n' "${a#-Title=}" > "$HOME/title"; fi; done
        echo "    1 image files updated" """,
    "emacsclient": 'echo "emacsclient $*" >> "$HOME/log"; exit "${EMACS:-0}"',
}


class EditMetadataTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.home = Path(temp.name).resolve()
        self.tmp, self.bin, self.work = self.home / "tmp", self.home / "bin", self.home / "papers"
        for folder in (self.tmp, self.bin, self.work, self.home / "wiki/doc", self.home / "wiki/static"):
            folder.mkdir(parents=True)
        (self.home / "wiki/static/build").symlink_to(BUILD)  # where the bash.sh wrapper looks
        # Only the stand-ins are on PATH, and no inherited variables (`BASH_FUNC_red%%` etc.).
        self.env = dict(HOME=str(self.home), PATH=str(self.bin), TMPDIR=str(self.tmp))
        for name, body in STUBS.items():
            tool = self.bin / name
            tool.write_text("#!/bin/bash\nPATH=/usr/bin:/bin\n" + body + "\n")
            tool.chmod(0o700)
        self.target = self.file("paper one.pdf", "page 1\npage 2\n", 0o640)

    def file(self, name, text="data\n", mode=0o600, folder=None):
        path = (folder or self.work) / name
        path.write_text(text)
        path.chmod(mode)
        return path

    def e(self, *args, status=0, cwd=None, **env):
        p = subprocess.run(["/usr/bin/python3", "-I", "-B", BUILD / "edit_metadata.py", *args], cwd=cwd or self.work,
                           env=dict(self.env, **env), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, status, p)
        self.assertNotIn("Traceback", p.stderr)
        self.assertEqual(list(self.tmp.iterdir()), [])  # the temporary directory is always removed
        return p

    def log(self, prefix=""):
        log = self.home / "log"
        return [line for line in (log.read_text().splitlines() if log.exists() else []) if line.startswith(prefix)]

    def edits(self):
        return self.log("exiftool -m ") + self.log("exiftool -overwrite_original -Title=")

    def state(self):
        """Every file outside the temporary directory, with its mode."""
        return {str(p.relative_to(self.home)): (p.read_bytes(), p.stat().st_mode) for p in sorted(self.home.rglob("*"))
                if p.is_file() and not {"build", "bin", "tmp", "log"} & set(p.relative_to(self.home).parts)}

    def assert_refused(self, *args, status=1, message="", **env):
        """Nothing is changed, and nothing is edited afterwards."""
        before = self.state()
        p = self.e(*args, status=status, **env)
        self.assertIn(message, p.stderr)
        self.assertEqual(self.state(), before)
        self.assertEqual(self.edits(), [])
        self.assertEqual(p.stdout, "")
        return p

    def test_both_argument_orders(self):
        for args in (["paper one.pdf", "-Title=Foo Bar", "-Author=A B, C"], ["-Title=Foo Bar", "-Author=A B, C", "paper one.pdf"]):
            with self.subTest(args=args):
                (self.home / "log").unlink(missing_ok=True)
                p = self.e(*args)
                self.assertEqual(p.stdout, "paper one.pdf\n    1 image files updated\n")
                work = self.log("pdftk")[0].split(" cat output ")[1].removesuffix("/rebuilt.pdf")
                self.assertEqual(self.log(), [
                    f"exiftool -q -q -Encryption {self.target}",
                    f"pdftk {self.target} cat output {work}/rebuilt.pdf",
                    f"exiftool -overwrite_original -TagsFromFile {self.target} {work}/rebuilt.pdf",
                    "exiftool -m -overwrite_original paper one.pdf -Title=Foo Bar -Author=A B, C",  # the file once
                    "exiftool -s3 -Title -- paper one.pdf"])
                self.assertEqual((self.home / "title").read_text(), "Foo Bar\n")

    def test_rebuild_replaces_in_place(self):
        """The rebuilt PDF used to arrive by `mv` from a `mktemp` file: mode 0600, and not atomic across filesystems."""
        self.e("paper one.pdf")
        self.assertEqual(self.target.read_text(), "page 1\npage 2\nREBUILT\n")
        self.assertEqual(self.target.stat().st_mode & 0o777, 0o640)
        self.assertEqual([f.name for f in self.work.iterdir()], ["paper one.pdf"])  # no temporary file left

    @unittest.skipUnless(os.path.isdir("/dev/shm") and os.access("/dev/shm", os.W_OK), "needs a second filesystem")
    def test_temporary_directory_on_another_filesystem(self):
        with tempfile.TemporaryDirectory(dir="/dev/shm") as shm:
            p = subprocess.run(["/usr/bin/python3", "-I", "-B", BUILD / "edit_metadata.py", "paper one.pdf"], cwd=self.work,
                               env=dict(self.env, TMPDIR=shm), capture_output=True, text=True, timeout=300)
            self.assertEqual(p.returncode, 0, p)
            self.assertEqual(os.listdir(shm), [])
        self.assertEqual(self.target.read_text(), "page 1\npage 2\nREBUILT\n")
        self.assertEqual(self.target.stat().st_mode & 0o777, 0o640)

    def test_failed_rebuild_changes_nothing(self):
        for message, status, env in [("Could not rebuild PDF, so not editing it", 1, dict(PDFTK="fail")),
                                     ("Could not rebuild PDF, so not editing it", 1, dict(EXIFTOOL="copyfail")),
                                     ("the rebuilt PDF has 1 pages, not 2", 1, dict(PDFTK="drop")),
                                     ("", 143, dict(PDFTK="signal"))]:
            with self.subTest(env=env):
                self.assert_refused("paper one.pdf", "-Title=x", status=status, message=message, **env)
        self.target.write_text("page 1\nBROKEN\n")
        self.assert_refused("paper one.pdf", "-Title=x", message="Not a readable PDF with pages")
        self.target.write_text("")
        self.assert_refused("paper one.pdf", "-Title=x", message="empty")

    def test_concurrent_change(self):
        """A PDF which another process changed during the rebuild is not overwritten with the stale rebuild."""
        p = self.e("paper one.pdf", "-Title=x", status=1, PDFTK="edit")
        self.assertIn("changed while it was being rebuilt, so not editing it", p.stderr)
        self.assertEqual(self.target.read_text(), "page 1\npage 2\nedited meanwhile\n")
        self.assertEqual(self.edits(), [])
        self.assertEqual([f.name for f in self.work.iterdir()], ["paper one.pdf"])

    def test_signed_pdf_is_refused(self):
        self.target.write_text("page 1\n<< /Type /Sig /ByteRange [0 1 2 3] >>\n")
        p = self.assert_refused("-Title=x", "paper one.pdf", message="Refusing to modify digitally-signed PDF")
        self.assertIn(str(self.target), p.stderr)
        self.assertEqual(self.log(), [])

    def test_usage_rights_signature_is_not_a_signature(self):
        """As compressPDF: a 'Reader-enabled' PDF (`/Perms /UR3`) which `pdfsig` reports as unsigned may be rewritten."""
        tool = self.bin / "pdfsig"
        tool.write_text("#!/bin/bash\necho \"File '$2' does not contain any signatures\"\n")
        tool.chmod(0o700)
        self.target.write_text("page 1\n<< /Perms << /UR3 5 0 R >> /ByteRange [0 1 2 3] >>\n")
        self.e("paper one.pdf", "-Title=x")
        self.assertIn("REBUILT", self.target.read_text())

    def test_encrypted(self):
        self.target.write_text("ENCRYPTED\npage 1\npage 2\n")
        self.e("paper one.pdf", "-Title=x")
        self.assertEqual(self.target.read_text(), "page 1\npage 2\nREBUILT\n")
        self.assertEqual(self.target.stat().st_mode & 0o777, 0o640)
        work = self.log("pdftk")[0].split(" input_pw output ")[1].removesuffix("/decrypted.pdf")
        self.assertEqual(self.log()[:4], [  # the decrypted copy is what is rebuilt & the source of the metadata
            f"exiftool -q -q -Encryption {self.target}",
            f"pdftk {self.target} input_pw output {work}/decrypted.pdf",
            f"pdftk {work}/decrypted.pdf cat output {work}/rebuilt.pdf",
            f"exiftool -overwrite_original -TagsFromFile {work}/decrypted.pdf {work}/rebuilt.pdf"])

    def test_failed_decryption_is_caught_by_the_rebuild(self):
        """The decryption pass is optional, but then the rebuild must succeed on the still-encrypted file, or nothing is edited."""
        for text, env in [("USERPW\npage 1\n", {}), ("ENCRYPTED\npage 1\n", dict(PDFTK="nodecrypt"))]:
            with self.subTest(text=text):
                self.target.write_text(text)
                self.assert_refused("paper one.pdf", "-Title=x", message="Could not rebuild PDF, so not editing it", **env)
                self.assertEqual(len(self.log("pdftk")), 2)
                (self.home / "log").unlink()

    def test_missing_file_is_an_error(self):
        for args, name in [(["absent.pdf", "-Title=x"], f"{self.home}/wiki/absent.pdf"), (["-Title=x", "/doc/absent.pdf"], f"{self.home}/wiki/doc/absent.pdf"),
                           ([], ""), (["-Title=x"], f"{self.home}/wiki/-Title=x")]:
            with self.subTest(args=args):
                p = self.assert_refused(*args)
                self.assertRegex(p.stderr, rf"\A📷 \S+Error \(edit_metadata.module:\d+\): failed:\S+ File does not exist\? {name}\n\Z")
        self.assertEqual(self.log(), [])

    def test_failed_edit_is_an_error(self):
        (self.home / "title").write_text("Untidy.\n")
        p = self.e("paper one.pdf", "-Title=x", status=8, EXIFTOOL="fail")
        self.assertEqual(p.stdout, "paper one.pdf\n")
        self.assertIn("Error: nope", p.stderr)
        self.assertEqual(self.log("exiftool -s3"), [])  # and the title is not then rewritten
        self.assertEqual((self.home / "title").read_text(), "Untidy.\n")

    def test_missing_tool(self):
        (self.bin / "pdftk").unlink()
        self.assert_refused("paper one.pdf", "-Title=x", message="required command not found: pdftk")
        (self.bin / "exiftool").unlink()
        self.assert_refused("paper one.pdf", "-Title=x", message="required command not found: exiftool")
        picture = self.file("a.png")
        self.assertIn("required command not found: exiftool", self.e(picture.name, "-Title=x", status=1).stderr)

    def test_title_cleanup(self):
        for title, cleaned in [("  Deep‐learning_ a ‐ survey. ", "Deep-learning: a - survey"),
                               ("Über naïve‐té_ 日本語の題名。.", "Über naïve-té: 日本語の題名。"),  # (`tr` was bytewise)
                               ("Et al...", "Et al.."), ("Trailing space . ", "Trailing space"),
                               ("Already: fine — “quoted”", None), ("", None)]:
            with self.subTest(title=title):
                (self.home / "log").unlink(missing_ok=True)
                (self.home / "title").write_text(title + "\n")
                self.e("paper one.pdf")
                self.assertEqual(self.log("exiftool -overwrite_original -Title="),
                                 [] if cleaned is None else [f"exiftool -overwrite_original -Title={cleaned} -- paper one.pdf"])
                self.assertEqual((self.home / "title").read_text(), (title if cleaned is None else cleaned) + "\n")

    def test_title_set_and_cleaned_in_one_run(self):
        self.e("-Title=A study_ part‐1.", "paper one.pdf")
        self.assertEqual((self.home / "title").read_text(), "A study: part-1\n")

    def test_images_are_not_rebuilt(self):
        for name in ("photo.jpg", "figure.png", "SCAN.JPG"):
            with self.subTest(name=name):
                (self.home / "log").unlink(missing_ok=True)
                picture = self.file(name, mode=0o644)
                p = self.e(name, "-Author=Me")
                self.assertEqual(p.stdout, f"{name}\n    1 image files updated\n")
                self.assertEqual(self.log(), [f"exiftool -m -overwrite_original {name} -Author=Me", f"exiftool -s3 -Title -- {name}"])
                self.assertEqual(picture.read_text(), "data\n")

    def test_other_files_open_in_emacs(self):
        for name in ("notes.md", "paper.pdf.md", "pdf", "x.pdfmark"):  # (an unanchored `=~ .*\.pdf` took the 2nd & 4th for PDFs)
            self.file(name)
            self.assertEqual(self.e(name, status=3, EMACS="3").stdout, "")
        page = self.file("page.md", folder=self.home / "wiki")
        self.e("page.md")  # relative to ~/wiki, as `path2File`
        self.assertEqual(self.log(), [f"emacsclient {n}" for n in ("notes.md", "paper.pdf.md", "pdf", "x.pdfmark", page)])

    def test_site_paths(self):
        paper = self.file("2000-foo.pdf", "page 1\n", folder=self.home / "wiki/doc")
        for argument in ("/doc/2000-foo.pdf", "https://gwern.net/doc/2000-foo.pdf#page=3", "doc/2000-foo.pdf", "~/doc/2000-foo.pdf"):
            with self.subTest(argument=argument):
                (self.home / "log").unlink(missing_ok=True)
                paper.write_text("page 1\n")
                p = self.e(argument, "-Title=x", cwd=self.home)
                self.assertEqual(p.stdout.splitlines()[0], str(paper))
                self.assertEqual(paper.read_text(), "page 1\nREBUILT\n")
                self.assertEqual(self.log("exiftool -m"), [f"exiftool -m -overwrite_original {paper} -Title=x"])

    def test_uppercase_extension_and_leading_dash(self):
        upper = self.file("OLD.PDF", "page 1\n")
        self.e("OLD.PDF", "-Title=x")
        self.assertEqual(upper.read_text(), "page 1\nREBUILT\n")
        dashed = self.file("-odd.pdf", "page 1\n")
        self.e("-Title=x", "-odd.pdf")
        self.assertEqual(dashed.read_text(), "page 1\nREBUILT\n")
        self.assertEqual(self.log("exiftool -m")[-1], "exiftool -m -overwrite_original ./-odd.pdf -Title=x")  # not an option

    def test_symlink_is_followed_not_replaced(self):
        link = self.work / "link.pdf"
        link.symlink_to(self.target)
        p = self.e("link.pdf", "-Title=x")
        self.assertTrue(link.is_symlink())
        self.assertEqual(self.target.read_text(), "page 1\npage 2\nREBUILT\n")
        self.assertEqual(p.stdout.splitlines()[0], "link.pdf")
        self.assertEqual(self.log("exiftool -m"), [f"exiftool -m -overwrite_original {self.target} -Title=x"])

    def test_bash_wrapper(self):
        script = WRAPPER + '\ne "$@"'
        p = subprocess.run(["/bin/bash", "-ec", script, "test", "paper one.pdf", "-Title=A  B"], cwd=self.work,
                           env=self.env | dict(PATH=f"{self.bin}:/usr/bin:/bin"), capture_output=True, text=True, timeout=300)
        self.assertEqual((p.returncode, p.stdout), (0, "paper one.pdf\n    1 image files updated\n"), p)
        self.assertEqual((self.home / "title").read_text(), "A  B\n")
        p = subprocess.run(["/bin/bash", "-c", script, "test", "absent.pdf"], cwd=self.work, env=self.env, capture_output=True, text=True)
        self.assertEqual(p.returncode, 1)
        self.assertIn("File does not exist?", p.stderr)


def pdf(pages=2):
    objects = [b"<< /Type /Catalog /Pages 2 0 R >>",
               b"<< /Type /Pages /Kids [" + b" ".join(b"%d 0 R" % (3 + n) for n in range(pages)) + b"] /Count %d >>" % pages]
    objects += [b"<< /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] >>"] * pages
    out, offsets = b"%PDF-1.4\n", []
    for number, body in enumerate(objects, 1):
        offsets.append(len(out))
        out += b"%d 0 obj\n%s\nendobj\n" % (number, body)
    xref = len(out)
    out += b"xref\n0 %d\n0000000000 65535 f \n" % (len(objects) + 1) + b"".join(b"%010d 00000 n \n" % o for o in offsets)
    return out + b"trailer\n<< /Size %d /Root 1 0 R >>\nstartxref\n%d\n%%%%EOF\n" % (len(objects) + 1, xref)


def png():
    def chunk(kind, data):
        return struct.pack(">I", len(data)) + kind + data + struct.pack(">I", zlib.crc32(kind + data))
    return (b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 0, 0, 0, 0))
            + chunk(b"IDAT", zlib.compress(b"\x00\x00")) + chunk(b"IEND", b""))


@unittest.skipUnless(all(map(shutil.which, ["pdftk", "exiftool", "pdfinfo"])), "needs pdftk, exiftool, Poppler")
class RealToolsTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.home = Path(temp.name).resolve()
        (self.home / "tmp").mkdir()
        self.env = dict(HOME=str(self.home), PATH="/usr/bin:/bin", TMPDIR=str(self.home / "tmp"))

    def e(self, *args, status=0):
        p = subprocess.run(["/usr/bin/python3", "-I", "-B", BUILD / "edit_metadata.py", *args], cwd=self.home, env=self.env,
                           capture_output=True, text=True, timeout=600)
        self.assertEqual(p.returncode, status, p)
        self.assertEqual(os.listdir(self.home / "tmp"), [])
        return p

    def tags(self, path, *tags):
        return subprocess.run(["exiftool", "-s3", *tags, str(path)], env=self.env, capture_output=True, text=True).stdout.splitlines()

    def pages(self, path):
        return subprocess.run(["pdfinfo", str(path)], env=self.env, capture_output=True, text=True).stdout.split("Pages:")[1].split()[0]

    def test_pdf(self):
        paper = self.home / "paper.pdf"
        paper.write_bytes(pdf(3))
        paper.chmod(0o640)
        self.e("paper.pdf", "-Title= Deep‐learning_ Über survey. ", "-Author=A. Bee")
        self.assertEqual(self.tags(paper, "-Title", "-Author"), ["Deep-learning: Über survey", "A. Bee"])
        self.e("-Subject=kept by the next rebuild", "paper.pdf")
        self.assertEqual(self.tags(paper, "-Title", "-Author", "-Subject"), ["Deep-learning: Über survey", "A. Bee", "kept by the next rebuild"])
        self.assertEqual((self.pages(paper), paper.stat().st_mode & 0o777), ("3", 0o640))
        self.assertEqual(sorted(os.listdir(self.home)), ["paper.pdf", "tmp"])
        before = paper.read_bytes()
        self.assertIn("NoSuchTag", self.e("paper.pdf", "-NoSuchTag=x", status=1).stderr)  # exiftool's failure is the exit status
        self.assertEqual(self.tags(paper, "-Title"), ["Deep-learning: Über survey"])
        before = paper.read_bytes()
        paper.write_bytes(before[:200])  # truncated: neither pdftk nor pdfinfo can read it
        p = self.e("paper.pdf", "-Title=x", status=1)
        self.assertIn("Could not rebuild PDF, so not editing it", p.stderr)
        self.assertEqual(paper.read_bytes(), before[:200])

    def test_png(self):
        picture = self.home / "figure.png"
        picture.write_bytes(png())
        picture.chmod(0o644)
        self.e("figure.png", "-Title=A figure_ one.")
        self.assertEqual(self.tags(picture, "-Title"), ["A figure: one"])
        self.assertEqual(picture.stat().st_mode & 0o777, 0o644)

    @unittest.skipUnless(shutil.which("qpdf"), "needs qpdf to make encrypted PDFs")
    def test_encrypted(self):
        plain = self.home / "plain.pdf"
        plain.write_bytes(pdf(2))
        subprocess.run(["exiftool", "-q", "-overwrite_original", "-Title=Secret", str(plain)], env=self.env, check=True)
        def encrypt(name, *options):
            subprocess.run(["qpdf", "--allow-weak-crypto", "--encrypt", *options, "--", str(plain), str(self.home / name)], env=self.env, check=True)
            return self.home / name
        owner = encrypt("owner.pdf", "", "owner", "128", "--modify=none")
        self.assertTrue(self.tags(owner, "-Encryption"))
        self.e("owner.pdf", "-Author=Me")
        self.assertEqual(self.tags(owner, "-Encryption", "-Title", "-Author"), ["Secret", "Me"])  # decrypted, metadata kept
        self.assertEqual(self.pages(owner), "2")
        # What pdftk cannot decrypt (a user password; AES-256) it cannot rebuild either, so the file is left alone:
        for name, options in [("user.pdf", ["user", "owner", "128"]), ("aes256.pdf", ["", "owner", "256"])]:
            with self.subTest(name=name):
                locked = encrypt(name, *options)
                before = locked.read_bytes()
                p = self.e(name, "-Author=Me", status=1)
                self.assertIn("Could not rebuild PDF, so not editing it", p.stderr)
                self.assertEqual((p.stdout, locked.read_bytes()), ("", before))


if __name__ == "__main__":
    unittest.main()
