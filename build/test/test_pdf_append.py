#!/usr/bin/env python3
"""Run pdf_append.py (`pdf-append`) in a temporary HOME with stand-in tools, and once with the real ones.

A stand-in 'PDF' is a text file with 1 line per page: `pdftk` concatenates, `pdfinfo` counts lines (& rejects
'BROKEN'), the converters write 1 line naming their input. Nothing touches the real ~/wiki. CC0."""
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import unittest

BUILD = Path(__file__).resolve().parents[1]
BASH = (BUILD / "bash.sh").read_text()
OFFICE = r"""
    echo "${0##*/} $*" >> "$HOME/log"
    while (( $# > 1 )); do if [[ $1 == --outdir ]]; then out=$2; fi; shift; done
    name=${1##*/}
    case ${OFFICE:-} in
        fail) exit 1;;
        none) exit 0;;
        odd) name=.x;;
    esac
    echo "converted ${1##*/}" > "$out/${name%.*}.pdf" """
STUBS = {
    "pdfinfo": 'if grep -q BROKEN "$1"; then echo "Syntax Error" >&2; exit 1; fi; echo "Pages:           $(wc -l < "$1")"',
    "pdftk": r"""
        echo "pdftk $*" >> "$HOME/log"
        case ${PDFTK:-} in
            fail) exit 6;;
            signal) kill -TERM "$PPID"; exec sleep 5;;
            drop) cat "${@:2:$#-4}" > "${!#}"; exit;;
        esac
        cat "${@:1:$#-3}" > "${!#}"
        case ${PDFTK:-} in  # another process, during the run
            edit) echo "page added meanwhile" >> "$1";;
            edit-input) touch --date=2001-01-01 "$2";;
        esac """,
    "exiftool": 'echo "exiftool $*" >> "$HOME/log"; if [[ ${EXIFTOOL:-} == fail ]]; then exit 8; fi',
    "soffice": OFFICE, "libreoffice": OFFICE,
    "img2pdf": 'echo "img2pdf $*" >> "$HOME/log"; if [[ ${IMG2PDF:-} == fail ]]; then echo "alpha channel" >&2; exit 1; fi; echo "image ${1##*/}" > "$3"',
    "convert": 'echo "convert $*" >> "$HOME/log"; echo "image ${1##*/}" > "$2"',
    "crossref": 'echo "crossref $*" >> "$HOME/log"; if [[ ${CROSSREF:-} == signal ]]; then kill -TERM "$PPID"; exec sleep 5; fi; exit "${CROSSREF:-0}"',
}


def function(source, name):
    return re.search(r"^( *)" + re.escape(name) + r" *\(\) \{.*?^\1\}", source, re.M | re.S)[0]


class PdfAppendTest(unittest.TestCase):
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
        self.stub("pdftk", "exiftool", "pdfinfo")
        self.target = self.file("paper one.pdf", "title\nbody\n", 0o640)
        self.second = self.file("second.pdf", "supplement\n")

    def stub(self, *names):
        for name in names:
            tool = self.bin / name
            tool.write_text("#!/bin/bash\nPATH=/usr/bin:/bin\n" + STUBS[name] + "\n")
            tool.chmod(0o700)

    def file(self, name, text="data\n", mode=0o600, folder=None):
        path = (folder or self.work) / name
        path.write_text(text)
        path.chmod(mode)
        return path

    def run_append(self, *args, status=0, cwd=None, **env):
        p = subprocess.run(["/usr/bin/python3", "-I", "-B", BUILD / "pdf_append.py", *args], cwd=cwd or self.work,
                           env=dict(self.env, **env), capture_output=True, text=True, timeout=60)
        self.assertEqual(p.returncode, status, p)
        self.assertNotIn("Traceback", p.stderr)
        self.assertEqual(p.stdout, "")
        return p

    def log(self, tool=""):
        log = self.home / "log"
        return [line for line in (log.read_text().splitlines() if log.exists() else []) if line.startswith(tool)]

    def state(self):
        """Every file outside the temporary directory, with its mode."""
        return {str(p.relative_to(self.home)): (p.read_bytes(), p.stat().st_mode) for p in sorted(self.home.rglob("*"))
                if p.is_file() and not {"build", "bin", "tmp", "log"} & set(p.relative_to(self.home).parts)}

    def kept(self):
        folder, = self.tmp.iterdir()
        return folder

    def assert_refused(self, *args, status=1, message="", **env):
        before = self.state()
        p = self.run_append(*args, status=status, **env)
        self.assertIn(message, p.stderr)
        self.assertEqual(self.state(), before)
        self.assertEqual(list(self.tmp.iterdir()), [])  # no directory is left behind
        return p

    def test_usage(self):
        for args in ([], [self.target.name]):
            self.assert_refused(*args, message="Usage: pdf-append <target_pdf>")
        self.assertEqual(self.log(), [])

    def test_append(self):
        third = self.file("third.PDF", "appendix a\nappendix b\n")
        p = self.run_append(self.target.name, "second.pdf", third.name)
        self.assertEqual(self.target.read_text(), "title\nbody\nsupplement\nappendix a\nappendix b\n")
        self.assertEqual(self.target.stat().st_mode & 0o777, 0o640)  # not the 0600 of a temporary file
        self.assertEqual(sorted(f.name for f in self.work.iterdir()), ["paper one.pdf"])  # inputs & temporary file gone
        kept = self.kept()
        self.assertRegex(kept.name, r"^pdf-append-work-")
        self.assertEqual({f.name: f.read_text() for f in kept.iterdir()},
                         {"second.pdf": "supplement\n", "third.PDF": "appendix a\nappendix b\n"})
        self.assertIn(f"Original appended files and intermediate PDFs are in: {kept}", p.stderr)
        candidate = f"{kept}/candidate.pdf"
        self.assertEqual(self.log(), [
            f"pdftk {self.target} {self.second} {third} cat output {candidate}",
            f"exiftool -q -q -TagsFromFile {self.target} -all:all --pdf-update:all {candidate} -overwrite_original"])

    def test_failures_change_nothing(self):
        for message, env in [("concatenation failed", dict(PDFTK="fail")),
                             ("exiftool failed", dict(EXIFTOOL="fail")),
                             ("has 1 pages, not the 3", dict(PDFTK="drop")),
                             ("", dict(PDFTK="signal"))]:
            with self.subTest(env=env):
                self.assert_refused(self.target.name, "second.pdf", message=message,
                                    status=143 if env.get("PDFTK") == "signal" else 1, **env)
        self.second.write_text("BROKEN\n")
        self.assert_refused(self.target.name, "second.pdf", message="Not a readable PDF")
        self.assertEqual(len(self.log("pdftk")), 4)  # the unreadable input was caught before concatenating

    def test_concurrent_change(self):
        """A target or input which another process changed during the run is not overwritten or moved away."""
        for change in ("edit", "edit-input"):
            with self.subTest(change=change):
                p = self.run_append(self.target.name, "second.pdf", status=1, PDFTK=change)
                self.assertIn("changed while it was being appended", p.stderr)
                self.assertTrue(self.second.exists())
                self.assertEqual(list(self.tmp.iterdir()), [])
        self.assertEqual(self.target.read_text(), "title\nbody\npage added meanwhile\n")  # the other process's version
        self.assertEqual(sorted(f.name for f in self.work.iterdir()), ["paper one.pdf", "second.pdf"])

    def test_bad_inputs_refuse_everything(self):
        """A skipped, missing or unconvertible input used to be soft-deleted after the rest was appended without it."""
        self.stub("libreoffice", "img2pdf")
        for name in ("notes.txt", "sheet.csv", "figure.png", "memo.docx", "empty.pdf"):
            self.file(name, "" if name == "empty.pdf" else "data\n")
        for message, args, env in [("Unsupported file type", ["second.pdf", "notes.txt"], {}),
                                   ("No such file", ["second.pdf", "absent.pdf"], {}),
                                   ("is empty", ["second.pdf", "empty.pdf"], {}),
                                   ("is the target itself", ["second.pdf", "./paper one.pdf"], {}),
                                   ("libreoffice conversion failed", ["sheet.csv", "second.pdf"], dict(OFFICE="fail")),
                                   ("0 PDFs made", ["memo.docx", "second.pdf"], dict(OFFICE="none")),
                                   ("alpha channel", ["second.pdf", "figure.png"], dict(IMG2PDF="fail"))]:
            with self.subTest(message=message):
                self.assert_refused(self.target.name, *args, message=message, **env)
        self.assertEqual(self.log("pdftk"), [])
        (self.work / "link.pdf").symlink_to(self.target)
        self.assert_refused(self.target.name, "link.pdf", message="is the target itself")

    def test_missing_tools(self):
        for name in ("sheet.ods", "figure.gif", "memo.odt"):
            self.file(name)
            self.assert_refused(self.target.name, "second.pdf", name, message="not found). Nothing changed.")
        (self.bin / "pdfinfo").unlink()
        self.assert_refused(self.target.name, "second.pdf", message="required command not found: pdfinfo")
        self.assertEqual(self.log(), [])

    def test_target_must_be_pdf(self):
        self.stub("soffice")
        memo = self.file("memo.docx")
        self.assert_refused(memo.name, "second.pdf", message="is not a PDF")
        self.assert_refused("absent.pdf", "second.pdf", message="No such file")
        self.assertEqual(self.log(), [])

    def test_spreadsheets(self):
        self.stub("libreoffice")
        self.file("one sheet.xlsx")
        self.file("two.ODS")
        self.run_append(self.target.name, "one sheet.xlsx", "two.ODS")
        self.assertEqual(self.target.read_text(), "title\nbody\nconverted one sheet.xlsx\nconverted two.ODS\n")
        kept = self.kept()
        self.assertEqual(sorted(str(f.relative_to(kept)) for f in kept.rglob("*") if f.is_file()),
                         ["converted/1/one sheet.pdf", "converted/2/two.pdf", "one sheet.xlsx", "two.ODS"])
        self.assertEqual(self.log("libre")[0], f"libreoffice --headless --invisible -env:UserInstallation=file://{kept}/lo-profile "
                         f"--convert-to pdf:calc_pdf_Export --outdir {kept}/converted/1 {self.work}/one sheet.xlsx")

    def test_unexpected_office_name(self):
        """Whatever single PDF LibreOffice leaves is the output: never an earlier input's conversion."""
        self.stub("libreoffice")
        self.file("a.csv")
        self.file("b.csv")
        self.run_append(self.target.name, "a.csv", "b.csv", OFFICE="odd")
        self.assertEqual(self.target.read_text(), "title\nbody\nconverted a.csv\nconverted b.csv\n")

    def test_documents(self):
        """`paper one.docx` next to `paper one.pdf`: `doc2pdf` used to move the *target* into the temporary directory."""
        self.stub("soffice", "libreoffice")
        self.file("paper one.docx")
        self.run_append(self.target.name, "paper one.docx")
        self.assertEqual(self.target.read_text(), "title\nbody\nconverted paper one.docx\n")
        self.assertRegex(self.log("soffice")[0], r"--convert-to pdf --outdir \S+/converted/1 ")
        self.assertEqual(self.log("libreoffice"), [])
        (self.bin / "soffice").unlink()
        self.file("more.DOC")
        p = self.run_append(self.target.name, "more.DOC")
        self.assertIn("(using libreoffice as fallback)", p.stderr)
        self.assertIn("--convert-to pdf:writer_pdf_Export", self.log("libreoffice")[0])
        self.assertEqual(self.target.read_text(), "title\nbody\nconverted paper one.docx\nconverted more.DOC\n")

    def test_images(self):
        self.stub("img2pdf", "convert")
        self.file("a.PNG")
        self.run_append(self.target.name, "a.PNG")
        self.assertEqual([line.split()[0] for line in self.log() if not line.startswith(("pdftk", "exiftool"))], ["img2pdf"])
        (self.bin / "img2pdf").unlink()
        self.file("b.jpeg")
        self.run_append(self.target.name, "b.jpeg")
        self.assertEqual(self.log("convert"), [f"convert {self.work}/b.jpeg {max(self.tmp.iterdir(), key=os.path.getmtime)}/converted/1/image.pdf"])
        self.assertEqual(self.target.read_text(), "title\nbody\nimage a.PNG\nimage b.jpeg\n")

    def test_same_name_twice(self):
        """Originals with the same name in different directories (or the same file twice) are all recoverable."""
        other = self.work / "other"
        other.mkdir()
        self.file("second.pdf", "other supplement\n", folder=other)
        self.run_append(self.target.name, "second.pdf", "other/second.pdf", "second.pdf")
        self.assertEqual(self.target.read_text(), "title\nbody\nsupplement\nother supplement\nsupplement\n")
        self.assertEqual({f.name: f.read_text() for f in self.kept().iterdir()},
                         {"second.pdf": "supplement\n", "2-second.pdf": "other supplement\n"})

    def test_interrupted_postprocessing(self):
        self.stub("crossref")
        self.run_append(self.target.name, "second.pdf", status=143, CROSSREF="signal")
        self.assertEqual(self.target.read_text(), "title\nbody\nsupplement\n")
        self.assertEqual((self.kept() / "second.pdf").read_text(), "supplement\n")
        self.assertEqual(self.log("crossref"), [f"crossref {self.target}"])

    def test_crossref_failure_is_a_warning(self):
        self.stub("crossref")
        self.file("third.pdf")
        p = self.run_append(self.target.name, "second.pdf", CROSSREF="3")
        self.assertIn("Warning: crossref failed", p.stderr)

    def test_site_paths(self):
        """`path2File`: arguments which are not files here name files in ~/wiki."""
        doc = self.home / "wiki/doc"
        target = self.file("paper.pdf", "title\n", folder=doc)
        for argument in ("/doc/a.pdf", "https://gwern.net/doc/b.pdf#page=2", "doc/c.pdf", "wiki/doc/d.pdf"):
            self.file(argument.split("#")[0].rsplit("/", 1)[1], "page\n", folder=doc)
            self.run_append("/doc/paper.pdf", argument, cwd=self.home)
        self.assertEqual(target.read_text(), "title\n" + "page\n" * 4)
        self.assertEqual(sorted(f.name for f in doc.iterdir()), ["paper.pdf"])

    def test_symlinked_target(self):
        link = self.work / "link.pdf"
        link.symlink_to(self.target)
        self.run_append("link.pdf", "second.pdf")
        self.assertTrue(link.is_symlink())
        self.assertEqual(self.target.read_text(), "title\nbody\nsupplement\n")

    @unittest.skipUnless(os.path.isdir("/dev/shm") and os.access("/dev/shm", os.W_OK)
                         and os.stat("/dev/shm").st_dev != os.stat(tempfile.gettempdir()).st_dev, "needs a 2nd filesystem")
    def test_other_filesystem(self):
        """The temporary directory on another filesystem: the target is still replaced by a rename in its own directory."""
        shm = tempfile.TemporaryDirectory(dir="/dev/shm")
        self.addCleanup(shm.cleanup)
        self.assertNotEqual(os.stat(shm.name).st_dev, self.work.stat().st_dev)
        self.run_append(self.target.name, "second.pdf", TMPDIR=shm.name)
        self.assertEqual(self.target.read_text(), "title\nbody\nsupplement\n")
        self.assertEqual(self.target.stat().st_mode & 0o777, 0o640)
        kept, = Path(shm.name).iterdir()
        self.assertEqual((kept / "second.pdf").read_text(), "supplement\n")
        self.assertEqual(sorted(f.name for f in self.work.iterdir()), ["paper one.pdf"])

    def test_bash_wrapper(self):
        wrapper = next(line for line in BASH.splitlines() if re.match(r"pdf-append *\(\) +\{", line))
        p = subprocess.run(["bash", "-ec", wrapper + '\npdf-append "$@"', "test", self.target.name, "second.pdf"],
                           cwd=self.work, env=self.env | dict(PATH=f"{self.bin}:/usr/bin:/bin"), capture_output=True, text=True, timeout=60)
        self.assertEqual((p.returncode, p.stdout), (0, ""), p)
        self.assertEqual(self.target.read_text(), "title\nbody\nsupplement\n")
        p = subprocess.run(["/bin/bash", "-c", wrapper + "\npdf-append only.pdf"], cwd=self.work, env=self.env, capture_output=True, text=True)
        self.assertEqual(p.returncode, 1)
        self.assertIn("Usage: pdf-append", p.stderr)

    def test_doc2pdf(self):
        """The shell `doc2pdf`: the PDF is written to the output's directory, and a neighbouring PDF is not moved instead."""
        self.file("memo.docx")
        neighbour = self.file("memo.pdf", "unrelated\n")
        out = self.home / "out"
        out.mkdir()
        script = function(BASH, "doc2pdf") + r"""
            red() { echo "$*" >&2; }
            soffice() { if [[ -n ${OFFICE:-} ]]; then return 0; fi; local name=${3##*/}; echo converted > "$6/${name%.*}.pdf"; }
            doc2pdf "$@" """
        for args, made in ([["memo.docx", str(out / "result.pdf")], out / "result.pdf"], [["memo.docx", str(out / "memo.pdf")], out / "memo.pdf"]):
            p = subprocess.run(["bash", "-c", script, "test", *args], cwd=self.work, env=self.env | dict(PATH="/usr/bin:/bin"), capture_output=True, text=True)
            self.assertEqual(p.returncode, 0, p)
            self.assertEqual(made.read_text(), "converted\n")
            self.assertEqual(neighbour.read_text(), "unrelated\n")
        for status in (0, 1):  # 1 argument: beside the input (this used to return 1); then with no output at all
            neighbour.unlink()
            p = subprocess.run(["bash", "-c", script, "test", "memo.docx"], cwd=self.work, capture_output=True, text=True,
                               env=self.env | dict(PATH="/usr/bin:/bin", OFFICE="none" if status else ""))
            self.assertEqual(p.returncode, status, p)
            self.assertEqual(neighbour.exists(), not status)
            neighbour.touch()


@unittest.skipUnless(all(map(shutil.which, ["pdftk", "exiftool", "pdfinfo", "img2pdf", "convert"])), "needs pdftk, exiftool, Poppler, img2pdf")
class RealToolsTest(unittest.TestCase):
    def test_real_tools(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        home = Path(temp.name)
        (home / "tmp").mkdir()
        env = dict(HOME=temp.name, TMPDIR=str(home / "tmp"), PATH=os.pathsep.join(
            p for p in os.environ["PATH"].split(os.pathsep) if not (Path(p) / "crossref").exists()))
        run = lambda *argv: subprocess.run(argv, cwd=home, env=env, check=True, capture_output=True, text=True, timeout=120)  # noqa: E731
        for color in ("red", "blue", "lime"):
            run("convert", "-size", "40x40", f"xc:{color}", f"{color}.png")
        for color in ("red", "blue"):
            run("img2pdf", f"{color}.png", "-o", f"{color}.pdf")
        run("pdftk", "blue.pdf", "blue.pdf", "cat", "output", "two.pdf")
        run("exiftool", "-q", "-Title=A Paper", "-Author=A. Author", "-overwrite_original", "red.pdf")
        os.chmod(home / "red.pdf", 0o644)
        p = subprocess.run(["/usr/bin/python3", "-I", "-B", BUILD / "pdf_append.py", "red.pdf", "two.pdf", "lime.png"],
                           cwd=home, env=env, capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p)
        info = run("pdfinfo", "red.pdf").stdout
        self.assertRegex(info, r"(?m)^Pages:\s+4$")
        self.assertRegex(info, r"(?m)^Title:\s+A Paper$")
        self.assertRegex(info, r"(?m)^Author:\s+A\. Author$")
        self.assertEqual((home / "red.pdf").stat().st_mode & 0o777, 0o644)
        kept, = (home / "tmp").iterdir()
        self.assertEqual(sorted(str(f.relative_to(kept)) for f in kept.rglob("*") if f.is_file()),
                         ["converted/2/image.pdf", "lime.png", "two.pdf"])
        self.assertEqual(sorted(f.name for f in home.glob("*.pdf")), ["blue.pdf", "red.pdf"])
        # a truncated input is refused by the page count, before anything changes
        before = (home / "red.pdf").read_bytes()
        (home / "bad.pdf").write_bytes((home / "blue.pdf").read_bytes()[:200])
        p = subprocess.run(["/usr/bin/python3", "-I", "-B", BUILD / "pdf_append.py", "red.pdf", "bad.pdf"],
                           cwd=home, env=env, capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 1, p)
        self.assertIn("Not a readable PDF", p.stderr)
        self.assertEqual((home / "red.pdf").read_bytes(), before)
        self.assertTrue((home / "bad.pdf").exists())


if __name__ == "__main__":
    unittest.main()
