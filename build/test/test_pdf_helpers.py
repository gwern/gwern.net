#!/usr/bin/env python3
"""Exercise the actual PDF helper functions with local, fallible tools."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

SOURCE = (Path(__file__).resolve().parents[1] / "bash.sh").read_text()
CUT = SOURCE[SOURCE.index("_pdf_reorder ()"):SOURCE.index("# concatenate a set of PDFs")]
APPEND = SOURCE[SOURCE.index("pdf-append () ("):SOURCE.index("doc2pdf ()")]
STUBS = r"""
red() { echo "$*" >&2; }
bold() { :; }
path2File() { printf '%s\n' "$1"; }
crossref() { echo "crossref $1"; }
pdftk() {
    if [[ $2 == dump_data ]]; then
        [[ $FAIL != dump ]] || return 6
        echo "NumberOfPages: ${PAGES-3}"
        return
    fi
    if [[ $FAIL == cut && $1 != good.pdf ]]; then return 7; fi
    if [[ $FAIL == empty ]]; then return 0; fi
    printf '%s\n' "${@:3:$#-4}" > "${!#}"
}
exiftool() { if [[ $FAIL == metadata ]]; then return 8; fi; }
mv() { if [[ $FAIL == move ]]; then return 9; fi; command mv "$@"; }
"""


class PDFHelpers(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.pdf = self.root / "paper one.pdf"
        self.pdf.write_text("original")
        self.pdf.chmod(0o640)

    def shell(self, source, *args, **settings):
        return subprocess.run(["bash", "-ec", STUBS + "\n" + source, "test", *args],
                              cwd=self.root, capture_output=True, text=True, timeout=10,
                              env=dict(HOME=str(self.root), PATH=os.environ["PATH"], **settings))

    def test_cut_failures(self):
        for op in ("pdf-cut", "pdf-cut-last", "pdf-cut-append"):
            for failure, code in (("cut", 7), ("metadata", 8), ("move", 9), ("empty", 1)):
                with self.subTest(op=op, failure=failure):
                    result = self.shell(CUT + '\n"$@"', op, self.pdf.name, FAIL=failure)
                    self.assertEqual(result.returncode, code, result)
                    self.assertEqual(result.stdout, "")
                    self.assertEqual(self.pdf.read_text(), "original")
                    self.assertEqual(list(self.root.iterdir()), [self.pdf])

    def test_unsafe_page_count(self):
        for settings in (dict(PAGES="1"), dict(PAGES="nan"), dict(FAIL="dump")):
            result = self.shell(CUT + '\npdf-cut-last "$1"', self.pdf.name, **settings)
            self.assertNotEqual(result.returncode, 0)
            self.assertEqual(self.pdf.read_text(), "original")
            self.assertEqual(list(self.root.iterdir()), [self.pdf])

    def test_order_and_metadata(self):
        for op, pages in (("pdf-cut", "2-end\n"), ("pdf-cut-last", "1-r2\n"),
                          ("pdf-cut-append", "2-end\n1\n")):
            result = self.shell(CUT + '\n"$@"', op, self.pdf.name)
            self.assertEqual(result.returncode, 0, result)
            self.assertEqual(result.stdout, "crossref paper one.pdf\n")
            self.assertEqual(self.pdf.read_text(), pages)
            self.assertEqual(self.pdf.stat().st_mode & 0o777, 0o640)
            self.assertEqual(list(self.root.iterdir()), [self.pdf])

    def test_batch_status(self):
        (self.root / "good.pdf").touch()
        result = self.shell(CUT + '\npdf-cut "$1" good.pdf', self.pdf.name, FAIL="cut")
        self.assertEqual(result.returncode, 7, result)
        self.assertEqual(result.stdout, "crossref good.pdf\n")
        self.assertEqual(self.pdf.read_text(), "original")

    def append(self, fail="", enabled=False):
        (self.root / "second.pdf").write_text("second")
        result = self.shell(APPEND + r"""
            mktemp() { command mktemp --tmpdir="$HOME" "${@##*/}"; }
            pdftk() {
                if [[ $FAIL == signal ]]; then kill -TERM "$BASHPID"; fi
                if [[ $FAIL == merge ]]; then return 6; fi
                cat "$1" "$2" > "${!#}"
            }
            crossref() { if [[ $FAIL == after ]]; then kill -TERM "$BASHPID"; fi; }
            trap 'echo "outer exit"' EXIT
            trap 'echo "outer signal"' HUP INT TERM
            if [[ $ENABLED == yes ]]; then shopt -s nocasematch; else shopt -u nocasematch; fi
            before=$(trap -p EXIT HUP INT TERM)
            rc=0
            pdf-append "paper one.pdf" second.pdf || rc=$?
            [[ $(trap -p EXIT HUP INT TERM) == "$before" ]]
            if shopt -q nocasematch; then [[ $ENABLED == yes ]]; else [[ $ENABLED == no ]]; fi
            echo "$rc"
        """, FAIL=fail, ENABLED="yes" if enabled else "no")
        self.assertEqual(result.returncode, 0, result)
        self.assertEqual(result.stdout.splitlines()[-1], "outer exit")
        return int(result.stdout.splitlines()[0])

    def test_append_failure_cleanup(self):
        for failure, status in (("merge", 1), ("signal", 143), ("move", 1)):
            with self.subTest(failure=failure):
                self.assertEqual(self.append(failure, enabled=True), status)
                self.assertEqual(self.pdf.read_text(), "original")
                self.assertEqual((self.root / "second.pdf").read_text(), "second")
                self.assertEqual(list(self.root.glob("pdf-append-*")), [])

    def test_append_success(self):
        self.assertEqual(self.append(), 0)
        self.check_recovery()

    def test_interrupted_postprocessing(self):
        self.assertEqual(self.append("after"), 143)
        self.check_recovery()

    def check_recovery(self):
        self.assertEqual(self.pdf.read_text(), "originalsecond")
        directory, = self.root.glob("pdf-append-*")
        self.assertEqual((directory / "second.pdf").read_text(), "second")


if __name__ == "__main__":
    unittest.main()
