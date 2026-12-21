#!/usr/bin/env python3
"""Exercise the actual PDF helper functions with local, fallible tools. (`pdf-append`: see test_pdf_append.py.)"""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

SOURCE = (Path(__file__).resolve().parents[1] / "bash.sh").read_text()
CUT = SOURCE[SOURCE.index("_pdf_reorder ()"):SOURCE.index("# concatenate a set of PDFs")]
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


if __name__ == "__main__":
    unittest.main()
