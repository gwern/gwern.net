#!/usr/bin/env python3
"""Offline PDF destination, archive, compression and build checks. CC0."""
import contextlib
import io
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

import pikepdf as pdf

BUILD = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(BUILD))
import pdf_fragments as fragments
from linkArchiveCheck import check_pdf


def make_pdf(path, pages=2, named=True, padding=0):
    with pdf.new() as doc:
        for _ in range(pages):
            doc.add_blank_page()
        if named:
            tree = pdf.NameTree.new(doc)
            tree["A+B & C"] = pdf.Dictionary(D=pdf.Array([doc.pages[-1].obj, pdf.Name.Fit]))
            tree["bad"] = pdf.Array([doc.make_indirect(pdf.Dictionary()), pdf.Name.Fit])
            doc.Root.Names = pdf.Dictionary(Dests=tree.obj)
            doc.Root.Dests = pdf.Dictionary(Old=pdf.Array([doc.pages[0].obj, pdf.Name.Fit]))
        if padding:
            doc.docinfo["/Subject"] = "x" * padding
        doc.save(path)


class Fragments(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        env = patch.dict(os.environ, XDG_CACHE_HOME=str(self.root / "cache"), GWERN_PDF_FRAGMENT="")
        env.start()
        self.addCleanup(env.stop)
        self.site = self.root / "_site"
        self.site.mkdir()
        self.source = self.root / "x.pdf"
        make_pdf(self.source)
        (self.site / "x.pdf").symlink_to(self.source)
        self.page = self.site / "a page"

    def audit(self, body, status):
        self.page.write_text(body)
        log = io.StringIO()
        with contextlib.redirect_stdout(log), contextlib.redirect_stderr(log):
            actual = fragments.audit(self.site, [self.page], {"google", "openai"})
        self.assertEqual(actual, status, log.getvalue())
        return log.getvalue()

    def test_sources(self):
        source = self.site.parent / "page.md"
        for link, status in [("[a](/x.pdf#page=1)", 0), ('[a](/x.pdf#page=99 "t")', 0), ("/doc/none.pdf#page=1", 1)]:
            source.write_text(link + "\n")
            with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
                self.assertEqual(fragments.audit(self.site, [source], set(), sources=True), status, link)  # only /doc/ is checked

    def test_physical_pages(self):
        for value in ("0", "-2", "19q", "", "1.5", "20", "1&page=1", "1&nameddest=Old"):
            with self.subTest(value=value):
                self.audit(f'<a href="/x.pdf#page={value}">bad</a>', 1)
        for fragment in ("page=1", "page=02&org=x", "page=2&view=FitH&pagemode=none", "openai&page=2"):
            with self.subTest(fragment=fragment):
                self.assertIn("1 destinations", self.audit(f'<a href="/x.pdf?d=1#{fragment}">ok</a>', 0))

    def test_names(self):
        self.audit('<a href="/x.pdf#nameddest=Old"></a><a href="/x.pdf#nameddest=A%2BB%20%26%20C"></a>', 0)
        self.assertEqual(fragments.referenced_names(self.source, self.source), {"Old": 1, "A+B & C": 2})
        for key in ("bad", "absent", "bad%zz", ""):
            self.audit(f'<a href="/x.pdf#nameddest={key}"></a>', 1)
        self.assertIn("unresolved bare", self.audit('<a href="/x.pdf#chapter"></a>', 0))

    def test_rewrite_and_metadata(self):
        self.assertIn("dropped", self.audit('<a data-url-original="https://x/a.pdf#page=2" href="/x.pdf"></a>', 1))
        self.assertIn("changed", self.audit('<a href="/x.pdf#page=1" data-url-original="https://x/a.pdf#page=2"></a>', 1))
        self.audit('<a href="/x.pdf#page=2" data-url-archive="/x.pdf#page=77"></a>', 1)
        self.audit('<iframe src="/missing.pdf#page=1"></iframe>', 1)
        self.audit('<a href="https://arxiv.org/pdf/123#page=19q"></a>', 1)
        log = self.audit('''<a href="https://remote.test/r.pdf#page=42">remote</a>
                      <a href="/x.pdf#google"></a><a href="/x.pdf#org=google"></a>
                      <a class="id-not link-bibliography-context" href="/x.pdf#_ABC"></a>
                      <code>&lt;a href="/x.pdf#page=800"&gt;</code>''', 0)
        self.assertIn("1 remote URLs not opened, 0 warnings", log)

    def test_cache_and_replacement(self):
        body = '<a href="/x.pdf#page=2"></a>'
        self.audit(body, 0)
        with patch.object(pdf, "open", side_effect=AssertionError("cache miss")):
            self.audit(body, 0)
            self.audit('<a href="/x.pdf#page=3"></a>', 1)
        make_pdf(self.source, 1)
        self.audit(body, 1)
        with patch.dict(os.environ, GWERN_PDF_FRAGMENT="Old"):
            expected = fragments.referenced_names(self.source, self.source)
        self.assertEqual(expected, {"Old": 1})
        fragments.check_replacement(self.source, expected)
        make_pdf(self.source, 1, False)
        with self.assertRaises(ValueError):
            fragments.check_replacement(self.source, expected)

    def test_archive(self):
        for fragment in ("page=1&org=google", "nameddest=Old", "google"):
            self.assertFalse(check_pdf(str(self.source), "https://x/pdf/1#" + fragment))
        for fragment in ("page=3", "page=1q", "nameddest=absent"):
            self.assertTrue(check_pdf(str(self.source), "https://x/pdf/1#" + fragment))

    def test_compressor_rejects_lost_destination(self):
        candidate = self.root / "stripped.pdf"
        make_pdf(candidate, 2, False, padding=5000)
        make_pdf(self.source, padding=16000)
        before = self.source.read_bytes()
        for name, script in {
            "ocrmypdf": 'echo "$*" > "$HOME/options"; cp "$HOME/stripped.pdf" "${@: -1}"',
            "exiftool": "exit 0", "pdfsig": "exit 0",
        }.items():
            tool = self.root / name
            tool.write_text("#!/bin/bash\n" + script + "\n")
            tool.chmod(0o700)
        env = dict(os.environ, HOME=str(self.root), PATH=str(self.root) + ":" + os.environ["PATH"],
                   GWERN_PDF_FRAGMENT="nameddest=Old")
        result = subprocess.run([BUILD / "compressPDF", self.source], cwd=self.root, env=env,
                                capture_output=True, text=True, timeout=45)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("--output-type pdf", (self.root / "options").read_text())
        self.assertIn("removed or moved", result.stderr + result.stdout)
        self.assertEqual(before, self.source.read_bytes())


if __name__ == "__main__":
    unittest.main()
