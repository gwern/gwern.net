#!/usr/bin/env python3
"""Tests for strip-pdf-stamp.py: only a text block which is entirely the Wiley stamp is deleted."""
import importlib.util
from pathlib import Path
import tempfile
import unittest

import pikepdf

spec = importlib.util.spec_from_file_location("stamp", Path(__file__).parents[1] / "strip-pdf-stamp.py")
stamp = importlib.util.module_from_spec(spec)
spec.loader.exec_module(stamp)

WILEY = (rb" 13652990, 2026, 6, Downloaded from https://onlinelibrary.wiley.com/doi/10.1111/nan.70104, Wiley Online Library on "
         rb"[29/10/2026]. See the Terms and Conditions \(https://onlinelibrary.wiley.com/terms-and)Tj (-conditions\) on Wiley Online "
         rb"Library for rules of use; OA articles are governed by the applicable Creative Commons License")


def text(s):
    return b"BT /F1 9 Tf 50 50 Td (" + s + b")Tj ET\n"


class StripStamp(unittest.TestCase):
    def run_on(self, content, form=None):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "a.pdf"
            pdf = pikepdf.new()
            page = pdf.add_blank_page()
            if form is not None:
                x = pdf.make_stream(form)
                x.Type, x.Subtype, x.BBox = pikepdf.Name.XObject, pikepdf.Name.Form, [0, 0, 600, 800]
                page.obj.Resources = pikepdf.Dictionary(XObject=pikepdf.Dictionary(Xi2=x))
            page.obj.Contents = pdf.make_stream(content)
            pdf.save(path)
            before = path.read_bytes()
            n = stamp.strip(path)
            with pikepdf.open(path) as out:
                xs = out.pages[0].resources.get("/XObject", {})
                got = out.pages[0].obj.Contents.read_bytes() + b"".join(x.read_bytes() for _, x in xs.items())
            self.assertEqual([p.name for p in Path(d).iterdir()], ["a.pdf"])
            if n == 0:
                self.assertEqual(path.read_bytes(), before)
            return n, got

    def test_deleted(self):
        for args in ((text(b"Body") + b"q /Xi2 Do Q", text(WILEY)), (text(b"Body") + text(WILEY),)):
            n, got = self.run_on(*args)
            self.assertEqual(n, 1)
            self.assertNotIn(b"Downloaded", got)
            self.assertTrue(b"(Body)" in got or b"<426f6479>" in got) # (a rewritten page has hexadecimal strings)

    def test_variants(self):
        by = WILEY.replace(b"nan.70104, ", b"nan.70104 by Nes, Example Central Office, ")
        for s in (by, WILEY.replace(b"13652990, 2026, 6", b"1546427x, 0"), WILEY.replace(b"2026, 6", b"2016, S2")):
            self.assertNotEqual(s, WILEY)
            self.assertEqual(self.run_on(text(b"Body") + text(s))[0], 1)

    def test_kept(self):
        for s in (b"Data were Downloaded from https://example.com/ in 2016", b"See: " + WILEY, WILEY + b" And more text"):
            n, got = self.run_on(text(s))
            self.assertEqual(n, 0)
            self.assertIn(b"Downloaded", got)


if __name__ == "__main__":
    unittest.main()
