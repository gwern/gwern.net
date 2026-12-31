"""Tests for deskew-pdf.py: straighten only tilted scans, without touching their images."""
import importlib.util
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

import pikepdf
from PIL import Image, ImageDraw

BUILD = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location("deskew", BUILD / "deskew-pdf.py")
deskew = importlib.util.module_from_spec(spec)
spec.loader.exec_module(deskew)


def scan(degrees=0.0, picture=False):
    """A page of 'text': rows of dark blocks of varying width, turned counterclockwise."""
    image = Image.new("L", (1240, 1754), 255)
    draw = ImageDraw.Draw(image)
    if picture:
        draw.polygon([(200, 300), (1000, 500), (900, 1500), (300, 1200)], fill=0)
    else:
        for row, y in enumerate(range(150, 1600, 36)):
            x = 130
            while x < 1080:
                width = 20 + (x * 7 + row * 31) % 60
                draw.rectangle([x, y, x + width, y + 14], fill=0)
                x += width + 14
    return image.rotate(degrees, resample=Image.BICUBIC, fillcolor=255).point(lambda v: 255 if v > 127 else 0)


class Deskew(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.path = Path(work.name) / "a.pdf"

    def make(self, *images, extra=b"", rotate=0, link=False):
        pdf = pikepdf.new()
        for image in images:
            page = pdf.add_blank_page(page_size=(595, 842))
            stream = pdf.make_stream(image.tobytes(), Type=pikepdf.Name.XObject, Subtype=pikepdf.Name.Image, Width=image.width,
                                     Height=image.height, ColorSpace=pikepdf.Name.DeviceGray, BitsPerComponent=8)
            font = pikepdf.Dictionary(Type=pikepdf.Name.Font, Subtype=pikepdf.Name.Type1, BaseFont=pikepdf.Name.Helvetica)
            page.obj.Resources = pikepdf.Dictionary(XObject=pikepdf.Dictionary(Im0=stream), Font=pikepdf.Dictionary(F1=font))
            page.obj.Contents = pdf.make_stream(b"q 595 0 0 842 0 0 cm /Im0 Do Q BT 3 Tr /F1 9 Tf 60 700 Td (hidden) Tj ET " + extra)
            page.obj.Rotate = rotate
            if link:
                page.obj.Annots = pikepdf.Array([pikepdf.Dictionary(Type=pikepdf.Name.Annot, Subtype=pikepdf.Name.Link, Rect=[60, 60, 100, 70])])
        pdf.docinfo["/Title"] = "Kept"
        pdf.save(self.path)
        return self.path.read_bytes()

    def untouched(self, before):
        self.assertEqual(deskew.process(self.path), {})
        self.assertEqual(self.path.read_bytes(), before)

    def test_straightens(self):
        for degrees in (1.2, -0.6):
            with self.subTest(degrees=degrees):
                self.make(scan(degrees), scan(), link=True)
                self.path.chmod(0o604)
                images = [scan(degrees).tobytes(), scan().tobytes()]
                self.assertEqual(list(deskew.process(self.path, check=True)), [1])
                found = deskew.process(self.path)
                self.assertEqual(list(found), [1])
                self.assertAlmostEqual(found[1], -degrees, delta=0.1)
                self.assertEqual(deskew.process(self.path), {})  # done: running it again changes nothing
                with pikepdf.open(self.path) as pdf:
                    self.assertEqual([p.resources.XObject.Im0.read_bytes() for p in pdf.pages], images)  # lossless
                    self.assertEqual(str(pdf.docinfo["/Title"]), "Kept")
                    self.assertNotEqual(float(pdf.pages[0].Annots[0].Rect[1]), 60)
                    self.assertEqual(float(pdf.pages[1].Annots[0].Rect[1]), 60)
                self.assertEqual(self.path.stat().st_mode & 0o777, 0o604)
                self.assertEqual(os.listdir(self.path.parent), ["a.pdf"])
                self.assertIn("hidden", subprocess.run(["pdftotext", self.path, "-"], capture_output=True, text=True, check=True).stdout)

    def test_page_rotation(self):
        self.make(scan(1).rotate(90, expand=True), rotate=90)  # stored sideways
        self.assertEqual(list(deskew.process(self.path)), [1])
        self.assertEqual(deskew.process(self.path), {})

    def test_grows_page_rather_than_cut_ink(self):
        image = scan(1.5)
        ImageDraw.Draw(image).rectangle([120, 2, 180, 12], fill=0)  # a page number in the corner which will move up
        self.make(image)
        deskew.process(self.path)
        with pikepdf.open(self.path) as pdf:
            self.assertGreater(float(pdf.pages[0].mediabox[3]), 842)

    def test_leaves_alone(self):
        for name, before in [("straight", lambda: self.make(scan())), ("harmless", lambda: self.make(scan(0.1))),
                             ("picture", lambda: self.make(scan(picture=True))), ("blank", lambda: self.make(Image.new("L", (600, 800), 255))),
                             ("born digital", lambda: self.make(scan(1), extra=b"BT 0 Tr /F1 9 Tf 60 60 Td (visible) Tj ET")),
                             ("unbalanced", lambda: self.make(scan(1), extra=b"Q"))]:
            with self.subTest(name):
                self.untouched(before())

    def test_signed(self):
        self.make(scan(1))
        with pikepdf.open(self.path, allow_overwriting_input=True) as pdf:
            pdf.Root.AcroForm = pikepdf.Dictionary(Fields=[pikepdf.Dictionary(FT=pikepdf.Name.Sig, V=pikepdf.Dictionary())])
            pdf.save(self.path)
        self.untouched(self.path.read_bytes())


if __name__ == "__main__":
    unittest.main()
