#!/usr/bin/env python3
"""Exercise the compress* safety gates on generated files with stand-in encoders: what must never be replaced. CC0."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

import pikepdf
from PIL import Image

BUILD = Path(__file__).resolve().parents[1]


class CompressTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.tools = self.root / "bin"
        self.tools.mkdir()
        self.env = dict(os.environ, PATH=str(self.tools) + os.pathsep + os.environ["PATH"], HOME=temp.name, TMPDIR=temp.name)
        noise = Image.effect_noise((64, 64), 60)
        noise.convert("RGB").save(self.root / "big.png")
        Image.new("RGB", (64, 64), "red").save(self.root / "small.png")
        Image.new("RGB", (32, 32), "red").save(self.root / "resized.png")
        # stand-ins: 'compress' by substituting `$CANDIDATE`, after optionally editing the original as a concurrent user would
        self.stub("pngnq", 'echo run >> "$HOME/log"; if [[ -n ${EDIT:-} ]]; then printf x >> "$EDIT"; fi; cp -- "$CANDIDATE" "${3%.png}-nq8.png"')
        self.stub("optipng", "exit 0")

    def stub(self, name, body):
        tool = self.tools / name
        tool.write_text("#!/bin/bash\nset -eu\n" + body + "\n")
        tool.chmod(0o700)

    def run_tool(self, name, *args, status=0, **env):
        p = subprocess.run([BUILD / name, *args], cwd=self.root, env=dict(self.env, **env), capture_output=True, text=True, timeout=60)
        self.assertEqual(p.returncode, status, p)
        self.assertNotIn("Traceback", p.stderr)
        return p.stdout + p.stderr

    def runs(self):
        log = self.root / "log"
        return len(log.read_text().splitlines()) if log.exists() else 0

    def test_replacement(self):
        png = self.root / "big.png"
        png.chmod(0o640)
        self.run_tool("compressPNG", png, CANDIDATE=str(self.root / "small.png"))
        self.assertEqual(png.read_bytes(), (self.root / "small.png").read_bytes())
        self.assertEqual(png.stat().st_mode & 0o777, 0o640)  # not the temporary file's 0600
        self.assertEqual(sorted(p.name for p in self.root.iterdir()), ["big.png", "bin", "log", "resized.png", "small.png"])

    def test_concurrent_edit(self):
        # A file changed while it was being compressed is the user's newer version: never overwrite it.
        png = self.root / "big.png"
        original = png.read_bytes()
        self.run_tool("compressPNG", png, CANDIDATE=str(self.root / "small.png"), EDIT=str(png), status=1)
        self.assertEqual(png.read_bytes(), original + b"x")

    def test_changed_dimensions(self):
        png = self.root / "big.png"
        original = png.read_bytes()
        output = self.run_tool("compressPNG", png, CANDIDATE=str(self.root / "resized.png"), status=1)
        self.assertIn("changed its dimensions", output)
        self.assertEqual(png.read_bytes(), original)

    def test_animated_png(self):
        png = self.root / "animated.png"
        frames = [Image.effect_noise((64, 64), 60).convert("RGB") for _ in range(3)]
        frames[0].save(png, save_all=True, append_images=frames[1:])
        original = png.read_bytes()
        output = self.run_tool("compressPNG", png, CANDIDATE=str(self.root / "small.png"))
        self.assertIn("animated PNG", output)
        self.assertEqual((png.read_bytes(), self.runs()), (original, 0))

    def test_jpeg_trailer(self):
        self.stub("jpegtran", 'echo run >> "$HOME/log"; cp -- "$7" "$6"')
        self.stub("mogrify", 'cp -- "$CANDIDATE" "$3"')
        self.stub("exiftool", "exit 2")
        image = Image.effect_noise((64, 64), 60).convert("RGB")
        image.save(self.root / "candidate.jpeg.data", format="JPEG", quality=5)
        jpg = self.root / "motion.jpg"
        image.save(jpg, quality=95)
        plain = jpg.read_bytes()
        jpg.write_bytes(plain + b"\0\0\0\x18ftypmp42" + b"video" * 100)  # a Motion Photo: an MP4 appended to the JPEG
        output = self.run_tool("compressJPG", jpg, CANDIDATE=str(self.root / "candidate.jpeg.data"))
        self.assertIn("data after the end of the image", output)
        self.assertEqual((jpg.read_bytes()[:len(plain)], len(jpg.read_bytes()), self.runs()), (plain, len(plain) + 512, 0))
        jpg.write_bytes(plain + b"\0\0\n")  # harmless padding is not a payload
        self.run_tool("compressJPG", jpg, CANDIDATE=str(self.root / "candidate.jpeg.data"))
        self.assertEqual((jpg.read_bytes(), self.runs()), ((self.root / "candidate.jpeg.data").read_bytes(), 1))
        # Some other 2nd picture (eg. a stereo pair): a JPEG indexed by an MPF segment, which Pillow reports as format `MPO` rather than `JPEG`.
        image.save(jpg, format="MPO", save_all=True, append_images=[Image.new("L", (16, 16))])
        original = jpg.read_bytes()
        with Image.open(jpg) as multiple:
            self.assertEqual(multiple.format, "MPO")
        output = self.run_tool("compressJPG", jpg, CANDIDATE=str(self.root / "candidate.jpeg.data"))
        self.assertIn("multiple pictures (MPF)", output)
        self.assertEqual((jpg.read_bytes(), self.runs()), (original, 1))

    def test_gain_map(self):
        # An 'Ultra HDR' photo: the primary image is compressed; its metadata & the gain map after it are kept, & found.
        self.stub("jpegtran", 'echo run >> "$HOME/log"; cp -- "$7" "$6"')
        self.stub("mogrify", 'cp -- "$CANDIDATE" "$3"')
        self.stub("exiftool", "exit 2")
        small = self.root / "candidate.jpeg.data"
        image = Image.effect_noise((64, 64), 60).convert("RGB")
        image.save(small, format="JPEG", quality=5)
        gain = Image.effect_noise((16, 16), 60)
        gain.info["comment"] = b"http://ns.adobe.com/hdr-gain-map/1.0/"
        exif = Image.Exif()
        exif[0x0110] = "Pixel"
        jpg = self.root / "hdr.jpg"
        image.save(jpg, format="MPO", save_all=True, append_images=[gain], quality=95, exif=exif, icc_profile=b"profile" * 20)
        data = jpg.read_bytes()
        extra = data[data.rindex(b"\xff\xd8\xff"):]
        signature = b"\xff\xeb\x00\x10JP c2pa manife"
        original = data[:2] + signature + data[2:]  # as Pixels do, leaving the primary image's recorded size out of date
        # Anything beyond the gain map (eg. a Motion Photo's video), or an index pointing elsewhere: left alone.
        for unknown in (original + b"\0\0\0\x18ftypmp42", original[:-len(extra)] + b"\0" + extra, original[:-40]):
            jpg.write_bytes(unknown)
            self.assertIn("leaving it alone", self.run_tool("compressJPG", jpg, CANDIDATE=str(small)))
            self.assertEqual((jpg.read_bytes(), self.runs()), (unknown, 0))
        jpg.write_bytes(original)
        self.run_tool("compressJPG", jpg, CANDIDATE=str(small))
        result = jpg.read_bytes()
        self.assertLess(len(result), len(original))
        self.assertTrue(result.endswith(b"\xff\xd9" + extra))
        self.assertNotIn(b"c2pa", result)
        with Image.open(jpg) as new, Image.open(small) as expected:
            self.assertEqual((new.format, new.n_frames, new.getexif()[0x0110], new.info["icc_profile"]),
                             ("MPO", 2, "Pixel", b"profile" * 20))
            self.assertEqual(new.convert("RGB").tobytes(), expected.convert("RGB").tobytes())
            sizes = [(entry["Size"], entry["DataOffset"]) for entry in new.mpinfo[0xB002]]
            start = len(result) - len(extra)
            self.assertEqual(sizes, [(start, 0), (len(extra), start - (result.index(b"MPF\0") + 4))])
        self.run_tool("compressJPG", jpg, CANDIDATE=str(small))  # no further savings
        self.assertEqual((jpg.read_bytes(), self.runs()), (result, 2))

    def test_batches(self):
        self.assertEqual(self.run_tool("compressPNG", "--skip-invalid"), "")  # an empty listing is not 'the current directory'
        (self.root / "text.png").write_text("not an image")
        original = (self.root / "big.png").read_bytes()
        self.run_tool("compressPNG", "big.png", "text.png", CANDIDATE=str(self.root / "small.png"), status=1)
        self.assertEqual(((self.root / "big.png").read_bytes(), self.runs()), (original, 0))  # explicit arguments: all or nothing
        self.run_tool("compressPNG", "--skip-invalid", "big.png", "text.png", "missing.png", CANDIDATE=str(self.root / "small.png"))
        self.assertEqual((self.root / "big.png").read_bytes(), (self.root / "small.png").read_bytes())

    def test_pdf_links(self):
        # A smaller file with pixel-identical pages can have no working links.
        source, candidate = self.root / "links.pdf", self.root / "out.pdf"
        with pikepdf.new() as doc:
            first, last = doc.add_blank_page(), doc.add_blank_page()
            tree = pikepdf.NameTree.new(doc)
            tree["end"] = pikepdf.Array([last.obj, pikepdf.Name.Fit])
            doc.Root.Names = pikepdf.Dictionary(Dests=tree.obj)
            links = first.obj.Annots = pikepdf.Array()
            for y in (80, 120):
                action = pikepdf.Dictionary(S=pikepdf.Name.URI, URI="https://example.org/#a")
                links.append(pikepdf.Dictionary(Subtype=pikepdf.Name.Link, Rect=[10, y, 90, y + 20], A=action))
            links.append(pikepdf.Dictionary(Subtype=pikepdf.Name.Link, Rect=[10, 200, 90, 220], F=8,
                                           Dest=[last.obj, pikepdf.Name.XYZ, 0, 100, None]))
            links.append(pikepdf.Dictionary(Subtype=pikepdf.Name.Link, Rect=[10, 240, 90, 260], F=4,
                                           A=pikepdf.Dictionary(S=pikepdf.Name.GoTo, D="end")))
            for link in links:
                link.Border = [0, 0, 0]
            doc.Root.Padding = doc.make_stream(os.urandom(25000))
            doc.save(source, object_stream_mode=pikepdf.ObjectStreamMode.generate)
        before = source.read_bytes()
        self.stub("ocrmypdf", 'echo "$*" > options; cp "${@: -2:1}" input.pdf; cp out.pdf "${@: -1}"')
        self.stub("exiftool", "exit 0")
        self.stub("pdftotext", 'printf "%0600d" 0')
        for change in ("deleted", "uri", "swapped", "page", "position", "named", "malformed", "intact"):
            with self.subTest(change=change):
                source.write_bytes(before)
                with pikepdf.open(source) as doc:
                    doc.Root.Padding = doc.make_stream(os.urandom(5000))
                    links = doc.pages[0].Annots
                    if change == "deleted":
                        del links[0]
                    elif change == "uri":
                        links[0].A.URI = "https://example.org/#b"
                    elif change == "swapped":
                        links[0].Rect, links[2].Rect = links[2].Rect, links[0].Rect
                    elif change == "page":
                        links[2].Dest[0] = doc.pages[0].obj
                    elif change == "position":
                        links[2].Dest[3] = 40
                    elif change == "malformed":
                        del links[0].A["/URI"]
                    elif change == "named":
                        pikepdf.NameTree(doc.Root.Names.Dests)["end"] = pikepdf.Array([doc.pages[0].obj, pikepdf.Name.Fit])
                    else:
                        # Harmless reordering, renumbered objects and sub-pixel rounding by pdfwrite.
                        links[0].Rect[0] = 10.0004
                        doc.pages[0].Annots = pikepdf.Array(reversed(list(links)))
                    doc.save(candidate)
                if change == "intact":
                    self.run_tool("compressPDF", source)
                    self.assertEqual(source.read_bytes(), candidate.read_bytes())
                else:
                    output = self.run_tool("compressPDF", source, status=1)
                    self.assertIn("PDF link", output)
                    self.assertEqual(source.read_bytes(), before)
        self.assertNotIn("--output-type pdf ", (self.root / "options").read_text())
        with pikepdf.open(self.root / "input.pdf") as doc:
            self.assertEqual([link.get("/F") for link in doc.pages[0].Annots], [4, 4, 12, 4])

    def test_hidden_link(self):
        # A deliberately hidden link must never be made printable or visible.
        source = self.root / "hidden.pdf"
        with pikepdf.new() as doc:
            page = doc.add_blank_page()
            page.obj.Annots = [pikepdf.Dictionary(Subtype=pikepdf.Name.Link, Rect=[1, 2, 3, 4], F=2,
                                                  Dest=[page.obj, pikepdf.Name.Fit])]
            doc.docinfo["/Subject"] = "x" * 5000
            doc.save(source)
        before = source.read_bytes()
        self.stub("pdftotext", 'printf "%0600d" 0')
        self.stub("ocrmypdf", 'echo "$*" > options; cp "${@: -2:1}" "${@: -1}"')
        self.run_tool("compressPDF", source)
        self.assertIn("--output-type pdf ", (self.root / "options").read_text())
        self.assertEqual(source.read_bytes(), before)

    def test_pdf(self):
        self.stub("pdfsig", "exit 0")
        self.stub("pdfinfo", "echo 'Pages:          2'")
        self.stub("ocrmypdf", 'cp small.pdf "${@: -1}"')
        self.stub("exiftool", '[[ ! -e "$HOME/broken" ]]')
        pdf = self.root / "Scan.PDF"
        candidate = self.root / "small.pdf"
        with pikepdf.new() as doc:
            doc.add_blank_page()
            doc.add_blank_page()
            doc.docinfo["/Subject"] = "x" * 5000
            doc.save(candidate)
            doc.docinfo["/Subject"] = "x" * 20000
            doc.save(pdf)
        pdf.chmod(0o604)
        original = pdf.read_bytes()
        (self.root / "broken").touch()
        # Without its metadata (title, author…) the compressed PDF is not a replacement.
        output = self.run_tool("compressPDF", pdf, status=1)
        self.assertIn("exiftool failed", output)
        normalized = self.root / "Scan.pdf"
        self.assertEqual(normalized.read_bytes(), original)
        (self.root / "broken").unlink()
        self.run_tool("compressPDF", normalized)
        self.assertEqual((normalized.stat().st_size, normalized.stat().st_mode & 0o777), (candidate.stat().st_size, 0o604))
        # A smaller version whose text layer has lost letters (eg. broken ligatures) is not a replacement either.
        damaged = self.root / "damaged.pdf"
        damaged.write_bytes(original)
        self.stub("pdftotext", 'if [[ ${1##*/} == candidate.pdf ]]; then echo "the efÏcacy was afÏrmed"; else echo "the efﬁcacy was affirmed"; fi')
        self.assertIn("lost 4 letters", self.run_tool("compressPDF", damaged))
        self.assertEqual(damaged.read_bytes(), original)
        (self.tools / "pdftotext").unlink()
        signed = self.root / "signed.pdf"
        signed.write_bytes(original + b"/ByteRange [0 1 2 3]")
        self.assertIn("digitally-signed", self.run_tool("compressPDF", signed, self.root / "missing.pdf", status=1))
        self.assertEqual(signed.read_bytes(), original + b"/ByteRange [0 1 2 3]")


class UsageRights(unittest.TestCase):
    """`strip_usage_rights` only touches a PDF with a `/ByteRange` which is not a real signature, & never raises."""
    def test_leaves_other_files_alone(self):
        import sys
        sys.path.insert(0, str(Path(__file__).resolve().parent.parent))
        import compress
        with tempfile.TemporaryDirectory() as work:
            plain, fake = Path(work) / "plain.pdf", Path(work) / "fake.pdf"
            plain.write_bytes(b"%PDF-1.4 no signature here\n")
            fake.write_bytes(b"%PDF-1.4\n<< /Perms << /UR3 5 0 R >> /ByteRange [0 1 2 3] >>\n")  # not parseable by qpdf
            for path in (plain, fake):
                content = path.read_bytes()
                self.assertFalse(compress.strip_usage_rights(path))
                self.assertEqual(path.read_bytes(), content)


if __name__ == "__main__":
    unittest.main()
