#!/usr/bin/env python3
"""Tests of `pdf-metadata-checker.py`; the end-to-end test needs `exiftool`."""
import importlib.util
from pathlib import Path
import shutil, subprocess, tempfile, unittest

SCRIPT = Path(__file__).resolve().parent.parent / 'pdf-metadata-checker.py'
spec = importlib.util.spec_from_file_location('pdf_metadata_checker', SCRIPT)
checker = importlib.util.module_from_spec(spec); spec.loader.exec_module(checker)


def minimal_pdf():
    pdf = b'%PDF-1.4\n'; offsets = []  # 1 blank page, because `qpdf --check` 12 rejects a PDF with none
    for i, obj in enumerate((b'<</Type/Catalog/Pages 2 0 R>>', b'<</Type/Pages/Kids[3 0 R]/Count 1>>',
                             b'<</Type/Page/Parent 2 0 R/MediaBox[0 0 612 792]>>'), 1):
        offsets.append(len(pdf)); pdf += b'%d 0 obj\n%s\nendobj\n' % (i, obj)
    xref = len(pdf)
    return pdf + b'xref\n0 4\n0000000000 65535 f \n' + b''.join(b'%010d 00000 n \n' % o for o in offsets) + \
        b'trailer\n<</Size 4/Root 1 0 R>>\nstartxref\n%d\n%%%%EOF\n' % xref


def undersized_pdf():
    """A 1-page PDF whose last xref section declares '/Size 1', so that `exiftool` reuses the number of object 1 (the page's contents)."""
    contents = b'BT /F1 24 Tf 72 700 Td (The page text) Tj ET'
    pdf = b'%PDF-1.4\n'; offsets = []
    for i, obj in enumerate((b'<</Length %d>>stream\n%s\nendstream' % (len(contents), contents), b'<</Type/Catalog/Pages 3 0 R>>',
                             b'<</Type/Pages/Kids[4 0 R]/Count 1>>',
                             b'<</Type/Page/Parent 3 0 R/MediaBox[0 0 612 792]/Resources<</Font<</F1 5 0 R>>>>/Contents 1 0 R>>',
                             b'<</Type/Font/Subtype/Type1/BaseFont/Helvetica>>'), 1):
        offsets.append(len(pdf)); pdf += b'%d 0 obj\n%s\nendobj\n' % (i, obj)
    first = len(pdf)
    pdf += b'xref\n0 6\n0000000000 65535 f \n' + b''.join(b'%010d 00000 n \n' % o for o in offsets) + \
        b'trailer\n<</Size 6/Root 2 0 R>>\nstartxref\n%d\n%%%%EOF\n' % first
    second = len(pdf)
    return pdf + b'xref\n0 1\n0000000000 65535 f \ntrailer\n<</Size 1/Root 2 0 R/Prev %d>>\nstartxref\n%d\n%%%%EOF\n' % (first, second)


class PDFMetadataCheckerTest(unittest.TestCase):
    def test_unmojibake(self):
        for bad, good in [('childrenâ€™s', 'children’s'), ('EinÃ¶ther', 'Einöther'), ('Î³-tACS', 'γ-tACS')]:
            self.assertEqual(checker.unmojibake(bad), good)
        for text in ['Einöther', 'γ-tACS', 'children’s £5–10', 'Plain', '夏への扉', 'Café “Müller” 2×2']:
            self.assertEqual(checker.unmojibake(text), text)

    def test_junk(self):
        for junk in ['', 'Untitled', 'untitled-3', 'NONE', 'Microsoft Word - Document3', 'doi:10.1016/j.cub.2004.11.039', 'bb14x81s.qxd', 'PII: S0031']:
            self.assertTrue(checker.JUNK.fullmatch(junk), junk)
        for title in ['A Marker for the End of Adolescence', 'Nonesuch', 'Unknown Pleasures', 'Attention.', '夏への扉', '1984', 'Microsoft Research at 20']:
            self.assertFalse(checker.JUNK.fullmatch(title), title)

    @unittest.skipUnless(shutil.which('exiftool'), 'exiftool is not installed')
    def test_missing(self):
        with tempfile.TemporaryDirectory() as tmp:
            pdf = Path(tmp) / 'a.pdf'; pdf.write_bytes(minimal_pdf())
            tag = lambda *args: subprocess.run(['exiftool', '-q', '-overwrite_original', *args, str(pdf)], check=True)
            run = lambda *args: subprocess.run([SCRIPT, *args, pdf], capture_output=True, text=True)
            tag('-Title=Untitled', '-PDF:CreateDate=2004:12:01 00:00:00')
            self.assertEqual((run().returncode, run('--missing').returncode), (0, 1))
            self.assertIn('no usable Title, Author, Date', run('--missing').stdout)
            tag('-Title=A Title', '-Author=A. Einöther', '-XMP-dc:Date=2004-12')
            again = run('--fix', '--missing'); self.assertEqual((again.returncode, again.stdout), (0, ''))

    def test_damage_is_reported_only(self):
        self.assertEqual(checker.check({'Title': 'a\x92b', 'Keywords': 'a\x92b'}), ({}, ['Title']))

    @unittest.skipUnless(shutil.which('exiftool'), 'exiftool is not installed')
    def test_fix(self):
        with tempfile.TemporaryDirectory() as tmp:
            pdf = Path(tmp) / 'a.pdf'; pdf.write_bytes(minimal_pdf())
            subprocess.run(['exiftool', '-q', '-overwrite_original', '-Title=childrenâ€™s', '-Author=A. Einöther', str(pdf)], check=True)
            run = lambda *args: subprocess.run([SCRIPT, *args, pdf], capture_output=True, text=True)
            self.assertEqual(run().returncode, 1)
            self.assertEqual(run('--fix').returncode, 0)
            again = run(); self.assertEqual((again.returncode, again.stdout), (0, ''))
            self.assertEqual(next(checker.metadata([str(pdf)]))['Title'], 'children’s')

    @unittest.skipUnless(all(map(shutil.which, ('exiftool', 'qpdf', 'pdftk', 'pdftotext'))), 'needs exiftool, qpdf, pdftk & pdftotext')
    def test_undersized_xref_keeps_its_contents(self):
        with tempfile.TemporaryDirectory() as tmp:
            pdf = Path(tmp) / 'a.pdf'; pdf.write_bytes(undersized_pdf()); pdf.chmod(0o644)
            self.assertIn(b'The page text', checker.text(str(pdf)))
            # the hazard itself: a plain edit succeeds, yet destroys the page. (If this fails, `exiftool` was fixed & the rebuild is unneeded.)
            naive = Path(tmp) / 'naive.pdf'; shutil.copyfile(pdf, naive)
            subprocess.run(['exiftool', '-q', '-overwrite_original', '-Title=x', str(naive)], check=True)
            self.assertNotIn(b'The page text', checker.text(str(naive)))

            self.assertIsNone(checker.write_metadata(str(pdf), ['-Title=children’s']))
            self.assertIn(b'The page text', checker.text(str(pdf)))
            self.assertEqual(next(checker.metadata([str(pdf)]))['Title'], 'children’s')
            self.assertNotIn(b'pdftk', subprocess.run(['exiftool', '-Creator', '-CreateDate', '-Producer', str(pdf)], capture_output=True).stdout)
            self.assertEqual((checker.structure(str(pdf)), pdf.stat().st_mode & 0o777), (0, 0o644))
            self.assertEqual(sorted(p.name for p in Path(tmp).iterdir()), ['a.pdf', 'naive.pdf'])

    @unittest.skipUnless(all(map(shutil.which, ('exiftool', 'qpdf', 'pdftk', 'pdftotext'))), 'needs exiftool, qpdf, pdftk & pdftotext')
    def test_unrebuildable_pdf_is_untouched(self):
        with tempfile.TemporaryDirectory() as tmp:
            pdf = Path(tmp) / 'a.pdf'; pdf.write_bytes(b'%PDF-1.4\nnot really a PDF\n'); original = pdf.read_bytes()
            self.assertIn('could not rebuild', checker.write_metadata(str(pdf), ['-Title=x']))
            self.assertEqual(pdf.read_bytes(), original)


if __name__ == '__main__': unittest.main()
