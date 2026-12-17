#!/usr/bin/env python3
"""Tests of `pdf-metadata-checker.py`; the end-to-end test needs `exiftool`."""
import importlib.util
from pathlib import Path
import shutil, subprocess, tempfile, unittest

SCRIPT = Path(__file__).resolve().parent.parent / 'pdf-metadata-checker.py'
spec = importlib.util.spec_from_file_location('pdf_metadata_checker', SCRIPT)
checker = importlib.util.module_from_spec(spec); spec.loader.exec_module(checker)


def minimal_pdf():
    pdf = b'%PDF-1.4\n'; offsets = []
    for i, obj in enumerate((b'<</Type/Catalog/Pages 2 0 R>>', b'<</Type/Pages/Kids[]/Count 0>>'), 1):
        offsets.append(len(pdf)); pdf += b'%d 0 obj\n%s\nendobj\n' % (i, obj)
    xref = len(pdf)
    return pdf + b'xref\n0 3\n0000000000 65535 f \n' + b''.join(b'%010d 00000 n \n' % o for o in offsets) + \
        b'trailer\n<</Size 3/Root 1 0 R>>\nstartxref\n%d\n%%%%EOF\n' % xref


class PDFMetadataCheckerTest(unittest.TestCase):
    def test_unmojibake(self):
        for bad, good in [('childrenâ€™s', 'children’s'), ('EinÃ¶ther', 'Einöther'), ('Î³-tACS', 'γ-tACS')]:
            self.assertEqual(checker.unmojibake(bad), good)
        for text in ['Einöther', 'γ-tACS', 'children’s £5–10', 'Plain', '夏への扉', 'Café “Müller” 2×2']:
            self.assertEqual(checker.unmojibake(text), text)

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


if __name__ == '__main__': unittest.main()
