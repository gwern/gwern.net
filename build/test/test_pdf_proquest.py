"""Tests of `pdf-proquest.py`, on synthetic PDFs."""
import importlib.util
import os
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

BUILD = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SCRIPT = os.path.join(BUILD, 'pdf-proquest.py')
spec = importlib.util.spec_from_file_location('pdf_proquest', SCRIPT)
proquest = importlib.util.module_from_spec(spec)
spec.loader.exec_module(proquest)

UMI = ['UMI Number: 3366531', 'All rights reserved', 'INFORMATION TO ALL USERS',
       'The quality of this reproduction is dependent upon the quality of the copy submitted.']
BODY = ['Chapter 1. This is an ordinary page of a thesis, with enough words on it to count as a page of real text.']
STAMP = proquest.STAMP.replace('. ', '.  ')


def pdf(path, pages):
    """Write a PDF with these pages, each a list of lines, by hand: 1 text object per line, as ProQuest does."""
    objects = ['<</Type/Catalog/Pages 2 0 R>>', None, '<</Type/Font/Subtype/Type1/BaseFont/Helvetica>>']
    kids = []
    for lines in pages:
        code = ''.join(f'BT\n/F1 8 Tf\n1 0 0 1 40 {18 if line == STAMP else 700 - 20 * i} Tm\n({line})Tj\nET\n' for i, line in enumerate(lines))
        objects.append(f'<</Length {len(code)}>>\nstream\n{code}endstream')
        objects.append(f'<</Type/Page/Parent 2 0 R/MediaBox[0 0 600 800]/Resources<</Font<</F1 3 0 R>>>>/Contents {len(objects)} 0 R>>')
        kids.append(f'{len(objects)} 0 R')
    objects[1] = f"<</Type/Pages/Kids[{' '.join(kids)}]/Count {len(kids)}>>"
    out, offsets = '%PDF-1.4\n', []
    for i, body in enumerate(objects, 1):
        offsets.append(len(out))
        out += f'{i} 0 obj\n{body}\nendobj\n'
    table = ''.join(f'{offset:010} 00000 n \n' for offset in offsets)
    out += f'xref\n0 {len(objects) + 1}\n0000000000 65535 f \n{table}trailer\n<</Size {len(objects) + 1}/Root 1 0 R>>\nstartxref\n{len(out)}\n%%EOF\n'
    with open(path, 'w') as file:
        file.write(out)


class CoverTests(unittest.TestCase):
    def test_covers(self):
        for text in [' '.join(UMI), 'UMI N um ber: 3000150 Copyright 2001 by Santo UMI Microform 3000150',
                     'INFORMATION TO U SER S This manuscript has been reproduced from the microfilm master.',
                     '72-20,462 MOORE, Conrad Taylor MAN AND FIRE University Microfilms, A XEROX Company',
                     f'This dissertation has been microfilmed exactly as received {STAMP}']:
            self.assertTrue(proquest.is_cover(text), text)

    def test_not_covers(self):
        for text in ['', STAMP, BODY[0], 'I consent to University Microfilms copying it. ' + 'word ' * 150,
                     'All rights reserved. Copyright by the author', ' '.join(UMI) + ' word' * 500]:
            self.assertFalse(proquest.is_cover(text), text)


class FileTests(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.path = os.path.join(folder.name, 'thesis.pdf')

    def script(self, *options):
        done = subprocess.run([sys.executable, SCRIPT, *options, self.path], capture_output=True, text=True)
        return done.returncode, done.stdout

    def test_cover_after_the_title_page(self):
        pdf(self.path, [['A Thesis'], UMI, BODY])
        subprocess.run(['exiftool', '-q', '-overwrite_original', '-Title=A Thesis', '-XMP-pdf:Keywords=Berkeley, California', '-PDF:Keywords=Berkeley, California', self.path], check=True)
        metadata = lambda: subprocess.run(['exiftool', '-G1', '-PDF:Title', '-PDF:Keywords', '-XMP:all', self.path], capture_output=True, text=True).stdout
        before = metadata()
        self.assertIn('Berkeley, California', before)
        code, out = self.script()
        self.assertEqual(code, 1)
        self.assertIn('cover page 2', out)
        self.assertEqual(len(proquest.pages(self.path)), 3)  # only reported
        code, out = self.script('--fix')
        self.assertEqual(code, 0, out)
        self.assertIn('removed cover page 2', out)
        self.assertEqual([page.split()[0] for page in proquest.pages(self.path)], ['A', 'Chapter'])
        self.assertEqual(metadata(), before)
        self.assertEqual(self.script(), (0, ''))

    def test_clean_file_is_untouched(self):
        pdf(self.path, [['A Thesis'], BODY])
        with open(self.path, 'rb') as file:
            before = file.read()
        self.assertEqual(self.script('--fix'), (0, ''))
        with open(self.path, 'rb') as file:
            self.assertEqual(file.read(), before)

    def test_only_a_cover(self):
        pdf(self.path, [UMI])
        code, out = self.script('--fix')
        self.assertEqual(code, 1)
        self.assertIn('nothing would be left', out)

    def test_stamp(self):
        pdf(self.path, [[STAMP], [STAMP]])
        self.assertTrue(proquest.stamped_scan(self.path))
        self.assertEqual(proquest.unstamp(self.path, self.path + '.new'), 2)
        self.assertEqual(''.join(proquest.pages(self.path + '.new')).strip(), '')
        pdf(self.path, [[STAMP, *BODY], [STAMP, *BODY]])
        self.assertFalse(proquest.stamped_scan(self.path))  # already has text

    def test_changed_pages_are_refused(self):
        pdf(self.path, [['A Thesis'], UMI, BODY])
        renders = iter([1, 2])
        with mock.patch.object(proquest, 'render', lambda *_: next(renders)):
            self.assertEqual(proquest.repair(self.path), ([], 'the edit would change page 1; left unchanged'))
        self.assertEqual(len(proquest.pages(self.path)), 3)


if __name__ == '__main__':
    unittest.main()
