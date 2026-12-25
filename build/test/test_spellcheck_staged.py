#!/usr/bin/env python3
# test_spellcheck_staged.py: GTX field selection & typo filters of `spellcheck-staged.py`.
# Author: gwern+Claude, 2026-12-24
import collections, importlib.util, pathlib, shutil, unittest

spec = importlib.util.spec_from_file_location('spellcheck_staged', pathlib.Path(__file__).parent.parent / 'spellcheck-staged.py')
sc = importlib.util.module_from_spec(spec)
spec.loader.exec_module(sc)

GTX = """---
/doc/rndomized.pdf
A mlticenter Trial
Jane Phelphs
2020
2021
[("note","seperate")]
statistics

<p>The GPipeuses n<sub>effective</sub> <a href="/doc/recieve">model</a>.</p>
---
/doc/statistics/index
Generated definately"""

class SpellcheckGTX(unittest.TestCase):
    def test_fields(self):
        words = {w for _, _, l in sc.gtx_prose(GTX.split('\n')) for w in sc.gtx_words(l)}
        self.assertLessEqual({'mlticenter', 'GPipeuses', 'model'}, words)
        self.assertFalse({'rndomized', 'Phelphs', 'seperate', 'recieve', 'effective', 'definately'} & words)

    @unittest.skipUnless(shutil.which('aspell'), 'needs aspell')
    def test_filters(self):
        sc.word_freq = lambda: collections.Counter()
        typos = ['mlticenter', 'Hyteresis', 'MovementsImplications', 'efficientlyuses']
        fine = ['multicenter', 'tabac', 'Hysteresis']
        self.assertEqual(set(typos), set(sc.gtx_typos({w: 'x' for w in typos + fine}, ' '.join(typos + fine))))

if __name__ == '__main__': unittest.main()
