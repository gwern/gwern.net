#!/usr/bin/env python3
"""The table of scripts in build/README.md is complete & current, & script-index.py reads each kind of header. CC0."""
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

BUILD = Path(__file__).resolve().parents[1]


def index(*arguments):
    return subprocess.run([sys.executable, '-B', BUILD / 'script-index.py', *arguments], capture_output=True, text=True)


class ScriptIndexTest(unittest.TestCase):
    def test_current(self):
        p = index('--check')
        self.assertEqual((p.returncode, p.stderr), (0, ''), 'run build/script-index.py')

    def test_headers(self):
        with tempfile.TemporaryDirectory() as temp:
            temp = Path(temp)
            (temp / 'README.md').write_text('before\n<!-- script-index -->\nold\n<!-- /script-index -->\nafter\n')
            for name, text in {'a.py': '#!/usr/bin/env python3\n# -*- coding: utf-8 -*-\n"""a.py: first\nsentence, eg. this. Second."""\nimport os\n',
                               'b.sh': '#!/bin/bash\n\nset -e\n# Author: X\n# b.sh: do several | things\n# Usage: b.sh\n'}.items():
                (temp / name).write_text(text)
            self.assertEqual(index(temp, temp / 'README.md').returncode, 0)
            self.assertEqual((temp / 'README.md').read_text(), 'before\n<!-- script-index -->\n| Script | What it does |\n|---|---|\n'
                             '| `a.py` | First sentence, eg. this |\n| `b.sh` | Do several \\| things |\n<!-- /script-index -->\nafter\n')
            self.assertEqual(index('--check', temp, temp / 'README.md').returncode, 0)
            (temp / 'c.py').write_text('import os\n')
            p = index('--check', temp, temp / 'README.md')
            self.assertEqual(p.returncode, 1)
            self.assertIn('c.py: no description', p.stderr)
            self.assertIn('out of date', p.stderr)


if __name__ == '__main__':
    unittest.main()
