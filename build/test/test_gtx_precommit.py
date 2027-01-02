#!/usr/bin/env python3
"""gtx-precommit.py: a reference-ID conflict or logged error refuses a commit of a GTX file, but is not checked for other commits; quotation marks are checked as staged."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

HOOK = Path(__file__).resolve().parents[1] / 'gtx-precommit.py'
# stands in for the real `checkMetadata`: logs its arguments, & fails like the real one if the file 'conflict' exists
STUB = '''#!/bin/sh
echo "checkMetadata $*" >> calls
if [ "$1" = --reference-ids ] && [ -e conflict ]; then echo "Conflicting reference ID lee-et-al-2026"; exit 1; fi
[ $# != 0 ] || [ ! -e logged ] || cat logged >&2
'''


class PrecommitTest(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        for path, text in {'bin/checkMetadata': STUB, 'bin/lintGTX': '#!/bin/sh\n[ ! -e amount ] || { echo "malformed amount"; exit 1; }\n', 'metadata/half.gtx': 'x\n', 'notes.txt': 'x\n',
                           'static/build/gtx-quote-checker.py': '', 'static/build/pdf_fragments.py': ''}.items():
            (self.root / path).parent.mkdir(parents=True, exist_ok=True)
            (self.root / path).write_text(text)
        for tool in ['checkMetadata', 'lintGTX']:
            (self.root / 'bin' / tool).chmod(0o755)
        self.env = {k: v for k, v in os.environ.items() if not k.startswith('GIT_') and k != 'GTX_OK'}
        self.env['PATH'] = f"{self.root / 'bin'}:{self.env['PATH']}"
        subprocess.run(['git', 'init', '-q'], cwd=self.root, env=self.env, check=True)

    def hook(self, staged, **env):
        subprocess.run(['git', 'add', staged], cwd=self.root, env=self.env, check=True)
        return subprocess.run(['python3', '-B', str(HOOK)], cwd=self.root, env=self.env | env, capture_output=True, text=True)

    def calls(self):
        log = self.root / 'calls'
        return log.read_text().splitlines() if log.exists() else []

    def test_clean(self):
        result = self.hook('metadata/half.gtx')
        self.assertEqual((result.returncode, result.stderr), (0, ''))
        self.assertIn('checkMetadata --reference-ids', self.calls())

    def test_conflict(self):
        (self.root / 'conflict').touch()
        result = self.hook('metadata/half.gtx')
        self.assertEqual(result.returncode, 1)
        self.assertIn('Conflicting reference ID lee-et-al-2026', result.stderr)
        self.assertIn('failed: reference IDs & page anchors.', result.stderr)

    def test_lint(self):
        (self.root / 'amount').touch()
        result = self.hook('metadata/half.gtx')
        self.assertEqual(result.returncode, 1)
        self.assertIn('malformed amount', result.stderr)
        self.assertIn('failed: lintGTX.', result.stderr)

    def test_logged_errors(self):
        warning = '📚 \033[33mWarning (A.b:511): single-word author:\033[0m\n  "/doc/odd.pdf"\n'
        (self.root / 'logged').write_text(warning)
        self.assertEqual(self.hook('metadata/half.gtx').returncode, 0)
        (self.root / 'logged').write_text('💔 \033[41;97mError (A.b:475): unbalanced brackets:\033[0m\n  "/doc/bad.pdf"\n' + warning * 20)
        result = self.hook('metadata/half.gtx')
        self.assertEqual(result.returncode, 1)
        self.assertIn('/doc/bad.pdf', result.stderr)
        self.assertNotIn('/doc/odd.pdf', result.stderr)
        self.assertIn('GTX_OK=1', result.stderr)

    def test_quotes_as_staged(self):
        # stands in for the real checker: prints the files which contain 'bad'
        (self.root / 'static/build/gtx-quote-checker.py').write_text(
            'import sys\nfor p in sys.argv[1:]:\n    if "bad" in open(p).read(): print(p + ": unbalanced")\n')
        gtx = self.root / 'metadata/half.gtx'
        def staged_then_edited(staged, edited):
            gtx.write_text(staged)
            subprocess.run(['git', 'add', 'metadata/half.gtx'], cwd=self.root, env=self.env, check=True)
            gtx.write_text(edited)
            return subprocess.run(['python3', '-B', str(HOOK)], cwd=self.root, env=self.env, capture_output=True, text=True)
        result = staged_then_edited('bad\n', 'good\n')
        self.assertEqual(result.returncode, 1)
        self.assertIn('metadata/half.gtx: unbalanced', result.stderr)
        self.assertEqual(staged_then_edited('good\n', 'bad\n').returncode, 0)

    def test_not_checked(self):
        (self.root / 'conflict').touch()
        self.assertEqual(self.hook('notes.txt').returncode, 0)
        self.assertEqual(self.hook('metadata/half.gtx', GTX_OK='1').returncode, 0)
        self.assertEqual(self.calls(), [])


if __name__ == '__main__':
    unittest.main()
