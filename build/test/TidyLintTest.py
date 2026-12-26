#!/usr/bin/env python3
"""Exercise sync.sh's actual Tidy options without running or sourcing the build.

Run: python3 build/test/TidyLintTest.py
Set TIDY_BIN to use a Tidy executable outside PATH.
"""

import io
import os
from pathlib import Path
import re
import shlex
import subprocess
import sys
import tempfile
import unittest


class TidyLintTest(unittest.TestCase):
    def test_quote_errors_survive_the_production_filter(self):
        sync = (Path(__file__).resolve().parents[1] / "sync.sh").read_text()
        invocation = re.search(r'xargs [^\n]*? tidy [\s\S]*?\|\s*\\\n\s*gfv ([\s\S]*?)\| \\\n', sync)
        self.assertIsNotNone(invocation, "Cannot locate sync.sh's Tidy filter")
        options = shlex.split(invocation.group(1).replace('\\\n', ''))
        diagnostics = ('line 1 column 10 - Error: missing quote mark for attribute value\n'
                       'line 2 column 20 - Warning: <img> attribute with missing trailing quote mark\n'
                       'line 3 column 30 - Warning: discarding unexpected </span>\n')
        result = subprocess.run(['grep', '--fixed-strings', '--invert-match', *options],
                                input=diagnostics, capture_output=True, text=True)
        self.assertEqual(result.returncode, 0)
        self.assertEqual(result.stdout, diagnostics)

    def test_cleanup_noise_and_structural_errors(self):
        sync = (Path(__file__).resolve().parents[1] / "sync.sh").read_text()
        invocation = re.search(r'xargs [^\n]*? (tidy -[^\n]+?) 2>&1', sync)
        self.assertIsNotNone(invocation, "Cannot locate sync.sh's Tidy command")
        command = shlex.split(invocation.group(1))
        command[0] = os.environ.get("TIDY_BIN", command[0])
        fixture = '''<!doctype html>
<html lang="en"><head><title>Tidy regression</title></head><body>
<span class="mjx-line" style="border-bottom: 1px solid"></span>
<span class="mjx-vsize" style="height: 1em"></span>
<span class="reader-mode-disable-when-here"></span>
<a href="#one-ℝ-to-rule-them-all">Unicode fragment</a>
<a href="https://en.wikipedia.org/wiki/Jürgen_Schmidhuber">Unicode path</a>
<a href="bad url">Illegal URI space</a>
<a id="duplicate">First</a><a id="duplicate">Second</a>
</figure><p><b>Unclosed bold</p>
</body></html>'''
        with tempfile.TemporaryDirectory() as temporary:
            path = Path(temporary) / "fixture.html"
            path.write_text(fixture)
            result = subprocess.run(command + [str(path)], capture_output=True, text=True)
        self.assertNotIn("trimming empty", result.stderr)
        self.assertNotIn("escaping malformed URI", result.stderr)
        for diagnostic in ["illegal characters found in URI", 'anchor "duplicate" already defined',
                           "discarding unexpected </figure>", "missing </b> before </p>"]:
            self.assertIn(diagnostic, result.stderr)

    def test_whole_lint(self):
        """Run the lint itself on a small site: it names each invalid file, & expires only regenerable fragments, 200 at most."""
        build = Path(__file__).resolve().parents[1]
        lint = re.search(r"    λ\(\)\{\n(?:(?!\n    \}\n)[\s\S])*?tidy -quiet[\s\S]*?\n    \}\n", (build / "sync.sh").read_text())
        self.assertIsNotNone(lint, "Cannot locate sync.sh's Tidy lint")
        valid, invalid = "<p>Good.</p>\n", "<p><b>Unclosed bold</p>\n"
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            fragments = {"metadata/annotation/%2Fgood.html": valid,
                         "metadata/annotation/%2Fbad, 1:2.html": invalid,
                         "metadata/annotation/link-bibliography/%2Fbad.html": invalid,
                         "metadata/annotation/backlink/%2Fbad.html": invalid}
            pages = {"essay": valid, "doc/index": invalid, "index": valid, "404": valid}

            def run(files):
                for name, text in files.items():
                    for path in (root / "_site" / name, root / name):
                        path.parent.mkdir(parents=True, exist_ok=True)
                        path.write_text(text)
                script = (f'cd "$2"; . "$1/bash.sh"; PAGE_FILES=(./essay.md ./doc/index.md ./gone.md)\n{lint.group()}\nλ')
                return subprocess.run(["bash", "-c", script, "lint", str(build), temporary], capture_output=True, text=True)

            output = run(fragments | pages).stdout
            for name in ["./doc/index", *(n for n, text in fragments.items() if text == invalid)]:
                self.assertIn(f"./_site/{name}:1:", output)
            self.assertIn('"./_site/./gone" is not a file!', output)
            self.assertNotIn("good.html", output)
            self.assertNotIn("This document has errors", output)
            left = {name for name in fragments if (root / name).exists()}
            self.assertEqual(left, {"metadata/annotation/%2Fgood.html", "metadata/annotation/backlink/%2Fbad.html"})
            self.assertTrue((root / "_site/metadata/annotation/%2Fbad, 1:2.html").exists())

            result = run({f"metadata/annotation/{i}.html": invalid for i in range(250)})
            self.assertEqual(sum((root / f"metadata/annotation/{i}.html").exists() for i in range(250)), 50)
            self.assertIn("250 invalid annotation fragments", result.stdout + result.stderr)


if __name__ == "__main__":
    if sys.argv[1:] == ["--quiet-success"]:
        stream = io.StringIO()
        result = unittest.main(argv=[sys.argv[0]], exit=False,
                               testRunner=unittest.TextTestRunner(stream=stream)).result
        if not result.wasSuccessful():
            sys.stderr.write(stream.getvalue())
            sys.exit(1)
    else:
        unittest.main()
