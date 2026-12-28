#!/usr/bin/env python3
"""Test the JSON post-processor on temporary files; MathJax is replaced by a stand-in. CC0."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

BUILD = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(BUILD))
import annotation_json  # noqa: E402

STAND_IN = """() {  sed -i -e 's|^<p></p>|<html><head><style id="mathjax-styles" type="text/css">.mjx-chtml {}</style></head><body><p></p>|' \
 -e 's|\\\\(x\\\\)|<span class="mjpage">X</span>|g' "$1"; }"""


class AnnotationJSON(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)

    def run_on(self, *annotations, status=0, math=STAND_IN):
        paths = []
        for i, annotation in enumerate(annotations):
            path = self.root / f"%2Fdoc%2F{i} it's.json"
            path.write_text(annotation if isinstance(annotation, str) else annotation_json.encode(annotation), encoding="utf-8")
            paths.append(path)
        environment = dict(os.environ, **{"BASH_FUNC_staticCompileMathJax%%": math})
        self.command = ["python3", "-B", BUILD / "annotation_json.py", *paths]
        self.environment = environment
        self.result = subprocess.run(self.command, env=environment, capture_output=True, text=True, timeout=60)
        self.assertEqual(self.result.returncode, status, self.result)
        self.assertEqual(sorted(self.root.iterdir()), sorted(paths), "no temporary files left")
        return paths

    def test_fields(self):
        minimal = {"title": "“A”", "href": "/a", "class": "link-annotated-partial"}
        full = dict(minimal, **{"class": "id-not link-live link-annotated", "date": "2014", "fileSize": '12 <span class="file-size-units">mb</span>',
                                "similars": '<a href="/s" class="aux-links id-not similars">similar</a>',
                                "tags": '<a class="link-tag id-not" href="/x">x</a>',
                                "abstract": '<p class="id-not">In 1⁄2 “q” \\ </p><hr /><a href="#cb1-1" aria-hidden="true" tabindex="-1"></a>'})
        paths = self.run_on(minimal, full)
        first, second = (json.loads(path.read_text(encoding="utf-8")) for path in paths)
        self.assertEqual(first, minimal)
        self.assertEqual(second["class"], "link-live link-annotated")
        self.assertEqual(second["tags"], '<a class="link-tag" href="/x">x</a>')
        self.assertEqual((second["date"], second["fileSize"]), ("2014", '12 <span class="file-size-units">mb</span>'))
        self.assertEqual(second["similars"], '<a href="/s" class="aux-links similars">similar</a>')
        self.assertTrue(second["abstract"].startswith("<p>In ") and second["abstract"].endswith("“q” \\ </p><hr>"), second)
        self.assertIn('class="fraction"', second["abstract"])
        self.assertIn('<hr>', paths[1].read_text(encoding="utf-8"), "< is literal")
        before = [(path.read_bytes(), path.stat().st_mtime_ns) for path in paths]
        subprocess.run(self.command, env=self.environment, check=True)
        self.assertEqual([(path.read_bytes(), path.stat().st_mtime_ns) for path in paths], before, "a 2nd run changes nothing")

    def test_math(self):
        annotation = {"title": "T", "href": "/a", "abstract": '<p>A <span class="math inline">\\(x\\)</span></p>\n<p>B</p>', "author": "Q"}
        path, = self.run_on(annotation)
        result = json.loads(path.read_text(encoding="utf-8"))
        self.assertEqual(result["mathjaxStyles"], ".mjx-chtml {}")
        self.assertIn('<span class="mjpage">X</span>', result["abstract"])
        self.assertTrue(result["abstract"].endswith("</p>\n<p>B</p>"))
        self.assertEqual((result["title"], result["author"]), ("T", "Q"))
        done = path.read_bytes()
        subprocess.run(self.command, env=self.environment, check=True)
        self.assertEqual(path.read_bytes(), done, "math is not compiled twice")

    def test_failures(self):
        math = {"title": "T", "href": "/a", "abstract": '<span class="math inline">\\(x\\)</span>'}
        good = {"title": "T", "href": "/a", "abstract": "<hr />"}
        paths = self.run_on("{broken", math, good, status=1, math="() {  return 1; }")
        self.assertEqual(paths[0].read_text(), "{broken")
        self.assertEqual(json.loads(paths[1].read_text()), math)
        self.assertEqual(json.loads(paths[2].read_text())["abstract"], "<hr>", "the rest are still done")
        self.assertEqual(len(self.result.stderr.splitlines()), 2)


if __name__ == "__main__":
    unittest.main()
