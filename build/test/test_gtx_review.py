#!/usr/bin/env python3
"""Test both read-only commands on private GTX fixtures with no site dependencies."""
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

INSPECT = Path(sys.argv.pop(1)).resolve()
DIFF = Path(sys.argv.pop(1)).resolve()


def record(url, title="title", kv="", tags="a b", abstract="line 1\n--- more\nline 3"):
    return f"---\n{url}\n{title}\nAuthor\n1999\n2001-01-01\n{kv}\n{tags}\n{abstract}\n"


class Review(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.db = self.root / "metadata"
        self.db.mkdir()
        for name in ["me", "full", "half", "auto"]:
            (self.db / (name + ".gtx")).write_text(record("/x", name))
        self.me = self.db / "me.gtx"

    def command(self, *args, status=0):
        result = subprocess.run(args, cwd=self.root, text=True, capture_output=True, timeout=30)
        self.assertEqual(result.returncode, status, result.stderr + result.stdout)
        if status == 2:
            self.assertFalse(result.stdout)
            self.assertTrue(result.stderr)
        return [json.loads(line) for line in result.stdout.splitlines()]

    def diff(self, first, second, *flags, status=0):
        a, b = self.root / "a", self.root / "b"
        a.write_text(first)
        b.write_text(second)
        result, = self.command(DIFF, *flags, a, b, status=status)
        self.assertEqual(result["unexpected"], status == 1)
        return result["files"][0]

    def test_lookup(self):
        original = record("/x", "first") + record("/x", "last", '[("k","雪"),("k","2")]')
        self.me.write_text(original)
        found, missing = self.command(INSPECT, "/x", "/X", status=1)
        self.assertIsNone(missing["winner"])
        w = found["winner"]
        self.assertEqual(w["title"], "last")
        self.assertEqual(w["location"], dict(source="metadata/me.gtx", record=2,
                         occurrence=2, start_line=12, url_line=13, end_line=22))
        self.assertEqual(w["kv"], [["k", "雪"], ["k", "2"]])
        self.assertNotIn("abstract", w)
        self.assertEqual([r["title"] for r in found["shadowed"]], ["first", "full", "half", "auto"])
        self.assertEqual(self.me.read_text(), original)
        self.me.write_text("")
        full, = self.command(INSPECT, "--metadata", self.db, "--full", "/x")
        self.assertEqual(full["winner"]["title"], "full")
        self.assertEqual(full["winner"]["abstract"], "line 1\n--- more\nline 3\n")

    def test_review_retains_values_for_repair(self):
        kv = '[("doi","/10.1234/test"),("invert","false"),("invert","False")]'
        original = record("/x", kv=kv)
        self.me.write_text(original)
        result, = self.command(INSPECT, "/x")
        self.assertEqual(result["winner"]["kv"], [
            ["doi", "/10.1234/test"], ["invert", "false"], ["invert", "False"]])
        self.assertEqual(self.me.read_text(), original)
        repaired = record("/x", kv='[("doi","10.1234/test"),("invert","False")]')
        report = self.diff(original, repaired, "--field", "kv")
        self.assertEqual(report["changes"][0]["fields"], ["kv"])

    def test_crlf_boundaries_and_field_scope(self):
        before = record("/a") + record("/b")
        crlf = before.replace("\n", "\r\n")
        self.me.write_bytes(crlf.encode())
        found, = self.command(INSPECT, "--full", "/b")
        self.assertEqual(found["winner"]["location"], dict(source="metadata/me.gtx",
                         record=2, occurrence=1, start_line=12, url_line=13, end_line=22))
        self.assertEqual(found["winner"]["abstract"], "line 1\n--- more\nline 3\n")
        self.assertEqual(self.me.read_bytes(), crlf.encode())
        changed = crlf.replace("/b\r\ntitle", "/b\r\nnew")
        report = self.diff(crlf, changed, "--field", "title", "--url", "/b")
        self.assertEqual([c["fields"] for c in report["changes"]], [["title"]])
        self.assertTrue(self.diff(before, crlf, "--field", "title", status=1)["line_ending_changed"])
        self.assertTrue(self.diff(crlf, crlf[:-2], "--url", "/b", status=1)["final_lf_changed"])
        self.assertEqual(self.diff(crlf, crlf + "\r\n")["changes"][0]["fields"], ["abstract"])

    def test_scope_and_source_spelling(self):
        a = record("/a") + record("/b")
        b = record("/a", kv="10.1000/xyz") + record("/b", tags="a a  b")
        file = self.diff(a, b, "--field", "kv", "--url", "/a", status=1)
        first, second = file["changes"]
        self.assertFalse(first["unexpected"])
        self.assertEqual(first["fields"], ["kv"])
        self.assertTrue(second["unexpected"])
        self.assertEqual(second["fields"], ["tags"])
        self.diff(a, b, "--field", "kv", "--field", "tags", "--url", "/a", "--url", "/b")
        self.diff(a, b, "--url", "/a", status=1)
        self.diff(a, b, "--field", "tags", status=1)

    def test_moves_and_shadowed_entries(self):
        other = self.root / "after"
        shutil.copytree(self.db, other)
        (other / "full.gtx").write_text(record("/x", "edited"))
        (other / "half.gtx").write_text("")
        (other / "auto.gtx").write_text(record("/x", "auto") + record("/x", "half"))
        result, = self.command(DIFF, self.db, other, "--field", "title", status=1)
        changes = [c for f in result["files"] for c in f["changes"]]
        self.assertEqual([c["change"] for c in changes], ["modified", "deleted", "added"])
        self.assertEqual(changes[-1]["after"]["occurrence"], 2)

    def test_order_rename_and_insertion(self):
        a, b, c = map(record, ["/a", "/b", "/c"])
        self.assertTrue(self.diff(a+b, b+a, "--url", "/a", status=1)["reordered"])
        file = self.diff(a+b, c+a+b, "--url", "/c")
        self.assertFalse(file["reordered"])
        self.assertEqual(len(file["changes"]), 1)
        file = self.diff(a+b, a+c)
        self.assertEqual([c["change"] for c in file["changes"]], ["deleted", "added"])

    def test_whitespace(self):
        a = record("/a")
        self.assertEqual(self.diff(a, a)["changes"], [])
        self.assertTrue(self.diff(a, a[:-1], "--field", "abstract", status=1)["final_lf_changed"])
        self.assertEqual(self.diff(a, a+"\n")["changes"][0]["fields"], ["abstract"])

    def test_fail_closed(self):
        self.command(DIFF, "--field", "typo", self.db, self.db, status=2)
        self.command(INSPECT, "--metadata", "missing", "/x", status=2)
        for bad in [b"not GTX", b"---\n/short\n", b"\xff", record("/a", kv="[bad").encode(),
                    record("/ space").encode(), record("/x", kv='[("id","bad/id")]').encode(), record("/x").encode()+b"---\n"]:
            (self.db / "auto.gtx").write_bytes(bad)
            self.command(INSPECT, "/x", status=2)
            self.command(DIFF, self.db, self.db, status=2)


if __name__ == "__main__":
    unittest.main()
