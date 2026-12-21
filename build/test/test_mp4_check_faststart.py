#!/usr/bin/env python3
"""`mp4-check-faststart` on hand-made atom layouts: slow files on stdout, everything else on stderr. CC0."""
import os
from pathlib import Path
import re
import struct
import subprocess
import tempfile
import unittest

BUILD = Path(__file__).resolve().parents[1]
WRAPPER = re.search(r"^mp4-check-faststart \(\) \{.*\}$", (BUILD / "bash.sh").read_text(), re.M)[0]


def atoms(*names):
    return b"".join(struct.pack(">I4s", 16, name.encode()) + bytes(8) for name in names)


class Mp4CheckFaststart(unittest.TestCase):
    def check(self, *files, status=0):
        p = subprocess.run(["bash", "-c", WRAPPER + '\nmp4-check-faststart "$@"', "test", *files], cwd=self.root,
                           env=dict(HOME=str(self.root), PATH=os.environ["PATH"]), capture_output=True, text=True, timeout=30)
        self.assertEqual(p.returncode, status, p)
        self.assertNotIn("Traceback", p.stderr)
        return p.stdout, p.stderr

    def test_report(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        (self.root / "wiki/static").mkdir(parents=True)
        (self.root / "wiki/static/build").symlink_to(BUILD)
        self.assertIn("No .mp4 files found", self.check(status=1)[1])
        (self.root / "fast 1.mp4").write_bytes(atoms("ftyp", "moov", "mdat"))
        (self.root / "moov only.MP4").write_bytes(atoms("ftyp", "moov"))
        (self.root / "slow 10.mp4").write_bytes(atoms("ftyp", "free", "mdat", "moov"))
        (self.root / "slow 9.mp4").write_bytes(struct.pack(">I4sQ", 1, b"mdat", 24) + bytes(8) + atoms("moov"))  # 64-bit size
        (self.root / "junk.mp4").write_bytes(atoms("ftyp") + struct.pack(">I4s", 4, b"moov"))
        (self.root / "empty.mp4").touch()
        (self.root / "other.txt").touch()
        stdout, stderr = self.check()
        self.assertEqual(stdout, "./slow 9.mp4\n./slow 10.mp4\n")  # version-sorted
        self.assertEqual(stderr.count("Warning: Could not determine atom order for: "), 2)
        self.assertTrue(stderr.endswith("---\n6 checked: 2 slow (moov after mdat), 2 already fast\n"), stderr)
        stdout, stderr = self.check("slow 9.mp4", "missing.mp4", "fast 1.mp4")
        self.assertEqual(stdout, "slow 9.mp4\n")
        self.assertIn("Error: File not found: missing.mp4", stderr)
        self.assertTrue(stderr.endswith("---\n3 checked: 1 slow (moov after mdat), 1 already fast\n"), stderr)


if __name__ == "__main__":
    unittest.main()
