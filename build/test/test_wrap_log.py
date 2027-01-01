#!/usr/bin/env python3
"""`wrap` (bash.sh) saves lint findings in the sync record. CC0."""
from pathlib import Path
import os
import subprocess
import tempfile
import unittest

BASH = Path(__file__).resolve().parents[1] / "bash.sh"
SCRIPT = r'''set -e
. "$1"
λ(){ printf '\e[01;31m\e[Kbad\e[m\e[K line\n'; }; wrap λ file "First"
λ(){ :; }; wrap λ file "Silent"
for i in {1..20}; do λ(){ for j in {1..2000}; do echo "check$i"; done; }; wrap λ file "Parallel" & done; wait
echo reached
'''


class WrapLogTest(unittest.TestCase):
    def run_wrap(self, sync_dir):
        env = {k: v for k, v in os.environ.items() if k != "SYNC_DIR"}
        if sync_dir is not None:
            env["SYNC_DIR"] = str(sync_dir)
        return subprocess.run(["bash", "-c", SCRIPT, "bash", BASH], env=env, capture_output=True, text=True, check=True)

    def test_saved(self):
        with tempfile.TemporaryDirectory() as temp:
            out = self.run_wrap(temp).stdout
            self.assertIn("\x1b[01;31m", out)
            log = Path(temp) / "lints.log"
            self.assertEqual(log.stat().st_mode & 0o777, 0o600)
            blocks = log.read_text().strip("\n").split("\n\n")
            self.assertEqual(len(blocks), 21)
            self.assertRegex(blocks[0], r"\A## 💾 Warning \([^)]*\): First\nbad line\Z")
            for block in blocks[1:]:  # not interleaved
                self.assertEqual(len(set(block.split("\n")[1:])), 1)
                self.assertEqual(block.count("\n"), 2000)

    def test_no_record(self):
        for sync_dir in (None, "", "/nonexistent"):  # a lost record must not stop the checks
            self.assertIn("reached", self.run_wrap(sync_dir).stdout)


if __name__ == "__main__":
    unittest.main()
