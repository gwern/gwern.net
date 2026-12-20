#!/usr/bin/env python3
"""Fail the backend suite on ShellCheck errors or warnings, including in extensionless commands."""
import os
from pathlib import Path
import re
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
SHELL = re.compile(rb"^#!.*\b(?:sh|bash|dash|ksh)(?:\s|$)")


def scripts(root):
    tracked = subprocess.check_output(["git", "ls-files", "-z"], cwd=root)
    for name in tracked.split(b"\0"):
        path = root / os.fsdecode(name)
        if path.is_symlink() or not path.is_file():
            continue
        with path.open("rb") as src:
            if name.endswith(b".sh") or SHELL.match(src.readline(256)):
                yield "./" + os.fsdecode(name)


def check(root):
    paths = list(scripts(root))
    if not paths:
        raise RuntimeError("No tracked shell scripts found")
    # Read the working copies. Ignore user settings, but honor per-command
    # directives in the scripts. Resolve sourced helpers beside their callers.
    return subprocess.run(["shellcheck", "--norc", "--source-path=SCRIPTDIR",
                           "--severity=warning", "--format=gcc", *paths],
                          cwd=root, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)


class ShellCheckTest(unittest.TestCase):
    def test_backend(self):
        result = check(ROOT)
        self.assertEqual(result.returncode, 0, result.stdout.decode(errors="replace"))

    def test_new_scripts(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            subprocess.run(["git", "init", "-q"], cwd=root, check=True)
            (root / "nested").mkdir()
            tool = root / "nested/new tool"
            tool.write_text("#!/usr/bin/env bash\nf() { local result=$(false); echo \"$result\"; }\nf\n")
            lib = root / "library.sh"
            lib.write_text("# shellcheck shell=bash\ntrue\n")
            (root / "other").write_text("#!/bin/python3\nprint('bash')\n")
            (root / "alias.sh").symlink_to(tool)
            subprocess.run(["git", "add", "."], cwd=root, check=True)
            self.assertEqual(sorted(scripts(root)), ["./library.sh", "./nested/new tool"])
            bad = check(root)
            self.assertEqual(bad.returncode, 1, bad.stdout)
            self.assertIn(b"SC2155", bad.stdout)
            tool.write_text("#!/usr/bin/env bash\ntrue\n")
            self.assertEqual(check(root).returncode, 0)
            lib.write_text("# shellcheck shell=bash\nif true; then\n")
            self.assertEqual(check(root).returncode, 1)


if __name__ == "__main__":
    unittest.main()
