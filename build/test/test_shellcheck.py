#!/usr/bin/env python3
"""Fail the backend suite on any ShellCheck diagnostic, including in extensionless commands."""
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
    # The repository .shellcheckrc resolves sibling helpers. Pass all scripts
    # together so the analysis sees both wrap and its callers.
    return subprocess.run(["shellcheck", "--severity=style", "--format=gcc", *paths],
                          cwd=root, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)


class ShellCheckTest(unittest.TestCase):
    def test_backend(self):
        result = check(ROOT)
        self.assertEqual(result.returncode, 0, result.stdout.decode(errors="replace"))

    def test_new_scripts(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            subprocess.run(["git", "init", "-q"], cwd=root, check=True)
            (root / ".shellcheckrc").write_bytes((ROOT / ".shellcheckrc").read_bytes())
            (root / "nested").mkdir()
            tool = root / "nested/new tool"
            tool.write_text("#!/usr/bin/env bash\ntrue\n")
            lib = root / "library.sh"
            lib.write_text("# shellcheck shell=bash\ntrue\n")
            (root / "other").write_text("#!/bin/python3\nprint('bash')\n")
            (root / "alias.sh").symlink_to(tool)
            subprocess.run(["git", "add", "."], cwd=root, check=True)
            self.assertEqual(sorted(scripts(root)), ["./library.sh", "./nested/new tool"])
            for code, script in [
                ("SC2155", 'f() { local result=$(false); echo "$result"; }\nf'),
                ("SC2317", "exit 0\necho unreachable"),
                ("SC2086", "echo $1"),
                ("SC2002", "cat file | wc -l"),
            ]:
                with self.subTest(code=code):
                    tool.write_text("#!/usr/bin/env bash\n" + script + "\n")
                    bad = check(root)
                    self.assertEqual(bad.returncode, 1, bad.stdout)
                    self.assertIn(code.encode(), bad.stdout)

            # Both paths have to be passed in one invocation. Resolution of
            # helper.sh relative to nested/new tool uses the project config.
            helper = root / "nested/helper.sh"
            helper.write_text("# shellcheck shell=bash\nhelper() { :; }\n")
            subprocess.run(["git", "add", "nested/helper.sh"], cwd=root, check=True)
            tool.write_text("#!/usr/bin/env bash\n. ./helper.sh\nhelper\n")
            good = check(root)
            self.assertEqual(good.returncode, 0, good.stdout)
            lib.write_text("# shellcheck shell=bash\nif true; then\n")
            self.assertEqual(check(root).returncode, 1)


if __name__ == "__main__":
    unittest.main()
