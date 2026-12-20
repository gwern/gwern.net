#!/usr/bin/env python3
"""Test worker command lines in a temporary tree, with no remote access."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

BUILD = Path(__file__).resolve().parents[1]
SYNC = (BUILD / "sync.sh").read_text()
UPLOAD = (BUILD / "upload.sh").read_text()


class ShellWorkers(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.env = dict(HOME=tmp.name, PATH=tmp.name + os.pathsep + os.environ["PATH"])

    def stub(self, name, script):
        program = self.root / name
        program.write_text("#!/bin/bash\n" + script + "\n")
        program.chmod(0o700)

    def shell(self, script, *args, **env):
        return subprocess.run(["bash", "-ec", script, "test", *args], cwd=self.root,
                              env=dict(self.env, **env), capture_output=True, text=True, timeout=15)

    def test_verify_upload(self):
        verify = UPLOAD[UPLOAD.index("verify_upload() {"):UPLOAD.index("# the fundamental function")]
        self.stub("ssh", r"""
            [[ $# == 2 && $2 == "xargs -0 -r sha256sum --" ]] || exit 2
            sh -c "$2" || exit 1
            exit "${SSH_STATUS:-0}"
        """)
        script = verify + '\nred() { :; }\nbold() { :; }\nverify_upload local "$1"'
        (self.root / "local").write_text("data")
        for name in ["O'Brien 1.pdf", 'copy "2" $5.pdf', "line\nbreak\\file"]:
            path = self.root / name
            path.write_text("data")
            result = self.shell(script, name)
            self.assertEqual(result.returncode, 0, result)
            self.assertEqual(self.shell(script, name, SSH_STATUS="1").returncode, 12)
            path.write_text("changed")
            self.assertEqual(self.shell(script, name).returncode, 12)
        self.assertEqual(self.shell(script, "missing").returncode, 12)

    def test_mp4(self):
        label = SYNC.index('wrap λ "Some MP4 files are invalid?')
        worker = SYNC[SYNC.rindex('λ(){', 0, label):label]
        self.stub("ffmpeg", r"""
            while [[ $# -gt 0 && $1 != -i ]]; do shift; done
            printf '%s\0' "$2" >> "$HOME/paths"
            echo 'non monotonically increasing dts to muxer'
            echo broken >&2
        """)
        script = "everyNDays() { return 0; }\n" + worker + "\nλ"
        self.assertEqual(self.shell(script).returncode, 0)
        paths = self.root / "paths"
        self.assertFalse(paths.exists())
        names = ['episode "one".mp4', "episode\ntwo's $5.mp4"]
        for name in names:
            (self.root / name).touch()
        result = self.shell(script)
        self.assertEqual(result.returncode, 0, result)
        self.assertCountEqual(paths.read_text().split("\0")[:-1], ["./" + n for n in names])
        self.assertNotIn("monotonically", result.stdout)
        for name in names:
            self.assertIn("FAIL: ./" + name + "\nbroken", result.stdout)

    def test_substack_pairs(self):
        self.stub("dig", "exit 0")
        self.stub("curl", r"""
            printf '%s\n' "${!#}" >> "$HOME/requests"
            if [[ ${!#} == https://one.example/* ]]; then echo 'x-served-by: Substack'; fi
        """)
        urls = ["https://one.example/a b", "https://two.example/c'd"]
        command = [BUILD / "old/substack-check.sh", "input", "output"]
        for batch in [[], urls]:
            (self.root / "input").write_text("".join(url + "\n" for url in batch))
            subprocess.run(command, cwd=self.root, env=self.env, check=True, capture_output=True, timeout=10)
            self.assertEqual((self.root / "output").read_text().splitlines(), batch[:1])
            requests = self.root / "requests"
            if batch:
                self.assertCountEqual(requests.read_text().splitlines(), batch)
            else:
                self.assertFalse(requests.exists())


if __name__ == "__main__":
    unittest.main()
