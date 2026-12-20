#!/usr/bin/env python3
"""Test worker command lines in a temporary tree, with no remote access."""
import os
import re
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

    def test_wrap_dispatch(self):
        helpers = (BUILD / "bash.sh").read_text()
        wrap = re.search(r"^wrap \(\) \{.*?^\}", helpers, re.M | re.S)[0]
        result = self.shell(wrap + r"""
            red() { echo "$*"; }
            report() { printf 'report %s <%s>\n' "$1" "$2"; }
            λ() { echo first >> calls; echo message >&2; return 5; }
            named() { echo named >> calls; return 3; }
            wrap λ label --report report
            wrap named other --report report
            λ() { echo second >> calls; }
            wrap λ quiet &
            wait "$!"
        """)
        self.assertEqual(result.returncode, 0, result)
        self.assertEqual(result.stderr, "")
        self.assertEqual(result.stdout.splitlines(), ["report 5 <message>", "Begin: label", "message",
                                                    "End: label", "report 3 <>"])
        self.assertEqual((self.root / "calls").read_text().splitlines(), ["first", "named", "second"])

    def test_pdf_headers(self):
        label = SYNC.index('wrap λ "Remove academic-publisher wrapper')
        worker = SYNC[SYNC.rindex("λ(){", 0, label):label]
        doc = self.root / "doc"
        doc.mkdir()
        for name, text in [("clean", "An ordinary first page"), ("ip", "Downloaded by 192.0.2.1"),
                           ("spam", "INFORMATION TO USERS")]:
            (doc / (name + ".pdf")).write_text(text + "\n")
        script = r"""
            curl() { printf '%s' "$IP"; return "$STATUS"; }
            gf() { grep -F "$@"; }
            gfv() { grep -Fv "$@"; }
            pdftotext() { cat "$5"; }
            parallel() { while IFS= read -r path; do "$1" "$path"; done; }
        """ + worker + "\nλ || exit 1"
        for ip, status in [("", "0"), ("192.0.2.1", "1"), ("192.0.2.1", "0")]:
            result = self.shell(script, IP=ip, STATUS=status)
            self.assertEqual(result.returncode, 0, result)
            expected = ["Header: ./doc/spam.pdf"]
            if ip and status == "0":
                expected.append("Header: ./doc/ip.pdf")
            self.assertCountEqual(result.stdout.splitlines(), expected)

    def test_upload_exit_handler(self):
        handler = UPLOAD[UPLOAD.index("TRANSFER_PIDS=()"):UPLOAD.index("# Verify upload integrity")]
        for status in [0, 19]:
            result = self.shell(handler + r"""
                red() { echo "$*"; }
                (exit "$RESULT") &
                TRANSFER_PIDS+=($!)
                TRANSFER_NAMES+=("test file")
                exit 0
            """, RESULT=str(status))
            self.assertEqual(result.returncode, status, result)
            self.assertEqual(result.stdout.count("test file"), int(status != 0))


if __name__ == "__main__":
    unittest.main()
