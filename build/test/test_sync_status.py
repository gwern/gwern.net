#!/usr/bin/env python3
"""Exercise sync's actual reporting, wait and test paths in a private fake wiki."""
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import unittest

BUILD = Path(__file__).resolve().parents[1]
SOURCE = (BUILD / "sync.sh").read_text()


def section(start, end):
    i = SOURCE.index(start)
    return SOURCE[i:SOURCE.index(end, i)]


# Retain the order of the foreground transfers, background wait and status
# updates. Replace the transfer commands entirely, including the destination.
UPLOAD = section("    sync_stage upload uploading", '    bold "Expiring')
UPLOAD = re.sub(r"(?m)^    REMOTE=.*$", "", UPLOAD)
UPLOAD = re.sub(r"(?m)^(    sync_logged rsync-(\w+)) el rsync .*?(&?)$",
                r"\1 fake_transfer \2 \3", UPLOAD)
assert UPLOAD.count("fake_transfer") == 3 and "REMOTE" not in UPLOAD
START = section(". ./static/build/sync-status.sh", "DEPENDENCIES=(")
CHECKS = section("    sync_stage regression_tests", "    sync_stage final_lints")
FINISH = SOURCE[SOURCE.index("    sync_stage complete"):].split("    echo -n")[0]
WRAP = re.search(r"^wrap \(\) \{\n.*?^\}", (BUILD / "bash.sh").read_text(), re.M | re.S)[0]
PRELUDE = """
set -e
bold() { echo "$*"; }
red() { echo "$*"; }
everyNDays() { return 1; }
fake_transfer() { if [[ $FAIL == "$1" ]]; then echo "transfer $1" >&2; return 23; fi; }
""" + WRAP + "\n" + START
RUN = PRELUDE + """
SLOW=true
if [[ $SYNC_MODE == fast ]]; then SLOW=''; fi
checkMetadata() {
    if [[ $1 == --reference-ids ]]; then
        [[ -f cleaned ]] || return 9
        if [[ $FAIL == references ]]; then echo 'Conflicting reference ID' >&2; return 12; fi
    else
        touch cleaned
        if [[ $FAIL == metadata ]]; then return 8; fi
    fi
}
""" + section("    λ(){ checkMetadata;", "    sync_stage generation") + UPLOAD + section(
    "    sync_stage live_access", "    # Direct uploads") + '\nif [[ $SLOW ]]; then\n' + CHECKS + "fi\n" + FINISH


class SyncStatus(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="sync report ")
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        self.wiki = root / "wiki"
        build = self.wiki / "static/build"
        tests = build / "test"
        tests.mkdir(parents=True)
        shutil.copy(BUILD / "sync-status.sh", build)
        shutil.copy(BUILD / "test/run-tests.sh", tests)
        (build / "gwernnet.cabal").touch()
        (root / "cabal").write_text('#!/bin/bash\nif [[ $FAIL == build ]]; then echo broken; exit 2; fi\n')
        (root / "cabal").chmod(0o755)
        for script, name in [(build / "site_access.py", "live"), (tests / "content-fixtures.py", "content"),
                             (tests / "test_example.py", "backend")]:
            script.write_text(f'import os,sys\nif os.getenv("FAIL") == "{name}": sys.exit("bad {name}")\n')
        self.env = dict(os.environ, HOME=str(root), XDG_CACHE_HOME=str(root / "cache"),
                        PATH=str(root) + os.pathsep + os.environ["PATH"])
        self.latest = root / "cache/gwernnet/sync/latest"

    def execute(self, code=RUN, fail="", flags=(), rc=0):
        result = subprocess.run(["bash", "-c", code, "fixture", *flags], cwd=self.wiki,
                                env=dict(self.env, FAIL=fail), capture_output=True, text=True, timeout=40)
        self.assertEqual(result.returncode, rc, result)
        self.assertNotIn("cannot", result.stderr)
        status = json.loads((self.latest / "status.json").read_text())
        self.assertEqual(status["exit_code"], rc)
        self.assertEqual(status["run"], self.latest.resolve().name)
        self.assertEqual(self.latest.stat().st_mode & 0o077, 0)
        self.assertGreaterEqual(status["duration_seconds"], 0)
        self.assertTrue(status["finished_at"])
        self.assertFalse((self.latest / ".status.tmp").exists())
        self.assertEqual("Sync successful" in result.stdout, status["result"] == "success")
        return status

    def test_full_and_fast(self):
        status = self.execute(flags=["--skip-directories"])
        self.assertTrue(status["skip_directories"])
        self.assertEqual((status["result"], status["deployment"]), ("success", "uploaded"))
        self.assertEqual(status["tests"]["backend"]["total"], 1)
        self.assertTrue(all(t["status"] == "passed" for t in status["tests"].values()))
        old = self.latest.resolve()
        self.assertTrue((old / "results.tsv").is_file())
        self.assertFalse(list(old.glob("*.log")))
        fast = self.execute(flags=["--fast"])
        self.assertNotEqual(old, self.latest.resolve())
        self.assertEqual(json.loads((old / "status.json").read_text()), status)
        self.assertEqual(fast["tests"]["backend"]["status"], "skipped")
        self.assertEqual(fast["tests"]["content"]["status"], "skipped")
        self.assertFalse((self.latest / "results.tsv").exists())

    def test_reference_failure_stops_before_generation_and_upload(self):
        for flags in [(), ('--fast',), ('--skip-directories',)]:
            with self.subTest(flags=flags):
                status = self.execute(fail='references', flags=flags, rc=12)
                self.assertEqual(status['phase'], 'reference_ids')
                self.assertEqual(status['result'], 'failed')
                self.assertEqual(status['deployment'], 'not_started')
                self.assertIn('Conflicting reference ID', (self.latest / 'reference-ids.log').read_text())

    def test_upload_and_live_failures(self):
        for transfer in ("static", "pages", "other"):
            with self.subTest(transfer=transfer):
                status = self.execute(fail=transfer, rc=23)
                self.assertEqual((status["result"], status["deployment"]), ("failed", "incomplete"))
                self.assertIn("transfer " + transfer, (self.latest / f"rsync-{transfer}.log").read_text())
        status = self.execute(fail="live", rc=1)
        self.assertEqual((status["phase"], status["deployment"]), ("live_access", "uploaded"))
        self.assertEqual(status["tests"]["backend"]["status"], "not_run")
        self.assertIn("bad live", (self.latest / "check-live.log").read_text())

    def test_test_failures_are_visible_but_do_not_redeploy(self):
        for fail in ("metadata", "content", "backend", "build"):
            with self.subTest(fail=fail):
                status = self.execute(fail=fail)
                self.assertEqual((status["result"], status["deployment"]), ("tests_failed", "uploaded"))
                name = "backend" if fail == "build" else fail
                self.assertEqual(status["tests"][name]["status"], "failed")
                self.assertTrue((self.latest / (name + ".log")).is_file())
                if fail == "backend":
                    self.assertEqual(status["tests"][name]["failed"], ["py:test_example"])
                    log, = self.latest.glob("gwernnet-tests.*/py:test_example.log")
                    self.assertIn("bad backend", log.read_text())

    def test_missing_worker_is_a_failure(self):
        # Simulate a dispatcher exiting successfully without launching its job.
        dispatcher = self.wiki.parent / "xargs"
        dispatcher.write_text("#!/bin/sh\ncat >/dev/null\n")
        dispatcher.chmod(0o755)
        status = self.execute()
        self.assertEqual(status["tests"]["backend"]["status"], "failed")
        self.assertIn("incomplete test results", (self.latest / "backend.log").read_text())

    def test_no_cache_in_published_tree(self):
        self.env["XDG_CACHE_HOME"] = str(self.wiki)
        result = subprocess.run(["bash", "-c", RUN], cwd=self.wiki, env=dict(self.env, FAIL="pages"),
                                capture_output=True, text=True, timeout=20)
        self.assertEqual(result.returncode, 23)
        self.assertIn("Continuing without it", result.stderr)
        self.assertFalse((self.wiki / "gwernnet").exists())

    def test_early_exit(self):
        for cmd, rc, expected in [("exit 5", 5, "failed"), ("kill -TERM $$", 143, "interrupted"),
                                  ("sync_stage skipped", 0, "skipped")]:
            with self.subTest(cmd=cmd):
                status = self.execute(PRELUDE + cmd, rc=rc)
                self.assertEqual((status["result"], status["deployment"]), (expected, "not_started"))


if __name__ == "__main__":
    unittest.main()
