#!/usr/bin/env python3
"""Exercise sync's actual reporting, wait and test paths in a private fake wiki."""
import json
import os
from pathlib import Path
import re
import select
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
UPLOAD = section("    sync_stage upload uploading", '    logInfo "expiring')
UPLOAD = re.sub(r"(?m)^    REMOTE=.*$", "", UPLOAD)
UPLOAD = re.sub(r"(?m)^( +sync_logged (?:rsync-)?([\w-]+)) (?:el )?rsync .*?(&?)$",
                r"\1 fake_transfer \2 \3", UPLOAD)
assert UPLOAD.count("fake_transfer") == 4 and "REMOTE" not in UPLOAD
START = section(". ./static/build/sync-status.sh", "DEPENDENCIES=(")
CHECKS = section("    sync_stage regression_tests", "    sync_stage final_lints")
FINISH = SOURCE[SOURCE.index("    sync_stage complete"):].split("    echo -n")[0]
WRAP = re.search(r"^yellow \(\) \{\n.*?^wrap \(\) \{\n.*?^\}", (BUILD / "bash.sh").read_text(), re.M | re.S)[0]
PRELUDE = """
set -e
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


# Exercise the actual lock, both cleanup paths and the final descriptor
# redirection. Supply only the external process/disk probes and build body.
LOCK = section("# Lock the wiki directory", "    # lower priority")
CLOSE = SOURCE.rsplit("\n", 2)[-2]
PROBES = """
pgrep() { return "${HAKYLL_STATUS:-1}"; }
df() { printf 'Filesystem Blocks Used Available\\n. . . 30G\\n'; }
"""


def guarded(body):
    return PRELUDE + PROBES + LOCK + body + "\n" + CLOSE + "\n"


class SyncStatus(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="sync report ")
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        self.wiki = root / "wiki"
        build = self.wiki / "static/build"
        tests = build / "test"
        tests.mkdir(parents=True)
        for name in ("sync-status.sh", "messages.py"):
            shutil.copy(BUILD / name, build)
        shutil.copy(BUILD / "test/run-tests.sh", tests)
        # Each fake program contains 1 suite, which passes.
        (root / "cabal").write_text('''#!/bin/bash
if [[ $FAIL == build ]]; then echo broken; exit 2; fi
if [[ $1 == list-bin ]]; then echo "$HOME/${*: -1}"; else mkdir -p "$XDG_CACHE_HOME/gwernnet/dist-dev"; fi
''')
        for program in "exe:gw-tools", "exe:gw-threaded", "exe:gw-batch", "test:tests", "test:tests-threaded":
            (root / program).write_text('#!/bin/bash\nif [[ $1 == --list ]]; then echo "${0##*:}-tests"; fi\n')
            (root / program).chmod(0o755)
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
        self.assertNotRegex(result.stderr, "cannot (create|update|finalize|save)")
        run = Path(re.search(r"^Sync record: (.*)/status\.json$", result.stderr, re.M)[1])
        status = json.loads((run / "status.json").read_text())
        self.assertEqual(status["exit_code"], rc)
        self.assertEqual(status["run"], run.name)
        if status["result"] != "skipped":
            self.assertEqual(run.name, self.latest.resolve().name)
        self.assertEqual(run.stat().st_mode & 0o077, 0)
        self.assertGreaterEqual(status["duration_seconds"], 0)
        self.assertTrue(status["finished_at"])
        self.assertFalse((run / ".status.tmp").exists())
        self.assertEqual("sync successful" in result.stderr, status["result"] == "success")
        return status

    def test_sync_lock_spans_generation_and_upload(self):
        paths = [self.wiki / '_site/index', self.wiki / '_cache/build',
                 self.wiki / 'static/build/flycheck_temp.hs', self.wiki / '#temp.md#']
        # No status directory for the owner. Only the wiki itself is shared.
        env = dict(self.env, XDG_CACHE_HOME=str(self.wiki))
        owner = guarded("""
            [[ ! -e /proc/$$/fd/9 ]] || exit 14
            for phase in generation upload; do
                sync_stage "$phase"
                echo "$phase"
                read -r -t 20 _
            done
            sync_stage complete
        """)
        with subprocess.Popen(['bash', '-c', owner], cwd=self.wiki, env=env,
                              text=True, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE) as child:
            try:
                for phase in ('generation', 'upload'):
                    self.assertTrue(select.select([child.stdout], [], [], 10)[0])
                    self.assertEqual(child.stdout.readline().strip(), phase)
                    for f in paths:
                        f.parent.mkdir(exist_ok=True)
                        f.write_text(phase)
                    status = self.execute(code=guarded('exit 19'))
                    self.assertEqual((status['result'], status['deployment']), ('skipped', 'not_started'))
                    self.assertTrue(all(f.read_text() == phase for f in paths))
                    child.stdin.write('continue\n')
                    child.stdin.flush()
                self.assertEqual(child.wait(timeout=10), 0)
            finally:
                if child.poll() is None:
                    child.kill()
        status = self.execute(code=guarded('sync_stage complete; logInfo "sync successful"'))
        self.assertEqual(status['result'], 'success')
        self.assertFalse(any(f.exists() for f in paths))

    def test_hakyll_or_lock_error_prevents_cleanup(self):
        marker = self.wiki / '_site/index'
        marker.parent.mkdir()
        marker.touch()
        for pre, rc, result in [('HAKYLL_STATUS=0', 0, 'skipped'),
                                ('HAKYLL_STATUS=3', 3, 'failed'),
                                ('flock() { return 71; }', 71, 'failed')]:
            with self.subTest(pre=pre):
                status = self.execute(code=pre + '\n' + guarded('exit 19'), rc=rc)
                self.assertEqual(status['result'], result)
                self.assertTrue(marker.exists())

    def test_full_and_fast(self):
        status = self.execute(flags=["--skip-directories"])
        self.assertTrue(status["skip_directories"])
        self.assertEqual((status["result"], status["deployment"]), ("success", "uploaded"))
        self.assertEqual(status["tests"]["backend"]["total"], 6)  # 5 suites & test_example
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

    def test_skipped_run_does_not_become_latest(self):
        self.execute()
        ran = self.latest.resolve()
        skipped = self.execute(code='HAKYLL_STATUS=0\n' + guarded('exit 19'))
        self.assertEqual(skipped["result"], "skipped")
        self.assertNotEqual(skipped["run"], ran.name)
        self.assertEqual(self.latest.resolve(), ran)

    def test_every_n_days_goes_by_the_start_of_the_sync(self):
        function = re.search(r"^everyNDays \(\) \{\n.*?^\}", (BUILD / "bash.sh").read_text(), re.M | re.S)[0]
        code = function + """
date() { echo 15; }
! everyNDays 14 && everyNDays 14 -1 || exit 3
SYNC_DAY=14
everyNDays 14 && ! everyNDays 14 1 || exit 4
"""
        subprocess.run(["bash", "-c", code], check=True)
        self.execute(code=PRELUDE + '[[ $SYNC_DAY == "$(date -d "@$SYNC_STARTED" +%-j)" ]] || exit 5\n', rc=0)

    def test_reference_failure_stops_before_generation_and_upload(self):
        for flags in [(), ('--fast',), ('--skip-directories',)]:
            with self.subTest(flags=flags):
                status = self.execute(fail='references', flags=flags, rc=12)
                self.assertEqual(status['phase'], 'reference_ids')
                self.assertEqual(status['result'], 'failed')
                self.assertEqual(status['deployment'], 'not_started')
                self.assertIn('Conflicting reference ID', (self.latest / 'reference-ids.log').read_text())

    def test_bibliography_failure_retains_log_and_stops_upload(self):
        run = PRELUDE + section('    ELAPSED_MIN=', '    if [ "$SLOW" ]; then (cd') + """
        N=2
        generateLinkBibliography() {
            if [[ $FAIL == render ]]; then
                echo "Cannot render bibliography" >&2
                return 23
            fi
        }
        """ + section('        logInfo "updating link bibliographies', '        # we want to generate') + UPLOAD + FINISH
        status = self.execute(code=run, fail='render', rc=23)
        self.assertEqual((status['phase'], status['result'], status['deployment']),
                         ('bibliographies', 'failed', 'not_started'))
        self.assertIn('Cannot render bibliography', (self.latest / 'bibliographies.log').read_text())
        self.assertEqual(self.execute(code=run)['deployment'], 'uploaded')
        self.assertFalse((self.latest / 'bibliographies.log').exists())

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

    def test_lint_summary(self):
        lints = "".join(f"λ() {{ echo '## 💾 Warning: quoted'; }}; wrap λ {topic} lint\n" for topic in ("url", "markup", "markup", "prose"))
        code = PRELUDE + lints + "λ() { :; }; wrap λ file silent\nexit "
        for rc in (0, 5):  # an abort has a summary, too, before its last line
            result = subprocess.run(["bash", "-c", code + str(rc)], cwd=self.wiki, env=self.env, capture_output=True, text=True, timeout=20)
            self.assertEqual(result.returncode, rc, result)
            self.assertRegex(result.stderr, r'⏩ \S+Log \(messages.lint_summary:\d+\): lints with findings:\S*\n  "💔 2  💬 1  🔗 1"\n  ".*/lints.log"\n')
            self.assertRegex(result.stderr.splitlines()[-1], "sync failed")
        self.assertNotIn("lints with findings", subprocess.run(["bash", "-c", PRELUDE], cwd=self.wiki, env=self.env, capture_output=True, text=True, timeout=20).stderr)

    def test_early_exit(self):
        for cmd, rc, expected in [("exit 5", 5, "failed"), ("kill -TERM $$", 143, "interrupted"),
                                  ("sync_stage skipped", 0, "skipped")]:
            with self.subTest(cmd=cmd):
                status = self.execute(PRELUDE + cmd, rc=rc)
                self.assertEqual((status["result"], status["deployment"]), (expected, "not_started"))


if __name__ == "__main__":
    unittest.main()
