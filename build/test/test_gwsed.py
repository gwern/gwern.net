#!/usr/bin/env python3
"""Exercise gwsed.py with a disposable HOME/wiki, the real ripgrep & grep, and a controllable `stringReplace`.

The stand-in writer checks the GTX lock, can be paused or made to fail per phase (marker files in HOME), and
records its process IDs so a test can kill the annotation worker. Locks are also taken with flock(1), as the
retired Bash gwsed & other shell tools do. Nothing touches the real ~/wiki. CC0."""
import contextlib
import fcntl
import importlib.util
import json
import os
from pathlib import Path
import signal
import subprocess
import tempfile
import time
import unittest

SCRIPT = Path(__file__).resolve().parents[1] / "gwsed.py"
WRITER = r'''#!/usr/bin/env python3
from pathlib import Path
import fcntl
import os
import sys
import time

old, new, *files = sys.argv[1:]
home = Path.home()
with open(home / "calls", "a") as log:
    log.write(f"{len(files)}\n")


def pause(marker):
    deadline = time.monotonic() + 30
    while (home / marker).exists():
        assert time.monotonic() < deadline
        time.sleep(0.02)


for name in files:
    path = Path(name)
    assert path.is_relative_to(home)
    if path.suffix == ".gtx":
        fd = os.open(home / "wiki/metadata", os.O_RDONLY | os.O_DIRECTORY)
        try:
            fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            pass
        else:
            sys.exit("GTX rewrite without an exclusive metadata lock")
        finally:
            os.close(fd)
    if home / "wiki/metadata/annotation" in path.parents:
        (home / "pids.new").write_text(f"{os.getpid()} {os.getppid()}")
        (home / "pids.new").rename(home / "pids")  # the tests wait for it to exist, so it must never be seen empty
        (home / "started").touch()
        pause("pause")
        if (home / "fail").exists():
            sys.exit("simulated annotation failure")
    else:
        (home / "started-source").touch()
        pause("pause-source")
    path.write_text(path.read_text().replace(old, new))
'''


def eventually(condition):
    deadline = time.monotonic() + 15
    while not condition():
        assert time.monotonic() < deadline, "background rewrite timed out"
        time.sleep(0.02)


class GwsedTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.home = Path(temp.name)
        self.wiki = self.home / "wiki"
        self.state = self.home / ".local/state/gwsed"
        self.popup = self.wiki / "metadata/annotation/odd 'name'\nfile.html"
        self.popup.parent.mkdir(parents=True)
        (self.home / "bin").mkdir()
        self.archive = self.wiki / "metadata/archive.hs"
        self.archive.touch()
        self.database = self.wiki / "metadata/half.gtx"
        self.source = self.wiki / "page.md"
        for path in (self.popup, self.database, self.source):
            path.write_text("alpha")
        self.stub("stringReplace", WRITER)
        (self.home / "bin/gwsed").symlink_to(SCRIPT)  # as installed: ~/bin/bin/gwsed
        # No inherited variables: an exported shell function (`BASH_FUNC_gwhttp%%` etc.) must not be needed, or shadow a stub.
        self.env = dict(HOME=temp.name, PATH=f"{self.home / 'bin'}{os.pathsep}{os.environ['PATH']}", LANG="C.UTF-8")

    def stub(self, name, text):
        tool = self.home / "bin" / name
        tool.write_text(text)
        tool.chmod(0o700)

    def run_gwsed(self, *args, sync=False, status=0, **options):
        result = subprocess.run(["gwsed", *args], cwd=self.home, capture_output=True, timeout=15,
                                env=dict(self.env, GWSED_SYNC="1" if sync else ""), **options)
        self.assertEqual(result.returncode, status, (args, result))
        return result

    def start(self, *args):
        return subprocess.Popen(["gwsed", *args], cwd=self.home, env=self.env, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)

    @contextlib.contextmanager
    def held(self, path):
        """Hold an exclusive lock from another process with flock(1), as a Bash gwsed or sync.sh would."""
        holder = subprocess.Popen(["flock", str(path), "sh", "-c", "echo held; read _"], stdin=subprocess.PIPE, stdout=subprocess.PIPE)
        self.assertEqual(holder.stdout.readline(), b"held\n")
        try:
            yield
        finally:
            holder.communicate()

    def free(self, path):
        return subprocess.run(["flock", "--nonblock", str(path), "true"]).returncode == 0

    def jobs(self):
        return sorted(path.name for path in self.state.glob("*.job"))

    @contextlib.contextmanager
    def paused(self, marker="pause"):
        (self.home / marker).touch()
        try:
            yield
        finally:
            (self.home / marker).unlink(missing_ok=True)

    def seed(self, **files):
        self.state.mkdir(parents=True, exist_ok=True)
        for name, data in files.items():
            (self.state / name.replace("_", ".")).write_bytes(data)

    # The behaviour kept from the shell script

    def test_rewrites(self):
        backup = self.wiki / "metadata/changeMetadata-backup-123/half.gtx"
        backup.parent.mkdir()
        backup.write_text("alpha")
        backlinks = self.wiki / "metadata/backlinks.hs"
        backlinks.write_text("alpha")
        # Captured pipes must close while the first annotation write is still blocked.
        with self.paused():
            self.assertEqual(self.run_gwsed("alpha", "beta").stdout,
                             b"Replacing in: " + os.fsencode(self.database) + b"\n" + os.fsencode(self.source) + b"\n")
            for directory in (".local", ".local/state", ".local/state/gwsed"):
                self.assertEqual((self.home / directory).stat().st_mode & 0o777, 0o700)
            self.assertEqual(self.database.read_text(), "beta")
            # An annotation worker waiting on the test fixture cannot keep the GTX lock or the source lock
            # after the foreground command returns, but it does hold the annotation lock.
            self.assertTrue(self.free(self.wiki / "metadata") and self.free(self.state / "sources.lock"))
            self.assertEqual(backup.read_text() + backlinks.read_text(), "alphaalpha")
            eventually((self.home / "started").exists)
            self.assertFalse(self.free(self.state / "annotations.lock"))
            self.assertEqual((self.state / "active").read_bytes(), b"alpha\0beta\0")
            self.run_gwsed("beta\tgamma")
            self.assertEqual(self.jobs(), ["000000000001.job"])  # numbered after the last one still queued
            self.assertEqual((self.source.read_text(), self.popup.read_text()), ("gamma", "alpha"))
        # Check autonomous progress before --wait, which can itself drain queued jobs.
        eventually(lambda: self.popup.read_text() == "gamma")
        self.run_gwsed("--wait")
        for name in os.listdir(self.state):
            self.assertEqual((self.state / name).stat().st_mode & 0o777, 0o600, name)
        self.popup.write_text("only in HTML")
        self.assertEqual(self.run_gwsed("only in HTML", "updated").stderr, b"No matches in sources. Checking annotations in the background.\n")
        self.run_gwsed("--wait")
        self.assertEqual(self.popup.read_text(), "updated")
        self.run_gwsed("updated", "redirected", "to", "synchronous", sync=True)
        self.assertEqual(self.popup.read_text(), "synchronous")
        self.run_gwsed("alpha", "sync-test", sync=True)
        self.assertEqual(backup.read_text(), "alpha")
        self.assertEqual(self.run_gwsed("nothing", "here", sync=True).stderr, b"No matches; exiting while doing nothing.\n")

    def test_failed_annotation_rewrite(self):
        (self.home / "fail").touch()
        self.run_gwsed("alpha", "failed")
        eventually(lambda: not self.jobs() and self.free(self.state / "annotations.lock"))
        self.assertEqual(self.run_gwsed("alpha", "x").stderr, b"gwsed: background errors. Run gwsed --wait for details.\n"
                         b"No matches in sources. Checking annotations in the background.\n")
        report = b"simulated annotation failure\nFailed annotation rewrite: alpha \xe2\x86\x92 failed\n"
        self.assertEqual(self.run_gwsed("--wait", status=1).stderr, report + report.replace(b"failed\n", b"x\n"))
        self.assertEqual(self.popup.read_text(), "alpha")
        self.assertEqual((self.state / "last-error.log").read_bytes(), report + report.replace(b"failed\n", b"x\n"))
        self.run_gwsed("--wait")  # A failed, possibly partial edit must not be silently retried.
        # The synchronous modes are barriers too: recorded errors stop them before they rewrite anything.
        self.run_gwsed("alpha", "again")
        eventually(lambda: not self.jobs() and self.free(self.state / "annotations.lock"))
        self.run_gwsed("failed", "never", sync=True, status=1)
        self.assertEqual(self.source.read_text(), "failed")

    def test_usage(self):
        usage = b"Expected two different strings, a TSV pair, or --wait.\n"
        tsv = b"Expected exactly two nonempty tab-separated fields on one line.\n"
        lines = b"Empty search string or line break in arguments; not rewriting.\n"
        for args, status, message in [
                ((), 2, usage), (("a",), 2, usage), (("a", "a"), 2, usage), (("a", "b", "c"), 2, usage), (("a\ta",), 2, usage),
                (("a", "redirect", "to", "b"), 2, usage), (("--wait", "--wait"), 2, usage),
                (("a\tb\tc",), 2, tsv), (("\tb",), 2, tsv), (("a\t",), 2, tsv), (("a\tb\nc",), 2, tsv),
                (("", "b"), 2, lines), (("a\nb", "c"), 2, lines), (("a", "b\rc"), 2, lines),
                (("http://https://", "https://"), 3, b"Unsafe rewrite specified, erroring out.\n"),
                (("--batch",), 2, b"gwsed: expected OLD NEW pairs\n"), (("--batch", "a"), 2, b"gwsed: expected OLD NEW pairs\n"),
                (("--batch", "a", "aa"), 2, b"gwsed: invalid literal rule\n"), (("--batch", "", "a"), 2, b"gwsed: invalid literal rule\n")]:
            result = self.run_gwsed(*args, status=status)
            self.assertEqual((result.stdout, result.stderr), (b"", message), args)
        self.assertEqual(self.source.read_text(), "alpha")

    def test_scopes_and_report(self):
        text = "see alpha, Alpha & ALPHA\n"
        self.popup.unlink()
        rewritten = ["page.md", "metadata/half.gtx", "metadata/archive.hs", "haskell/a.hs", "static/template/x.html", "sub/b.md",
                     "static/build/Config/LinkLive.hs", "static/build/Config/LinkIcon.hs",
                     "static/build/Config/Metadata/AuthorLink.hs", "static/build/Config/Metadata/AuthorLink.tsv",
                     "static/build/Utils.hs", ".hidden/h.md"]
        kept = ["static/build/test/t.md", "static/build/Config/Metadata/Format.hs", "static/build/Config/Metadata/Sitewide.hs",
                "static/build/Metadata/URLCruft.hs", "static/js/tablesorter.js", "static/build/Config/LinkArchive.hs",
                "static/build/Config/Metadata/Author.hs", "static/build/Config/Metadata/Title.hs", "static/build/Typography.hs",
                "static/include/inlined-head.html", "static/include/inlined-standalone.html", "static/build/sitewide-rewrites.hs",
                "static/build/Metadata/TagEdit.hs", "static/build/Transclude.hs", "static/build/Metadata/DOI.hs", "static/build/Config/LinkLiveTestcases.hs", "static/build/Config/LinkLiveTestcases.tsv", "static/build/site_live.tsv", "lorem-link.md", "metadata/backlinks.hs", "metadata/changeMetadata-backup-1/half.gtx",
                "static/js/x.js", "static/nginx/x.conf", "doc/a/b.html", "x.md.txt", ".#page.md", "top.html", "metadata/x.txt"]
        for name in rewritten + kept + ["metadata/annotation/backlink/y.html", "metadata/annotation/x.txt"]:
            path = self.wiki / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text)
        (self.home / "notes.md").write_text(text)
        (self.home / "other.txt").write_text(text)
        (self.wiki / "long.md").write_bytes(b"x" * 2600 + b" ALPHA\n" + "é".encode() * 1300 + b" Alpha\nalpha\n")
        result = self.run_gwsed("alpha", "beta", sync=True)
        new = text.replace("alpha", "beta")
        for name in rewritten + ["metadata/annotation/backlink/y.html"]:
            self.assertEqual((self.wiki / name).read_text(), new, name)
        for name in kept + ["metadata/annotation/x.txt"]:
            self.assertEqual((self.wiki / name).read_text(), text, name)
        self.assertEqual(((self.home / "notes.md").read_text(), (self.home / "other.txt").read_text()), (new, text))
        listing, _, variants = result.stdout.partition(b"\x1b")
        self.assertEqual(listing.split(b"\n")[0], b"Replacing in: " + os.fsencode(self.home / "notes.md"))
        self.assertEqual(listing.split(b"\n")[1:-1], sorted(listing.split(b"\n")[1:-1]))
        variants = (b"\x1b" + variants).split(b"\n")
        self.assertTrue(all(len(line) <= 2548 for line in variants))
        plain = [line.replace(b"\x1b[m\x1b[K", b"").replace(b"\x1b[01;31m\x1b[K", b"").replace(b"\x1b[35m\x1b[K", b"").replace(b"\x1b[36m\x1b[K", b"")
                 for line in variants]
        wiki = os.fsencode(self.wiki)
        # The report covers more file types than the rewrite (but neither annotations nor /doc/ HTML), & cuts long lines.
        self.assertIn(wiki + b"/page.md:see beta, Alpha & ALPHA", plain)
        for name in (b"static/js/x.js", b"static/nginx/x.conf", b"x.md.txt", b"top.html", b"static/build/Config/LinkArchive.hs"):
            self.assertIn(wiki + b"/" + name + b":see alpha, Alpha & ALPHA", plain)
        self.assertFalse(any(name in line for line in plain for name in (b"annotation", b"doc/a/b.html", b"backlinks.hs", b"tablesorter")))
        self.assertEqual([len(line) for line in variants if b"/long.md" in line], [2548, 2548])  # bytes, as `cut` counted
        self.assertIn(b"\x1b[01;31m\x1b[KAlpha\x1b[m\x1b[K", result.stdout)

    def test_json(self):
        old, new = '<a href="/x">', '<a class="y" href="/x\\z">'
        path = self.wiki / "metadata/annotation/%2Fa b.json"
        index = self.wiki / "metadata/annotation/id/all.json"
        index.parent.mkdir(parents=True, exist_ok=True)
        index.write_text(json.dumps({"k": old}))
        def check(expected, *args, **options):
            self.source.write_text(old)
            path.write_text(json.dumps({"abstract": f"é {old}"}, ensure_ascii=False))
            self.run_gwsed(*args, **options)
            self.run_gwsed("--wait")
            self.assertEqual(json.loads(path.read_text()), {"abstract": f"é {expected}"}, args)
        check(new, old, new)              # in the background
        check(new, old, new, sync=True)
        self.assertEqual(json.loads(index.read_text()), {"k": old})

    def test_doubled_fragment(self):
        self.source.write_text("https://x.org/a https://x.org/a#b")
        self.popup.write_text("https://x.org/a#b")
        self.run_gwsed("https://x.org/a", "https://x.org/a#b")
        self.run_gwsed("--wait")
        self.assertEqual((self.source.read_text(), self.popup.read_text()), ("https://x.org/a#b https://x.org/a#b", "https://x.org/a#b"))

    def test_sitewide(self):
        build = self.wiki / "static/build"
        (build / "test").mkdir(parents=True)
        (build / "rewrite_sitewide.py").symlink_to(SCRIPT.with_name("rewrite_sitewide.py"))
        excluded = build / "test/rules.md"
        excluded.write_bytes(b"alpha")
        # Sync's literal URL cleanups must leave the tracking fixtures intact.
        tracking = build / "Metadata/URLCruft.hs"
        tracking.parent.mkdir()
        tracking.write_bytes(b"alpha")
        rules = b"alpha\tbeta\nbeta\tomega\n.*\tliteral\nab\tx\n"
        (self.home / "rules").write_bytes(rules)
        self.stub("runghc", '#!/bin/bash\ncat "$HOME/rules"\n')

        def run(*args, ok=True):
            p = subprocess.run(["gwsed", *(args or ["--sitewide"])], cwd=self.home, env=self.env, capture_output=True, timeout=15)
            self.assertEqual(p.returncode == 0, ok, p)

        self.popup.unlink()
        popup = self.wiki / "metadata/annotation/odd\nname.html"
        article = self.home / "two words.md"
        large = self.wiki / "metadata/full.gtx"
        backup = self.wiki / "metadata/changeMetadata-backup-123/full.gtx"
        backup.parent.mkdir()
        backup.write_bytes(b"alpha beta")
        article.write_bytes(b"alpha beta .*")
        popup.write_bytes(b"alpha")
        padding = b"unchanged\r\n" * 15000
        large.write_bytes(padding + b"alpha\r\n.* alpha")
        self.archive.write_bytes(b"alpha")
        run()
        self.assertEqual(article.read_bytes(), b"omega omega literal")
        self.assertEqual(popup.read_bytes() + self.archive.read_bytes(), b"omegaomega")
        self.assertEqual(large.read_bytes(), padding + b"omega\r\nliteral omega")
        self.assertEqual(excluded.read_bytes() + tracking.read_bytes(), b"alphaalpha")
        self.assertEqual(backup.read_bytes(), b"alpha beta")
        # Sync's literal groups can delete, cascade, and repeat a key.
        # archive.hs gets a second pass for EACH rule, including overlaps.
        self.archive.write_bytes(b"xxxx")
        popup.write_bytes(b"alpha--!")
        annotation = self.wiki / "metadata/annotation/a.json"
        annotation.write_text('{"abstract":"<b class=\\\\"alpha\\\\">"}'.replace("\\\\", "\\"))
        run("--batch", 'class="alpha"', 'id="q"')
        self.assertEqual(json.loads(annotation.read_text()), {"abstract": '<b id="q">'})
        run("--batch", "xx", "x", "alpha", "beta", "--", "", "beta", "alpha", "alpha", "z", "!", "")
        self.assertEqual(backup.read_bytes(), b"alpha beta")
        self.assertEqual(popup.read_bytes() + self.archive.read_bytes(), b"zx")
        self.assertEqual(tracking.read_bytes(), b"alpha")
        for args in [(), ("a",), ("", "a"), ("a", "aa"), ("a", "b\nc"), ("a", "b\tc")]:
            run("--batch", *args, ok=False)
            run("--batch-prose", *args, ok=False)
        # Prose rules skip Haskell code, but not data; URL rules & literal calls update both.
        code = [build / "app/lint.hs", self.wiki / "haskell/x.hs"]
        for path in code:
            path.parent.mkdir(exist_ok=True)
        for args, changed in [((), False), (("--batch-prose", "alpha", "omega"), False),
                              (("--batch", "alpha", "omega"), True), (("alpha", "omega"), True)]:
            for path in [*code, article, self.archive]:
                path.write_bytes(b"alpha")
            run(*(args or ["--sitewide"]))
            self.assertEqual([path.read_bytes() for path in code], [b"omega" if changed else b"alpha"] * 2, args)
            self.assertEqual(article.read_bytes() + self.archive.read_bytes(), b"omegaomega", args)
        article.write_bytes(b"alpha")
        (self.home / "rules").write_bytes(rules + b"extra\textra-extra\n")
        run(ok=False)
        self.assertEqual(article.read_bytes(), b"alpha")
        (self.home / "rules").write_bytes(rules)
        self.stub("runghc", '#!/bin/bash\ncat "$HOME/rules"\nexit 2\n')
        run(ok=False)
        self.assertEqual(article.read_bytes(), b"alpha")
        self.stub("runghc", '#!/bin/bash\ncat "$HOME/rules"\n')
        self.stub("rg", '#!/bin/bash\nprintf "%s\\0" "$HOME/two words.md"\nexit 2\n')
        run(ok=False)
        self.assertEqual(article.read_bytes(), b"alpha")

    def test_search_failure_rewrites_nothing(self):
        self.stub("rg", '#!/bin/bash\nprintf "%s\\0" "$HOME/wiki/page.md"\nexit 2\n')
        for sync, scope in ((False, b"sources"), (True, b"all")):
            self.assertEqual(self.run_gwsed("alpha", "beta", sync=sync, status=1).stderr, b"Search failed; not rewriting " + scope + b".\n")
        self.assertEqual(self.source.read_text(), "alpha")
        self.assertEqual(self.jobs(), [])
        self.assertFalse((self.home / "calls").exists())

    # The queue & its locks

    def test_command_substitution_does_not_wait_for_the_worker(self):
        """`$(gwsed A B)` & a pipe inherited from the caller (sync.sh's fd 3) reach EOF while the worker is still busy."""
        with self.paused():
            started = time.monotonic()
            shell = subprocess.run(["bash", "--norc", "-c", 'exec 3>&1; out=$(gwsed alpha beta 2>&1); echo "rc=$? ${out%%:*}"'], cwd=self.home,
                                   env=self.env, stdin=subprocess.DEVNULL, capture_output=True, timeout=15)
            self.assertEqual(shell.stdout, b"rc=0 Replacing in\n")
            self.assertLess(time.monotonic() - started, 10)
            eventually((self.home / "started").exists)
            self.assertEqual((self.source.read_text(), self.popup.read_text()), ("beta", "alpha"))
        eventually(lambda: self.popup.read_text() == "beta")

    def test_worker_is_detached(self):
        with self.paused():
            self.run_gwsed("alpha", "beta")
            eventually((self.home / "pids").exists)
            worker = int((self.home / "pids").read_text().split()[1])
            self.assertNotIn(os.getsid(worker), (os.getsid(0), worker))  # a session of its own, which it cannot attach a terminal to
            self.assertNotEqual(os.getpgid(worker), os.getpgid(0))
            self.assertEqual(os.readlink(f"/proc/{worker}/fd/0"), "/dev/null")
            self.assertEqual(os.readlink(f"/proc/{worker}/fd/1"), "/dev/null")
            # Nothing of the caller's is left open: only the lock, the job's diagnostics (as stderr) & the error log.
            self.assertEqual(sorted(os.readlink(f"/proc/{worker}/fd/{fd}") for fd in os.listdir(f"/proc/{worker}/fd") if int(fd) > 1),
                             [str(self.state / name) for name in ("annotations.lock", "diagnostics", "errors")])
            os.kill(worker, signal.SIGHUP)
            time.sleep(0.1)
            os.kill(worker, 0)
        eventually(lambda: self.popup.read_text() == "beta")

    def test_burst_is_applied_in_order_by_one_worker(self):
        """A→B, B→C & C→D queued while the first job is still running: the first worker picks up the later jobs."""
        with self.paused():
            self.run_gwsed("alpha", "beta")
            eventually((self.home / "started").exists)
            self.run_gwsed("beta", "gamma")
            self.run_gwsed("gamma", "delta")
            self.assertEqual(self.jobs(), ["000000000001.job", "000000000002.job"])
            self.assertEqual((self.source.read_text(), self.popup.read_text()), ("delta", "alpha"))
        eventually(lambda: self.popup.read_text() == "delta")
        eventually(lambda: self.free(self.state / "annotations.lock"))
        self.assertEqual(self.jobs(), [])
        self.run_gwsed("--wait")

    def test_annotation_lock_held_elsewhere(self):
        """With `annotations.lock` held by flock(1), edits return at once & queue in order; `--wait` blocks, then drains."""
        self.state.mkdir(parents=True)
        with self.held(self.state / "annotations.lock"):
            self.run_gwsed("alpha", "beta")
            self.run_gwsed("beta", "gamma")
            time.sleep(0.2)
            self.assertEqual(self.jobs(), ["000000000001.job", "000000000002.job"])
            self.assertEqual((self.state / "000000000002.job").read_bytes(), b"beta\0gamma\0")
            self.assertEqual(self.popup.read_text(), "alpha")
            barrier = self.start("--wait")
            time.sleep(0.3)
            self.assertIsNone(barrier.poll())
        self.assertEqual(barrier.wait(timeout=15), 0)
        self.assertEqual((self.popup.read_text(), self.jobs()), ("gamma", []))

    def test_source_and_gtx_locks_held_elsewhere(self):
        for lock in (self.state / "sources.lock", self.wiki / "metadata"):
            self.state.mkdir(parents=True, exist_ok=True)
            before = self.source.read_text()
            with self.held(lock):
                edit = self.start(before, before + "x")
                time.sleep(0.3)
                self.assertIsNone(edit.poll(), lock)
                self.assertEqual(self.source.read_text(), before)
            self.assertEqual(edit.wait(timeout=15), 0)
            self.assertEqual(self.source.read_text(), before + "x")
        self.run_gwsed("--wait")
        self.assertEqual(self.popup.read_text(), "alphaxx")

    def test_concurrent_source_edits_are_serialised(self):
        (self.wiki / "other.md").write_text("one")
        with self.paused("pause-source"):
            first = self.start("alpha", "beta")
            eventually((self.home / "started-source").exists)
            # The first edit holds both locks, as flock(1) sees them; the second waits for it, searching nothing yet.
            self.assertFalse(self.free(self.state / "sources.lock") or self.free(self.wiki / "metadata"))
            second = self.start("beta", "gamma")
            time.sleep(0.3)
            self.assertIsNone(second.poll())
            self.assertEqual((self.home / "calls").read_text(), "2\n")
        self.assertEqual((first.wait(timeout=15), second.wait(timeout=15)), (0, 0))
        self.run_gwsed("--wait")
        self.assertEqual([path.read_text() for path in (self.source, self.database, self.popup)], ["gamma"] * 3)

    def test_killed_worker_is_reported_not_replayed(self):
        with self.paused():
            self.run_gwsed("alpha", "alpha#x")
            eventually((self.home / "pids").exists)
            for pid in map(int, reversed((self.home / "pids").read_text().split())):
                os.kill(pid, signal.SIGKILL)
            eventually(lambda: self.free(self.state / "annotations.lock"))
        self.assertEqual((self.state / "active").read_bytes(), b"alpha\0alpha#x\0")
        self.assertEqual(self.run_gwsed("--wait", status=1).stderr, b"Interrupted annotation rewrite: alpha \xe2\x86\x92 alpha#x\n")
        self.assertEqual(self.popup.read_text(), "alpha")
        self.assertFalse((self.state / "active").exists())
        self.run_gwsed("--wait")
        # A later edit's worker reports it too, without the barrier, & still runs its own job.
        self.seed(active=b"alpha\0never\0")
        self.run_gwsed("alpha#x", "omega")
        eventually(lambda: self.popup.read_text() == "alpha" and not self.jobs() and self.free(self.state / "annotations.lock"))
        self.assertEqual((self.state / "errors").read_bytes(), b"Interrupted annotation rewrite: alpha \xe2\x86\x92 never\n")

    def test_queue_left_by_the_shell_script(self):
        """State written by the Bash gwsed: numbered jobs of 2 NUL-terminated strings, lock files, an old error log."""
        self.seed(sources_lock=b"", annotations_lock=b"", diagnostics=b"", errors=b"",
                  **{"000000000007_job": b"alpha\0beta\0", "000000000008_job": b"beta\0gamma delta\0", "last-error_log": b"old\n"})
        self.run_gwsed("gamma delta", "epsilon")
        eventually(lambda: self.popup.read_text() == "epsilon")
        self.run_gwsed("--wait")
        self.assertEqual(self.jobs(), [])
        # The next job continues the numbering; malformed jobs are reported, never run or kept.
        self.seed(**{"000000000041_job": b"epsilon\0", "000000000042_job": b"a\0b\0c\0", "000000000043_job": b""})
        with self.held(self.state / "annotations.lock"):
            self.run_gwsed("alpha", "zeta")
            self.assertEqual(self.jobs()[-1], "000000000044.job")
        arrow = " \u2192 ".encode()
        self.assertEqual(self.run_gwsed("--wait", status=1).stderr,
                         b"Failed annotation rewrite: epsilon" + arrow + b"''\nFailed annotation rewrite: a" + arrow + b"b\n"
                         b"Failed annotation rewrite: c" + arrow + b"''\nFailed annotation rewrite: ''" + arrow + b"''\n")
        self.assertEqual((self.popup.read_text(), self.jobs()), ("epsilon", []))

    def test_unusable_queue_or_metadata(self):
        self.seed(foo_job=b"alpha\0q\0")
        with self.held(self.state / "annotations.lock"):
            result = self.run_gwsed("alpha", "beta", status=1)
        self.assertTrue(result.stderr.endswith(b"gwsed: could not queue annotation rewrite.\n"), result.stderr)
        (self.wiki / "metadata").rename(self.home / "away")
        for args in (("beta", "gamma"), ("--batch", "beta", "gamma")):
            self.assertEqual(self.run_gwsed(*args, status=1).stderr, os.fsencode(f"gwsed: {self.wiki}/metadata: No such file or directory\n"))
        self.assertEqual(self.source.read_text(), "beta")

    # Fixed in the port

    def test_http_upgrade_needs_no_shell_function(self):
        """The widening to the whole host was the Bash function `gwhttp`, which only an interactive shell exports."""
        self.source.write_text("http://example.com/a http://example.com/b http://user@example.com/c http://example.org/")
        self.run_gwsed("http://example.com/a", "https://example.com/a", sync=True)
        self.assertEqual(self.source.read_text(), "https://example.com/a https://example.com/b http://user@example.com/c http://example.org/")
        self.run_gwsed("http://user@example.com/c", "https://user@example.com/c", sync=True)
        self.assertEqual(self.source.read_text(), "https://example.com/a https://example.com/b http://user@example.com/c http://example.org/")
        self.run_gwsed("http://example.org/", "https://example.org/x", sync=True)  # not a plain upgrade: taken literally
        self.assertTrue(self.source.read_text().endswith(" https://example.org/x"))

    def test_closed_stdout_does_not_abandon_the_annotations(self):
        """`gwsed A B | head -1` used to die on the listing or the report, after the sources but before queueing the job."""
        (self.wiki / "many.md").write_text("Alpha alpha\n" * 20000)
        reader, writer = os.pipe()
        os.close(reader)
        try:
            edit = subprocess.run(["gwsed", "alpha", "beta"], cwd=self.home, env=self.env, stdout=writer, stderr=subprocess.PIPE, timeout=15)
        finally:
            os.close(writer)
        self.assertEqual((edit.returncode, edit.stderr), (0, b""))
        self.run_gwsed("--wait")
        self.assertEqual((self.source.read_text(), self.popup.read_text()), ("beta", "beta"))

    def test_long_file_lists_are_split(self):
        names = [self.wiki / f"{'directory' * 10}/{index:04d}-{'n' * 80}.md" for index in range(900)]
        names[0].parent.mkdir()
        for path in names:
            path.write_text("alpha")
        self.run_gwsed("alpha", "beta", sync=True)
        self.assertTrue(all(path.read_text() == "beta" for path in names))
        calls = [int(line) for line in (self.home / "calls").read_text().split()]
        self.assertEqual(sum(calls[:-1]), 903)  # every hit exactly once, then archive.hs again
        self.assertGreater(len(calls), 2)

    def test_shell_quote_is_printf_q(self):
        spec = importlib.util.spec_from_file_location("gwsed", SCRIPT)
        gwsed = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(gwsed)
        samples = ["", "plain", "a b", "it's", "#a#", "~a~", "a=~b:~", "é → x", "tab\there", "new\nline \x1b\x7f\a'\\", "\u0085", "\udcff a",
                   "https://example.com/a?b=c&d=e#f", "".join(map(chr, range(32, 127)))]
        for text in samples:
            bash = subprocess.run(["bash", "--norc", "-c", 'printf %q "$1"', "_", os.fsencode(text)], stdin=subprocess.DEVNULL,
                                  capture_output=True, env=dict(LANG="C.UTF-8"))
            self.assertEqual(os.fsencode(gwsed.shell_quote(text)), bash.stdout, repr(text))


if __name__ == "__main__":
    unittest.main()
