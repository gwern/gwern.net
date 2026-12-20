#!/usr/bin/env python3
"""Exercise gwsed with a disposable wiki and a controllable annotation writer."""
from pathlib import Path
import fcntl
import os
import subprocess
import tempfile
import time

SCRIPT = Path(__file__).resolve().parents[1] / "gwsed.sh"
WRITER = r'''#!/usr/bin/env python3
from pathlib import Path
import fcntl
import os
import sys
import time

old, new, *files = sys.argv[1:]
home = Path.home()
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
        (home / "started").touch()
        deadline = time.monotonic() + 30
        while (home / "pause").exists():
            assert time.monotonic() < deadline
            time.sleep(0.02)
        if (home / "fail").exists():
            sys.exit("simulated annotation failure")
    path.write_text(path.read_text().replace(old, new))
'''


def eventually(condition):
    deadline = time.monotonic() + 15
    while not condition():
        assert time.monotonic() < deadline, "background rewrite timed out"
        time.sleep(0.02)


def test_rewrites():
    with tempfile.TemporaryDirectory() as tmp:
        home = Path(tmp)
        wiki = home / "wiki"
        popup = wiki / "metadata/annotation/odd 'name'\nfile.html"
        popup.parent.mkdir(parents=True)
        (wiki / "metadata/archive.hs").touch()
        backup = wiki / "metadata/changeMetadata-backup-123/half.gtx"
        backup.parent.mkdir()
        backup.write_text("alpha")
        backlinks = wiki / "metadata/backlinks.hs"
        backlinks.write_text("alpha")
        database = wiki / "metadata/half.gtx"
        database.write_text("alpha")
        source = wiki / "page.md"
        source.write_text("alpha")
        popup.write_text("alpha")
        writer = home / "stringReplace"
        writer.write_text(WRITER)
        writer.chmod(0o700)
        env = dict(HOME=tmp, PATH=tmp + os.pathsep + os.environ["PATH"], LANG="C.UTF-8")

        def run(*args, sync=False, status=0):
            result = subprocess.run(["bash", SCRIPT, *args], cwd=home, capture_output=True, timeout=15,
                                    env=dict(env, GWSED_SYNC="1" if sync else ""))
            assert result.returncode == status, (args, result)
            return result

        # Captured pipes must close while the first annotation write is still blocked.
        pause = home / "pause"
        pause.touch()
        try:
            run("alpha", "beta")
            for directory in (".local", ".local/state", ".local/state/gwsed"):
                assert (home / directory).stat().st_mode & 0o777 == 0o700
            assert database.read_text() == "beta"
            # An annotation worker waiting on the test fixture cannot
            # keep the GTX lock after the foreground command returns.
            fd = os.open(wiki / "metadata", os.O_RDONLY | os.O_DIRECTORY)
            try:
                fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
            finally:
                os.close(fd)
            assert backup.read_text() == backlinks.read_text() == "alpha"
            eventually((home / "started").exists)
            run("beta\tgamma")
            assert source.read_text() == "gamma" and popup.read_text() == "alpha"
        finally:
            pause.unlink()
        # Check autonomous progress before --wait, which can itself drain queued jobs.
        eventually(lambda: popup.read_text() == "gamma")
        run("--wait")
        popup.write_text("only in HTML")
        run("only in HTML", "updated")
        run("--wait")
        assert popup.read_text() == "updated"
        run("updated", "synchronous", sync=True)
        assert popup.read_text() == "synchronous"
        run("alpha", "sync-test", sync=True)
        assert backup.read_text() == "alpha"

        (home / "fail").touch()
        run("synchronous", "failed")
        assert b"simulated annotation failure" in run("--wait", status=1).stderr
        assert popup.read_text() == "synchronous"
        run("--wait")  # A failed, possibly partial edit must not be silently retried.


def test_sitewide():
    with tempfile.TemporaryDirectory() as tmp:
        home = Path(tmp)
        wiki = home / "wiki"
        build = wiki / "static/build"
        build.mkdir(parents=True)
        (build / "rewrite_sitewide.py").symlink_to(SCRIPT.with_name("rewrite_sitewide.py"))
        (build / "test").mkdir()
        excluded = build / "test/rules.md"
        excluded.write_bytes(b"alpha")
        # Sync's literal URL cleanups must leave the tracking fixtures intact.
        tracking = build / "Metadata/URLCruft.hs"
        tracking.parent.mkdir()
        tracking.write_bytes(b"alpha")
        rules = b"alpha\tbeta\nbeta\tomega\n.*\tliteral\nab\tx\n"
        (home / "rules").write_bytes(rules)
        mock = home / "runghc"
        mock.write_text('#!/bin/bash\ncat "$HOME/rules"\n')
        mock.chmod(0o700)
        env = dict(HOME=tmp, PATH=tmp + os.pathsep + os.environ["PATH"], LANG="C.UTF-8")

        def run(*args, ok=True):
            p = subprocess.run(["bash", SCRIPT, *(args or ["--sitewide"])], cwd=home, env=env,
                               capture_output=True, timeout=15)
            assert (p.returncode == 0) == ok, p

        popup = wiki / "metadata/annotation/odd\nname.html"
        popup.parent.mkdir(parents=True)
        article = home / "two words.md"
        archive = wiki / "metadata/archive.hs"
        large = wiki / "metadata/full.gtx"
        backup = wiki / "metadata/changeMetadata-backup-123/full.gtx"
        backup.parent.mkdir()
        backup.write_bytes(b"alpha beta")
        article.write_bytes(b"alpha beta .*")
        popup.write_bytes(b"alpha")
        padding = b"unchanged\r\n" * 15000
        large.write_bytes(padding + b"alpha\r\n.* alpha")
        archive.write_bytes(b"alpha")
        run()
        assert article.read_bytes() == b"omega omega literal"
        assert popup.read_bytes() == archive.read_bytes() == b"omega"
        assert large.read_bytes() == padding + b"omega\r\nliteral omega"
        assert excluded.read_bytes() == tracking.read_bytes() == b"alpha"
        assert backup.read_bytes() == b"alpha beta"
        # Sync's literal groups can delete, cascade, and repeat a key.
        # archive.hs gets a second pass for EACH rule, including overlaps.
        archive.write_bytes(b"xxxx")
        popup.write_bytes(b"alpha--!")
        run("--batch", "xx", "x", "alpha", "beta", "--", "", "beta", "alpha", "alpha", "z", "!", "")
        assert backup.read_bytes() == b"alpha beta"
        assert popup.read_bytes() == b"z" and archive.read_bytes() == b"x"
        assert tracking.read_bytes() == b"alpha"
        for args in [(), ("a",), ("", "a"), ("a", "aa"), ("a", "b\nc"), ("a", "b\tc")]:
            run("--batch", *args, ok=False)
        article.write_bytes(b"alpha")
        (home / "rules").write_bytes(rules + b"extra\textra-extra\n")
        run(ok=False)
        assert article.read_bytes() == b"alpha"
        (home / "rules").write_bytes(rules)
        mock.write_text('#!/bin/bash\ncat "$HOME/rules"\nexit 2\n')
        run(ok=False)
        assert article.read_bytes() == b"alpha"
        mock.write_text('#!/bin/bash\ncat "$HOME/rules"\n')
        rg = home / "rg"
        rg.write_text('#!/bin/bash\nprintf "%s\\0" "$HOME/two words.md"\nexit 2\n')
        rg.chmod(0o700)
        run(ok=False)
        assert article.read_bytes() == b"alpha"


if __name__ == "__main__":
    test_rewrites()
    test_sitewide()
