#!/usr/bin/env python3
"""Exercise gwsed with a disposable wiki and a controllable annotation writer."""
from pathlib import Path
import os
import subprocess
import tempfile
import time

SCRIPT = Path(__file__).resolve().parents[1] / "gwsed.sh"
WRITER = r'''#!/usr/bin/env python3
from pathlib import Path
import sys
import time

old, new, *files = sys.argv[1:]
home = Path.home()
for name in files:
    path = Path(name)
    assert path.is_relative_to(home)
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

        (home / "fail").touch()
        run("synchronous", "failed")
        assert b"simulated annotation failure" in run("--wait", status=1).stderr
        assert popup.read_text() == "synchronous"
        run("--wait")  # A failed, possibly partial edit must not be silently retried.


if __name__ == "__main__":
    test_rewrites()
