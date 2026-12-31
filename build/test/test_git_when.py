#!/usr/bin/env python3
"""`git when` finds the commits which added & removed a string, in a disposable repository. CC0."""
from pathlib import Path
import os
import subprocess
import tempfile

TOOL = Path(__file__).resolve().parents[1] / "git-when"


def test_git_when():
    with tempfile.TemporaryDirectory(prefix="git when ") as temp:
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        env.update(GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_SYSTEM=os.devnull, GIT_AUTHOR_NAME="t", GIT_AUTHOR_EMAIL="t@example.org",
                   GIT_COMMITTER_NAME="t", GIT_COMMITTER_EMAIL="t@example.org")

        def git(*args):
            subprocess.run(["git", *args], cwd=temp, env=env, check=True, capture_output=True)

        def when(*args, cwd=temp):
            p = subprocess.run([TOOL, *args], cwd=cwd, env=env, text=True, capture_output=True, timeout=60)
            assert "Traceback" not in p.stderr, p.stderr
            return p.returncode, [(line.split()[0], line.split()[-1]) for line in p.stdout.splitlines()], p.stderr

        git("init", "-q")
        sub = Path(temp, "sub")
        sub.mkdir()
        for i in range(1, 31):
            lines = [str(i), "ORIGINAL", *(["LATER"] if i >= 7 else []), *(["GONE"] if 9 <= i < 20 else [])]
            Path(sub, "a [b].txt").write_text("\n".join(lines))
            git("add", "-A")
            git("commit", "-qm", f"c{i}")
        name = "sub/a [b].txt"
        assert when("ORIGINAL", name) == (0, [("added:", "c1")], "")
        assert when("LATER", name) == (0, [("added:", "c7")], "")
        assert when("GONE", name) == (0, [("added:", "c9"), ("removed:", "c20")], "")
        assert when("LATER", "a [b].txt", cwd=sub) == (0, [("added:", "c7")], "")
        for args, message in ((("NEVER", name), "nor in 30 of its 30 versions"), (("x", "nofile"), "no commits touch"), ((), "Usage:")):
            code, found, error = when(*args)
            assert code == 1 and not found and message in error, (args, code, found, error)


if __name__ == "__main__":
    test_git_when()
    print("OK")
