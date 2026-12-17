#!/usr/bin/env python3
"""Check gwa cache reuse and invalidation without reading the real wiki."""
import os
from pathlib import Path
import subprocess
import tempfile


GWA = Path(__file__).resolve().parents[1] / "gwa"
DUMP = r'''#!/bin/bash
echo run >> "$HOME/count"
cat "$HOME"/wiki/metadata/{me,full,half,auto}.gtx
if [[ -f $HOME/fail ]]; then exit 1; fi
if [[ -f $HOME/update ]]; then
    rm "$HOME/update"
    echo refreshed >> "$HOME/wiki/metadata/me.gtx"
fi
'''


def test_cache():
    with tempfile.TemporaryDirectory() as tmp:
        home = Path(tmp)
        metadata = home / "wiki/metadata"
        metadata.mkdir(parents=True)
        inputs = [metadata / f"{name}.gtx" for name in ("me", "full", "half", "auto")]
        for path in inputs:
            path.write_text(f"{path.stem} Original\n")
        dump = home / "annotation-dump"
        dump.write_text(DUMP)
        dump.chmod(0o700)
        env = dict(HOME=tmp, PATH=tmp + os.pathsep + os.environ["PATH"], LANG="C.UTF-8",
                   XDG_CACHE_HOME=str(home / "cache"))

        def count():
            return len((home / "count").read_text().splitlines())

        def run(*args, status=0):
            p = subprocess.run(["bash", GWA, *args], env=env, capture_output=True, timeout=15)
            assert p.returncode == status, (p, p.stderr)
            return p.stdout

        procs = [subprocess.Popen(["bash", GWA, "ME", "orig"], env=env, stdout=subprocess.PIPE)
                 for _ in range(5)]
        for proc in procs:
            assert proc.communicate(timeout=15)[0] == b"me Original\n" and not proc.returncode
        assert count() == 1
        assert run("https://gwern.net/full.*nal") == b"full Original\n"
        assert run("not present", status=1) == b"" and count() == 1

        for i, path in enumerate(inputs):
            # Atomic replacement with the same size and mtime must invalidate too.
            saved = path.stat()
            new = path.with_suffix(".tmp")
            new.write_text(f"{path.stem} Modified\n")
            os.utime(new, ns=(saved.st_atime_ns, saved.st_mtime_ns))
            new.replace(path)
            assert run(path.stem, "modified") == f"{path.stem} Modified\n".encode()
            assert count() == i + 2
        dump.write_text(DUMP + "echo rebuilt\n")
        assert b"rebuilt" in run() and count() == 6
        (home / "update").touch()
        inputs[0].write_text("new version\n")
        assert b"refreshed" in run() and count() == 8
        (home / "fail").touch()
        inputs[0].write_text("partial\n")
        assert run(status=2) == b""
        assert not (home / "cache/gwa/new").exists()
        (home / "fail").unlink()
        inputs[0].write_text("complete\n")
        assert run().startswith(b"complete\n") and count() == 10
        cache = home / "cache/gwa"
        assert len(list(cache.glob("dump-*"))) == 1
        assert not any(f.stat().st_mode & 0o077 for f in cache.iterdir())


if __name__ == "__main__":
    test_cache()
