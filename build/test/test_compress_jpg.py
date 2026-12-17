#!/usr/bin/env python3
"""Exercise the JPEG scheduler without real photos or compression tools."""
from pathlib import Path
import os
import subprocess
import tempfile

SCRIPT = Path(__file__).resolve().parents[1] / "compressJPG"


def test_compress_jpg():
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        env = dict(PATH=tmp + os.pathsep + os.environ["PATH"], HOME=tmp)

        def stub(name, body):
            tool = root / name
            tool.write_text("#!/bin/bash\nset -eu\n" + body)
            tool.chmod(0o700)

        def run(*args, status=0):
            p = subprocess.run(["bash", SCRIPT, *args], env=env, cwd=tmp, capture_output=True, timeout=20)
            assert p.returncode == status, (args, p)
            return p.stdout

        stub("file", 'echo image/jpeg\n')
        stub("exiftool", '''echo checking >> checks
if [[ -f failed ]]; then exit 1; fi
if [[ -f gps ]]; then echo photo.jpg; else exit 2; fi
''')
        stub("jpegtran", '''[[ $1 == -copy && $2 == all && $5 == -outfile ]]
[[ ! -f gps || -f force ]]
printf 'started\\n' >> log
cp -- "$7" "$6"
''')
        stub("mogrify", '''[[ $1 == -quality && $2 == 60 ]]
if grep -q fail "$3"; then exit 9; fi
if [[ -f require_overlap ]]; then
    for (( i=0; i<100; i++ )); do
        (( $(wc -l < log) >= 4 )) && break
        sleep .025
    done
    (( $(wc -l < log) >= 4 ))
fi
if [[ -f serial ]]; then mkdir lock; sleep .03; rmdir lock; fi
printf 'done\\n' >> log
printf x >"$3"
''')
        names = ["one.jpg", "two two.jpeg", "three\nthree.jpg", "-four.jpg", "five.JPG"]
        for name in names:
            (root / name).write_bytes(b"original")

        (root / "gps").touch()
        run(*names, status=3)
        assert not (root / "log").exists()
        assert all((root / f).read_bytes() == b"original" for f in names)
        (root / "gps").unlink()
        (root / "failed").touch()
        run(*names, status=3)
        assert not (root / "log").exists()
        (root / "failed").unlink()
        (root / "require_overlap").touch()
        run()
        (root / "require_overlap").unlink()
        assert (root / "checks").read_text().count("checking") == 3
        assert all((root / f).with_suffix(".jpg").read_bytes() == b"x" for f in names)
        (root / "one.jpg").write_bytes(b"fail")
        run("one.jpg", "five.jpg", status=9)
        assert (root / "one.jpg").read_bytes() == b"fail"
        assert (root / "log").read_text().count("done") == 6
        (root / "serial").touch()
        run("five.jpg", "./five.jpg")
        (root / "five.jpeg").write_bytes(b"conflict")
        run("five.jpeg", "five.jpg", status=2)
        assert (root / "five.jpeg").read_bytes() == b"conflict"
        (root / "gps").touch()
        (root / "force").touch()
        run("--force", "five.jpg")
        assert (root / "checks").read_text().count("checking") == 6


if __name__ == "__main__":
    test_compress_jpg()
