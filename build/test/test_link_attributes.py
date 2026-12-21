#!/usr/bin/env python3
"""Opt-in link audit on a disposable page, separate from the sync lints."""
from pathlib import Path
import subprocess
import sys
import tempfile

exe = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory() as temp:
    path = Path(temp) / "page.md"
    original = b"""[A](/one){.link-tag .directory-indexes-upwards rel="tag"}
[B](/two){.icon-z .icon-a}
[C](/three){.directory-indexes-upwards .link-tag rel="tag"}
[D](/four){link-icon-type="text" link-icon-color="red"}
[E](/five){data-k="1" k="2"}
[F](/six){k="1" data-k="1"}
[G](/seven){data-rel="custom" rel="tag"}
`x`{.python .bash} ![image](/image.png){.z .a}
"""
    path.write_bytes(original)
    def lint(*args):
        return subprocess.check_output([exe, *args, path.name], text=True, cwd=temp)
    assert lint() == ""
    result = lint("--link-attributes").splitlines()
    assert result == [
        "page.md: noncanonical link attribute order on /one",
        "page.md: review link attribute order on /two",
        "page.md: noncanonical link attribute order on /four",
        "page.md: duplicate HTML attribute data-k on /five",
        "page.md: duplicate HTML attribute data-k on /six",
    ], result
    assert path.read_bytes() == original
