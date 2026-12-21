#!/usr/bin/env python3
"""Exercise linkExtractor against a miniature wiki and unrelated files."""
import os
from pathlib import Path
import subprocess
import sys
import tempfile

exe = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory() as home:
    wiki = Path(home) / "wiki"
    for name in ["one/index.md", "two/index.md", "two/A, B's.md"]:
        page = wiki / name
        page.parent.mkdir(parents=True, exist_ok=True)
        page.write_text("[section](#s) [elsewhere](/other)\n")
    standalone = Path(home) / "outside.md"
    standalone.write_text("[section](#s)\n")
    (wiki / "one/local.html").write_text('<a href="#s">section</a>')

    def extract(*args, text="", cwd=wiki):
        return subprocess.check_output([exe, *args], cwd=cwd, env=dict(os.environ, HOME=home),
                                       text=True, input=text).splitlines()

    flag = "--print-filenames"
    for args in [(), (flag,)]:
        assert extract(*args, text="[link](/p)") == ["/p"]
        assert extract(*args, text='<a href="/q">q</a>') == ["/q"]
        assert extract(*args) == []
    assert extract("./one/index.md", "two/index.md") == ["/one/index#s", "/other", "/two/index#s", "/other"]
    assert extract(flag, "two/A, B's.md") == ["two/A, B's.md:/two/A-Bs#s", "two/A, B's.md:/other"]
    assert extract(wiki / "one/index.md", cwd=home) == ["/one/index#s", "/other"]
    assert extract("index.md", "../two/index.md", cwd=wiki / "one") == [
        "/one/index#s", "/other", "/two/index#s", "/other"]
    copy = Path(home) / "copy"
    for name in ["doc/t/index.md", "doc/s/index.md"]:
        page = copy / name
        page.parent.mkdir(parents=True)
        page.write_text("[section](#s)\n")
    assert extract("doc/t/index.md", "doc/s/index.md", cwd=copy) == ["/doc/t/index#s", "/doc/s/index#s"]
    assert extract(standalone, "one/local.html") == ["/outside#s", "/local#s"]
