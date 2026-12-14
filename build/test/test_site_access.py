#!/usr/bin/env python3
"""Run the sync access checks with local fixtures and no network requests."""
import os
import re
import subprocess
from pathlib import Path
import sys
import tempfile
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import site_access as access


def rejected(action):
    try:
        action()
    except SystemExit as exc:
        assert exc.code and "never-log" not in str(exc)
        return
    raise AssertionError("Invalid result was accepted")


def check():
    # Exercise the real dry run on a local destination. No uploads or deletions.
    sync = (Path(__file__).resolve().parents[1] / "sync.sh").read_text()
    drift = re.search(r"^    report_misc_drift.*?^    \)", sync, re.M | re.S)[0]
    for folder in ("doc/www/misc", "target/doc/www/misc"):
        Path(folder).mkdir(parents=True)
        (Path(folder) / "common").touch()
    Path("doc/www/misc/local").touch()
    extra = Path("target/doc/www/misc/never-log")
    extra.touch()
    result = subprocess.run(["bash", "-ec", "REMOTE=target/\n" + drift + "\nreport_misc_drift"],
                            capture_output=True, text=True, check=True)
    assert "misc/ = 1" in result.stdout and "never-log" not in result.stdout
    assert extra.is_file() and not extra.with_name("local").exists()

    source = access.CANARY
    source.parent.mkdir()
    staged = access.SITE / source
    staged.parent.mkdir(parents=True)
    data = b"Canary token: `" + b"b" * 128 + b"`.\n<!-- keep -->\n"
    note = b"<!-- update .htpasswd\nnever-log -->"
    source.write_bytes(data + note)
    staged.symlink_to(source.resolve())
    staged.with_suffix("").write_bytes(data + note)
    access.prepare()
    assert source.read_bytes() == data + note
    assert not staged.is_symlink() and staged.read_bytes() == data
    assert staged.with_suffix("").read_bytes() == data
    sitemap = access.SITE / "sitemap.xml"
    sitemap.write_bytes(b"<urlset/>")
    preview = staged.with_suffix(".md.html")
    for unsafe in [data + note, b"missing"]:
        preview.write_bytes(unsafe)
        rejected(access.check_build)
    preview.write_bytes(data)
    access.check_build()
    sitemap.write_bytes(b"<loc>https://gwern.net/doc/www/misc/test</loc>")
    rejected(access.check_build)

    with patch.object(access.http.client, "HTTPSConnection") as https:
        connection = https.return_value
        response = connection.getresponse.return_value
        response.read.return_value = b"never-log"
        response.length = 0
        response.getheader.side_effect = lambda name, default=None: (
            'Basic realm="Non-Public Pages"' if name == "WWW-Authenticate" else default)
        connection.request.side_effect = lambda method, path, headers: setattr(
            response, "status", 403 if path == "/doc/www/misc/" else 401)
        access.check_live()
        assert connection.request.call_count == 6
        for request in connection.request.call_args_list:
            assert set(request.kwargs["headers"]) <= {"Accept"}
        connection.request.side_effect = None
        for status in (200, 301, 403, 500):
            response.status = status
            rejected(access.check_live)
        response.status = 401
        response.read.return_value = access.marker() + b"never-log"
        rejected(access.check_live)
        response.read.return_value = b"never-log"
        response.getheader.side_effect = None
        response.getheader.return_value = ""
        rejected(access.check_live)
        connection.request.side_effect = TimeoutError("never-log")
        rejected(access.check_live)


if __name__ == "__main__":
    previous = Path.cwd()
    with tempfile.TemporaryDirectory() as tmp:
        try:
            os.chdir(tmp)
            check()
        finally:
            os.chdir(previous)
