#!/usr/bin/env python3
"""Exercise the real `linkArchive.sh` attempt sequence (live, patient retry, Internet Archive copies) offline.

The script runs unmodified in a sandbox directory. `curl`, `docker`, `sleep` and `linkArchiveCheck.py` are replaced by
stubs driven by environment variables, so no network, container or browser is used; every capture the script asks
for is logged, and the snapshot check accepts or rejects by the URL it is told the snapshot is of. Silent on success.
"""

from pathlib import Path
import hashlib
import os
import shutil
import stat
import subprocess
import sys
import tempfile

BUILD = Path(__file__).resolve().parents[1]

CURL = r"""#!/bin/bash
# status for `--write-out %{http_code}`, a MIME type for `--write-out %{content_type}`, nothing for a plain fetch
url="${@: -1}"; args="$*"
case "$url" in *web.archive.org*) status=200 ;; *) status="${STUB_LIVE_STATUS:-200}" ;; esac
case "$args" in *http_code*) printf '%s' "$status" ;; *content_type*) printf 'text/html' ;; esac
"""

DOCKER = r"""#!/bin/bash
# `docker run … singlefile URL …`: log the URL, and emit a snapshot unless told this source captures as nothing
while [ $# -gt 0 ]; do if [ "$1" = singlefile ]; then url="$2"; break; fi; shift; done
echo "$url" >> "$STUB_LOG"
if [ -n "$STUB_EMPTY_REGEX" ] && [[ "$url" =~ $STUB_EMPTY_REGEX ]]; then exit 0; fi
printf '<html><title>Stub</title><body>'; head -c 2000 /dev/zero | tr '\0' 'x'; printf '</body></html>'
"""

CHECKER = r"""#!/bin/bash
# `--wayback URL` lists the configured candidates; otherwise reject the snapshot if its `--url` matches the reject pattern
if [ "$1" = --wayback ]; then [ -n "$STUB_WAYBACK" ] && printf '%s\n' $STUB_WAYBACK; exit 0; fi
url=""; while [ $# -gt 0 ]; do if [ "$1" = --url ]; then url="$2"; fi; shift; done
if [ -n "$STUB_REJECT_REGEX" ] && [[ "$url" =~ $STUB_REJECT_REGEX ]]; then echo "stub: rejected" >&2; exit 1; fi
exit 0
"""

IA1 = "https://web.archive.org/web/2020if_/http://example.org/essay"
IA2 = "https://web.archive.org/web/2015if_/http://example.org/essay"
URL = "http://example.org/essay"


def executable(path, text):
    path.write_text(text)
    path.chmod(path.stat().st_mode | stat.S_IXUSR)


def main():
    failures = []
    sha1 = hashlib.sha1((URL + "\n").encode()).hexdigest()  # the script's `sed | cut` pipeline appends a newline, as `LinkArchive.hs` expects
    expected_path = f"doc/www/example.org/{sha1}.html"

    def run(name, want_status, want_captures, want_file, args=("--no-preview", URL), **env):
        with tempfile.TemporaryDirectory() as tmp:
            box = Path(tmp)
            (box / "static/build").mkdir(parents=True); (box / "doc/www").mkdir(parents=True); (box / "bin").mkdir()
            shutil.copy(BUILD / "linkArchive.sh", box / "static/build/linkArchive.sh")
            (box / "static/build/linkArchive-killsticky.js").write_text("")
            executable(box / "static/build/linkArchiveCheck.py", CHECKER)
            executable(box / "bin/curl", CURL); executable(box / "bin/docker", DOCKER)
            executable(box / "bin/sleep", "#!/bin/bash\nexit 0\n")
            log = box / "captures.log"; log.write_text("")
            environment = {**os.environ, "PATH": f"{box / 'bin'}:{os.environ['PATH']}", "STUB_LOG": str(log),
                           **{f"STUB_{key.upper()}": value for key, value in env.items()}}
            for inherited in ("LINKARCHIVE_ATTEMPT", "LINKARCHIVE_FETCH", "LINKARCHIVE_PATIENT"): environment.pop(inherited, None)
            result = subprocess.run(["./static/build/linkArchive.sh", *args], cwd=box, env=environment, capture_output=True, text=True, timeout=120)
            captures = log.read_text().split()
            saved = sorted(str(p.relative_to(box)) for p in (box / "doc/www").rglob("*") if p.is_file())
            if result.returncode != want_status: failures.append(f"{name}: exit {result.returncode}, want {want_status}")
            if captures != want_captures: failures.append(f"{name}: captures {captures}, want {want_captures}")
            if want_file:
                if result.stdout != expected_path: failures.append(f"{name}: printed {result.stdout!r}, want {expected_path!r}")
                if saved != [expected_path]: failures.append(f"{name}: files {saved}, want only {expected_path}")
            else:
                if result.stdout: failures.append(f"{name}: printed {result.stdout!r}, want nothing")
                if saved: failures.append(f"{name}: left files behind: {saved}")
            Path(f"/tmp/{sha1}.html").unlink(missing_ok=True)

    run("live page is fine: one capture", 0, [URL], True)
    run("curl is refused (403) but the browser capture is fine", 0, [URL], True, live_status="403")
    run("dead (404), no IA copy: no capture at all", 2, [], False, live_status="404")
    run("dead (404): newest IA copy is saved under the original URL's path", 0, [IA1], True, live_status="404", wayback=f"{IA1} {IA2}")
    run("dead (404): newest IA copy rejected, the older one is used", 0, [IA1, IA2], True,
        live_status="404", wayback=f"{IA1} {IA2}", reject_regex="/2020if_/")
    run("dead live page, empty IA fallback remains retryable", 6, [IA1], False,
        live_status="404", wayback=IA1, empty_regex="web.archive.org")
    run("rate-limited (429): retried, then reported", 7, [], False, live_status="429")
    run("live snapshot rejected: one patient retry, then the IA copy", 0, [URL, URL, IA1], True,
        wayback=IA1, reject_regex="^http://example")
    run("live capture comes back empty: retry, then the IA copy", 0, [URL, URL, IA1], True, wayback=IA1, empty_regex="^http://example")
    run("everything rejected: nothing is kept", 5, [URL, URL, IA1, IA2], False, wayback=f"{IA1} {IA2}", reject_regex=".")
    run("--check never archives", 0, [], False, args=("--check", URL))

    # A fragment belongs to the result, never to the on-disk key. A lookup
    # miss, including one with a fragment, must not look like a captured URL.
    with tempfile.TemporaryDirectory() as tmp:
        box = Path(tmp)
        archive = box / expected_path
        archive.parent.mkdir(parents=True)
        for extension in (None, ".html", ".pdf"):
            if extension:
                archive = archive.with_suffix(extension)
                archive.write_bytes(b"small snapshot")
            for fragment in ("", "#", "#one", "#one#two"):
                for mode in ("--check", "--dry-run"):
                    if mode == "--check":
                        expected = str(archive.relative_to(box)) + fragment if extension else ""
                    else:
                        expected = str(archive.relative_to(box).with_suffix(".*")) if extension else expected_path
                    result = subprocess.run([BUILD / "linkArchive.sh", mode, URL + fragment], cwd=box,
                                            capture_output=True, text=True, timeout=5, check=True)
                    if result.stdout != expected:
                        failures.append(f"{mode} {fragment!r}: got {result.stdout!r}, want {expected!r}")
            if extension:
                assert archive.read_bytes() == b"small snapshot"
                archive.unlink()

    if failures:
        print("\n".join(failures), file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
