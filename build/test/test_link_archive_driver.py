#!/usr/bin/env python3
"""Exercise the real `linkArchive.py` attempt sequence (live, patient retry, Internet Archive copies) offline.

The program runs unmodified in a sandbox directory (with `$HOME` & `$TMPDIR` inside it). `curl`, `wget`, `docker`,
`compressPDF`, `x-www-browser` and `linkArchiveCheck.py` are replaced by stubs driven by environment variables, and
`time.sleep` by a recorder, so no network, container, browser or waiting is used; every capture the program asks for is
logged, and the snapshot check accepts or rejects by the URL it is told the snapshot is of. Silent on success.
"""

from pathlib import Path
import hashlib
import os
import shutil
import signal
import stat
import subprocess
import sys
import tempfile
import time

BUILD = Path(__file__).resolve().parents[1]

CURL = r"""#!/bin/bash
# status for `--write-out %{http_code}`, a MIME type for `--write-out %{content_type}`, a page body for a plain fetch
url="${@: -1}"; args="$*"
if [ -n "$STUB_CURL_FAIL" ] && [[ "$args" == *"$STUB_CURL_FAIL"* ]]; then exit 7; fi
if [ -n "$STUB_IA_REFUSES" ] && [[ "$url" == *web.archive.org* ]]; then echo "$url" >> "$STUB_LOG.refused"; exit 7; fi
case "$url" in *web.archive.org*) status=200 ;; *) status="${STUB_LIVE_STATUS:-200}" ;; esac
case "$args" in *http_code*) printf '%s' "$status" ;; *content_type*) printf '%s' "${STUB_MIME:-text/html}" ;; *) printf '%s' "$STUB_BODY" ;; esac
"""

WGET = r"""#!/bin/bash
# `wget … URL --output-document=FILE`: log the URL, and 'download' a PDF
for arg in "$@"; do case "$arg" in http*) echo "$arg" >> "$STUB_LOG" ;; --output-document=*) printf '%%PDF-1.4 stub' > "${arg#*=}" ;; esac; done
"""

DOCKER = r"""#!/bin/bash
# `docker run … singlefile URL …`: log the URL & the arguments, and emit a snapshot unless told this source captures as nothing
if [ "$1" = rm ]; then echo "${@: -1}" >> "$STUB_LOG.removed"; exit 1; fi   # as if `--rm` had already removed it
echo "$*" >> "$STUB_LOG.args"
while [ $# -gt 0 ]; do if [ "$1" = singlefile ]; then url="$2"; break; fi; shift; done
echo "$url" >> "$STUB_LOG"
if [ -n "$STUB_HANG" ]; then exec /bin/sleep 60; fi
if [ -n "$STUB_EMPTY_REGEX" ] && [[ "$url" =~ $STUB_EMPTY_REGEX ]]; then exit 0; fi
printf '<html><title>Stub</title><body>'; head -c 2000 /dev/zero | tr '\0' 'x'; printf '</body></html>'
"""

CHECKER = r"""#!/bin/bash
# `--wayback URL` lists the configured candidates; otherwise reject the snapshot if its `--url` matches the reject pattern
if [ "$1" = --wayback ]; then [ -n "$STUB_INDEX_DOWN" ] && exit 3; [ -n "$STUB_WAYBACK" ] && printf '%s\n' $STUB_WAYBACK; exit 0; fi
url=""; while [ $# -gt 0 ]; do if [ "$1" = --url ]; then url="$2"; fi; shift; done
if [ -n "$STUB_REJECT_REGEX" ] && [[ "$url" =~ $STUB_REJECT_REGEX ]]; then echo "stub: rejected" >&2; exit 1; fi
exit 0
"""

BROWSER = r"""#!/bin/bash
echo "browser noise"; echo "$*" >> "$STUB_LOG.browser"
"""

# run `main()` of the copy in the sandbox, recording instead of sleeping
RUNNER = """import os, sys, time
time.sleep = lambda seconds: open(os.environ["STUB_LOG"] + ".sleeps", "a").write(f"{seconds}\\n")
sys.path.insert(0, "static/build")
import linkArchive
sys.exit(linkArchive.main(sys.argv[1:]))"""

IA1 = "https://web.archive.org/web/2020if_/http://example.org/essay"
IA2 = "https://web.archive.org/web/2015if_/http://example.org/essay"
URL = "http://example.org/essay"


def executable(path, text):
    path.write_text(text)
    path.chmod(path.stat().st_mode | stat.S_IXUSR)


def archive_path(url, extension=".html"):
    """`doc/www/$DOMAIN/$SHA1.$EXT`: the hash input ends in a newline & omits the fragment, as `LinkArchive.hs` expects."""
    base = url.split("#")[0]
    return f"doc/www/{base.split('/')[2]}/{hashlib.sha1((base + chr(10)).encode()).hexdigest()}{extension}"


def main():
    failures = []
    expected_path = archive_path(URL)

    def run(name, want_status, want_captures, want_file, args=("--no-preview", URL), seed=None, root=True, sleeps=None, docker=(),
            browser=None, kill=False, refused=None, **env):
        """Run the program in a fresh sandbox. `want_file`: False, or the path it must print (minus fragment) & leave as the only archive file."""
        want_file = expected_path if want_file is True else want_file
        with tempfile.TemporaryDirectory() as tmp:
            box = Path(tmp)
            for directory in ("static/build", "bin", "home", "tmp") + (("doc/www",) if root else ()): (box / directory).mkdir(parents=True)
            for name in ("linkArchive.py", "messages.py"):
                shutil.copy(BUILD / name, box / "static/build" / name)
            (box / "static/build/linkArchive-killsticky.js").write_text("")
            executable(box / "static/build/linkArchiveCheck.py", CHECKER)
            for tool, text in (("curl", CURL), ("wget", WGET), ("docker", DOCKER), ("x-www-browser", BROWSER),
                               ("compressPDF", "#!/bin/bash\necho noise; exit 1\n")):
                executable(box / "bin" / tool, text)
            if seed: (box / seed).parent.mkdir(parents=True); (box / seed).write_bytes(b"small snapshot")
            log = box / "captures.log"
            logged = lambda suffix: Path(f"{log}{suffix}").read_text().splitlines() if Path(f"{log}{suffix}").exists() else []
            # (exported shell functions of an interactive environment could shadow the stubs)
            environment = {**{key: value for key, value in os.environ.items() if not key.startswith("BASH_FUNC_")},
                           "PATH": f"{box / 'bin'}:{os.environ['PATH']}", "HOME": str(box / "home"), "TMPDIR": str(box / "tmp"),
                           "STUB_LOG": str(log), **{f"STUB_{key.upper()}": value for key, value in env.items() if key != "DRY_RUN"},
                           **{key: value for key, value in env.items() if key == "DRY_RUN"}}
            process = subprocess.Popen([sys.executable, "-c", RUNNER, *args], cwd=box, env=environment,
                                       stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
            if kill:  # once the capture has started, kill the program as `timeout` would
                deadline = time.time() + 30
                while not logged("") and time.time() < deadline: time.sleep(0.05)
                process.send_signal(signal.SIGTERM)
            try:
                stdout, _ = process.communicate(timeout=20 if kill else 120)
            except subprocess.TimeoutExpired:  # (the stub capture would hang for 60s)
                process.kill(); stdout, _ = process.communicate()
                failures.append(f"{name}: still running")
            captures = logged("")
            saved = sorted(str(p.relative_to(box)) for p in (box / "doc").rglob("*") if p.is_file()) if (box / "doc").exists() else []
            if process.returncode != want_status: failures.append(f"{name}: exit {process.returncode}, want {want_status}")
            if captures != want_captures: failures.append(f"{name}: captures {captures}, want {want_captures}")
            if want_file:
                fragment = "#" + args[-1].split("#", 1)[1] if "#" in args[-1] else ""
                if stdout != want_file + fragment: failures.append(f"{name}: printed {stdout!r}, want {want_file + fragment!r}")
                if saved != [want_file]: failures.append(f"{name}: files {saved}, want only {want_file}")
            else:
                if stdout: failures.append(f"{name}: printed {stdout!r}, want nothing")
                if saved != ([seed] if seed else []): failures.append(f"{name}: left files behind: {saved}")
                if (box / "doc/www").exists() and [p for p in (box / "doc/www").iterdir() if not seed]:
                    failures.append(f"{name}: left a domain directory behind")
            if list((box / "tmp").iterdir()): failures.append(f"{name}: left scratch files behind: {list((box / 'tmp').iterdir())}")
            if sleeps is not None and logged(".sleeps") != sleeps: failures.append(f"{name}: slept {logged('.sleeps')}, want {sleeps}")
            if refused is not None and len(logged(".refused")) != refused: failures.append(f"{name}: contacted IA {logged('.refused')}, want {refused}×")
            # killing the Docker client does not stop its container, so every container must be named & then force-removed:
            containers = [(line.split("--name ", 1) + [""])[1].split(" ")[0] for line in logged(".args")]
            if "" in containers or len(set(containers)) != len(containers) or logged(".removed") != containers:
                failures.append(f"{name}: containers {containers}, but force-removed {logged('.removed')}")
            for index, wanted in enumerate(docker):
                given = (logged(".args") + [""] * len(docker))[index]
                if not all(option in given for option in wanted): failures.append(f"{name}: capture {index} lacks {wanted}: {given}")
            if browser is not None:
                deadline = time.time() + 10  # the browser is detached, so may start after the program has exited
                while not logged(".browser") and browser and time.time() < deadline: time.sleep(0.05)
                if logged(".browser") != browser: failures.append(f"{name}: browser opened {logged('.browser')}, want {browser}")

    impatient = ["--browser-load-max-time 30000", "--browser-wait-delay 0", "--block-scripts false"]
    patient = ["--browser-load-max-time 60000", "--browser-wait-delay 8000"]
    run("live page is fine: one capture", 0, [URL], True, sleeps=[], docker=[impatient], browser=[])
    run("curl is refused (403) but the browser capture is fine", 0, [URL], True, live_status="403")
    run("dead (404), no IA copy: no capture at all", 2, [], False, live_status="404", sleeps=[])
    run("dead (404): newest IA copy is saved under the original URL's path", 0, [IA1], True, live_status="404", wayback=f"{IA1} {IA2}",
        sleeps=["30"], docker=[patient])
    run("dead (404): newest IA copy rejected, the older one is used", 0, [IA1, IA2], True,
        live_status="404", wayback=f"{IA1} {IA2}", reject_regex="/2020if_/")
    run("dead live page, empty IA fallback remains retryable", 6, [IA1], False,
        live_status="404", wayback=IA1, empty_regex="web.archive.org")
    run("rate-limited (429): retried, then reported", 7, [], False, live_status="429", sleeps=["20"])
    run("live snapshot rejected: one patient retry, then the IA copy", 0, [URL, URL, IA1], True,
        wayback=IA1, reject_regex="^http://example", sleeps=["20", "30"], docker=[impatient, patient, patient])
    run("live capture comes back empty: retry, then the IA copy", 0, [URL, URL, IA1], True, wayback=IA1, empty_regex="^http://example")
    run("everything rejected: nothing is kept", 5, [URL, URL, IA1, IA2], False, wayback=f"{IA1} {IA2}", reject_regex=".")
    run("dead, but the IA index is unreachable: retryable, not dead", 7, [], False, live_status="404", index_down="1")
    run("IA refuses: exit 8 at once, with no retry", 8, [], False, args=("--no-preview", IA1), ia_refuses="1", sleeps=[], refused=1)
    run("IA refuses the 1st copy: the 2nd is not even tried", 8, [], False, live_status="404", wayback=f"{IA1} {IA2}", ia_refuses="1", refused=1)
    run("--check never archives", 0, [], False, args=("--check", URL))

    # curl failing is a failure of the attempt (the Bash `$(… || exit 1)` only left its subshell & went on to capture):
    run("status request fails: retried, then exit 1", 1, [], False, curl_fail="http_code", sleeps=["20"])
    run("MIME request fails: retried, then exit 3", 3, [], False, curl_fail="content_type", sleeps=["20"])
    run("a `$DRY_RUN` in the environment does not make a dry run", 0, [URL], True, DRY_RUN="1")
    run("Substack fingerprint: scripts are blocked", 0, [URL], True, body="<link href=https://substackcdn.com/x.css>",
        docker=[["--block-scripts true"]])

    # PDFs: `compressPDF` failing (the stub exits 1 & prints) is neither our failure nor our output; a rejected download is exit 4 & not retried.
    pdf = archive_path(URL, ".pdf")
    run("PDF by MIME type, compression fails", 0, [URL], pdf, mime="application/pdf", sleeps=[])
    run("PDF by URL, with a fragment", 0, ["http://example.org/a.pdf#page=2"], archive_path("http://example.org/a.pdf", ".pdf"),
        args=("http://example.org/a.pdf#page=2",), browser=[])
    run("bad PDF: exit 4, no retry", 4, [URL], False, mime="application/pdf", reject_regex=".", sleeps=[])
    run("checker sees the PDF fragment", 4, [URL + "#page=42"], False,
        args=(URL + "#page=42",), mime="application/pdf", reject_regex="#page=42$", sleeps=[])

    # Previews: opened for a fresh HTML snapshot only, and the browser's output is not ours.
    run("preview", 0, [URL + "#one"], True, args=(URL + "#one",), browser=[f"./{expected_path}#one {URL}#one"])
    # A too-small archive is recaptured; one of another type must not survive to shadow the new snapshot.
    run("tiny snapshot is replaced", 0, [URL], True, seed=expected_path)
    run("tiny PDF does not shadow the new snapshot", 0, [URL], True, seed=pdf)
    # Only a live arXiv URL is fetched from the export mirror, not the copy of it inside an Internet Archive URL.
    arxiv, arxiv_ia = "https://arxiv.org/abs/1706.03762", "https://web.archive.org/web/2020if_/https://arxiv.org/abs/1706.03762"
    run("arXiv: export mirror, then the unrewritten IA copy", 0, ["https://export.arxiv.org/abs/1706.03762"] * 2 + [arxiv_ia], archive_path(arxiv),
        args=("--no-preview", arxiv), wayback=arxiv_ia, empty_regex="export")
    # Killed mid-capture: the capture is stopped, and no scratch or staged file is left.
    run("SIGTERM during the capture", 143, [URL], False, kill=True, hang="1")
    # Misuse is an error on stderr, before anything is fetched:
    run("outside the wiki root", 97, [], False, root=False)
    run("unknown option", 98, [], False, args=("--chekc", URL))
    run("too many arguments", 98, [], False, args=("--check", "--dry-run", URL))
    run("no URL", 99, [], False, args=("--check",))
    run("not a URL", 99, [], False, args=("example.org/essay",))
    run("no domain", 99, [], False, args=("http://../essay",))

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
                    result = subprocess.run([BUILD / "linkArchive.py", mode, URL + fragment], cwd=box,
                                            capture_output=True, text=True, timeout=60, check=True)
                    if result.stdout != expected:
                        failures.append(f"{mode} {fragment!r}: got {result.stdout!r}, want {expected!r}")
            if extension:
                assert archive.read_bytes() == b"small snapshot"
                archive.unlink()
        # a full-size archive is returned as it is, without any fetching (no stub is on the `PATH` here)
        archive.with_suffix(".html").write_bytes(b"x" * 2000)
        result = subprocess.run([BUILD / "linkArchive.py", URL + "#one"], cwd=box, capture_output=True, text=True, timeout=60)
        if (result.returncode, result.stdout) != (0, expected_path + "#one"):
            failures.append(f"existing archive: exit {result.returncode}, printed {result.stdout!r}")

    if failures:
        print("\n".join(failures), file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
