#!/usr/bin/env python3
"""Offline checks of linkArchiveCheck.py's static rules and its repair transform.

Each fixture is a breakage class found in the 2026-12 audit of /doc/www/: error
pages saved with HTTP 200, bot walls, parked domains, redirects to a homepage
or login wall, and live scripts. No browser and no network are used. Silent on
success.
"""

from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import linkArchiveCheck as L  # noqa: E402

PROSE = " ".join(["An ordinary sentence of archived prose about the subject at hand."] * 40)


def page(title, body, saved_from=""):
    header = f"<!--\n Page saved with SingleFile \n url: {saved_from} \n saved date: now\n-->" if saved_from else ""
    return f"<!DOCTYPE html><html>{header}<head><title>{title}</title></head><body>{body}</body></html>".encode()


def kinds(html, url=""):
    return sorted({r.split(":")[0] for r in L.check_html_static(html, url)["reasons"]})


def main():
    failures = []

    def expect(name, got, want):
        if got != want:
            failures.append(f"{name}: got {got!r}, want {want!r}")

    def expect_in(name, kind, got):
        if kind not in got:
            failures.append(f"{name}: {kind!r} not in {got!r}")

    expect("good page", kinds(page("An Essay", f"<p>{PROSE}</p>")), [])
    expect("404 Media is a publication, not an error",
           kinds(page("404 Media", f"<p>{PROSE}</p>")), [])
    expect("a long page may discuss errors",
           kinds(page("On Bot Walls", f"<p>Checking your browser is a phrase. {PROSE}</p>")), [])

    expect_in("error title", "error-title", kinds(page("404 Not Found", "<p>Nothing here.</p>")))
    expect_in("bot wall", "error-title", kinds(page("Just a moment...", "<p>Checking your browser before accessing.</p>")))
    expect_in("bot wall text", "error-text",
              kinds(page("example.org", "<p>Checking your browser before accessing example.org.</p>")))
    expect_in("client-side crash", "error-text",
              kinds(page("App", "<p>Application error: a client-side exception has occurred.</p>")))
    expect_in("empty", "empty", kinds(page("App", "<div id=root></div>")))
    expect_in("live scripts", "live-scripts",
              kinds(page("An Essay", f"<p>{PROSE}</p><script>location.href='/'</script>")))
    expect_in("redirect to site root", "wrong-page",
              kinds(page("Home", f"<p>{PROSE}</p>", "https://example.org/"), "https://example.org/2019/some-post"))
    expect("archiving rewrites are not redirects",
           kinds(page("Post", f"<p>{PROSE}</p>", "https://old.reddit.com/r/x/comments/1/y/"),
                 "https://www.reddit.com/r/x/comments/1/y/"), [])

    # The repair removes executable scripts and meta refreshes but keeps inert data blocks…
    dirty = (b'<html><head><meta http-equiv="refresh" content="0;url=/"><style>.bar{position:fixed;top:0}'
             b'.nav{position: sticky}</style></head><body><div style="position:fixed">cookie</div>'
             b'<pre>position: fixed</pre><script>alert(1)</script>'
             b'<script type="application/ld+json">{"html":"<script async src=\\"x.js\\"><\\/script>"}</script>'
             b'</body></html>')
    plain = L.repair(dirty)
    expect("scripts removed", L.count_scripts(plain), 0)
    expect("quoted markup inside a data block is not a script", L.count_scripts(
        b'<script type="application/json">{"a":"<script async src=\\"x.js\\">"}</script>'), 0)
    expect("data block kept", b"application/ld+json" in plain, True)
    expect("meta refresh removed", b"http-equiv" in plain, False)
    expect("banners untouched without --kill-fixed", plain.count(b"position:fixed"), 2)
    # …and --kill-fixed rewrites CSS only, never the page's own text.
    killed = L.repair(dirty, True)
    expect("fixed CSS hidden", killed.count(b"display:none!important"), 2)
    expect("sticky CSS unstuck", killed.count(b"position:static!important"), 1)
    expect("text left alone", b"<pre>position: fixed</pre>" in killed, True)

    # Render judgments, on synthetic browser metrics (no browser needed):
    static = L.check_html_static(page("An Essay", f"<p>{PROSE}</p>"))
    base = {"href": "file:///x/a.html", "title": "An Essay", "text": static["chars"], "textStart": PROSE[:200], "blank": 0.3,
            "overlays": [], "imgs": 0, "broken": 0}

    def judged(**changes):
        return sorted({r.split(":")[0] for r in L.judge_render({**base, **changes}, static, "/x/a.html")})

    expect("clean render", judged(), [])
    expect("navigation bar is not an overlay", judged(overlays=[{"tag": "nav", "id": "", "area": 0.04, "text": "Home Papers Posts Projects"}]), [])
    expect("small cookie bar is an overlay", judged(overlays=[{"tag": "div", "id": "", "area": 0.01, "text": "We use cookies. Accept"}]), ["overlay"])
    expect("large wordless layer is an overlay", judged(overlays=[{"tag": "div", "id": "", "area": 0.5, "text": ""}]), ["overlay"])
    expect("veil is an overlay", judged(overlays=[{"tag": "div", "id": "veil", "area": 1.0, "text": "[veil] "}]), ["overlay"])
    expect("navigates away", judged(href="https://example.org/"), ["navigates-away"])
    expect("blank render", judged(blank=0.99), ["blank-render"])
    expect("hidden content", judged(text=10), ["hidden-content"])
    expect("broken images", judged(imgs=10, broken=8), ["missing-media"])
    expect("error only after render", judged(textStart="Application error: a client-side exception has occurred"), ["error-after-render"])
    wordless = L.check_html_static(page("x", "<img src=a.png>"))
    expect("blank and wordless", sorted({r.split(":")[0] for r in L.judge_render({**base, "blank": 1.0, "text": 0}, wordless, "/x/a.html")}),
           ["blank-render"])

    # The presence of scripts is reported but is not a failure:
    expect("informational reasons", L.failures(["live-scripts: 3", "meta-refresh: x", "overlay: y"]), ["overlay: y"])

    # `--repair` is per-file: untouched if fine as saved; stripped only if broken with scripts & fine without; rejected & untouched otherwise.
    import asyncio, tempfile, os
    real_check_files = L.check_files

    def fake_checker(broken_with_scripts, broken_without):
        async def check_files(items, render=True, out=None, probe=False, vision=False):
            results = {}
            for path, _ in items:
                has = L.count_scripts(open(path, "rb").read()) > 0
                results[path] = ["blank-render: fake"] if (broken_with_scripts if has else broken_without) else []
            return results
        return check_files

    scripted = page("An Essay", f"<p>{PROSE}</p><script>document.body.innerHTML=''</script>")
    with tempfile.TemporaryDirectory() as tmp:
        for name, with_scripts, without, want_rc, want_changed in (
                ("fine as saved", False, False, 0, False),
                ("broken by its scripts", True, False, 0, True),
                ("broken either way", True, True, 1, False)):
            path = os.path.join(tmp, "snapshot.html")
            with open(path, "wb") as f: f.write(scripted)
            L.check_files = fake_checker(with_scripts, without)
            stderr, sys.stderr = sys.stderr, open(os.devnull, "w")
            try: rc = L.main(["--repair", "--no-render", path])
            finally: sys.stderr.close(); sys.stderr = stderr
            expect(f"--repair, {name}: exit code", rc, want_rc)
            expect(f"--repair, {name}: file changed", open(path, "rb").read() != scripted, want_changed)
            expect(f"--repair, {name}: no temporary file left", os.listdir(tmp), ["snapshot.html"])
    L.check_files = real_check_files

    # Internet Archive candidates: newest capture, then one from the middle; none for IA/localhost URLs or when the index is empty/unreachable.
    import json, subprocess
    real_run = subprocess.run

    def fake_cdx(rows):
        class Result: stdout = json.dumps([["timestamp", "original"]] + rows).encode() if rows is not None else b"<html>error</html>"
        return lambda *args, **kwargs: Result()

    L.subprocess.run = fake_cdx([["2010", "http://example.org/a"], ["2015", "http://example.org/a"], ["2020", "https://example.org/a"]])
    expect("wayback candidates", L.wayback_candidates("http://example.org/a"),
           ["https://web.archive.org/web/2020if_/https://example.org/a", "https://web.archive.org/web/2015if_/http://example.org/a"])
    expect("wayback: an IA URL has no fallback", L.wayback_candidates("https://web.archive.org/web/2020/http://example.org/a"), [])
    expect("wayback: localhost has no fallback", L.wayback_candidates("http://localhost:8081/user/status/1"), [])
    L.subprocess.run = fake_cdx([["2020", "http://example.org/a"]])
    expect("wayback: single capture", L.wayback_candidates("http://example.org/a"), ["https://web.archive.org/web/2020if_/http://example.org/a"])
    L.subprocess.run = fake_cdx([])
    expect("wayback: no captures", L.wayback_candidates("http://example.org/a"), [])
    L.subprocess.run = fake_cdx(None)
    stderr, sys.stderr = sys.stderr, open(os.devnull, "w")
    try: rc = L.main(["--wayback", "http://example.org/a"])
    finally: sys.stderr.close(); sys.stderr = stderr
    expect("wayback: an unreachable index is not 'no captures'", rc, 3)
    L.subprocess.run = real_run

    if failures:
        print("\n".join(failures), file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
