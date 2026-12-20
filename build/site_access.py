#!/usr/bin/env python3
"""Access and homepage checks for sync.sh. Never print response bodies."""
import argparse
import http.client
from pathlib import Path
import re
import tempfile

CANARY = Path("private/canary.md")
SITE = Path("_site")
PAGES = ("private/canary", "private/canary.md", "private/canary.md.html")
PROBES = [
    ("/private/", None, 401),
    *(("/" + page, None, 401) for page in PAGES),
    ("/private/canary", "text/markdown", 401),
    ("/doc/www/misc/", None, 403),
]


def marker():
    matches = re.findall(rb"(?im)^Canary token:\s*`([0-9a-f]{128})`", CANARY.read_bytes())
    if len(matches) != 1:
        raise SystemExit("Missing or ambiguous private canary marker")
    return matches[0]


def prepare():
    """Remove the htpasswd maintenance note before generating source previews."""
    token = marker()
    for page in PAGES[:2]:
        path = SITE / page
        original = path.read_bytes()
        clean = re.sub(rb"<!--.*?-->", lambda m: b"" if b".htpasswd" in m[0] else m[0],
                       original, flags=re.DOTALL)
        if token not in clean or b".htpasswd" in clean:
            raise SystemExit(f"Cannot safely prepare {page}")
        if clean != original:
            # The Markdown output is normally a symlink into the source checkout.
            with tempfile.TemporaryDirectory(dir=path.parent) as directory:
                replacement = Path(directory) / path.name
                replacement.write_bytes(clean)
                replacement.replace(path)


def check_build():
    token = marker()
    for page in PAGES:
        data = (SITE / page).read_bytes()
        if token not in data or b".htpasswd" in data:
            raise SystemExit(f"Unsafe or missing canary content in {page}")
    sitemap = (SITE / "sitemap.xml").read_bytes()
    if any(path in sitemap for path in (b"/private/", b"/doc/www/misc/")):
        raise SystemExit("Private or unlisted paths in sitemap.xml")


def check_homepage():
    """An SSI subrequest can fail while the outer page still returns 200."""
    connection = http.client.HTTPSConnection("gwern.net", timeout=15)
    try:
        connection.request("GET", "/", headers={"Accept": "text/html"})
        response = connection.getresponse()
        if response.status != 200:
            raise SystemExit(f"/ expected HTTP 200, got {response.status}")
        limit = 1024 * 1024
        body = response.read(limit + 1)
        if len(body) > limit or response.length or response.getheader("Content-Encoding"):
            raise SystemExit("/ unexpected homepage size or encoding")
    except (OSError, http.client.HTTPException) as exc:
        raise SystemExit(f"/ homepage check failed ({type(exc).__name__})") from None
    finally:
        connection.close()

    # Check each include in its own template markers, ignoring article text.
    for name, expected in (
        (b"INLINED-HEAD", (b"/static/css/head.css", b"/static/js/head.js")),
        (b"INLINED-ASSET-LINKS", (b"/static/css/style.css", b"/static/js/script.js")),
        (b"NAVBAR", (b'id="navbar"',)),
        (b"FOOTER", (b'id="footer"',)),
    ):
        block = re.search(rb"<!-- " + name + rb"-BEGIN\s*-->(.*?)<!-- " + name + rb"-END\s*-->",
                          body, re.DOTALL)
        if not block or not all(item in block[1] for item in expected):
            raise SystemExit(f"/ missing or broken SSI block {name.decode()}")


def check_live():
    token = marker()
    for path, accept, expected in PROBES:
        label = path + (f" ({accept})" if accept else "")
        connection = http.client.HTTPSConnection("gwern.net", timeout=15)
        try:
            connection.request("GET", path, headers={"Accept": accept} if accept else {})
            response = connection.getresponse()
            if response.status != expected:
                raise SystemExit(f"{label} expected HTTP {expected}, got {response.status}")
            challenge = response.getheader("WWW-Authenticate", "")
            if expected == 401 and not re.match(r"(?i)^Basic\s+realm=", challenge):
                raise SystemExit(f"{label} missing Basic challenge")
            # Bound the size of error pages. No redirects, cookies, or credentials.
            body = response.read(65537)
            if len(body) > 65536 or response.length or response.getheader("Content-Encoding"):
                raise SystemExit(f"{label} unexpected error response")
            if token in body:
                raise SystemExit(f"{label} exposed the private canary")
        except (OSError, http.client.HTTPException) as exc:
            raise SystemExit(f"{label} access check failed ({type(exc).__name__})") from None
        finally:
            connection.close()
    check_homepage()


if __name__ == "__main__":
    actions = {"prepare": prepare, "check-build": check_build, "check-live": check_live,
               "check-homepage": check_homepage}
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=actions)
    actions[parser.parse_args().action]()
