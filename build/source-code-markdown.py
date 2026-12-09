#!/usr/bin/env python3
"""Fence a source preview without altering its contents or permitting a breakout."""

import html
import itertools
import re
import sys
from urllib.parse import quote


def source_preview(filename: str, language: str, limit: int, original: str) -> bytes:
    if limit <= 0:
        raise ValueError("source preview line limit must be positive")
    with open(filename, "rb") as source:
        preview = b"".join(itertools.islice(source, limit))
    # The language comes from syntaxHighlight's fixed extension map.
    if language and not re.fullmatch(r"[A-Za-z0-9_-]+", language):
        raise ValueError("invalid source preview language")
    longest = max((len(match[0]) for match in re.finditer(b"~+", preview)), default=0)
    fence = b"~" * max(21, longest + 1)
    attributes = ("{." + language + "}").encode("ascii") if language else b""
    output = fence + attributes + b"\n" + preview + b"\n" + fence + b"\n"
    # Match the existing `wc --lines >= LENGTH` notice, including exact-boundary files.
    if preview.count(b"\n") >= limit:
        # This is a filesystem path: encode literal %, #, quotes, etc. exactly once as a URL.
        original = html.escape(quote(original, safe="/"), quote=True)
        output += (f'\n\n…[File truncated due to length; see <a class="link-page" '
                   f'href="{original}">original file</a>]…\n').encode("utf-8")
    return output


if __name__ == "__main__":
    filename, language, limit, original = sys.argv[1:]
    sys.stdout.buffer.write(source_preview(filename, language, int(limit), original))
