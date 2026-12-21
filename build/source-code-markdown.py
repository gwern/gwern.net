#!/usr/bin/python3 -I
"""Standalone syntax-highlighted source-code previews for popups (`FILE` → `FILE.html`); run by sync.sh.

    source-code-markdown.py --publish [--] FILE...          render & publish a preview of each file (run from ~/wiki)
    source-code-markdown.py FILE LANGUAGE LIMIT ORIGINAL    only print the fenced Markdown which Pandoc is given

sync.sh passes every source file under `_site/` (and plain text files, to get truncated & column-wrapped versions of
them). Previews are truncated at 2000 lines, because longer source files are not readable as popups and their complexity
makes browsers choke while rendering them (and Pandoc chokes on the largest .json/.jsonl); a truncated preview ends in
a link to the original file. For each new extension, add a `find` name in sync.sh, and an entry in
`content.js`/`LinkMetadata.is{Doc,Code}Viewable`.

Per file:

1. Non-UTF-8 or unreadable input is refused, naming the file and its `file -bi` type.
2. The language is chosen from the final extension (`LANGUAGES`); `.md.txt` is highlighted as Markdown without
   treating it as an essay or changing its URL; an unknown extension gets an unhighlighted code block. (CSV is
   unsupported by Pandoc skylighting, so sync.sh converts it to HTML instead.)
3. The first 2000 lines are fenced with a fence chosen from the actual preview text, so that source is never
   interpreted as Markdown/HTML and cannot break out of its code block.
4. `pandoc --from=markdown+smart --preserve-tabs --write=html5 --standalone` renders it with the template
   `static/template/pandoc/sourcecode.html5` (found relative to this script) and the file's path as title: FILE less
   every `_site/` (as before, so also one inside a name: 'my_site/x' → 'myx'). The link to the original is FILE less
   its first `_site`.
5. Pandoc/skylighting's empty self-links on line-numbered code are deleted (they are not configurable, and self-links
   get decorated with arrows), as is `type="text/css"` on the MathJax style tag; the first on a line, as `sed` did.
6. Only a complete successful rendering is published: it is written to a temporary file in the same directory
   (`.source-preview.*`) and renamed to `FILE.html` with the existing preview's permissions, or 0644 for a new one.
   On any failure the existing preview is left as it was and no temporary file remains.

Everything any step writes to stderr is prefixed with `[FILE] `. A file which fails is reported and the remaining files
are still processed. Exit status: 0 all published; 1 any file failed; 2 usage.

Requires: pandoc; optionally `file` (for the type in the refusal message).
"""
import codecs
import contextlib
import html
import itertools
import os
import re
import stat
import subprocess
import sys
import tempfile
from pathlib import Path
from urllib.parse import quote

LIMIT = 2000
TEMPLATE = Path(__file__).resolve().parents[1] / "template/pandoc/sourcecode.html5"
LANGUAGES = {"R": "R", "c": "C", "py": "Python", "css": "CSS", "hs": "Haskell", "js": "Javascript", "patch": "Diff",
             "diff": "Diff", "sh": "Bash", "bash": "Bash", "html": "HTML", "conf": "Bash", "php": "PHP", "opml": "Xml",
             "xml": "Xml", "md": "Markdown",
             # NOTE: we do 'text' to get a 'syntax-highlighted' version which has wrapped columns etc.
             "txt": "default", "jsonl": "JSON", "json": "JSON"}
SELF_LINK = re.compile(rb'<span id="cb[0-9]+-[0-9]+"><a href="#cb[0-9]+-[0-9]+" aria-hidden="true" tabindex="-1"></a>')
MATHJAX_TYPE = b'id="mathjax-styles" type="text/css"'


class Failure(Exception):
    pass


def source_preview(filename: str, language: str, limit: int, original: str) -> bytes:
    if limit <= 0:
        raise ValueError("source preview line limit must be positive")
    with open(filename, "rb") as source:
        preview = b"".join(itertools.islice(source, limit))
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


def language(filename: str) -> str:
    name = os.path.basename(filename)
    return LANGUAGES["md"] if name.endswith(".md.txt") else LANGUAGES.get(name.rpartition(".")[2], "")


def clean(page: bytes) -> bytes:
    """The 2 `sed` substitutions: each replaces the first match on a line."""
    return b"\n".join(SELF_LINK.sub(b"<span>", line, count=1).replace(MATHJAX_TYPE, b'id="mathjax-styles"', 1)
                      for line in page.split(b"\n"))


def is_utf8(filename: str) -> bool:
    """Is the *whole* file readable UTF-8 (not only the lines previewed)?"""
    decoder = codecs.getincrementaldecoder("utf-8")()
    try:
        with open(filename, "rb") as source:
            for chunk in iter(lambda: source.read(1 << 20), b""):
                decoder.decode(chunk)
        decoder.decode(b"", final=True)
    except (OSError, UnicodeDecodeError):
        return False
    return True


def file_type(filename: str) -> str:
    try:
        return subprocess.run(["file", "-bi", "--", filename], capture_output=True, text=True, errors="replace",
                              check=False).stdout.strip()
    except OSError:
        return ""


def diagnose(filename: str, text) -> None:
    if isinstance(text, bytes):
        text = text.decode("utf-8", "replace")
    for line in text.splitlines():
        print(f"[{filename}] {line}", file=sys.stderr)


def publish(filename: str) -> None:
    """Render `filename` and atomically publish `filename + '.html'`, or raise `Failure` having changed nothing."""
    if not is_utf8(filename):
        raise Failure(f"Non-UTF-8 or unreadable input: {filename} ({file_type(filename)})")
    target = filename + ".html"
    try:
        markdown = source_preview(filename, language(filename), LIMIT, filename.replace("_site", "", 1))
        pandoc = subprocess.run(["pandoc", "--from=markdown+smart", "--preserve-tabs", "--write=html5", "--standalone",
                                 f"--template={TEMPLATE}", "--metadata", "title=" + filename.replace("_site/", "")],
                                input=markdown, capture_output=True, check=False)
        diagnose(filename, pandoc.stderr)
        if pandoc.returncode != 0:
            raise Failure(f"Source-code preview failed: {filename}")
        try:  # (follows a symlinked preview, which is then replaced by a file, as `chmod --reference` & `mv` did)
            mode = stat.S_IMODE(os.stat(target).st_mode)
        except FileNotFoundError:
            mode = 0o644
        handle, temporary = tempfile.mkstemp(prefix=".source-preview.", dir=os.path.dirname(filename) or ".")
        try:
            with os.fdopen(handle, "wb") as output:
                output.write(clean(pandoc.stdout))
            os.chmod(temporary, mode)  # mkstemp starts at 0600
            os.replace(temporary, target)
        except BaseException:
            with contextlib.suppress(OSError):
                os.unlink(temporary)
            raise
    except (OSError, ValueError) as error:
        diagnose(filename, str(error))
        raise Failure(f"Source-code preview failed: {filename}") from error


def main(arguments) -> int:
    if arguments[:1] != ["--publish"]:
        if len(arguments) != 4:
            print(__doc__.split("\n\n")[1], file=sys.stderr)
            return 2
        filename, name, limit, original = arguments
        sys.stdout.buffer.write(source_preview(filename, name, int(limit), original))
        return 0
    files = arguments[2:] if arguments[1:2] == ["--"] else arguments[1:]
    if not files:
        print(__doc__.split("\n\n")[1], file=sys.stderr)
        return 2
    status = 0
    for filename in files:
        try:
            publish(filename)
        except Failure as failure:
            print(f"\033[41m{failure}\033[0m", file=sys.stderr)  # `red` in bash.sh
            status = 1
    return status


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
