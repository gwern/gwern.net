#!/usr/bin/python3 -I
"""Standalone syntax-highlighted source-code previews for popups (`FILE` → `FILE.html`); run by sync.sh.

    source-code-markdown.py --publish [--] FILE...          render & publish a preview of each file (run from ~/wiki)
    source-code-markdown.py --publish --rendered DIR [--] FILE...   the same, using any still-valid page from `--render-to`
    source-code-markdown.py --render-to DIR [--] SOURCE...  render ahead of time into DIR, publishing nothing
    source-code-markdown.py FILE LANGUAGE LIMIT ORIGINAL    only print the fenced Markdown which Pandoc is given

sync.sh passes every source file under `_site/` (and plain text files, to get truncated & column-wrapped versions of
them). Previews are truncated at 2000 lines or 600KB (a few files have multi-megabyte lines), because longer source files are not readable as popups and their complexity
makes browsers choke while rendering them (and Pandoc chokes on the largest .json/.jsonl); a truncated preview ends in
a link to the original file. For each new extension, add a `find` name in sync.sh, and an entry in
`content.js`/`LinkMetadata.is{Doc,Code}Viewable`.

Per file:

1. Non-UTF-8 or unreadable input is refused, naming the file and its `file -bi` type.
2. The language is chosen from the final extension (`LANGUAGES`); `.md.txt` is highlighted as Markdown without
   treating it as an essay or changing its URL; an unknown extension gets an unhighlighted code block. (CSV is
   unsupported by Pandoc skylighting, so sync.sh converts it to HTML instead.)
3. The first 2000 lines (at most 600KB) are fenced with a fence chosen from the actual preview text, so that source is never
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

Rendering takes ~1.5 minutes of every core, so sync.sh does most of it while Hakyll compiles, before `_site/` has the
files: `--render-to DIR doc/foo.py` renders what will be `_site/doc/foo.py` to `DIR/HASH.html`, where HASH covers
everything Pandoc is given (Markdown, title, template). `--publish --rendered DIR` uses that page only if the hash of
the file as it is *now* matches, else it renders as usual; so a file edited in between, or never rendered ahead, needs
no special handling. Failures of `--render-to` are not reported, as `--publish` will repeat & report them. DIR is for
1 sync: the hash does not cover the Pandoc version.

Everything any step writes to stderr is prefixed with `[FILE] `. A file which fails is reported and the remaining files
are still processed. Exit status: 0 all published; 1 any file failed; 2 usage.

Requires: pandoc; optionally `file` (for the type in the refusal message).
"""
import codecs
import contextlib
import hashlib
import html
import io
import itertools
import os
import re
import stat
import subprocess
import sys
import tempfile
from pathlib import Path
from urllib.parse import quote

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from messages import log_error

LIMIT = 2000
LIMIT_BYTES = 600_000  # more than any essay; some data files put megabytes on 1 line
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
        data = source.read(LIMIT_BYTES + 1)
    oversized = len(data) > LIMIT_BYTES
    if oversized:
        end = LIMIT_BYTES
        while end and data[end] & 0xC0 == 0x80:  # do not split a UTF-8 character
            end -= 1
        data = data[:end]
    preview = b"".join(itertools.islice(io.BytesIO(data), limit))
    if language and not re.fullmatch(r"[A-Za-z0-9_-]+", language):
        raise ValueError("invalid source preview language")
    longest = max((len(match[0]) for match in re.finditer(b"~+", preview)), default=0)
    fence = b"~" * max(21, longest + 1)
    attributes = ("{." + language + "}").encode("ascii") if language else b""
    output = fence + attributes + b"\n" + preview + b"\n" + fence + b"\n"
    # Match the existing `wc --lines >= LENGTH` notice, including exact-boundary files.
    if oversized or preview.count(b"\n") >= limit:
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


def write(target: str, page: bytes, mode: int) -> None:
    """Atomically create or replace `target`."""
    handle, temporary = tempfile.mkstemp(prefix=".source-preview.", dir=os.path.dirname(target) or ".")
    try:
        with os.fdopen(handle, "wb") as output:
            output.write(page)
        os.chmod(temporary, mode)  # mkstemp starts at 0600
        os.replace(temporary, target)
    except BaseException:
        with contextlib.suppress(OSError):
            os.unlink(temporary)
        raise


def prepare(source: str, filename: str):
    """What Pandoc is given for `source`, published as `filename`: the Markdown, the title, & the hash of it all."""
    markdown = source_preview(source, language(filename), LIMIT, filename.replace("_site", "", 1))
    title = filename.replace("_site/", "")
    key = hashlib.sha256()
    for part in (TEMPLATE.read_bytes(), os.fsencode(title), markdown):
        key.update(b"%d:" % len(part) + part)
    return markdown, title, key.hexdigest() + ".html"


def render(filename: str, markdown: bytes, title: str) -> bytes:
    pandoc = subprocess.run(["pandoc", "--from=markdown+smart", "--preserve-tabs", "--write=html5", "--standalone",
                             f"--template={TEMPLATE}", "--metadata", "title=" + title],
                            input=markdown, capture_output=True, check=False)
    diagnose(filename, pandoc.stderr)
    if pandoc.returncode != 0:
        raise Failure(f"Source-code preview failed: {filename}")
    return clean(pandoc.stdout)


def render_ahead(source: str, directory: str) -> None:
    filename = "_site/" + source.removeprefix("./")
    if is_utf8(source):
        markdown, title, key = prepare(source, filename)
        write(os.path.join(directory, key), render(filename, markdown, title), 0o600)


def publish(filename: str, rendered: str | None = None) -> None:
    """Render `filename` and atomically publish `filename + '.html'`, or raise `Failure` having changed nothing."""
    if not is_utf8(filename):
        raise Failure(f"Non-UTF-8 or unreadable input: {filename} ({file_type(filename)})")
    target = filename + ".html"
    try:
        markdown, title, key = prepare(filename, filename)
        try:
            page = Path(rendered, key).read_bytes() if rendered else None
        except FileNotFoundError:
            page = None
        if page is None:
            page = render(filename, markdown, title)
        try:  # (follows a symlinked preview, which is then replaced by a file, as `chmod --reference` & `mv` did)
            mode = stat.S_IMODE(os.stat(target).st_mode)
        except FileNotFoundError:
            mode = 0o644
        write(target, page, mode)
    except (OSError, ValueError) as error:
        diagnose(filename, str(error))
        raise Failure(f"Source-code preview failed: {filename}") from error


def usage() -> int:
    print(__doc__.split("\n\n")[1], file=sys.stderr)
    return 2


def main(arguments) -> int:
    if arguments[:1] not in (["--publish"], ["--render-to"]):
        if len(arguments) != 4:
            return usage()
        filename, name, limit, original = arguments
        sys.stdout.buffer.write(source_preview(filename, name, int(limit), original))
        return 0
    mode, *files = arguments
    directory = None
    if mode == "--render-to" or files[:1] == ["--rendered"]:
        files = files if mode == "--render-to" else files[1:]
        if not files or not os.path.isdir(files[0]):
            return usage()
        directory, *files = files
    if files[:1] == ["--"]:
        files = files[1:]
    if not files:
        return usage()
    if mode == "--render-to":
        for source in files:
            with contextlib.suppress(Failure, OSError, ValueError):  # `--publish` will report it
                render_ahead(source, directory)
        return 0
    status = 0
    for filename in files:
        try:
            publish(filename, directory)
        except Failure as failure:
            log_error('markup', 'no preview published', failure)
            status = 1
    return status


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
