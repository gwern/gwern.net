#!/usr/bin/env python3
"""Structural PDF deep-link checks shared by sync, linkArchiveCheck and compressPDF.

checkMetadata --pdf-fragments supplies the site's affiliation list and inherits a
newline-delimited list of built HTML files on stdin. No requests to remote hosts.
`pdf_fragments.py --sources FILE...` (from the wiki root) checks Markdown & GTX files instead;
sync.sh runs it before the build, and gtx-precommit.py before a commit.
"""
from collections import defaultdict
import json
import os
from itertools import islice
from pathlib import Path
import re
import subprocess
import sys
import tempfile
from urllib.parse import unquote, urljoin, urlsplit

import pikepdf as pdf

from compression_cache import identity
from messages import log_error, log_warning


def decode(field):
    if re.search(r"%(?![a-fA-F0-9]{2})", field):
        raise ValueError("bad percent escape")
    return unquote(field, errors="strict")


def selector(fragment, affiliations=()):
    """Select one physical page or name. Split before unescaping names containing '&'."""
    targets = []
    for field in fragment.split("&"):
        key, eq, value = field.partition("=")
        key, value = decode(key), decode(value)
        if not key:
            raise ValueError("empty PDF parameter")
        if key == "page":
            if not re.fullmatch("[0-9]+", value) or not value.lstrip("0"):
                raise ValueError("page must be a positive integer")
            targets.append(("page", int(value)))
        elif key == "nameddest":
            if not value:
                raise ValueError("empty named destination")
            targets.append(("name", value))
        elif not eq and key not in affiliations:
            targets.append(("bare", key))
        # org, topic and viewer options carry no page or destination.
    explicit = [pair for pair in targets if pair[0] != "bare"]
    # Older links include a bare attribution, e.g. #openai&page=4.
    if len(explicit) > 1 or (not explicit and len(targets) > 1):
        raise ValueError("multiple PDF destinations")
    return next(iter(explicit or targets), None)


def named_destination(doc, name):
    # A PDF name refers to the legacy dictionary, a PDF string to the name tree.
    # A URL fragment (plain Python str) may mean either.
    obj = None
    if not isinstance(name, pdf.Name):
        tree = doc.Root.get("/Names", {}).get("/Dests")
        if tree is not None:
            obj = pdf.NameTree(tree, auto_repair=False).get(str(name))
    if obj is None and not isinstance(name, pdf.String):
        key = str(name) if isinstance(name, pdf.Name) else "/" + name
        obj = doc.Root.get("/Dests", {}).get(key)
    if isinstance(obj, pdf.Dictionary):
        if "/D" not in obj:
            raise ValueError(f"invalid page reference for {name!r}")
        return obj["/D"]
    return obj


def destination(doc, name):
    """Return the physical page. A destination may be an array or a dictionary with /D."""
    obj = named_destination(doc, name)
    if obj is None:
        return None
    if isinstance(obj, pdf.Array) and len(obj) >= 2:
        ref = getattr(obj[0], "objgen", None)
        if ref and ref != (0, 0):
            for n, page in enumerate(doc.pages, 1):
                if page.objgen == ref:
                    return n
    raise ValueError(f"invalid page reference for {name!r}")


def resolve(doc, target):
    kind, value = target
    if kind == "page":
        if value > len(doc.pages):
            raise ValueError(f"page {value} exceeds {len(doc.pages)} pages")
        return value
    n = destination(doc, value)
    if n is None and kind == "name":
        raise ValueError(f"missing named destination {value!r}")
    return n  # Bare fragments can be site metadata, so their absence is advisory.


PDF_ERRORS = (OSError, ValueError, TypeError, RuntimeError, pdf.PdfError, pdf.PasswordError)


def check_download(path, url):
    """Check a fresh download before installing it, including extensionless URLs."""
    fragment = url.partition("#")[2]
    if fragment:
        target = selector(fragment)
        if target:
            with pdf.open(path, attempt_recovery=False) as doc:
                resolve(doc, target)


def cache_path():
    root = Path(os.environ.get("XDG_CACHE_HOME") or Path.home() / ".cache")
    return root / "gwernnet" / "pdf-fragments-v1.json"


def read_cache():
    try:
        entries = json.loads(cache_path().read_text())
        if isinstance(entries, dict):
            return entries
    except (OSError, ValueError):
        pass
    return {}


def write_cache(entries):
    path = cache_path()
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=path.parent) as directory:
        tmp = Path(directory) / "index"
        tmp.write_text(json.dumps(entries))
        os.replace(tmp, path)


def referenced_names(path, source):
    """Protect names from the last build and the URL being archived for the first time."""
    entry = read_cache().get(str(path.resolve()), {})
    names = set(entry["names"]) if isinstance(entry, dict) and isinstance(entry.get("names"), dict) else set()
    fragment = os.environ.get("GWERN_PDF_FRAGMENT")
    if fragment:
        target = selector(fragment)
        if target and target[0] != "page":
            names.add(target[1])
    if not names:
        return {}
    with pdf.open(source) as doc:
        return {name: page for name in names if (page := destination(doc, name)) is not None}


def check_replacement(path, expected):
    if expected:
        with pdf.open(path, attempt_recovery=False) as doc:
            for name, page in expected.items():
                if destination(doc, name) != page:
                    raise ValueError(f"PDF conversion removed or moved {name!r} from page {page}")


# PDF/A-2 §6.3.2 requires Print and forbids Invisible, Hidden, NoView and ToggleNoView.
# Ghostscript with -dPDFACompatibilityPolicy=1 drops non-printing links and exits
# successfully. Comparing rendered pages misses borderless links.
PRINT = 4
HIDDEN = 1 | 2 | 32 | 256


def link_target(doc, pages, note):
    """Compare destinations across object renumbering and /Dest ↔ /GoTo rewrites."""
    action = note.get("/A", {})
    if not isinstance(action, (dict, pdf.Dictionary)):
        raise ValueError("invalid PDF link action")
    if "/AA" in note or "/Next" in action or ("/Dest" in note and "/A" in note):
        raise ValueError("cannot verify multiple PDF link actions")
    if action.get("/S") == pdf.Name.URI:
        catalog_uri = doc.Root.get("/URI", {})
        if not isinstance(catalog_uri, (dict, pdf.Dictionary)):
            raise ValueError("invalid PDF link base")
        base = catalog_uri.get("/Base")
        uri = action.get("/URI")
        if not isinstance(uri, pdf.String) or (base is not None and not isinstance(base, pdf.String)):
            raise ValueError("invalid PDF link URI")
        return ("uri", bytes(base) if base is not None else None, bytes(uri), bool(action.get("/IsMap")))
    if action.get("/S") == pdf.Name.Named:
        if not isinstance(action.get("/N"), pdf.Name):
            raise ValueError("invalid named PDF link action")
        return ("named", str(action.N))
    target = action.get("/D") if action.get("/S") == pdf.Name.GoTo else note.get("/Dest")
    if isinstance(target, (pdf.Name, pdf.String)):
        target = named_destination(doc, target)
    if not isinstance(target, pdf.Array) or len(target) < 2 or getattr(target[0], "objgen", None) not in pages:
        raise ValueError("cannot verify PDF link destination")
    return ("page", pages[target[0].objgen], str(target[1]), tuple(list(target)[2:]))


def page_links(doc):
    """Group click regions by page, visibility and target, retaining repeated links."""
    pages = {page.objgen: n for n, page in enumerate(doc.pages, 1)}
    regions = defaultdict(list)
    notes = []
    for n, page in enumerate(doc.pages, 1):
        for note in page.obj.get("/Annots", []):
            if not isinstance(note, pdf.Dictionary) or note.get("/Subtype") != pdf.Name.Link:
                continue
            if len(note.get("/Rect", [])) != 4:
                raise ValueError(f"invalid PDF link rectangle on page {n}")
            flags = note.get("/F", 0) & HIDDEN
            area = tuple(map(float, note.Rect)) + tuple(map(float, note.get("/QuadPoints", [])))
            regions[n, flags, link_target(doc, pages, note)].append(area)
            notes.append(note)
    return regions, notes


def prepare_links(source, pdfa):
    """Only repair the temporary OCR input. Keep the snapshot intact for comparison and metadata."""
    with pdf.open(source) as doc:
        regions, notes = page_links(doc)
        missing = [note for note in notes if not note.get("/F", 0) & PRINT]
        # Never expose a hidden link or make a custom appearance print.
        if not pdfa or any(note.get("/F", 0) & HIDDEN for note in notes) or any("/AP" in note for note in missing):
            return regions, source, False
        if not missing:
            return regions, source, True
        for note in missing:
            note.F = note.get("/F", 0) | PRINT
        prepared = source.with_name("printable.pdf")
        doc.save(prepared)
        return regions, prepared, True


def check_links(candidate, expected):
    if not expected:
        return
    with pdf.open(candidate, attempt_recovery=False) as doc:
        actual, _ = page_links(doc)
    if actual.keys() != expected.keys():
        raise ValueError("PDF link missing, added, hidden or retargeted")
    for key, areas in expected.items():
        # pdfwrite rounds coordinates. Sorting rectangles can swap a column
        # of links if just one left edge moves. Match within 0.01 pt instead.
        remaining = actual[key]
        for area in areas:
            for i, other in enumerate(remaining):
                if len(area) == len(other) and all(abs(x - y) <= 0.01 for x, y in zip(area, other)):
                    remaining.pop(i)
                    break
            else:
                raise ValueError(f"PDF link removed or moved on page {key[0]}")
        if remaining:
            raise ValueError(f"PDF link added on page {key[0]}")


def rendered_links(file):
    from lxml import html

    data = file.read_bytes()
    # Most of the 150k+ fragments have no PDF links. Only parse plausible hits.
    if b"#" not in data:
        return
    tree = html.fromstring(data, parser=html.HTMLParser(encoding="utf-8"))
    for node in tree.iter("a", "area", "iframe", "object", "embed"):
        original = node.get("data-url-original", "")
        context = "link-bibliography-context" in node.get("class", "").split()
        for attr in ("href", "src", "data", "data-url-archive", "data-href-mobile", "data-url-iframe"):
            url = node.get(attr)
            if not url or ("#" not in url and "#" not in original):
                continue
            low = url.lower()
            if ".pdf" not in low and "/pdf/" not in low:
                continue
            # Links back into an annotation use the citing HTML ID as a bare
            # fragment on its source URL (which may happen to end in .pdf).
            if context and "=" not in url.partition("#")[2]:
                continue
            yield url, original if attr in ("href", "data-url-archive") else "", node.sourceline


def candidates(files):
    # Avoid opening and parsing all 150k+ HTML documents in Python. Filenames
    # are individual argv entries, not shell input. Fail closed on read errors.
    files = iter(files)
    # Keep argv under the Linux limit even for long percent-escaped filenames.
    while batch := list(islice(files, 2048)):
        result = subprocess.run(["grep", "-ilEZ", r"([.]pdf|/pdf/)[^#<>[:space:]]*#|#(page|nameddest)=",
                                 "--", *batch], stdout=subprocess.PIPE, env={**os.environ, "LC_ALL": "C"})
        if result.returncode not in (0, 1):
            raise RuntimeError("cannot select rendered pages for PDF checks")
        for name in result.stdout.split(b"\0"):
            if name:
                yield Path(os.fsdecode(name))


# '/doc/foo.pdf#page=2' in Markdown or GTX; a GTX key is a line by itself.
SOURCE_LINK = re.compile(r"""(?:(?<=[("'<\s])|^)/doc/[^\s"'<>()#`]+\.pdf#[^\s"'<>()`]+""", re.IGNORECASE)


def built_links(site, files):
    for file in candidates(files):
        base = "https://gwern.net/" + file.relative_to(site).as_posix()
        for url, original, line in rendered_links(file):
            yield file, base, url, original, line


def source_links(files):
    for file in files:
        with open(file, encoding="utf-8") as text:
            for line, content in enumerate(text, 1):
                if ".pdf#" in content:
                    for match in SOURCE_LINK.finditer(content):
                        yield file, "https://gwern.net/", match[0].replace("&amp;", "&"), "", line


def audit(site, files, affiliations, sources=False):
    """Group references by the actual published file. One parse per changed PDF."""
    site = site.resolve()
    root = site.parent
    refs = defaultdict(dict)
    remote, problems, warnings = set(), set(), set()
    files = list(files)
    if not files:
        raise ValueError("empty rendered page list")
    for file, base, url, original, line in (source_links(files) if sources else built_links(site, files)):
        if not url.startswith("#"):
            try:
                u = urlsplit(urljoin(base, url))
                local = u.hostname in ("gwern.net", "www.gwern.net")
                if not (u.path.lower().endswith(".pdf") or
                        u.hostname == "arxiv.org" and u.path.startswith("/pdf/")):
                    continue
                target = selector(u.fragment, affiliations) if u.fragment else None
                if original and "#" in original:
                    before = selector(original.partition("#")[2], affiliations)
                    if before and before[0] != "bare" and before != target:
                        raise ValueError(f"archive changed or dropped destination from {original}")
                if not target:
                    continue
                if not local:
                    remote.add(url)
                    continue
                # Hakyll symlinks PDFs into _site. Accept links into this checkout only.
                path = (site / decode(u.path).lstrip("/")).resolve()
                if not path.is_relative_to(root):
                    raise ValueError("PDF outside site root")
                refs[path].setdefault(target, f"{file}:{line}: {url}")
            except ValueError as error:
                problems.add(f"{file}:{line}: {url}: {error}")

    cache, fresh = read_cache(), {}
    checked = 0
    for path, targets in refs.items():
        key = str(path)
        try:
            # Include device, inode, byte length, mtime and ctime. Always recheck
            # the requested numbers, even if page count and name lookups are cached.
            token = identity(path)
            entry = cache.get(key)
            wanted = {v for k, v in targets if k != "page"}
            if not (isinstance(entry, dict) and entry.get("identity") == token
                    and isinstance(entry.get("pages"), int) and isinstance(entry.get("names"), dict)
                    and wanted == entry["names"].keys()):
                with pdf.open(path, attempt_recovery=False) as doc:
                    entry = dict(identity=token, pages=len(doc.pages),
                                 names={name: destination(doc, name) for name in wanted})
                if identity(path) != token:
                    raise ValueError("file changed during PDF validation")
            fresh[key] = entry
        except PDF_ERRORS as error:
            problems.add(f"{next(iter(targets.values()))}: cannot inspect PDF: {error}")
            continue
        for (kind, value), source in targets.items():
            if kind == "page" and value > entry["pages"]:
                problems.add(f"{source}: page {value} exceeds {entry['pages']} pages")
            elif kind != "page" and entry["names"][value] is None:
                if kind == "bare":
                    warnings.add(f"{source}: unresolved bare fragment (possibly metadata)")
                else:
                    problems.add(f"{source}: missing named destination {value!r}")
            else:
                checked += 1
    if not problems:
        write_cache({**cache, **fresh} if sources else fresh)
    if warnings and not sources:  # in sources, bare fragments are mostly affiliations like '#google'
        log_warning('url', "doubtful PDF links", *sorted(warnings))
    if problems:
        log_error('url', "broken PDF links", *sorted(problems))
    print(f"PDF fragments: {checked} destinations in {len(refs)} local PDFs, "
          f"{len(remote)} remote URLs not opened, {len(warnings)} warnings, {len(problems)} errors")
    return int(bool(problems))


if __name__ == "__main__":
    # `--sources FILE…`: check the links in Markdown/GTX sources, before spending an hour building the site from them.
    if sys.argv[1:2] == ["--sources"]:
        sys.exit(audit(Path.cwd(), sys.argv[2:], set(), sources=True))
    site = Path("_site").resolve()
    files = (Path(line.rstrip("\n")).absolute() for line in sys.stdin if line.strip())
    sys.exit(audit(site, files, set(sys.argv[1:])))
