#!/usr/bin/env python3
"""Remove recognized download stamps from journal PDFs. CC0.

  strip-pdf-stamp.py --check *.pdf    # read-only, counts by publisher
  strip-pdf-stamp.py paper.pdf        # in place, also used by compressPDF

Match publisher text AND layout. Don't mistake a quotation, a DOI, a copyright
notice or a generic watermark for a stamp. Fonts with 2-byte codes are read through
their Unicode map; leave other unsupported encodings alone.
Skip encrypted and digitally signed files. A count is the number of matched
objects, which can differ from the page count when a form is shared.
"""
import argparse
import os
import re
import sys
import tempfile
from collections import Counter, namedtuple

import pikepdf

STAMP = re.compile(rb"[\dXx]{7,8}, .{0,60}?Downloaded from https?://.{1,400}Wiley Online Library on \[\d\d/\d\d/\d{4}\]\. "
                   rb"See the Terms and Conditions.{1,300}Creative Commons License\.?", re.DOTALL)
# Oxford's final stream starts by restoring the state saved before the article (Q).
# Only the two self-contained q/Q pairs after it draw the stamp. Newer PDFs also
# mark it as a Watermark artifact. Leave other watermarks and inline quotations alone.
OXFORD = re.compile(
    rb"\s*Q\s+q\s+q\s+"
    rb"(?P<tag>/Artifact\s*<<\s*/Type\s*/Watermark\s*/Subtype\s*/Watermark\s*>>\s*BDC\s+)?"
    rb"0\.4 0\.4 0\.4 rg\s+BT\s+/Xi\d+ 8 Tf\s+0 -1 1 0 [\d.]+ [\d.]+ Tm\s+"
    rb"\(Downloaded from (?:https?://)?academic\.oup\.com/[^()\s]{1,500} by (?:guest|[^()\r\n]{1,200} user) "
    rb"on \d{1,2} [A-Za-z]{3,9} \d{4}\)\s*Tj\s+1 0 0 1 0 0 Tm\s+ET\s+(?(tag)EMC\s+)Q\s+Q\s*"
)
DMY = rb"\d{1,2} [A-Z][a-z]{2,8} \d{4}"
MDY = rb"[A-Z][a-z]{2,8} \d{1,2}, \d{4}"
IP = rb"(?:\d{1,3}\.){3}\d{1,3}"
TIME = rb"\d\d:\d\d:\d\d"
JSTOR = re.compile(rb"This content downloaded (?:from " + IP + rb" )?on (?:[A-Z][a-z]{2}, " + DMY +
                   rb"|" + MDY + rb") " + TIME + rb" (?:UTC|AM|PM|[+-]\d\d:\d\d)")
IEEE = re.compile(rb"Authorized licensed use limited to: .{1,200}\. Downloaded on [A-Z][a-z]+ \d{1,2}, ?\d{4}"
                  rb" at " + TIME + rb" UTC from IEEE Xplore\. Restrictions apply\.")
JAMA = re.compile(rb"Downloaded [Ff]rom:? (?:https?://)?(?:[a-z]+\.)?jamanetwork\.com/?"
                  rb"(?: by .{1,180})? on \d\d/\d\d/\d{4}")
# Only on a vertical baseline, with a complete access date.
SIDE = {
    "Taylor & Francis": rb"Downloaded [Bb]y:? \[[^\]]{1,180}\] [Aa]t:? \d\d:\d\d " + DMY,
    "Emerald": rb"Downloaded by .{1,180} At \d\d:\d\d " + DMY + rb" \(PT\)",
    "Science": rb"Downloaded from https://www\.science\.org(?: at .{1,180})? on " + MDY,
    "Royal Society": rb"Downloaded from https://royalsocietypublishing\.org/ on " + DMY,
    "AHA": rb"Downloaded from https?://ahajournals\.org by(?: .{1,180})? on " + MDY,
    "PNAS": rb"Downloaded from https://www\.pnas\.org by .{1,180} on " + MDY + rb" from IP address " + IP + rb"\.",
    "ACS": rb"Downloaded via .{1,160} on " + MDY + rb" at " + TIME + rb" \(UTC\)\.",
    "INFORMS": rb"Downloaded from informs\.org by \[" + IP + rb"\] on " + DMY +
               rb", at \d\d:\d\d \. For personal use only, all rights reserved\.",
}
# HighWire paints date, URL and "Downloaded from" in reverse order, sometimes
# in three different text objects after Ghostscript. Require all three pieces.
HIGHWIRE = {b"sagepub.com": "SAGE", b"aera.net": "SAGE", b"oxfordjournals.org": "Oxford",
            b"sciencemag.org": "Science", b"royalsocietypublishing.org": "Royal Society",
            b"bmj.com": "BMJ", b"pnas.org": "PNAS"}
WHEN = re.compile(rb"(?:(?:at|by) .{1,180} )?on " + MDY)
HOST = re.compile(rb"(?:https?://)?(?:[a-z0-9-]+\.)?([a-z]+\.(?:org|com|net))/?")
OUP = re.compile(rb"Downloaded from (?:https?://)?academic\.oup\.com/\S{1,500} by (?:guest|.{1,180} user) on " + DMY)
AIP = re.compile(rb"(This article is copyrighted as indicated in the (?:abstract|article)\. Reuse of (?:AIP|AAPT)"
                 rb" content is subject to the terms at: https?://scitation\.aip\.org/termsconditions\.) Downloaded to IP:")
AIP_TIME = re.compile(IP + rb" On: [A-Z][a-z]{2}, " + DMY + rb" " + TIME)
KARGER = re.compile(IP + rb" - \d{1,2}/\d{1,2}/\d{4} \d{1,2}:\d\d:\d\d [AP]M")
HINT = re.compile(rb"Downloaded|This content downloaded|Authorized licensed use limited to|For personal use only")
# A single literal can contain both access information and an unrelated notice.
# Keep the notice, without rewriting any surrounding text, font or graphics.
NOTICES = {
    "NEJM": rb"Downloaded from nejm\.org(?: at .{1,180})? on " + MDY +
            rb"\.(?: (For personal use only\.(?: No other uses without permission\.)?))?",
    "Chicago": rb"Downloaded from www\.journals\.uchicago\.edu by .{1,180} on \d\d/\d\d/\d\d\. (For personal use only\.)",
}
ANNUAL = re.compile(rb"(?:Access provided by|by) .{1,180} on \d\d/\d\d/\d\d\. (For personal use only\.)")
MIT = re.compile(rb"Downloaded from https?://www\.mitpressjournals\.org/doi/\S+ by (?:guest|.{1,180} user) on " + DMY)
# Silverchair hosts many publishers (Duke, MIT Press, ASTM...) with the same sidebar.
SILVERCHAIR = re.compile(rb"Downloaded from (?:https?://)?(?!academic\.oup\.com/)[a-z0-9.-]+/\S{1,500}\.pdf by (?:guest|.{1,180} user) on " + DMY)
# Informa Healthcare (now Taylor & Francis) prefixes the journal. Its "For personal use only." is a separate form, & is kept.
INFORMA = re.compile(rb"(?:[^()]{1,120} )?Downloaded from informahealthcare\.com by .{1,180} on \d\d/\d\d/\d\d")
CMAP = re.compile(rb"beginbf(char|range)(.*?)endbf(?:char|range)", re.DOTALL)
INVISIBLE = dict.fromkeys(map(ord, "\0\u00ad\u200b\u200c\u200d\u2060\ufeff"))
Run = namedtuple("Run", "text matrix size spans block original position")
TT = pikepdf.TokenType


def vertical(r):
    a, b, c, d, x, _ = r.matrix
    return a == d == 0 and b == -c and 0 < abs(b) * r.size <= 12 and (x <= 65 or x >= 300)


def footer(r, height=36):
    _, b, c, d, _, y = r.matrix
    return b == c == 0 and 0 < d * r.size <= 10 and -40 <= y <= height


def highwire(group):
    date, url, label = group
    if not WHEN.fullmatch(date.text):
        return None
    host = HOST.fullmatch(url.text)
    if not host or host[1] not in HIGHWIRE:
        return None
    # For separate text objects check a shared baseline, not just reading order.
    if all(vertical(r) for r in group):
        axis = 4
    elif all(footer(r) for r in group):
        axis = 5
    else:
        return None
    if all(abs(r.matrix[axis] - label.matrix[axis]) < 0.2 for r in group):
        return HIGHWIRE[host[1]]
    return None


def stamps(runs, merged, annual=False):
    """Yield publisher, complete runs to clear, and any inline notice to keep.

    A run is a single text-showing operator, possibly a kerned array of
    fragments. Its entire text must match, even inside a merged text object.
    """
    for i, r in enumerate(runs):
        text = r.text
        first = not i or runs[i-1].block != r.block
        last = i+1 == len(runs) or runs[i+1].block != r.block
        if text == b"Downloaded from" and i >= 2 and last:
            group = runs[i-2:i+1]
            if publisher := highwire(group):
                yield publisher, group, b""
        elif text.startswith(b"This content downloaded") and footer(r, 52):
            # Do not remove the following terms link, even if in the same BT.
            if JSTOR.fullmatch(text) and (last or runs[i+1].text.startswith(b"All use subject to")):
                yield "JSTOR", [r], b""
            elif (text == b"This content downloaded from" and i+1 < len(runs) and
                  footer(runs[i+1], 52) and JSTOR.fullmatch(text + b" " + runs[i+1].text.strip(b"\0"))):
                yield "JSTOR", runs[i:i+2], b""
        elif (first and footer(r) and (match := AIP.fullmatch(text)) and not last
              and footer(runs[i+1]) and AIP_TIME.fullmatch(runs[i+1].text)):
            yield "AIP", [r, runs[i+1]], match[1]
        elif last and r.size == 7 and IEEE.fullmatch(text) and footer(r, 32):
            yield "IEEE", [r], b""
        elif last and first and footer(r, 12) and JAMA.fullmatch(text):
            yield "JAMA", [r], b""
        elif first and text.startswith(b"Downloaded from https://academic.oup.com/") and footer(r, 20):
            group = runs[i:i+3]
            if (len(group) == 3 and all(k.size == 6 and footer(k, 20) and k.block == r.block for k in group)
                    and OUP.fullmatch(b" ".join(k.text for k in group))):
                yield "Oxford", group, b""
        elif last and first and footer(r, 10) and MIT.fullmatch(text):
            yield "MIT Press", [r], b""
        elif first and text == b"Downloaded by:" and i+2 < len(runs):
            group = runs[i:i+3]
            if (all(k.block == r.block and k.size == 4.5 and vertical(k) for k in group)
                    and KARGER.fullmatch(group[-1].text)):
                yield "Karger", group, b""
        elif (first and vertical(r) and text.startswith(b"Downloaded from")
              and len(group := [k for k in runs[i:i+3] if k.block == r.block]) <= 2
              and all(k.matrix == r.matrix for k in group)
              and SILVERCHAIR.fullmatch(b" ".join([k.text for k in group]))):
            yield "Silverchair", group, b""
        elif first and last and vertical(r) and INFORMA.fullmatch(text):
            yield "Informa", [r], b""
        elif vertical(r) and text.startswith(b"Downloaded"):
            if merged and first and last and OUP.fullmatch(text):
                yield "Oxford", [r], b""
            elif first and re.fullmatch(rb"Downloaded from on " + MDY, text) and i+1 < len(runs):
                # Some Ghostscript versions put the date in a kerned array with the label.
                url = runs[i+1]
                if url.text == b"www.sciencemag.org" and vertical(url) and url.matrix[4] == r.matrix[4]:
                    yield "Science", [r, url], b""
            elif (last and (first or text.startswith(b"Downloaded from informs.org"))) or (
                    first and not last and runs[i+1].text.startswith(b"See https://pubs.acs.org/sharingguidelines")):
                for name, pattern in SIDE.items():
                    if re.fullmatch(pattern, text):
                        keep = b"For personal use only, all rights reserved." if name == "INFORMS" else b""
                        yield name, [r], keep
                        break
        elif footer(r) and text.startswith(b"Downloaded from"):
            for name, pattern in NOTICES.items():
                if match := re.fullmatch(pattern, text):
                    yield name, [r], match[1] or b""
                    break
        elif annual and vertical(r) and last and (match := ANNUAL.fullmatch(text)):
            yield "Annual Reviews", [r], match[1]
        elif first and re.match(rb"[\dXx]{7,8},", text):
            end = i+1
            while end < len(runs) and runs[end].block == r.block:
                end += 1
            group = runs[i:end]
            if STAMP.fullmatch(b"".join(k.original for k in group).strip()):
                yield "Wiley", group, b""


def unicode_map(font):
    """Map the 2-byte codes of a composite font to text, or None if that is not possible."""
    if font.get("/Subtype") != "/Type0" or not isinstance(font.get("/ToUnicode"), pikepdf.Stream):
        return None
    codes = {}
    def put(code, value):
        codes[code] = value.decode("utf-16-be", "replace").translate(INVISIBLE).encode()
    for kind, body in CMAP.findall(font.ToUnicode.read_bytes()):
        items = [bytes.fromhex(h.decode()) if h else b for h, b in
                 re.findall(rb"<([0-9A-Fa-f]+)>|([\[\]])", body)]
        try:
            while items:
                low = items.pop(0)
                if len(low) != 2:
                    return None
                start = int.from_bytes(low, "big")
                if kind == b"char":
                    put(start, items.pop(0))
                    continue
                end = int.from_bytes(items.pop(0), "big")
                value = items.pop(0)
                if value == b"[":
                    while (value := items.pop(0)) != b"]":
                        put(start, value)
                        start += 1
                else:
                    for n in range(end - start + 1):
                        put(start + n, value[:-2] + ((int.from_bytes(value[-2:], "big") + n) & 0xFFFF).to_bytes(2, "big"))
        except IndexError:
            return None
    return codes


def unicode_maps(resources):
    maps = {name.encode(): unicode_map(font) for name, font in resources.get("/Font", {}).items()}
    return {name: codes for name, codes in maps.items() if codes}


class TextRuns(pikepdf.TokenFilter):
    """Locate string operands using qpdf's tokenizer, never a regex over PDF syntax.

    Record byte offsets so other operators, inline images, marked content and
    article text are preserved verbatim. Text matrices are local to a BT/ET.
    """
    def __init__(self, maps=None):
        super().__init__()
        self.maps = maps or {}
        self.codes = None
        self.offset = self.block = self.position = 0
        self.runs = []
        self.active = False
        self.valid = True

    def move(self, dx, dy):
        a, b, c, d, x, y = self.matrix
        self.matrix = (a, b, c, d, x+a*dx+c*dy, y+b*dx+d*dy)

    def handle_token(self, token):
        kind, raw = token.type_, token.raw_value
        start = self.offset
        self.offset += len(raw)
        if kind == TT.bad:
            self.valid = False
        # The font survives ET, so track it outside text objects too.
        if kind == TT.name_:
            self.name = raw
        elif kind == TT.word and raw == b"Tf":
            self.codes = self.maps.get(getattr(self, "name", None))
        # Each of these sets the text cursor independently of glyph advances.
        if kind == TT.word and raw in (b"BT", b"Tm", b"Td", b"TD", b"T*", b"'", b'"'):
            self.position += 1
        if kind == TT.word and raw == b"BT":
            if self.active:
                self.valid = False
            self.active = True
            self.block += 1
            self.size = 0
            self.matrix = (1, 0, 0, 1, 0, 0)
            self.leading = 0
            self.nums, self.strings = [], []
        elif self.active:
            if kind in (TT.integer, TT.real):
                self.nums.append(float(raw))
            elif kind == TT.string:
                self.strings.append((start, self.offset, raw))
            elif kind == TT.word:
                if raw == b"ET":
                    self.active = False
                elif raw == b"Tf" and self.nums:
                    self.size = self.nums[-1]
                elif raw == b"Tm" and len(self.nums) == 6:
                    self.matrix = tuple(self.nums)
                elif raw == b"Tr" and self.nums and self.nums[-1] >= 4:
                    # Never alter clipping paths formed from text.
                    self.valid = False
                elif raw == b"TL" and self.nums:
                    self.leading = self.nums[-1]
                elif raw in (b"Td", b"TD") and len(self.nums) == 2:
                    if raw == b"TD":
                        self.leading = -self.nums[1]
                    self.move(*self.nums)
                elif raw in (b"T*", b"'", b'"'):
                    self.move(0, -self.leading)
                if raw in (b"Tj", b"TJ", b"'", b'"'):
                    text = b"".join(s[1:-1] if s.startswith(b"(") and b"\\" not in s
                                    else bytes(pikepdf.Object.parse(s)) for _, _, s in self.strings)
                    if self.codes:
                        text = b"".join(self.codes.get(int.from_bytes(text[k:k+2], "big"), b"?")
                                        for k in range(0, len(text), 2))
                    if text.strip():
                        self.runs.append(Run(b" ".join(text.split()), self.matrix, self.size,
                                             self.strings, self.block, text, self.position))
                self.nums, self.strings = [], []
        return token


def cleaned(stream, raw, merged, counts, annual=False, maps=None):
    # Bound Python tokenization on unusually large drawings. Small, separate
    # overlays are still checked even when the article itself exceeds this.
    if len(raw) > 2 * 1024 * 1024 or not (maps or HINT.search(raw)):
        return None
    tracker = TextRuns(maps)
    # A temporary page lets qpdf tokenize a single stream, including a form.
    view = pikepdf.Page(pikepdf.Dictionary(Type=pikepdf.Name.Page, Contents=stream))
    if view.get_filtered_contents(tracker) != raw or tracker.active or not tracker.valid:
        return None
    edits = []
    annual = annual or b"annualreviews.org" in raw
    # Clearing a Tj/TJ shortens the line. Leave the stamp intact if the next
    # visible text relies on that advance for its own horizontal position.
    continued = {id(a) for a, b in zip(tracker.runs, tracker.runs[1:]) if a.position == b.position}
    for publisher, group, keep in stamps(tracker.runs, merged, annual):
        if id(group[-1]) in continued:
            continue
        if keep and (len(group[0].spans) != 1 or keep not in group[0].spans[0][2]):
            continue
        counts[publisher] += 1
        edits.extend((*span, keep if j == 0 else b"") for j, r in enumerate(group) for span in r.spans)
    if not edits:
        return None
    chunks, pos = [], 0
    for start, end, token, keep in sorted(edits):
        if start < pos or raw[start:end] != token:
            raise ValueError("inconsistent PDF text offsets")
        chunks.extend((raw[pos:start], b"(" + keep + b")"))
        pos = end
    return b"".join(chunks + [raw[pos:]])


def process_page(pdf, page, check, counts, seen):
    forms = [form for _, form in page.resources.get("/XObject", {}).items()
             if form.get("/Subtype") == "/Form" and form.objgen not in seen]
    # Annual Reviews places the citation and access line in separate forms.
    annual = any(b"annualreviews.org" in form.read_bytes()
                 for form in forms if form.get("/Length", 0) < 512)
    for form in forms:
        if form.objgen in seen:
            continue
        seen.add(form.objgen)
        new = cleaned(form, form.read_bytes(), False, counts, annual,
                      unicode_maps(form.get("/Resources", page.resources)))
        if new is not None and not check:
            form.write(new)
    maps = unicode_maps(page.resources)
    contents = page.obj.get("/Contents")
    if contents is None:
        return
    array = isinstance(contents, pikepdf.Array)
    parts = list(contents) if array else [contents]
    changed = False
    for i, part in enumerate(parts):
        raw = part.read_bytes()
        if i > 0 and i == len(parts)-1 and OXFORD.fullmatch(raw):
            counts["Oxford"] += 1
            new = b" Q\n"
        else:
            new = cleaned(part, raw, len(parts) == 1, counts, maps=maps)
        if new is not None and not check:
            parts[i] = pdf.make_stream(new)
            changed = True
    if changed:
        page.obj.Contents = pikepdf.Array(parts) if array else parts[0]


def signed(pdf):
    """Also protect signed originals when invoked directly, outside compressPDF."""
    if "/DocMDP" in pdf.Root.get("/Perms", {}):
        return True
    fields = list(pdf.Root.get("/AcroForm", {}).get("/Fields", []))
    seen = set()
    while fields:
        field = fields.pop()
        if field.is_indirect:
            if field.objgen in seen:
                continue
            seen.add(field.objgen)
        if field.get("/FT") == "/Sig" and field.get("/V") is not None:
            return True
        fields.extend(field.get("/Kids", []))
    return False


class IntegrityError(ValueError):
    """The file must not be sent on for recompression."""


def checked_pages(pdf):
    # qpdf 12 (Ubuntu 26.04) drops non-dictionary entries from the page tree while opening the file, leaving only a warning.
    if any("Pages tree includes non-dictionary object" in str(warning) for warning in pdf.get_warnings()):
        raise IntegrityError("invalid page tree: an entry is not a page")
    for number, page in enumerate(pdf.pages, 1):
        # A broken page tree can point at XMP, sometimes rewritten as a
        # /Page dictionary with just the XML header. Both count as a page.
        if (not isinstance(page.obj, pikepdf.Dictionary) or page.obj.get("/Type") != "/Page"
                or (page.obj.get("/Subtype") == "/XML" and "/Contents" not in page.obj)
                or not isinstance(page.mediabox, pikepdf.Array) or len(page.mediabox) != 4):
            raise IntegrityError(f"invalid page tree at page {number}")
        yield page


def metadata_bytes(pdf):
    return pdf.Root.Metadata.read_bytes() if "/Metadata" in pdf.Root else None


def process(path, check=False):
    """Count recognized objects by publisher. In check mode never save the PDF."""
    counts = Counter()
    with pikepdf.open(path) as pdf:
        if pdf.is_encrypted or signed(pdf):
            return counts
        seen = set()
        for page in checked_pages(pdf):
            process_page(pdf, page, check, counts, seen)
        if counts and not check:
            fd, tmp = tempfile.mkstemp(dir=os.path.dirname(os.path.abspath(path)), prefix=".strip-", suffix=".tmp")
            os.close(fd)
            try:
                original_xmp = metadata_bytes(pdf)
                pdf.save(tmp, fix_metadata_version=False)
                with pikepdf.open(tmp, attempt_recovery=False) as saved:
                    if sum(1 for _ in checked_pages(saved)) != len(pdf.pages):
                        raise IntegrityError("page count changed")
                    if metadata_bytes(saved) != original_xmp:
                        raise IntegrityError("XMP metadata changed")
                os.chmod(tmp, os.stat(path).st_mode & 0o7777)
                os.replace(tmp, path)
            finally:
                if os.path.exists(tmp):
                    os.unlink(tmp)
    return counts


def strip(path):
    return sum(process(path).values())


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--check", action="store_true", help="report matches without modifying files")
    parser.add_argument("files", nargs="+", metavar="PDF")
    args = parser.parse_args()
    status = 0
    for path in args.files:
        try:
            counts = process(path, args.check)
            if counts or args.check:
                detail = ", ".join(f"{key}={value}" for key, value in sorted(counts.items()))
                print(f"{'Found' if args.check else 'Deleted'} {sum(counts.values())} download stamp(s): {path}"
                      + (f" ({detail})" if detail else ""))
        except (OSError, pikepdf.PdfError, ValueError) as e:
            print(f"{path}: {e}", file=sys.stderr)
            status = max(status, 3 if isinstance(e, IntegrityError) else 1)
    return status


if __name__ == "__main__":
    sys.exit(main())
