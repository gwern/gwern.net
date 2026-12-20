#!/usr/bin/env python3
"""strip-pdf-stamp: delete the 'Downloaded from … Wiley Online Library on [date]' margin stamp from a PDF, in place. CC0.

Usage: strip-pdf-stamp.py FILE (run by `compressPDF`, before OCR & compression)

A text block is deleted only if its whole text is the stamp, whether it is still Wiley's own object on each page, or Ghostscript
has since merged it into the page. Anything else (eg. text in re-encoded fonts) is left alone; if there is no stamp, so is the file.
"""
import os
import re
import sys
import tempfile

import pikepdf

STAMP = re.compile(rb"[\dXx]{7,8}, .{0,60}?Downloaded from https?://.{1,400}Wiley Online Library on \[\d\d/\d\d/\d{4}\]\. "
                   rb"See the Terms and Conditions.{1,300}Creative Commons License\.?", re.DOTALL)
SHOW = {"Tj", "TJ", "'", '"'}


def strings(operands):
    for o in operands:
        if isinstance(o, pikepdf.String):
            yield bytes(o)
        elif isinstance(o, pikepdf.Array):
            yield from strings(o)


def strip_stream(stream):
    """The new content of a page or form XObject, or None if it has no stamp."""
    kept, block, found = [], None, False
    for instruction in pikepdf.parse_content_stream(stream):
        operator = str(instruction.operator)
        if operator == "BT":
            block = []
        (kept if block is None else block).append(instruction)
        if operator == "ET" and block is not None:
            text = b"".join(s for i in block if str(i.operator) in SHOW for s in strings(i.operands))
            if STAMP.fullmatch(text.strip()):
                block = [i for i in block if str(i.operator) not in SHOW]
                found = True
            kept += block
            block = None
    return pikepdf.unparse_content_stream(kept + (block or [])) if found else None


def strip(path):
    """Returns the number of stamps deleted."""
    n = 0
    with pikepdf.open(path) as pdf:
        if pdf.is_encrypted:
            return 0
        seen = set()
        for page in pdf.pages:
            for _, form in page.resources.get("/XObject", {}).items():
                if form.get("/Subtype") != "/Form" or form.objgen in seen:
                    continue
                seen.add(form.objgen)
                if b"Downloaded from http" in form.read_bytes():
                    new = strip_stream(form)
                    if new is not None:
                        form.write(new)
                        n += 1
            contents = page.obj.get("/Contents")
            parts = contents if isinstance(contents, pikepdf.Array) else [] if contents is None else [contents]
            if any(b"Downloaded from http" in part.read_bytes() for part in parts):
                new = strip_stream(page)
                if new is not None:
                    page.obj.Contents = pdf.make_stream(new)
                    n += 1
        if n:
            fd, tmp = tempfile.mkstemp(dir=os.path.dirname(os.path.abspath(path)), prefix=".strip-", suffix=".tmp")
            os.close(fd)
            try:
                pdf.save(tmp)
                with pikepdf.open(tmp) as check:
                    if len(check.pages) != len(pdf.pages):
                        raise ValueError("page count changed")
                os.chmod(tmp, os.stat(path).st_mode & 0o7777)
                os.replace(tmp, path)
            finally:
                if os.path.exists(tmp):
                    os.unlink(tmp)
    return n


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit("Usage: strip-pdf-stamp.py FILE")
    if count := strip(sys.argv[1]):
        print(f"Deleted {count} Wiley download stamps: {sys.argv[1]}")
