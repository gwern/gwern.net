#!/usr/bin/env python3
"""Decode downloaded HTML bytes and print its first complete title as UTF-8.

curl owns transport, redirects and decompression; the headers file may contain
several responses. Encoding precedence is BOM, final HTTP charset, HTML meta,
then strict UTF-8. Undeclared non-UTF-8 pages fail instead of guessing an encoding
and permanently caching mojibake. Requires only the Python standard library.
License: CC-0.
"""

import argparse
import codecs
from email.message import Message
import html
from html.parser import HTMLParser
from pathlib import Path
import re
import sys


class TitleError(ValueError):
    pass


def final_headers(raw):
    """Ignore proxy/redirect headers and trailers after the final header block."""
    headers = {}
    status = None
    reading = False
    previous = None
    for line in raw.decode("latin1").splitlines():
        match = re.match(r"HTTP/\S+\s+(\d{3})(?:\s|$)", line)
        if match:
            status = int(match[1])
            headers = {}
            reading = True
            previous = None
        elif reading and not line:
            reading = False
        elif reading and line[:1] in (" ", "\t") and previous:
            headers[previous] += " " + line.strip()
        elif reading and ":" in line:
            name, value = line.split(":", 1)
            previous = name.strip().lower()
            headers[previous] = value.strip()
    if status is not None and not 200 <= status < 300:
        raise TitleError(f"final HTTP status is {status}")
    return headers


def content_charset(content_type):
    message = Message()
    message["content-type"] = content_type
    return message.get_content_charset()


def html_encoding(label, *, meta=False):
    """Use HTML's common legacy aliases, never Python's non-HTML codecs."""
    label = label.strip().lower()
    if meta and label == "x-user-defined":
        return "cp1252"
    aliases = {
        "unicode-1-1-utf-8": "utf-8", "x-sjis": "cp932",
        "windows-31j": "cp932", "x-euc-jp": "euc_jp",
        "x-x-big5": "big5", "x-mac-cyrillic": "mac_cyrillic",
        "unicode": "utf-16-le",
    }
    try:
        name = codecs.lookup(aliases.get(label, label)).name
    except LookupError as error:
        raise TitleError(f"unknown charset {label!r}") from error
    name = {"ascii": "cp1252", "iso8859-1": "cp1252",
            "iso8859-9": "cp1254", "iso8859-11": "cp874",
            "shift_jis": "cp932", "gb2312": "gbk", "euc_kr": "cp949",
            "utf-16": "utf-16-le"}.get(name, name)
    if meta and name in ("utf-16-le", "utf-16-be"):
        name = "utf-8"  # HTML meta declarations cannot select UTF-16.
    allowed = {"utf-8", "utf-16-le", "utf-16-be", "cp866", "cp874",
               "cp932", "cp949", "big5", "gbk", "gb18030", "euc_jp",
               "iso2022_jp", "koi8-r", "koi8-u", "mac-roman", "mac-cyrillic"}
    allowed.update(f"cp{n}" for n in range(1250, 1259))
    allowed.update(f"iso8859-{n}" for n in (2, 3, 4, 5, 6, 7, 8, 10, 13, 14, 15, 16))
    if name not in allowed:
        raise TitleError(f"unsupported HTML charset {label!r}")
    return name


def is_document(headers):
    """Could this response have an HTML title? Flash, PDF, images, archives etc. never do.

    Only an explicit non-document Content-Type is ruled out: a missing type is still parsed."""
    mime = headers.get("content-type", "").split(";")[0].strip().lower()
    return (not mime or mime.startswith("text/") or mime.endswith("+xml")
            or mime == "application/xml") and mime != "image/svg+xml"


class OpaqueHTMLParser(HTMLParser):
    # Title/textarea are RCDATA, not nested markup. We unescape the collected
    # title exactly once; comments or <em> inside it are literal title text.
    CDATA_CONTENT_ELEMENTS = ("script", "style", "title", "textarea", "xmp",
                              "iframe", "noembed", "noframes")

    def __init__(self):
        super().__init__(convert_charrefs=False)

    def handle_starttag(self, tag, attrs):
        if tag == "plaintext":
            self.set_cdata_mode("\0plaintext")

    def handle_startendtag(self, tag, attrs):
        self.handle_starttag(tag, attrs)
        if tag in self.CDATA_CONTENT_ELEMENTS:
            self.set_cdata_mode(tag)  # HTML ignores the slash on these tags.


class MetaCharset(OpaqueHTMLParser):
    def __init__(self):
        super().__init__()
        self.charset = None

    def handle_starttag(self, tag, attrs):
        super().handle_starttag(tag, attrs)
        if tag != "meta" or self.charset is not None:
            return
        values = {}
        for key, value in attrs:
            values.setdefault(key, value or "")
        if values.get("charset"):
            self.charset = values["charset"]
        elif values.get("http-equiv", "").lower() == "content-type":
            self.charset = content_charset(values.get("content", ""))


def decode_html(body, headers):
    if body.startswith((codecs.BOM_UTF32_LE, codecs.BOM_UTF32_BE)):
        raise TitleError("UTF-32 is not a supported HTML encoding")
    for bom, encoding in ((codecs.BOM_UTF8, "utf-8"),
                          (codecs.BOM_UTF16_LE, "utf-16-le"),
                          (codecs.BOM_UTF16_BE, "utf-16-be")):
        if body.startswith(bom):
            return body[len(bom):].decode(encoding, errors="strict")
    label = content_charset(headers.get("content-type", ""))
    if label:
        encoding = html_encoding(label)
    else:
        prescan = MetaCharset()
        prescan.feed(body[:1024].decode("latin1"))
        prescan.close()
        encoding = html_encoding(prescan.charset, meta=True) if prescan.charset else "utf-8"
    try:
        return body.decode(encoding, errors="strict")
    except UnicodeDecodeError as error:
        raise TitleError(f"cannot decode HTML as {encoding} at byte {error.start}; "
                         "no replacement or encoding guess was cached") from error


class TitleParser(OpaqueHTMLParser):
    def __init__(self):
        super().__init__()
        self.active = False
        self.complete = False
        self.parts = []

    def handle_starttag(self, tag, attrs):
        super().handle_starttag(tag, attrs)
        if tag == "title" and not self.complete:
            self.active = True

    def handle_endtag(self, tag):
        if tag == "title" and self.active:
            self.active = False
            self.complete = True

    def handle_data(self, data):
        if self.active:
            self.parts.append(data)

    def handle_entityref(self, name):
        self.handle_data("&" + name + ";")

    def handle_charref(self, name):
        self.handle_data("&#" + name + ";")


def extract_title(document):
    parser = TitleParser()
    parser.feed(document)
    parser.close()
    if parser.active:
        raise TitleError("unterminated title element")
    raw_title = "".join(parser.parts)
    # html.unescape drops some forbidden numeric references entirely. Report
    # them instead of silently caching a different title. HTML's printable
    # Windows-1252 compatibility mappings (eg. &#146; -> ’) remain valid.
    for reference in re.finditer(r"&#(?:[xX]([0-9a-fA-F]+)|([0-9]+));?", raw_title):
        try:
            code = int(reference[1], 16) if reference[1] else int(reference[2])
            decoded = html.unescape(reference[0])
        except ValueError as error:
            raise TitleError("invalid numeric character reference in title") from error
        if forbidden_control(code):
            if not (0x80 <= code <= 0x9f and len(decoded) == 1 and not forbidden_control(ord(decoded))):
                raise TitleError(f"title contains forbidden control reference: U+{code:04X}")
        elif not decoded:
            raise TitleError(f"title contains invalid character reference: U+{code:04X}")
    title = html.unescape(raw_title)
    forbidden = sorted({ord(c) for c in title
                        if forbidden_control(ord(c))})
    if forbidden:
        raise TitleError("title contains forbidden controls: " +
                         ", ".join(f"U+{code:04X}" for code in forbidden))
    return re.sub(r"[\t\n\r\f ]+", " ", title).strip(" ")


def forbidden_control(code):
    return (code < 32 and code not in (9, 10, 12, 13)) or 0x7f <= code <= 0x9f


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--url", required=True)
    parser.add_argument("headers", type=Path)
    parser.add_argument("body", type=Path)
    args = parser.parse_args()
    try:
        headers = final_headers(args.headers.read_bytes())
        if not is_document(headers):
            return 0  # no title to find, which is not an error
        title = extract_title(decode_html(args.body.read_bytes(), headers))
        sys.stdout.buffer.write(title.encode("utf-8"))
    except (OSError, UnicodeError, TitleError) as error:
        print(f"download-title: {args.url!r}: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
