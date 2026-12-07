#!/usr/bin/env python3
"""Add prose/fraction/separator markup without rewriting tags or attributes.

Used by sync.sh after HTML generation. Preserve the input byte-for-byte outside
changed text nodes: serializing a parsed DOM would also rewrite unrelated HTML.
"""

import argparse
from html.parser import HTMLParser
from pathlib import Path
import re


VOID_ELEMENTS = frozenset("area base br col embed hr img input link meta param source track wbr".split())
LITERAL_ELEMENTS = frozenset("script style title textarea pre code xmp iframe noembed noframes plaintext svg math select option".split())
LITERAL_CLASSES = frozenset(("fraction", "separator-inline", "math", "MathJax", "mjx-chtml"))
FRACTION = re.compile(r"\b([0-9]{1,4})⁄([0-9]{1,4})\b")
ORDINAL = re.compile(r"(?<![\w/])([1-4]|20|21)(st|nd|rd|th)(?!\w)")
ORDINAL_SUFFIXES = {"1": "st", "2": "nd", "3": "rd", "4": "th", "20": "th", "21": "st"}
BEST_OF_N = re.compile(r"(?<![\w/])([Bb]est)-[Oo]f-[nN](?!\w)")
VARIABLE = re.compile(r"(?<!\w)(?:_n_s|_X_s|_r_s|_n_th)(?!\w)")
DE_NOVO = re.compile(r"(?<![\w/])(?:de novo|De Novo|De novo)(?!\w)")
GENE = re.compile(r"(?<![\w/])PCSK9(?!\w)")
DIMENSION = re.compile(r"(?<![\w/])n-dimensional(?!\w)")
UNITS = re.compile(r"(?<![\w/])(?:kg/m\(2\)|g/cm2)(?!\w)")


def prose_markup(data, tags):
    """Replace sync.sh's prose-to-HTML rewrites only in rendered prose.

    Token boundaries avoid altering words such as "best-of-novel". Existing
    emphasis/superscripts are respected, so a repeated build cannot nest them.
    The 1st–4th rules can now run on pages as well as annotations: code/pre are
    excluded by the caller, unlike the old source-wide GTX substitutions.
    """
    if not {"sup", "sub"}.intersection(tags):
        data = ORDINAL.sub(lambda match: (match[1] + "<sup>" + match[2] + "</sup>"
                           if ORDINAL_SUFFIXES[match[1]] == match[2] else match[0]), data)
        data = UNITS.sub(lambda match: {"kg/m(2)": "kg⧸m<sup>2</sup>",
                                      "g/cm2": "g⧸cm<sup>2</sup>"}[match[0]], data)
    if {"em", "i", "var"}.intersection(tags):
        return data.replace("𝛽", "β")
    data = BEST_OF_N.sub(r"\1-of-<em>n</em>", data)
    data = VARIABLE.sub(lambda match: "<em>" + match[0][1] + "</em>" + match[0][3:], data)
    data = re.sub(r"\([nN] = ", "(<em>n</em> = ", data)
    data = DE_NOVO.sub(r"<em>\g<0></em>", data)
    data = DIMENSION.sub("<em>n</em>-dimensional", data)
    data = GENE.sub("<em>PCSK9</em>", data)
    return data.replace("𝛽", "<em>β</em>")


class TextTypography(HTMLParser):
    # HTMLParser only recognizes script/style as raw text by default. Treat
    # RCDATA as opaque too: this transformer never edits title/textarea content.
    CDATA_CONTENT_ELEMENTS = ("script", "style", "title", "textarea", "xmp",
                              "iframe", "noembed", "noframes")

    def __init__(self, source, mode):
        super().__init__(convert_charrefs=False)
        self.source = source
        self.mode = mode
        self.stack = []
        self.edits = []
        self.line_starts = [0] + [match.end() for match in re.finditer("\n", source)]

    def handle_starttag(self, tag, attrs):
        if tag not in VOID_ELEMENTS:
            classes = dict(attrs).get("class") or ""
            literal = tag in LITERAL_ELEMENTS or bool(LITERAL_CLASSES.intersection(classes.split()))
            self.stack.append((tag, literal))
            if tag == "plaintext":
                # Unlike other raw-text elements, plaintext has no end tag.
                self.set_cdata_mode("\0plaintext")

    def handle_startendtag(self, tag, attrs):
        # Foreign elements honor the slash; non-void HTML elements ignore it.
        if tag in {"svg", "math"} or any(name in {"svg", "math"} for name, _ in self.stack):
            return
        if tag not in VOID_ELEMENTS:
            self.handle_starttag(tag, attrs)
            if tag != "plaintext" and tag in self.CDATA_CONTENT_ELEMENTS:
                self.set_cdata_mode(tag)

    def handle_endtag(self, tag):
        for i in range(len(self.stack) - 1, -1, -1):
            if self.stack[i][0] == tag:
                del self.stack[i:]
                break

    def handle_data(self, data):
        if any(literal for _, literal in self.stack):
            return
        if self.mode == "prose":
            replacement = prose_markup(data, {tag for tag, _ in self.stack})
        elif self.mode == "fraction":
            replacement = FRACTION.sub(r'<span class="fraction">\1⁄\2</span>', data)
        else:
            replacement = data.replace(" • ", ' <span class="separator-inline">•</span> ')
        if replacement != data:
            line, column = self.getpos()
            start = self.line_starts[line - 1] + column
            self.edits.append((start, start + len(data), replacement))


def transform(source, mode):
    parser = TextTypography(source, mode)
    parser.feed(source)
    parser.close()
    parts = []
    end = 0
    for start, stop, replacement in parser.edits:
        parts.extend((source[end:start], replacement))
        end = stop
    parts.append(source[end:])
    return "".join(parts)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("mode", choices=("prose", "fraction", "separator"))
    parser.add_argument("files", nargs="+", type=Path)
    args = parser.parse_args()
    for path in args.files:
        with path.open(encoding="utf-8", newline="") as handle:
            source = handle.read()
        result = transform(source, args.mode)
        if result != source:
            with path.open("w", encoding="utf-8", newline="") as handle:
                handle.write(result)


if __name__ == "__main__":
    main()
