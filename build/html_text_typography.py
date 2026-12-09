#!/usr/bin/env python3
"""Add prose/fraction/separator markup & micro-typographic spacing without rewriting tags or attributes.

Used by sync.sh after HTML generation. Preserve the input byte-for-byte outside
changed text nodes: serializing a parsed DOM would also rewrite unrelated HTML.

The `spacing` mode replaces the old `nonbreakSpace` sed pass in sync.sh
(<https://github.com/gwern/gwern.net/issues/55>), which rewrote raw HTML as
strings and so also hit attributes, code, and comments. It only ever inserts
invisible/thin space characters into text nodes (or swaps a `<wbr>` or a space
for one), and is idempotent.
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

WJ, HAIR, THIN, ZWSP, CITE_SPACE = "\u2060", "\u200a", "\u2009", "\u200b", "\u2005"
# Formatting which may sit between a link and adjacent punctuation without
# separating them visually (unlike eg. <sup>, <code>, or an image).
INLINE_FORMATTING = frozenset(("em", "strong", "i", "b", "span"))
ELLIPSIS_INDEX = re.compile(r"(?<=[a-z])[…⋯⋱](?=[0-9])")
ADJACENT_QUOTES = re.compile(r"“(?=“)|”(?=”)")
INVISIBLE_SPACES = re.compile("[" + HAIR + ZWSP + "]{2,}")
CITE_NAME = r"[A-Z\u00C0-\u00DE](?:[\w-]|[’'](?=\w\w))*"  # "O’Brien", but not the possessive "Smith’s"
CITE_YEAR = r"(?:1[5-9][0-9]{2}|20[0-9]{2})[a-z]?(?![\w/–-]|[.,][0-9])"
CITE_ET_AL = re.compile(r"(?<![\w-])" + CITE_NAME + r"( )et( )al\.?( )" + CITE_YEAR)
CITE_PAIR = re.compile(r"(?<![\w-])" + CITE_NAME + r"( )&( )" + CITE_NAME + r"( )" + CITE_YEAR)
# A lone capitalized word before a year is usually not a citation ("Copyright
# 2014", "NeurIPS 2019"), so the single-author form is only recognized where it
# is the entire text of a link; and even then, not for words such as these
# ("In 1999", "March 2020", "Windows 2000").
CITE_SINGLE = re.compile(r"\s*(" + CITE_NAME + r")( )" + CITE_YEAR + r"\s*")
NOT_SURNAMES = frozenset("""
A About After Almost An And Approximately Around As At Autumn Before Between But By Chapter Circa Christmas
During Early Easter Fall Figure For From Halloween If In Into Issue Just Late Mid Nearly No Number Of Office
On Only Or Over Page Roughly Section Since Some Spring Summer Table The Then Through Throughout Till To Under
Until Version Vol Volume When Windows Winter Year
January February March April May June July August September October November December
Jan Feb Mar Apr Jun Jul Aug Sep Sept Oct Nov Dec
Monday Tuesday Wednesday Thursday Friday Saturday Sunday
""".split())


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


class Spacing(TextTypography):
    """Micro-typographic spacing around links, parentheses, quotes, ellipses & citations.

    Two kinds of rule. *Adjacency* rules look at which tags sit between two text
    nodes (`</a>` then `,`; `(` then `<a>`). *Run* rules are regexps over the
    visible text of a run of text nodes joined by tags/entities which do not
    interrupt the reading of the text (`<sub>`, `&amp;`, the date-range span
    which wraps years), so that eg. `x<sub>…9</sub>` or
    `Foo et al <span class="date-range">2020` are seen as one string.
    """

    def __init__(self, source):
        super().__init__(source, "spacing")
        self.last_text = None  # (source offset, data) of the preceding visible text node
        self.since_text = []   # tag events since then: ("start"|"end", tag, classes, offset, length)
        self.run = []          # [(visible char, source offset or None)]

    def here(self):
        line, column = self.getpos()
        return self.line_starts[line - 1] + column

    def literal(self):
        return any(literal for _, literal in self.stack)

    def insert(self, position, text):
        self.edits.append((position, position, text))

    def interrupt(self):
        self.flush()
        self.last_text = None
        self.since_text = []

    def in_link(self):
        return any(tag == "a" for tag, _ in self.stack)

    def flush(self, in_link=None):
        text = "".join(char for char, _ in self.run)
        position = [where for _, where in self.run]
        self.run = []
        for match in ELLIPSIS_INDEX.finditer(text):
            self.insert(position[match.start()], WJ)
            self.insert(position[match.start()] + 1, WJ)
        for match in ADJACENT_QUOTES.finditer(text):
            self.insert(position[match.start()] + 1, HAIR)
        for i, char in enumerate(text[:-1]):
            if char == "𝒪" and text[i + 1] == "(":
                self.insert(position[i] + 1, THIN)
        spaces = set()
        for pattern in (CITE_ET_AL, CITE_PAIR):
            for match in pattern.finditer(text):
                spaces.update(match.start(group) for group in (1, 2, 3))
        match = CITE_SINGLE.fullmatch(text)
        if match and match[1] not in NOT_SURNAMES and (self.in_link() if in_link is None else in_link):
            spaces.add(match.start(2))
        for i in sorted(spaces):
            self.edits.append((position[i], position[i] + 1, CITE_SPACE))

    def handle_starttag(self, tag, attrs):
        start, length = self.here(), len(self.get_starttag_text())
        classes = (dict(attrs).get("class") or "").split()
        was_literal = self.literal()
        super().handle_starttag(tag, attrs)
        if was_literal or self.literal():
            self.interrupt()
            return
        if tag == "a" and self.last_text:
            where, data = self.last_text
            tags = [(event[1], event[2]) for event in self.since_text]
            if all(event[0] == "start" for event in self.since_text):
                # "( <a>": the open parenthesis otherwise touches the link.
                if (all(name in ("em", "strong") or (name == "span" and "smallcaps" in names) for name, names in tags)
                        and data.endswith("(") and (len(data) == 1 or data[-2].isspace())):
                    self.insert(where + len(data), HAIR)
                # "/<wbr><a>": a visible gap rather than a bare break opportunity.
                elif [name for name, _ in tags] == ["wbr"] and data.endswith("/"):
                    self.edits.append((self.since_text[0][3], self.since_text[0][3] + self.since_text[0][4], HAIR))
        if not (tag == "sub" or (tag == "span" and "date-range" in classes)):
            self.flush()
        self.since_text.append(("start", tag, classes, start, length))

    def handle_endtag(self, tag):
        was_literal, in_link = self.literal(), self.in_link()
        super().handle_endtag(tag)
        if was_literal:
            self.interrupt()
            return
        if tag != "sub":
            self.flush(in_link)
        self.since_text.append(("end", tag, [], self.here(), 0))

    def handle_data(self, data):
        if self.literal():
            self.interrupt()
            return
        start = self.here()
        events = self.since_text
        if any(event[1] == "a" for event in events) \
                and all(event[0] == "end" and (event[1] == "a" or event[1] in INLINE_FORMATTING) for event in events):
            if data[0] in ";,.":
                # Keep the punctuation on the link's line & out of its underline.
                self.insert(start, WJ)
            elif data[0] == "/":
                # "</a>/<a>": the slash is otherwise bitten by both links.
                self.insert(start, WJ + HAIR + WJ)
                if len(data) == 1 or not (data[1].isspace() or data[1] in HAIR + ZWSP):
                    self.insert(start + 1, HAIR)
        elif (self.last_text and self.last_text[1].endswith("/") and len(events) == 1
              and events[0][:2] == ("start", "wbr") and data[0] in '"“'):
            self.edits.append((events[0][3], events[0][3] + events[0][4], HAIR))
        self.run.extend((char, start + i) for i, char in enumerate(data))
        self.last_text = (start, data)
        self.since_text = []

    def handle_entityref(self, name):
        if self.literal() or name != "amp":
            self.interrupt()
        else:  # visible, but never edited: the offset is that of the entity
            self.run.append(("&", self.here()))
            self.last_text = None
            self.since_text = []

    def handle_charref(self, name):
        self.interrupt()

    def handle_comment(self, data):
        self.interrupt()

    def handle_decl(self, decl):
        self.interrupt()

    def handle_pi(self, data):
        self.interrupt()

    def unknown_decl(self, data):
        self.interrupt()

    def close(self):
        super().close()
        self.flush()


class SpacingCleanup(TextTypography):
    """Collapse runs of invisible spaces, so repeated or overlapping insertions cannot accumulate."""

    def __init__(self, source):
        super().__init__(source, "spacing")

    def handle_data(self, data):
        if any(literal for _, literal in self.stack):
            return
        replacement = INVISIBLE_SPACES.sub(lambda match: HAIR if HAIR in match[0] else ZWSP, data)
        if replacement != data:
            line, column = self.getpos()
            start = self.line_starts[line - 1] + column
            self.edits.append((start, start + len(data), replacement))


def apply_edits(source, edits):
    parts = []
    end = 0
    for start, stop, replacement in sorted(set(edits), key=lambda edit: edit[:2]):
        if start < end:  # overlaps an edit already applied
            continue
        parts.extend((source[end:start], replacement))
        end = stop
    parts.append(source[end:])
    return "".join(parts)


def transform(source, mode):
    if mode == "spacing":
        for parser_class in (Spacing, SpacingCleanup):
            parser = parser_class(source)
            parser.feed(source)
            parser.close()
            source = apply_edits(source, parser.edits)
        return source
    parser = TextTypography(source, mode)
    parser.feed(source)
    parser.close()
    return apply_edits(source, parser.edits)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("mode", choices=("prose", "fraction", "separator", "spacing"))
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
