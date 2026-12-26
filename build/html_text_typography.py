#!/usr/bin/env python3
"""Apply rendered typography and spacing to visible text.

Used by sync.sh after HTML generation. Preserve the input byte-for-byte outside
targeted edits: serializing a parsed DOM would also rewrite unrelated HTML.

The "all" mode also normalizes Pandoc's void tags as sync.sh did, then runs
prose, fraction, separator and spacing with one HTML parse. Individual modes
remain available for targeted text-only edits.
The `lint` mode only reports likely formatting mistakes in rendered prose.
Add --lint to a rewrite mode to check its output without reopening the files.

The `spacing` mode replaces the old `nonbreakSpace` sed pass in sync.sh
(<https://github.com/gwern/gwern.net/issues/55>), which rewrote raw HTML as
strings and so also hit attributes, code, and comments. It only ever inserts
invisible/thin space characters into text nodes (or swaps a `<wbr>` or a space
for one), and is idempotent.
"""

import argparse
from bisect import bisect_left, bisect_right
from html.parser import HTMLParser
from pathlib import Path
import re


VOID_ELEMENTS = frozenset("area base br col embed hr img input link meta param source track wbr".split())
LITERAL_ELEMENTS = frozenset("script style title textarea pre code xmp iframe noembed noframes plaintext svg math select option".split())
LITERAL_CLASSES = frozenset(("fraction", "separator-inline", "math", "MathJax", "mjx-chtml"))
FRACTION = re.compile(r"\b([0-9]{1,4})⁄([0-9]{1,4})\b")
# Cheap necessary substrings for prose_markup; keep in sync with its rules.
PROSE_MARKERS = re.compile(r"1st|2nd|3rd|4th|20th|kg/m|g/cm|𝛽|[Bb]est-|_[nXr]_|\([nN] = |[Dd]e[\s-][nN]ovo|[Ee]x[\s-][Vv]ivo|[Ii]n[\s-](?:[Ss]itu|[Vv]ivo|[Vv]itro|[Ss]ilico|[Uu]tero)|n-dimensional|PCSK9")
ORDINAL = re.compile(r"(?<![\w/])([1-4]|20|21)(st|nd|rd|th)(?!\w)")
ORDINAL_SUFFIXES = {"1": "st", "2": "nd", "3": "rd", "4": "th", "20": "th", "21": "st"}
BEST_OF_N = re.compile(r"(?<![\w/])([Bb]est)-[Oo]f-[nN](?!\w)")
VARIABLE = re.compile(r"(?<!\w)(?:_n_s|_X_s|_r_s|_n_th)(?!\w)")
# Latin phrases not yet naturalized in English (unlike "ad hoc", "post hoc", or "et al"); documented in </style-guide>.
LATIN = re.compile(r"(?<![\w/-])(?:[Dd]e[\s-][Nn]ovo|[Ee]x[\s-][Vv]ivo|[Ii]n[\s-](?:[Ss]itu|[Vv]ivo|[Vv]itro|[Ss]ilico|[Uu]tero))(?!\w)")
GENE = re.compile(r"(?<![\w/])PCSK9(?!\w)")
DIMENSION = re.compile(r"(?<![\w/])n-dimensional(?!\w)")
UNITS = re.compile(r"(?<![\w/])(?:kg/m\(2\)|g/cm2)(?!\w)")

WJ, HAIR, THIN, ZWSP, CITE_SPACE = "\u2060", "\u200a", "\u2009", "\u200b", "\u2005"
# Formatting which may sit between a link and adjacent punctuation without
# separating them visually (unlike eg. <sup>, <code>, or an image).
INLINE_FORMATTING = frozenset(("em", "strong", "i", "b", "span"))
RUN_MARKERS = re.compile(r"[…⋯⋱]|“\u200a?“|”\u200a?”|𝒪\u2009?\(")
ELLIPSIS_INDEX = re.compile(r"(?<=[a-z])[…⋯⋱](?=[0-9])")
ADJACENT_QUOTES = re.compile(r"“\u200a?(?=“)|”\u200a?(?=”)")
BIG_O = re.compile(r"𝒪\u2009?(?=\()")
# Link texts which are themselves a URL or path: '/doc/index', 'https://…', 'www.…', 'example.com/foo'.
URL_TEXT = re.compile(r"\s*(?:/|www\.|[\w.-]+\.[a-z]{2,}/\S*\s*$)|.*://", re.S)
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
    data = LATIN.sub(r"<em>\g<0></em>", data)
    data = DIMENSION.sub("<em>n</em>-dimensional", data)
    data = GENE.sub("<em>PCSK9</em>", data)
    return data.replace("𝛽", "<em>β</em>")


def fraction_markup(data):
    return FRACTION.sub(r'<span class="fraction">\1⁄\2</span>', data) if "⁄" in data else data


def separator_markup(data):
    return data.replace(" • ", ' <span class="separator-inline">•</span> ')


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
            replacement = fraction_markup(data)
        else:
            replacement = separator_markup(data)
        if replacement != data:
            line, column = self.getpos()
            start = self.line_starts[line - 1] + column
            self.edits.append((start, start + len(data), replacement))


class TypographyLint(TextTypography):
    """Flag likely rendering mistakes without guessing the intended correction."""
    prose = re.compile(r"\$(?:La)?TeX\$|[Α-Ωα-ω]_[a-zA-Z]_(?!\w)|[$£€¥],(?=\d)|(?<![\s.]) ,")
    page_break = re.compile(r'<span id="pg\d+"></span>[,.]')
    # Both ranges and single years can be false matches inside URLs or journal citations.
    url = re.compile(r"https?://[^\s<>]*$", re.I)
    pagination = re.compile(r"\b(?:pp?\.\s*|\d+\s*\(\d+\):\s*|\d{1,3}:)$", re.I)
    # Check units and decimal points only around single years.
    year = re.compile(r'\d{4}<sub>(?:<span [^>]*>)?[\d,]+ya(?:</span>)?</sub></span>')
    before = re.compile(r'\b(?:elev(?:ation)?\.?|\w+_TIME)\s+$', re.I)
    after = re.compile(r'\s+(?:ft|feet|mm|km|kg|lbs|mph|kHz|MHz|GHz)\b', re.I)

    def __init__(self, source):
        super().__init__(source, "lint")
        self.warnings = []

    def warn(self, offset, issue):
        line = bisect_right(self.line_starts, offset)
        self.warnings.append((line, issue.replace("\n", " ")))

    def handle_data(self, data):
        if any(literal for _, literal in self.stack):
            return
        line, column = self.getpos()
        start = self.line_starts[line - 1] + column
        self.check_text(start, data)

    def check_text(self, start, data):
        for match in self.prose.finditer(data):
            offset = start + match.start()
            if match[0] == " ,":
                # Verbatim samples can mark just this comma, never a whole quotation.
                if self.source.startswith("<!-- sic -->", start + match.end()):
                    continue
                context = self.source[max(0, offset - 25):offset + 16]
                self.warn(offset, f"space before comma: {context}")
            else:
                self.warn(offset, f"check prose {match[0]!r}")
        if data.endswith(" ") and data.strip() and self.page_break.match(self.source, start + len(data)):
            self.warn(start + len(data) - 1, "space before punctuation at a page break")

    def handle_starttag(self, tag, attrs):
        super().handle_starttag(tag, attrs)
        if tag != "span" or "date-range" not in (dict(attrs).get("class") or "").split():
            return
        if any(literal for _, literal in self.stack):
            return
        line, column = self.getpos()
        start = self.line_starts[line - 1] + column
        self.check_date(start, start + len(self.get_starttag_text()))

    def check_date(self, start, digits):
        left = self.source[max(0, start - 256):start]
        year = self.year.match(self.source, digits)
        if self.url.search(left) or self.pagination.search(left):
            self.warn(start, f"date annotation inside URL or page reference: {left[-40:]}{self.source[digits:digits+4]}")
        elif year:
            right = self.source[year.end():year.end() + 45]
            # A repeated noun flanking a count, e.g. "Tips 2000 Practical Tips".
            noun = re.search(r"\b([A-Za-z]{3,}s)\s+$", left)
            repeated = noun and re.match(r"\s+(?:\w+\s+)?" + noun[1] + r"\b", right, re.I)
            if re.search(r"\d\.$", left) or re.match(r"\.\d", right):
                self.warn(start, f"year annotation inside dotted number or date: {left[-22:]}{year[0][:4]}{right[:22]}")
            elif self.before.search(left) or self.after.match(right) or repeated:
                self.warn(start, f"quantity marked as year? {left[-22:]}{year[0][:4]}{right[:22]}")


def lint(source):
    if "date-range" not in source and 'id="pg' not in source and not TypographyLint.prose.search(source):
        return []
    parser = TypographyLint(source)
    parser.feed(source)
    parser.close()
    return parser.warnings


# Only the fixed, non-nested wrappers emitted by the three text rewrites.
# Their contents are atomic for spacing (no links, punctuation or citations).
GENERATED = re.compile(r'<(em|sup)>[^<]*</\1>|<span class="(?:fraction|separator-inline)">[^<]*</span>')


class Spacing(TextTypography):
    """Micro-typographic spacing around links, parentheses, quotes, ellipses & citations.

    Two kinds of rule. *Adjacency* rules look at which tags sit between two text
    nodes (`</a>` then `,`; `(` then `<a>`). *Run* rules are regexps over the
    visible text of a run of text nodes joined by tags/entities which do not
    interrupt the reading of the text (`<sub>`, `&amp;`, the date-range span
    which wraps years), so that eg. `x<sub>…9</sub>` or
    `Foo et al <span class="date-range">2020` are seen as one string.
    """

    def __init__(self, source, markup, check):
        super().__init__(source, "spacing")
        self.last_text = None  # (source offset, data) of the preceding visible text node
        self.since_text = []   # tag events since then: ("start"|"end", tag, classes, offset, length)
        self.link = None       # [(visible text, source offset or None if not editable)] of the current link
        self.run = []          # [(visible text, source offset or None for &amp;)]
        self.markup = [] if markup else None
        self.growth = 0
        self.nodes = []  # (start, stop, is date start tag), in document order
        self.check = check
        self.pages = check and 'id="pg' in source
        self.cleanup = bool(INVISIBLE_SPACES.search(source))

    def here(self):
        # HTMLParser reports input positions; spacing operates after inline markup.
        line, column = self.getpos()
        return self.line_starts[line - 1] + column + self.growth

    def literal(self):
        return any(literal for _, literal in self.stack)

    def insert(self, position, text):
        self.edits.append((position, position, text))

    def replace_wbr(self):
        # In </a>/<wbr><a>, the preceding slash already added a hair space
        # at this position. Replacing <wbr> supplies it just once.
        _, _, _, start, length = self.since_text[0]
        if self.edits and self.edits[-1] == (start, start, HAIR):
            self.edits.pop()
        self.edits.append((start, start + length, HAIR))

    def interrupt(self):
        self.flush()
        self.last_text = None
        self.since_text = []

    def in_link(self):
        return any(tag == "a" for tag, _ in self.stack)

    def link_text(self, data, start=None):
        if self.link is not None:
            self.link.append((data, start))

    def space_link_slashes(self):
        """'A/B' in a link: the underline's text-shadow bites the letters beside the slash.

        Decided on the whole link text, so that formatting ('A/<em>B</em>') does not matter
        & links which show a URL or path can be skipped. As with "</a>/", a line can break
        only after the slash. Existing gaps are kept.
        """
        chunks, self.link = self.link or [], None
        text = "".join(data for data, _ in chunks)
        if "/" not in text or URL_TEXT.match(text):
            return
        position = [None if start is None else start + i for data, start in chunks for i in range(len(data))]
        gaps = "/" + WJ + HAIR + THIN + ZWSP
        for i in range(1, len(text) - 1):
            if text[i] != "/" or position[i] is None or "/" in (text[i - 1], text[i + 1]):
                continue
            if not (text[i - 1].isspace() or text[i - 1] in gaps):
                self.insert(position[i], WJ + HAIR + WJ)
            if not (text[i + 1].isspace() or text[i + 1] in gaps):
                self.insert(position[i] + 1, HAIR)

    def flush(self, in_link=None):
        if not self.run:
            return
        run, self.run = self.run, []
        text = run[0][0] if len(run) == 1 else "".join(data for data, _ in run)
        link = self.in_link() if in_link is None else in_link
        # Cached fragments can already contain the old breakable gaps.
        # Match citations in either spelling without changing source offsets.
        if CITE_SPACE in text:
            text = text.replace(CITE_SPACE, " ")
        # Build the character-to-source map only for runs with possible edits.
        if not (RUN_MARKERS.search(text) or " et al" in text or " & " in text
                or (link and " " in text)):
            return
        position = []
        for data, start in run:
            if start is None:
                position.append(None)
            else:
                position.extend(range(start, start + len(data)))
        for match in ELLIPSIS_INDEX.finditer(text):
            self.insert(position[match.start()], WJ)
            self.insert(position[match.start()] + 1, WJ)
        # A hair/thin space permits a break after itself. Glue the gap to
        # the next glyph, also when upgrading previously formatted fragments.
        for pattern, gap in ((ADJACENT_QUOTES, HAIR), (BIG_O, THIN)):
            for match in pattern.finditer(text):
                self.insert(position[match.end() - 1] + 1, (gap if len(match[0]) == 1 else "") + WJ)
        # Do not force an arbitrarily long pair of surnames onto one line.
        # Allow wrapping after "&", keeping it with the first surname.
        # Keep single surnames, "et al" and their years together.
        spaces = {}
        for marker, pattern, breakable in ((" et al", CITE_ET_AL, None), (" & ", CITE_PAIR, 2)):
            if marker not in text:
                continue
            for match in pattern.finditer(text):
                for group in (1, 2, 3):
                    spaces[match.start(group)] = group != breakable
        match = CITE_SINGLE.fullmatch(text) if link else None
        if match and match[1] not in NOT_SURNAMES:
            spaces[match.start(2)] = True
        for i, glue in spaces.items():
            self.edits.append((position[i], position[i] + 1, CITE_SPACE + (WJ if glue else "")))

    def handle_starttag(self, tag, attrs):
        start, length = self.here(), len(self.get_starttag_text())
        classes = (dict(attrs).get("class") or "").split()
        was_literal = self.literal()
        super().handle_starttag(tag, attrs)
        if tag == "a" and not was_literal:
            self.link = []
        elif tag in ("br", "wbr"):
            self.link_text("\n" if tag == "br" else ZWSP)
        if was_literal or self.literal():
            self.interrupt()
            return
        if self.check and tag == "span" and "date-range" in classes:
            self.nodes.append((start, start + length, True))
        if tag == "a" and self.last_text:
            where, data = self.last_text
            tags = [(event[1], event[2]) for event in self.since_text]
            if all(event[0] == "start" for event in self.since_text):
                # Separate the link underline from "(" without stranding
                # the parenthesis at line end. Retain ordinary author spaces.
                before = data.removesuffix(HAIR)
                if (all(name in ("em", "strong") or (name == "span" and "smallcaps" in names) for name, names in tags)
                        and before.endswith("(") and (len(before) == 1 or before[-2].isspace())):
                    self.insert(where + len(data), (HAIR if before == data else "") + WJ)
                # "/<wbr><a>": a visible gap rather than a bare break opportunity.
                elif [name for name, _ in tags] == ["wbr"] and data.endswith("/"):
                    self.replace_wbr()
        if not (tag == "sub" or (tag == "span" and "date-range" in classes)):
            self.flush()
        self.since_text.append(("start", tag, classes, start, length))

    def handle_endtag(self, tag):
        was_literal, in_link = self.literal(), self.in_link()
        super().handle_endtag(tag)
        if tag == "a":
            self.space_link_slashes()
        if was_literal:
            self.interrupt()
            return
        if tag != "sub":
            self.flush(in_link)
        self.since_text.append(("end", tag, [], self.here(), 0))

    def visible(self, start, data):
        if data:
            self.space_text(start, data)
            # Store only possible matches. Every prose warning contains
            # a dollar sign, underscore or comma, or precedes a page break.
            if (self.check and ("$" in data or "_" in data or "," in data or (self.pages and data.endswith(" ")))
                    or self.cleanup and INVISIBLE_SPACES.search(data)):
                self.nodes.append((start, start + len(data), False))

    def handle_data(self, data):
        if self.literal():
            self.link_text(data)
            self.interrupt()
            return
        start = self.here()
        if self.markup is None:
            self.visible(start, data)
            return
        original = start - self.growth
        text = data
        if PROSE_MARKERS.search(data):
            text = prose_markup(data, {tag for tag, _ in self.stack})
        text = separator_markup(fraction_markup(text))
        if text == data:
            self.visible(start, data)
            return
        self.markup.append((original, original + len(data), text))
        self.growth += len(text) - len(data)
        # A newly generated wrapper ends a run just as if it were already in
        # the input. Do not run HTMLParser again or scan original tags.
        offset = 0
        for wrapper in GENERATED.finditer(text):
            self.visible(start + offset, text[offset:wrapper.start()])
            self.interrupt()
            self.link_text("&")
            if wrapper[1]:
                # The last closing tag still matters. In particular, </sup>
                # blocks link punctuation spacing whereas </em> allows it.
                self.since_text.append(("end", wrapper[1], (), 0, 0))
            offset = wrapper.end()
        self.visible(start + offset, text[offset:])

    def finish(self):
        html = apply_edits(self.source, self.markup)
        html = apply_edits(html, self.edits, self.nodes)
        if self.cleanup:
            edits = []
            for a, b, date in self.nodes:
                if not date and INVISIBLE_SPACES.search(html, a, b):
                    edits.append((a, b, collapse_spaces(html[a:b])))
            html = apply_edits(html, edits, self.nodes)
        if not self.check or not self.nodes:
            return html, []
        # Reuse the exact checks on final text and line numbers. No second parse.
        checker = TypographyLint(html)
        for a, b, date in self.nodes:
            if date:
                checker.check_date(a, b)
            else:
                checker.check_text(a, html[a:b])
        return html, checker.warnings

    def space_text(self, start, data):
        self.link_text(data, start)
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
            self.replace_wbr()
        self.run.append((data, start))
        self.last_text = (start, data)
        self.since_text = []

    def handle_entityref(self, name):
        self.link_text("&") # stands for any visible character
        if self.literal() or name != "amp":
            self.interrupt()
        else:  # visible, but never edited: the offset is that of the entity
            self.run.append(("&", self.here()))
            self.last_text = None
            self.since_text = []

    def handle_charref(self, name):
        self.link_text("&")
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


def collapse_spaces(data):
    return INVISIBLE_SPACES.sub(lambda match: HAIR if HAIR in match[0] else ZWSP, data)


def apply_edits(source, edits, nodes=None):
    """Apply non-overlapping edits, optionally keeping visible node offsets in sync."""
    if not edits:
        return source
    shifts = [0]
    positions = []
    parts = []
    end = 0
    for start, stop, replacement in sorted(set(edits), key=lambda edit: edit[:2]):
        if start < end:  # overlaps an edit already applied
            continue
        if nodes:
            positions.append(start)
            shifts.append(shifts[-1] + len(replacement) - (stop - start))
        parts.extend((source[end:start], replacement))
        end = stop
    if nodes:
        # Leading punctuation spacing belongs to a text node. An insertion
        # just before a date tag (e.g. after </a>/) is outside the tag.
        def moved(i, tag=False):
            index = bisect_right if tag else bisect_left
            return i + shifts[index(positions, i)]
        nodes[:] = [(moved(a, date), moved(b), date) for a, b, date in nodes]
    parts.append(source[end:])
    return "".join(parts)


def normalize_pandoc(source):
    """The old sync.sh hr sed rules, without a separate rewrite of every file."""
    source = (source.replace("<hr />", "<hr>").replace("<hr/>", "<hr>")
              .replace("<hr></hr>", "<hr>").replace("></img>", ">").replace("<br />", "<br>"))
    if "<col " in source:
        source = re.sub(r'(<col style="width: [0-9]{1,3}%") ?/>', r'\1>', source)
    return source


def combined(source, check=False, *, markup=True):
    if markup:
        source = normalize_pandoc(source)
    parser = Spacing(source, markup, check)
    parser.feed(source)
    parser.close()
    return parser.finish()


def transform(source, mode):
    if mode in ("all", "spacing"):
        return combined(source, markup=mode == "all")[0]
    parser = TextTypography(source, mode)
    parser.feed(source)
    parser.close()
    return apply_edits(source, parser.edits)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("mode", choices=("all", "prose", "fraction", "separator", "spacing", "lint"))
    parser.add_argument("--lint", action="store_true", help="also lint the rewritten HTML")
    parser.add_argument("files", nargs="+", type=Path)
    args = parser.parse_args()
    for path in args.files:
        with path.open(encoding="utf-8", newline="") as handle:
            source = handle.read()
        if args.mode in ("all", "spacing"):
            result, warnings = combined(source, args.lint, markup=args.mode == "all")
        else:
            result = source if args.mode == "lint" else transform(source, args.mode)
            warnings = lint(result) if args.mode == "lint" or args.lint else []
        if result != source:
            with path.open("w", encoding="utf-8", newline="") as handle:
                handle.write(result)
        for line, issue in warnings:
            print(f"{path}:{line}: {issue}")


if __name__ == "__main__":
    main()
