#!/usr/bin/env python3
"""Run with: python3 -m unittest discover -s build/test -p 'test_html_text_typography.py'."""

import importlib.util
from html.parser import HTMLParser
import io
import os
from pathlib import Path
import re
import shlex
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch


SCRIPT = Path(__file__).resolve().parents[1] / "html_text_typography.py"
SPEC = importlib.util.spec_from_file_location("html_text_typography", SCRIPT)
MODULE = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(MODULE)
transform = MODULE.transform


def unsafe_source_rewrites(source):
    lexer = shlex.shlex(source, posix=True, punctuation_chars=";|&()")
    lexer.whitespace_split = True
    tokens = list(lexer)
    # This repairs a misspelled closing tag; it is not a prose formatter.
    repairs = {(">/a>", "</a>")}
    return [(tokens[i + 1], tokens[i + 2]) for i, command in enumerate(tokens[:-2])
            if command in {"s", "stringReplace"}
            and "<" not in tokens[i + 1]
            and re.search(r"</?[A-Za-z][^>]*>", tokens[i + 2])
            and (tokens[i + 1], tokens[i + 2]) not in repairs]


class TextTypographyTest(unittest.TestCase):
    def test_rendered_prose_lint(self):
        year = '<span class="date-range">2000<sub><span title="2000 was 26 years ago.">26ya</span></sub></span>'
        for text in ["$TeX$", "$LaTeX$", "Σ_q_", "δ_A_", "said ,", 'word <span id="pg48"></span>.',
                     "42 ,", "(see note) ,", "<a>word</a> ,", "$,5000", "€,12", "F3 ,33",
                     f"arXiv:{year}.04948", f"doi:10.1287/mnsc.2013.{year}", f"{year}.5",
                     f"{year}.06.09", f"Elev {year},", f"ZULU_TIME {year}.00000", f"{year} ft", f"Tips {year} Practical Tips"]:
            with self.subTest(text=text):
                warnings = MODULE.lint(f"<p>First line.\n{text}</p>")
                self.assertEqual([line for line, _ in warnings], [2])
        for text in ["phrase ,<!-- sic --> verbatim", "a . . . , b", "a, b", "$1,500", "1997.06.09",
                     "<code>text ,</code>", '<a title="$,12">price</a>', f"March {year}.", f"From {year} to 2009", "Σq", "foo_bar_baz", "TeX",
                     '<span id="pg48"></span>.', '<a title="Σ_q_">$1,000</a>', '<!-- $TeX$ -->',
                     '<script>δ_A_</script>', '<pre>Σ_q_</pre>', '<span class="math">$TeX$</span>',
                     f"<code>Elev {year}.0000</code>"]:
            self.assertEqual(MODULE.lint(text), [], text)

    def test_lint_distinguishes_dates_from_page_ranges_and_urls(self):
        span = '<span class="date-range" title="The date range …">1939–1945</span>'
        for prefix in ["J. Med. 379 (9826): ", "Lancet 365:", "pp. ", "https://example.org/path/"]:
            warnings = MODULE.lint("Example\n" + prefix + span)
            self.assertEqual(len(warnings), 1, prefix)
            self.assertNotIn("\n", warnings[0][1])
        for prefix in ["War years: ", '<a href="https://example.org/">', "Smith et al "]:
            self.assertEqual(MODULE.lint(prefix + span), [], prefix)

    def test_sic_is_local_to_one_comma(self):
        source = "<blockquote>first ,<!-- sic --> second , third $TeX$<!-- sic --></blockquote>"
        self.assertEqual(len(MODULE.lint(source)), 2)

    def test_lint_reports_without_rewriting(self):
        with tempfile.TemporaryDirectory() as directory:
            page = Path(directory) / "test"
            source = b"<p>First line.\r\n$TeX$</p>"
            page.write_bytes(source)
            result = subprocess.run([sys.executable, str(SCRIPT), "lint", str(page)], check=True,
                                    text=True, capture_output=True)
            self.assertIn(f"{page}:2:", result.stdout)
            self.assertEqual(page.read_bytes(), source)

    def test_sync_lints_pages_and_annotation_fragments_during_typography(self):
        source = SCRIPT.with_name("sync.sh").read_text()
        self.assertIn('html_text_typography.py all --lint "$@"', source)
        self.assertRegex(source, r'(?m)^\s*printf .*"\$PAGES_ALL" \| .*parallel .* typography$')
        self.assertNotIn("html_text_typography.py lint;", source)
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            paths = [root / name for name in ("essay", "doc/index", "metadata/annotation/a%20b.html",
                                               "metadata/annotation/backlink/b.html")]
            for path in paths:
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text('<p><a href="/">x</a>, y</p>\n<p>typo , text</p>')
            # Include a second run with no spacing edits: persistent warnings must still be reported.
            for _ in range(2):
                run = subprocess.run([sys.executable, str(SCRIPT), "all", "--lint", *paths],
                                     check=True, capture_output=True, text=True)
                self.assertEqual(run.stderr, "")
                self.assertEqual(len(run.stdout.splitlines()), len(paths))
                for path in paths:
                    self.assertIn(f"{path}:2: space before comma", run.stdout)
                    self.assertEqual(path.read_text(), '<p><a href="/">x</a>\u2060, y</p>\n<p>typo , text</p>')

    def test_combined_matches_individual_passes_and_lint(self):
        date = '<span class="date-range">2000<sub><span title="x">26ya</span></sub></span>'
        cases = [
            '<p>1st 21st 20th kg/m(2) g/cm2 n-dimensional Best-of-N 𝛽 PCSK9 de novo _X_s (n = 7)</p>',
            '<p>PCSK9 • 1⁄2 • 2⁄3rd <em>de novo 1⁄2</em> &amp; Smith et al 2007</p>',
            '<a>20th</a>, <a>PCSK9</a>, <a>1⁄2</a>/<wbr><a>x</a>/“y”',
            '<a>x</a>/<wbr>"y" <a>Smith &amp; Jones 2000</a>. ““x…<sub>7</sub>”” 𝒪(n)',
            '<span title="1st • 1⁄2">𝛽</span><!-- 1st --> <code>1st • 1⁄2</code> <math>θ_w_</math>',
            '1st \u200b\u200a de novo ,<!-- sic -->\r\nθ_w_𝛽 $TeX$ word , text',
            '1st • 2⁄3 word <span id="pg3"></span>. <pre>1st ,</pre>',
            f'<a>x</a>/{date} ft. Elev {date}.0000 20th. Smith et al {date}.',
            f'<p>20th \u200b\u200b 1⁄2 doi:10.1111/xyz.{date}.234</p>',
        ]
        for source in cases:
            with self.subTest(source=source):
                expected = source
                for mode in ("prose", "fraction", "separator", "spacing"):
                    expected = transform(expected, mode)
                self.assertEqual(MODULE.combined(source, True), (expected, MODULE.lint(expected)))
                self.assertEqual(transform(source, "all"), expected)
                self.assertEqual(transform(expected, "all"), expected)

    def test_all_includes_sync_pandoc_cleanup(self):
        source = ('<hr /><hr/><hr></hr><hr /></hr><img src="x"></img><br />\r\n'
                  '<col style="width: 50%" /><col style="width: 1%"/><col style="width: 1234%"/>')
        expected = ('<hr><hr><hr><hr><img src="x"><br>\r\n'
                    '<col style="width: 50%"><col style="width: 1%"><col style="width: 1234%"/>')
        self.assertEqual(transform(source, "all"), expected)
        self.assertEqual(transform(source, "spacing"), source)

    def test_combined_parses_once_even_with_cleanup_and_warnings(self):
        source = "<p>1st • 2⁄3 \u200b\u200b <a>x</a>, $TeX$</p>"
        feed = HTMLParser.feed
        with patch.object(HTMLParser, "feed", autospec=True, side_effect=feed) as calls:
            html, warnings = MODULE.combined(source, True)
        self.assertEqual(calls.call_count, 1)
        self.assertEqual(html, '<p>1<sup>st</sup> <span class="separator-inline">•</span> '
                               '<span class="fraction">2⁄3</span> \u200b <a>x</a>\u2060, $TeX$</p>')
        self.assertEqual(warnings, [(1, "check prose '$TeX$'")])

    def test_mathjax_postprocessing_keeps_labels_and_supplies_math_role(self):
        source = SCRIPT.with_name("sync.sh").read_text()
        function = source.split("staticCompileMathJax () {", 1)[1].split("export -f staticCompileMathJax", 1)[0]
        match = re.search(r'\n\s*(sed -e [\s\S]*?) > "\$TARGET";', function)
        self.assertIsNotNone(match, "Cannot locate the MathJax output rewrites")
        tokens = shlex.split(match[1].replace("\\\n", ""))
        boundary = tokens.index("|")
        commands = [tokens[:boundary], tokens[boundary + 1:]]
        def rewrite(html):
            for command in commands:
                result = subprocess.run(command, input=html, text=True, capture_output=True, check=True)
                self.assertEqual(result.stderr, "")
                html = result.stdout
            return html
        fixture = ('<span class="math inline"><span class="mjx-math" aria-label="x &amp; y &lt; z">'
                   '<span class="mjx-mrow" aria-hidden="true">x</span></span></span>\n'
                   '<span class="math display"><span class="mjx-math" aria-label="\\frac{1}{2}">y</span></span>\n'
                   '<span class="mjx-math" role="img" aria-label="existing role">z</span>\n'
                   '<span class="mjx-math" aria-label="existing later role" role="img">z</span>\n'
                   '<span class="mjx-math" aria-label="\nx + y\n">multiline</span>\n'
                   '<span class="mjx-math">unlabelled</span><span aria-label="unrelated">text</span>\n'
                   '<code>&lt;span class="mjx-math" aria-label="example"&gt;</code>')
        class Spans(HTMLParser):
            def __init__(self, html):
                super().__init__(convert_charrefs=True)
                self.attrs = []
                self.text = []
                self.feed(html)
            def handle_starttag(self, tag, attrs):
                if tag == "span":
                    self.attrs.append(dict(attrs))
            def handle_data(self, data):
                self.text.append(data)
        output = rewrite(fixture)
        before, after = Spans(fixture), Spans(output)
        self.assertEqual(before.text, after.text)
        self.assertEqual(len(before.attrs), len(after.attrs))
        for old, new in zip(before.attrs, after.attrs):
            if old.get("class") == "mjx-math" and "aria-label" in old and "role" not in old:
                self.assertEqual(new.pop("role", None), "math")
            self.assertEqual(new, old)
        self.assertEqual(rewrite(output), output)
        # Keep the old font pass line-based while matching multiline TeX labels.
        css = "@font-face {font-family: first;}\n@font-face {font-family: second;}\n"
        self.assertEqual(rewrite(css).count("font-display: swap;"), 2)

    def test_sync_has_no_unscoped_prose_to_html_rewrites(self):
        source = SCRIPT.with_name("sync.sh").read_text()
        self.assertEqual(unsafe_source_rewrites(source), [])
        for mode in ("prose", "fraction", "separator", "spacing"):
            self.assertNotIn(f"html_text_typography.py {mode} ", source)
        self.assertEqual(unsafe_source_rewrites("s ' 20th' ' 20<sup>th</sup>'; stringReplace ' PCSK9' ' <em>PCSK9</em>' x.gtx"),
                         [(" 20th", " 20<sup>th</sup>"), (" PCSK9", " <em>PCSK9</em>")])
        self.assertEqual(unsafe_source_rewrites("s '>/a>' '</a>'; s '<Sub>' '<sub>'; s 'http:' 'https:'"), [])

    def test_prose_replaces_all_previous_source_wide_markup_pairs(self):
        pairs = [
            (" 20th", " 20<sup>th</sup>"), (" 21st", " 21<sup>st</sup>"),
            (" Best-Of-N ", " Best-of-<em>n</em> "),
            ("Best-of-n ", "Best-of-<em>n</em> "),
            (" best-of-n", " best-of-<em>n</em>"), (" best-of-N", " best-of-<em>n</em>"),
            (" 1st ", " 1<sup>st</sup> "), (" 2nd", " 2<sup>nd</sup>"),
            (" 3rd", " 3<sup>rd</sup>"), (" 4th", " 4<sup>th</sup>"),
            (" _n_s", " <em>n</em>s"), (" (n = ", " (<em>n</em> = "),
            (" (N = ", " (<em>n</em> = "), (" de novo ", " <em>de novo</em> "),
            (" De Novo ", " <em>De Novo</em> "), (". De novo ", ". <em>De novo</em> "),
            (" in vitro,", " <em>in vitro</em>,"), (" In Vivo ", " <em>In Vivo</em> "), (" in\nsitu ", " <em>in\nsitu</em> "),
            (" in-silico ", " <em>in-silico</em> "), (" Ex vivo ", " <em>Ex vivo</em> "), (" in utero.", " <em>in utero</em>."), (" in situations, ad hoc", " in situations, ad hoc"),
            ("_X_s", "<em>X</em>s"), (" _r_s", " <em>r</em>s"),
            ("_n_th", "<em>n</em>th"), (" n-dimensional", " <em>n</em>-dimensional"),
            ("kg/m(2)", "kg⧸m<sup>2</sup>"), ("g/cm2", "g⧸cm<sup>2</sup>"),
            ("𝛽", "<em>β</em>"), (" PCSK9", " <em>PCSK9</em>"),
        ]
        for source, expected in pairs:
            with self.subTest(source=source):
                self.assertEqual(transform(f"<p>{source}</p>", "prose"), f"<p>{expected}</p>")

    def test_prose_preserves_attributes_comments_and_literal_contexts(self):
        text = "20th 21st 1st 2nd 3rd 4th best-of-N _n_s (N = 7) de novo _X_s _r_s _n_th n-dimensional kg/m(2) g/cm2 𝛽 PCSK9"
        source = f'<!DOCTYPE html><!-- {text} --><img alt="{text}" src="/20th/PCSK9">'
        source += f"<a\r\n title='{text}'>unchanged</a>"
        source += "".join(f"<{tag}>{text}</{tag}>" for tag in ("script", "style", "title", "textarea", "pre", "code", "xmp", "iframe"))
        source += f'<span class="math inline">{text}</span>'
        self.assertEqual(transform(source, "prose"), source)

    def test_prose_boundaries_and_existing_markup_are_idempotent(self):
        source = '<p>20th, (21st) Best-of-N best-of-novel PCSK9ase x21st 1stRate /20th 20st <em>de novo PCSK9 𝛽 20th</em> <sup>21st</sup> <i>best-of-n</i> &amp; 4th</p>'
        expected = '<p>20<sup>th</sup>, (21<sup>st</sup>) Best-of-<em>n</em> best-of-novel PCSK9ase x21st 1stRate /20th 20st <em>de novo PCSK9 β 20<sup>th</sup></em> <sup>21st</sup> <i>best-of-n</i> &amp; 4<sup>th</sup></p>'
        self.assertEqual(transform(source, "prose"), expected)
        self.assertEqual(transform(expected, "prose"), expected)

    def test_raw_text_cannot_pop_outer_stack_or_end_plaintext(self):
        for mode in ("prose", "fraction", "separator", "spacing", "all"):
            for tag in ("script", "style", "title", "textarea", "xmp", "iframe", "noembed", "noframes"):
                for opening in (f"<{tag}>", f"<{tag}/>"):
                    source = f'<div>{opening}</div>20th 1⁄2 A • B</{tag}></div>'
                    with self.subTest(mode=mode, tag=opening):
                        self.assertEqual(transform(source, mode), source)
            source = '<plaintext></plaintext>20th 1⁄2 A • B'
            self.assertEqual(transform(source, mode), source)

    def test_foreign_elements_options_and_self_closing_html_are_protected(self):
        text = "20th PCSK9 1⁄2 A • B"
        source = f'<svg><text>{text}</text></svg><math><mi>{text}</mi></math>'
        source += f'<select><option>{text}</option></select><span class="math"/>{text}</span>'
        for mode in ("prose", "fraction", "separator"):
            self.assertEqual(transform(source, mode), source)
        self.assertEqual(transform('<svg/><math/><p>20th</p>', "prose"),
                         '<svg/><math/><p>20<sup>th</sup></p>')

    def test_separator_keeps_attributes_and_wraps_visible_text(self):
        # Murakami image alts and attention-overview title tooltips triggered Tidy.
        source = '<p><img alt="Caption • Figure 1a.6" src="x"><a title="Attention • Transformer">A • B</a></p>'
        expected = source.replace('>A • B<', '>A <span class="separator-inline">•</span> B<')
        self.assertEqual(transform(source, "separator"), expected)

    def test_fraction_keeps_attributes_and_respects_word_boundaries(self):
        source = '<p title="1⁄2">1⁄2 1234⁄5678 12345⁄6 1⁄23456 x1⁄2 1⁄2x</p>'
        expected = '<p title="1⁄2"><span class="fraction">1⁄2</span> <span class="fraction">1234⁄5678</span> 12345⁄6 1⁄23456 x1⁄2 1⁄2x</p>'
        self.assertEqual(transform(source, "fraction"), expected)

    def test_preserves_raw_text_comments_code_and_existing_wrappers(self):
        protected = '\n'.join(f'<{tag}>A • B 1⁄2</{tag}>' for tag in ("script", "style", "title", "textarea", "pre", "code"))
        protected += '\n<!-- A • B 1⁄2 --><span class="fraction">1⁄2</span><span class="separator-inline"> • </span><span class="math inline">A • B 1⁄2</span>'
        for mode in ("fraction", "separator"):
            self.assertEqual(transform(protected, mode), protected)

    def test_preserves_literal_entities_and_multiline_tags(self):
        source = '<!DOCTYPE html>\r\n<p\r\n title=\'A • B 1⁄2 &amp; "quote"\'>&#8226; &bull; &amp; A • B\r\n1⁄2</p>'
        expected = source.replace("&amp; A • B", '&amp; A <span class="separator-inline">•</span> B')
        expected = expected.replace('\r\n1⁄2</p>', '\r\n<span class="fraction">1⁄2</span></p>')
        self.assertEqual(transform(transform(source, "fraction"), "separator"), expected)

    def test_nested_and_void_elements_do_not_disable_later_text(self):
        source = '<pre><code>A • B</code></pre><p><img alt="C • D"/><br>A • B</p>'
        self.assertEqual(transform(source, "separator"), source.replace('<br>A • B', '<br>A <span class="separator-inline">•</span> B'))

    def test_idempotent_without_skipping_rest_of_line(self):
        source = '<p><span class="fraction">1⁄2</span> 3⁄4 A • B</p>'
        once = transform(transform(source, "fraction"), "separator")
        twice = transform(transform(once, "fraction"), "separator")
        self.assertEqual(twice, once)
        self.assertIn('<span class="fraction">3⁄4</span>', once)

    def test_spacing_rules_replace_the_old_nonbreakspace_sed_pass(self):
        WJ, HAIR, THIN, ZWSP, CITE = "\u2060", "\u200a", "\u2009", "\u200b", "\u2005"
        link = '<a href="/x">x</a>'
        pairs = [
            # Punctuation after a link, including through closing inline formatting.
            (f"<p>{link}, {link}; {link}.</p>", f"<p>{link}{WJ}, {link}{WJ}; {link}{WJ}.</p>"),
            ('<p><a href="/x"><em>x</em></a>. <em><a href="/x">x</a></em>, y</p>',
             f'<p><a href="/x"><em>x</em></a>{WJ}. <em><a href="/x">x</a></em>{WJ}, y</p>'),
            # Slash separators after links, and <wbr> before them.
            (f"<p>{link}/{link} {link}/y {link}/ y</p>",
             f"<p>{link}{WJ}{HAIR}{WJ}/{HAIR}{link} {link}{WJ}{HAIR}{WJ}/{HAIR}y {link}{WJ}{HAIR}{WJ}/ y</p>"),
            (f'<p>a/<wbr>{link} b/<wbr>"c" d/<wbr>e</p>', f'<p>a/{HAIR}{link} b/{HAIR}"c" d/<wbr>e</p>'),
            # Parenthetical links, with formatting outside the link.
            (f'<p>a ({link}) (<strong>{link}</strong>) (<em>{link}</em>) (<span class="smallcaps">{link}</span>)</p>',
             f'<p>a ({HAIR}{WJ}{link}) ({HAIR}{WJ}<strong>{link}</strong>) ({HAIR}{WJ}<em>{link}</em>) ({HAIR}{WJ}<span class="smallcaps">{link}</span>)</p>'),
            (f"<p>({link})</p>", f"<p>({HAIR}{WJ}{link})</p>"),
            # Variable-ellipsis-index compounds, across <sub> boundaries.
            ("<p>x…9 a⋯<sub>3</sub> b<sub>…7</sub> c<sub>⋱</sub>2</p>",
             f"<p>x{WJ}…{WJ}9 a{WJ}⋯{WJ}<sub>3</sub> b<sub>{WJ}…{WJ}7</sub> c<sub>{WJ}⋱{WJ}</sub>2</p>"),
            ("<p>“““a””” 𝒪(n)</p>", f"<p>“{HAIR}{WJ}“{HAIR}{WJ}“a”{HAIR}{WJ}”{HAIR}{WJ}” 𝒪{THIN}{WJ}(n)</p>"),
            # Citations, including an entity ampersand & a year wrapped by the date-range pass.
            ("<p>Smith et al 2020; Smith &amp; Jones 2020a, O’Brien et al 1999.</p>",
             f"<p>Smith{CITE}{WJ}et{CITE}{WJ}al{CITE}{WJ}2020; Smith{CITE}{WJ}&amp;{CITE}Jones{CITE}{WJ}2020a, O’Brien{CITE}{WJ}et{CITE}{WJ}al{CITE}{WJ}1999.</p>"),
            # A single author is only unambiguous as the whole text of a link.
            ('<p><a href="/x">Smith 2020</a> <a href="/x">Smith <span class="date-range">2020<sub><span title="x">6ya</span></sub></span></a></p>',
             f'<p><a href="/x">Smith{CITE}{WJ}2020</a> <a href="/x">Smith{CITE}{WJ}<span class="date-range">2020<sub><span title="x">6ya</span></sub></span></a></p>'),
            ('<p>DeGutis et al <span class="date-range">2014<sub><span title="x">12ya</span></sub></span></p>',
             f'<p>DeGutis{CITE}{WJ}et{CITE}{WJ}al{CITE}{WJ}<span class="date-range">2014<sub><span title="x">12ya</span></sub></span></p>'),
            # Invisible-space clusters collapse; a cluster with a HAIR SPACE stays visible.
            (f"<p>a{HAIR}{HAIR}{HAIR}b{ZWSP}{ZWSP}c{ZWSP}{HAIR}{ZWSP}d</p>", f"<p>a{HAIR}b{ZWSP}c{HAIR}d</p>"),
        ]
        for source, expected in pairs:
            with self.subTest(source=source):
                self.assertEqual(transform(source, "spacing"), expected)
                self.assertEqual(transform(expected, "spacing"), expected)

    def test_slashes_inside_links_are_not_bitten_by_the_underline(self):
        slash = "\u2060\u200a\u2060/\u200a"
        def a(text, attrs='href="/doc/a/b" title="p/q"'):
            return f"<p>x/y <a {attrs}>{text}</a> x/y</p>"
        changed = [
            ("Pop/Rock/Classical MIDI Files", f"Pop{slash}Rock{slash}Classical MIDI Files"),
            ("<em>A/B</em> testing", f"<em>A{slash}B</em> testing"),
            # A slash at the edge of nested formatting still has letters beside it.
            ("A/<em>B</em>", f"A{slash}<em>B</em>"),
            ("<em>A</em>/B", f"<em>A</em>{slash}B"),
            ("<code>a/b</code>/C", f"<code>a/b</code>{slash}C"),
            ("don&#39;t/won&#39;t", f"don&#39;t{slash}won&#39;t"),
            ("Q&amp;A/FAQ", f"Q&amp;A{slash}FAQ"),
            ("Nolan-Dev/GANInterface", f"Nolan-Dev{slash}GANInterface"),
        ]
        unchanged = ["A / B", "A\u200a/\u200aB", "<code>a/b</code>", "https://example.com/a/b", "https://example.com/<em>a</em>/b", "/doc/index", "x/",
                     "www.example.com/a", "example.com/a/b", "A//B", '<img src="/a/b.png" alt="A/B">']
        self.assertEqual(transform(a("1⁄2/B"), "all"), a(f'<span class="fraction">1⁄2</span>{slash}B'))
        for mode in ("spacing", "all"):
            for source, expected in changed + [(x, x) for x in unchanged]:
                with self.subTest(mode=mode, source=source):
                    self.assertEqual(transform(a(source), mode), a(expected))
                    self.assertEqual(transform(a(expected), mode), a(expected))

    def test_joiners_upgrade_cached_html_and_preserve_intentional_breaks(self):
        w, h, t, c = "\u2060", "\u200a", "\u2009", "\u2005"
        link = '<a href="/x">link</a>'
        raw = f'<p>({link}) ““a”” 𝒪(n) Foo et al 2020 Smith &amp; Jones 2001</p>'
        cached = f'<p>({h}{link}) “{h}“a”{h}” 𝒪{t}(n) Foo{c}et{c}al{c}2020 Smith{c}&amp;{c}Jones{c}2001</p>'
        expected = (f'<p>({h}{w}{link}) “{h}{w}“a”{h}{w}” 𝒪{t}{w}(n) '
                    f'Foo{c}{w}et{c}{w}al{c}{w}2020 Smith{c}{w}&amp;{c}Jones{c}{w}2001</p>')
        for mode in ("spacing", "all"):
            for source in (raw, cached, expected):
                self.assertEqual(transform(source, mode), expected)
            literal = f'<code>{cached}</code><p>f({link}) ( {link}) /{h}{link}</p>'
            self.assertEqual(transform(literal, mode), literal)
            self.assertEqual(transform(f'<p>/{link}/<wbr>{link}</p>', mode),
                             f'<p>/{link}{w}{h}{w}/{h}{link}</p>')

    def test_spacing_leaves_non_matches_and_protected_contexts_alone(self):
        link = '<a href="/x">x</a>'
        text = "x…9 ““a”” 𝒪(n) Smith et al 2020 Smith 2020"
        unchanged = [
            # Not citations: ordinary words before years, ranges, decimals, non-years.
            "<p>In 1999, March 2020 and Windows 2000; Smith 2020, Copyright 2014, NeurIPS 2019, Smith’s 2020 paper.</p>",
            '<p><a href="/x">March 2020</a> <a href="/x">see Smith 2020</a> <a href="/x">Smith 2020 paper</a></p>',
            "<p>Foo et al 2020-2021, Foo et al 2020–2021, Foo et al 2020.5, Foo et al 1234, Foo et al 20201.</p>",
            # Not parenthetical links, not link punctuation.
            f"<p>f({link}) ( {link}) {link} , {link}: {link}</p>",
            f'<p><a href="/x"><img src="/i.png"></a>, <a href="/x">x<sup>1</sup></a>, {link}<sup>2</sup>. {link}<code>,</code></p>',
            # Interrupted runs: the ellipsis is not adjacent to both a letter & a digit.
            "<p>x… 9 x<em>…</em>9 x<code>…</code>9 X…9 x…y</p>",
            # Attributes, comments, raw text, code, and math are never edited.
            f'<!-- {text} {link}, --><a href="/x" title="{text}">x</a> <img alt="{text}" src="/y">',
            "".join(f"<{tag}>{text} </a>, (<a>x</a>)</{tag}>" for tag in ("script", "style", "title", "textarea", "pre", "code")),
            f'<span class="math inline">{text}</span><svg><text>{text}</text></svg>',
            f"<pre><code>{link}, ({link})</code></pre>",
        ]
        for source in unchanged:
            with self.subTest(source=source):
                self.assertEqual(transform(source, "spacing"), source)

    def test_spacing_changes_only_spacing_characters(self):
        source = ('<!DOCTYPE html>\r\n<p\r\n class="a">Smith &amp; Jones 2020 (<a\r\n href="/x?a=1&amp;b=2">x</a>),'
                  ' <a href="/y">y</a>/<a href="/z">z</a>; a…1 &lt;b&gt; &#8226; ““q””.</p>\r\n')
        output = transform(source, "spacing")
        self.assertNotEqual(output, source)
        strip = lambda html: re.sub("[\u2060\u200a\u2009\u200b\u2005 ]", "", html)
        self.assertEqual(strip(output), strip(source))
        self.assertEqual(transform(output, "spacing"), output)

    def test_cli_processes_multiple_files_without_changing_newlines(self):
        with tempfile.TemporaryDirectory() as directory:
            paths = [Path(directory) / f"{i}.html" for i in range(2)]
            for path in paths:
                path.write_bytes(b'<p title="raw">A \xe2\x80\xa2 B</p>\r\n')
            subprocess.run([sys.executable, str(SCRIPT), "separator", *map(str, paths)], check=True)
            for path in paths:
                self.assertEqual(path.read_bytes(), '<p title="raw">A <span class="separator-inline">•</span> B</p>\r\n'.encode())

    def test_prose_cli_is_silent_and_leaves_unchanged_files_untouched(self):
        with tempfile.TemporaryDirectory() as directory:
            paths = [Path(directory) / f"{i}.html" for i in range(2)]
            for path in paths:
                path.write_bytes(b'<p title="20th PCSK9">20th PCSK9</p>\r\n')
            command = [sys.executable, str(SCRIPT), "prose", *map(str, paths)]
            first = subprocess.run(command, check=True, capture_output=True)
            self.assertEqual((first.stdout, first.stderr), (b"", b""))
            for path in paths:
                self.assertEqual(path.read_bytes(), b'<p title="20th PCSK9">20<sup>th</sup> <em>PCSK9</em></p>\r\n')
                os.utime(path, ns=(1_000_000_000, 1_000_000_000))
            before = [path.stat().st_mtime_ns for path in paths]
            second = subprocess.run(command, check=True, capture_output=True)
            self.assertEqual((second.stdout, second.stderr), (b"", b""))
            self.assertEqual([path.stat().st_mtime_ns for path in paths], before)


if __name__ == "__main__":
    if sys.argv[1:] == ["--quiet-success"]:
        stream = io.StringIO()
        result = unittest.main(argv=[sys.argv[0]], exit=False,
                               testRunner=unittest.TextTestRunner(stream=stream)).result
        if not result.wasSuccessful():
            sys.stderr.write(stream.getvalue())
            sys.exit(1)
    else:
        unittest.main()
