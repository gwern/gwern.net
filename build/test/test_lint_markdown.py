#!/usr/bin/env python3
"""Run with the compiled lintMarkdown path. Never run sync or contact a server."""
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

BUILD = Path(__file__).resolve().parents[1]
LINT = Path(sys.argv.pop(1)).resolve() if len(sys.argv) > 1 else "lintMarkdown"


class MarkdownLint(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.path = tmp.name + os.pathsep + os.environ["PATH"]
        binary = LINT if isinstance(LINT, Path) else shutil.which(LINT)
        self.assertIsNotNone(binary, "lintMarkdown must be built before running these tests")
        (self.root / "lintMarkdown").symlink_to(Path(binary).absolute())

    def write(self, name, body):
        path = self.root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(body, encoding="utf-8")

    def command(self, *args, check=True):
        # Exported Bash functions and startup files can override PATH stubs.
        # Pass only the fixture settings, including when invoked from sync.sh.
        env = dict(HOME=str(self.root), SHELL="/bin/bash", PATH=self.path,
                   TMPDIR=str(self.root), WWW_BROWSER=str(self.root / "browser"), LC_ALL="C.UTF-8")
        return subprocess.run(args, cwd=self.root, env=env, text=True,
                              capture_output=True, check=check)

    def test_boundaries_and_nested_blocks(self):
        self.write("essay.md", "~~~\n" + "a"*109 + "\n~~~\n\n"
                   "> ~~~\n> short\n> " + "λ"*110 + "\n> " + "x"*150 + "\n> ~~~\n\n"
                   "A^[" + "x"*2399 + "] and B^[" + "x"*2400 + "]\n")
        result = self.command(LINT, "essay.md")
        self.assertEqual(result.stdout.splitlines(), [
            "essay.md: code block 2, line 2 (110 characters)",
            "essay.md: footnote 2 (2401 characters)"])
        self.assertEqual(result.stderr, "")

    def test_actual_links(self):
        self.write("notes.md", """[a](https://arxiv.org/pdf/2101.12345) [b][paper]
[c](/two-words#fn12) [d](#fnref3) [e](https://gwern.net/other#fn2)
[f](https://arxiv.org/pdf/2101.12345) [g](https://arxiv.org/pdf/1.pdf#org=test)
[h](/doc/a.pdf#page=page2) ![i](images/file.jpg) [j]()
[broken]{,smallcaps} {.redirect-from-id}

[paper]: https://www.biorxiv.org/content/10.1101/12345v1.full.pdf?download=1
""")
        lines = self.command(LINT, "notes.md").stdout.splitlines()
        self.assertTrue(all(line.startswith("notes.md: ") for line in lines))
        self.assertEqual(len(lines), 11, lines)
        for part in ["2101.12345", "12345v1.full.pdf", "#org=test", "#fn12", "#fnref3",
                     "#fn2", "#page=page2", "images/file.jpg", "empty link", "{,smallcaps}", "redirect-from-id"]:
            self.assertEqual(sum(part in line for line in lines), 1, part)

    def test_pdf_page_parameters(self):
        self.write("pages.md", "[a](/doc/a.PDF#page=0) [b](https://arxiv.org/pdf/2404.07965#page=19q&org=microsoft) "
                   "[c](/doc/a.pdf#openai&page=2) [d](/doc/a.pdf#page=2&org=nvidia)")
        result = self.command(LINT, "pages.md").stdout
        self.assertEqual(result.count("check PDF fragment"), 2, result)

    def test_legacy_paper_links(self):
        self.write("papers.md", "[old](https://www.ncbi.nlm.nih.gov/pubmed/12345) "
                   "[new](https://pubmed.ncbi.nlm.nih.gov/12345/) "
                   "[old](http://www.pnas.org/content/100/1/123.abstract)")
        self.assertEqual(self.command(LINT, "papers.md").stdout.count("legacy paper URL"), 2)

    def test_undecodable_links(self):
        self.write("essay.md", "[a](https://example.com/Jau%9Aovec.pdf) [b](https://example.com/Jau%C5%A1ovec%20x.pdf) [c](/doc/100%25.pdf)\n")
        lines = self.command(LINT, "essay.md").stdout.splitlines()
        self.assertEqual(len(lines), 1, lines)
        self.assertIn("non-UTF-8 escape", lines[0])
        self.assertTrue(lines[0].endswith("https://example.com/Jau%9Aovec.pdf"))

    def test_nested_double_quotes(self):
        self.write("quotes.md", """He said, "I kept going "What did I just read" the entire novel."

Fine: "a 'b c' d", "foo"-bar, "x"s, ["a"](/a)b, "quoted," he said.
""")
        lines = self.command(LINT, "quotes.md").stdout.splitlines()
        self.assertEqual(len(lines), 1, lines)
        self.assertIn("before: What", lines[0])

    def test_lost_footnotes(self):
        self.write("dead.md", "A[^used] B[^missing] `[^code]`\n\n[^used]: x\n\n[^unused]: y\n\n"
                   "C[^twice]\n\n[^twice]: z\n\n[^twice]: w\n")
        lines = self.command(LINT, "dead.md").stdout.splitlines()
        self.assertEqual(len(lines), 3, lines)
        for part in ["dead footnote [^unused]", "duplicate footnote [^twice]", "broken footnote in prose: B[^missing]"]:
            self.assertEqual(sum(part in line for line in lines), 1, part)

    def test_intentional_examples(self):
        self.write("clean.md", """## Appendix {.collapse}

~~~{.Markdown}
[bad](https://arxiv.org/pdf/1234.pdf) [footnote](/x#fn4) {.redirect-from-id}
~~~

`[x](#fn1)` `.redirect-from-id` [x]{.redirect-from-id} [x](#fn2-old)
[page](https://arxiv.org/pdf/1234.pdf#page=4&org=x)
[figure](https://arxiv.org/pdf/1234.pdf#figure.caption.2&org=nvidia)
[page](https://biorxiv.org/content/biorxiv/1234.pdf#page=2)
[other](https://gwern.net.example.org/foo#fn1) [foreign](https://example.org/pdf/a.pdf)
[x](!W) [y]($2020) [x](/a) [x](/a) [id](/post#fn) [cite](https://arxiv.org/abs/1234)
""")
        self.assertEqual(self.command(LINT, "clean.md").stdout, "")

    def test_bad_input_does_not_hide_next_page(self):
        self.write("next.md", "[link](#fn1)")
        result = self.command(LINT, "missing.md", "next.md", check=False)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("missing.md", result.stderr)
        self.assertIn("next.md: use a stable ID", result.stdout)

    def test_newsletter(self):
        self.write("startup.sh", "cloudflare-expire () { return 98; }\n")
        # A missing stub must fail locally, even if the real tool is installed.
        self.path = str(self.root)
        for tool in ["bash", "grep", "xargs", "mktemp"]:
            (self.root / tool).symlink_to(shutil.which(tool, path=os.defpath))
        for tool in ["cloudflare-expire", "linkchecker", "urlencode", "pandoc", "browser"]:
            self.write(tool, '#!/bin/sh\necho "${0##*/} $*" >> "$HOME/calls"\necho stub\n')
            (self.root / tool).chmod(0o755)
        page = "wiki/newsletter/2026/12.md"
        cmd = ["bash", BUILD / "newsletter-lint", "2026/12"]
        self.write(page, "[paper](https://arxiv.org/pdf/2101.12345)")
        # Exercise the two override mechanisms independently.
        with patch.dict(os.environ, {"BASH_FUNC_cloudflare-expire%%": "() { return 97; }"}):
            result = self.command(*cmd)
        self.assertIn("prefer the preprint landing page", result.stdout)
        self.assertNotIn("Local link", result.stdout)
        calls = (self.root / "calls").read_text()
        self.assertEqual([line.split()[0] for line in calls.splitlines()],
                         ["cloudflare-expire", "linkchecker", "urlencode", "browser", "pandoc", "browser"])
        self.assertIn("https://gwern.net/newsletter/2026/12", calls)
        self.write(page, "[local](/page#fn1)")
        with patch.dict(os.environ, {"BASH_ENV": str(self.root / "startup.sh")}):
            result = self.command(*cmd)
        self.assertIn("Local link", result.stdout)
        self.assertIn("use a stable ID", result.stdout)
        before = (self.root / "calls").read_text()
        (self.root / "cloudflare-expire").rename(self.root / "disabled-stub")
        self.assertEqual(self.command(*cmd, check=False).returncode, 127)
        (self.root / "disabled-stub").rename(self.root / "cloudflare-expire")
        self.assertEqual((self.root / "calls").read_text(), before)
        (self.root / page).unlink()
        self.assertNotEqual(self.command(*cmd, check=False).returncode, 0)
        self.assertEqual((self.root / "calls").read_text(), before)

    def test_sync_domain_rules(self):
        # The site already checks domains and versioned arXiv links on
        # backlinks. Exercise that list rather than duplicating it per page.
        source = (BUILD / "sync.sh").read_text()
        helpers = (BUILD / "bash.sh").read_text()
        grep = "\n".join(re.findall(r"^g[ef] .*", helpers, re.M))
        rules = re.search(r"^    λ\(\)\{ gf -e 'http://dl\.dropbox'.*?sort --unique; \}",
                          source, re.M | re.S)
        if not rules:
            self.skipTest("the domain lint is commented out in sync.sh (since 2026-12-30)")
        rules = rules[0]
        self.write("metadata/backlinks.hs", "https://www.researchgate.net/a\n"
                   "https://arxiv.org/abs/2201.12345v2\nhttps://arxiv.org/abs/2201.12345\n")
        result = self.command("bash", "-c", "\n".join([grep, rules, "λ"]))
        self.assertEqual(result.stdout.splitlines(), ["https://www.researchgate.net/a",
                                                     "https://arxiv.org/abs/2201.12345v2"])

    def test_sync_batch(self):
        # Exercise exactly the production selection and pipeline, no deploy.
        source = (BUILD / "sync.sh").read_text()
        helpers = (BUILD / "bash.sh").read_text()
        selection = re.search(r"^    PAGES=.*$", source, re.M)[0]
        function = re.search(r"^    lint_markdown_pages \(\) \{.*?^    \}", source, re.M | re.S)[0]
        gfv = "\n".join(re.findall(r"^gfv? .*", helpers, re.M))
        self.write("doc/tag/index.md", "[generated](#fn1)")
        self.write("lorem-link.md", "redirect-from-id")
        self.write("newsletter/2026/12.md", "[bad](/essay#fn2)")
        self.write("test page.md", "~~~\n" + "x"*110 + "\n~~~")
        script = "\n".join(["set -eo pipefail", gfv, selection, function,
                            "N=2; SYNC_DIR=$1; lint_markdown_pages"])
        result = self.command("bash", "-c", script, "test", self.root)
        self.assertIn("newsletter/2026/12.md: use a stable ID", result.stdout)
        self.assertIn("1 long code", result.stdout)
        self.assertNotIn("test page.md", result.stdout)
        self.assertNotIn("index.md", result.stdout)
        self.assertNotIn("lorem-link.md", result.stdout)
        self.assertIn("test page.md: code block 1", (self.root / "lintMarkdown.log").read_text())
        unlogged = self.command("bash", "-c", script, "test", "")
        self.assertIn("test page.md: code block 1", unlogged.stdout)


if __name__ == "__main__":
    unittest.main()
