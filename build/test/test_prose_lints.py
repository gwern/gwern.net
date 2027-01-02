#!/usr/bin/env python3
"""Run sync.sh's a/an, bit-rate, & broken-URL lints on fixtures, without running the build.

Each was a fixed-string rewrite which silently damaged pages ('an onerous' → 'a onerous'; '400Gb/s' → '400GB⧸s', 8× off;
a LessWrong ID ending in 'GB/s…' → a dead link), so also check that those rewrites have not come back.
"""
from pathlib import Path
import re
import subprocess
import tempfile
import unittest

BUILD = Path(__file__).resolve().parents[1]
SYNC = (BUILD / "sync.sh").read_text()
HELPERS = "\n".join(re.findall(r"^(?:ge|gf|gfv)\s*\(\).*$", (BUILD / "bash.sh").read_text(), re.M))


def lint(message, text):
    """The lines of `text` which the lint above `message` reports."""
    body = re.search(r"^    (λ\(\)\{(?:(?!\n    wrap ).)*?\})\n    wrap λ \w+ \"" + re.escape(message), SYNC, re.M | re.S).group(1)
    with tempfile.TemporaryDirectory() as d:
        Path(d, "metadata").mkdir()
        for name in ["me", "full", "half"]:
            Path(d, "metadata", name + ".gtx").touch()
        Path(d, "page.md").write_text("\n".join(text) + "\n")
        p = subprocess.run(["bash", "-c", f"{HELPERS}\nPAGE_FILES=(./page.md)\n{body}\nλ"], cwd=d, capture_output=True, text=True)
    assert not p.stderr, p.stderr
    return [line.split(":", 1)[1] for line in p.stdout.splitlines()]


class ProseLints(unittest.TestCase):
    def check(self, message, bad, good):
        self.assertEqual(lint(message, bad + good), bad)

    def test_article(self):
        self.check("Grammar: 'a' ↔ 'an' by sound?",
                   ["Is this a onerous task?", "see a event", "an unique case", "an once-safe field", "an one-time fee", "an euploid embryo", "an uniform"],
                   ["an onerous task", "a one-time fee", "a once-weekly dose", "a unique case", "an uninhabited island", "an unimportant detail",
                    "an unidentified man", "an umbrella", "a European", "an event", "a or b", "By an universal law indeed"])

    def test_bit_rate(self):
        self.check("Data rate in bits",
                   ["Video at 400Gb/s on FreeBSD", "at 8.9Mbps, behind", "the average Mbps of", "400 gigabits per second of"],
                   ["at 50 gigabyte/s", "to 1.8MB/s", "100Gbps NICs and NVMe", "SATA 6 Gb⧸s", "coding at 3 kilobit/s"])

    def test_solidus_in_url(self):
        self.check("BIG SOLIDUS",
                   ["[x](https://www.lesswrong.com/posts/WxDpeBi6aQAMH4BGB⧸stub-the)", '<a href="/doc/g⧸kg.pdf">x</a>'],
                   ['[x](https://example.com/GB/stub "5 g⧸kg")', "5 g⧸kg"])

    def test_rewrites_stay_deleted(self):
        self.assertNotRegex(SYNC, r"\bs '[GM][Bb]/s'")
        self.assertNotIn('(" an one"', (BUILD / "Config/Metadata/Sitewide.hs").read_text())


if __name__ == "__main__":
    unittest.main()
