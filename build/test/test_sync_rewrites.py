#!/usr/bin/env python3
"""No URL rewrite rule of sync.sh may match the Haskell source code.

The `s OLD NEW` rules which sync.sh flushes without `--batch-prose` also edit build/**/*.hs, so that URLs in it stay current. But a parser's
string literal is not a link: on 2026-12-30 the 'youtu.be' & '.full-text' rules were found to have broken Transclude.hs & Metadata/DOI.hs.
Only the literal rules are checked, not those which sync.sh generates from the URLs it finds."""
from pathlib import Path
import re
import subprocess
import sys
import unittest

BUILD = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(BUILD))
import gwsed

# sync.sh's own definitions, but printing the rules: `s` queues, a flush for all files prints, & one for prose only discards.
STUB = r"""rules=(); s() { rules+=("$@"); }
flush() { [[ $1 == prose ]] || (( ${#rules[@]} == 0 )) || printf '%s\0' "${rules[@]}"; rules=(); }
"""


def url_rules():
    """[(OLD, NEW)], evaluated by Bash, as the quoting is Bash's."""
    source = (BUILD / "sync.sh").read_text()
    block = source[source.index("executing string rewrite cleanups"):source.index("3>&2 &> /dev/null &")]
    script = []
    for line in map(str.strip, block.splitlines()):
        if re.match(r"""s (['"]|\$')""", line):
            script.append(line)
        elif re.match(r"(\(\(.*\|\| )?flush_rewrites\b", line):
            script.append("flush prose" if "--batch-prose" in line else "flush all")
    output = subprocess.run(["bash", "-euc", STUB + "\n".join(script)], check=True, capture_output=True, text=True).stdout
    fields = output.split("\0")[:-1]
    return list(zip(fields[::2], fields[1::2]))


def matches(rules, excluded):
    """["FILE:LINE: 'OLD' → 'NEW'"] for the Haskell files which gwsed would edit."""
    found = []
    for path in sorted(BUILD.rglob("*.hs")):
        name = "static/build/" + str(path.relative_to(BUILD))
        if any(part in name for part in excluded):
            continue
        for number, line in enumerate(path.read_text().splitlines(), 1):
            found += [f"{name}:{number}: {old!r} → {new!r}" for old, new in rules if old in line]
    return found


class SyncRewrites(unittest.TestCase):
    def test_url_rules_spare_code(self):
        rules = url_rules()
        self.assertGreater(len(rules), 50, "sync.sh's rules were not found: has its layout changed?")
        self.assertIn(("https://twitter.com/", "https://x.com/"), rules)
        # The check itself works: the parsers which gwsed excludes would be hit.
        hits = "\n".join(matches(rules, ["static/build/test/"]))
        for parser in ("Transclude.hs", "Metadata/DOI.hs"):
            self.assertIn(f"static/build/{parser}:", hits)
        found = matches(rules, gwsed.EXCLUDE_SEARCH_AND_REPLACE)
        self.assertEqual(found, [], "\nThe next sync would edit this code. For a link, write the new URL; for a parser's literal, add the file "
                                    "to `EXCLUDE_SEARCH_AND_REPLACE` in gwsed.py:\n" + "\n".join(found))


if __name__ == "__main__":
    unittest.main()
