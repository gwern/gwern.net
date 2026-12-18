#!/usr/bin/env python3
"""Exercise the real Haskell writer, the independent checker and the Emacs reader."""
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

BUILD = Path(__file__).resolve().parents[1]
CHECKER = BUILD / "check-link-suggestions.py"

# Supply the intended strings independently of Haskell's Show or the Lisp reader.
WRITER = r"""
import Data.Aeson (eitherDecodeFileStrict')
import qualified Data.Text.IO as T
import LinkSuggestions (haskellListToElispList)
main = do
  pairs <- eitherDecodeFileStrict' "pairs.json"
  either fail (T.writeFile "out.el" . haskellListToElispList) pairs
"""


@unittest.skipUnless(shutil.which("emacs") and shutil.which("runghc"),
                     "link round trips require Emacs and runghc")
class LinkSuggestionsTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.output = self.root / "out.el"
        self.reference = self.root / "pairs.json"

    def check(self, status, *args):
        result = subprocess.run([sys.executable, CHECKER, self.output, *args],
                                capture_output=True, text=True, cwd=self.root, timeout=60)
        self.assertEqual(result.returncode, status, result.stderr + result.stdout)
        return json.loads(result.stderr if status == 2 else result.stdout)

    def render(self, pairs):
        self.reference.write_text(json.dumps(pairs))
        (self.root / "writer.hs").write_text(WRITER)
        subprocess.run(["runghc", "-i" + str(BUILD / "app"), "writer.hs"],
                       cwd=self.root, check=True, timeout=60)

    def test_round_trip(self):
        pairs = [["Winter’s", "/été/雪"], ["≥512px", "/π2"],
                 ["e\u0301 ≠ é 🧪", '/字"\\7'], ["ASCII", "/ordinary"],
                 ['"\\8217 \\& \\n', '/"quoted"'], ["日本語\u2028α\u2029", "/𐀀"],
                 ["".join(map(chr, range(32))) + "7", "/\x7f"]]
        self.render(pairs)
        self.assertEqual(self.check(0)["rules"], len(pairs))
        self.check(0, "--reference", self.reference)
        # The readers can agree on incorrectly ordered or already damaged data.
        pairs[0], pairs[1] = pairs[1], pairs[0]
        self.reference.write_text(json.dumps(pairs))
        self.assertEqual(self.check(1, "--reference", self.reference)["first_mismatched_rules"], [1, 2])

    def test_legacy_decimal_and_digit_separator(self):
        self.output.write_text(r"""(setq markdown-rewrites '(
("Winter\8217s" "/test")
("\8805\&512px" "/\233")
("ordinary" "/url")
)
)
""")
        self.assertEqual(self.check(1), dict(rules=3, mismatched_rules=2, mismatched_anchors=2,
                                             mismatched_urls=1, first_mismatched_rules=[1, 2]))

    def test_invalid_input(self):
        for row in ['("one")', '("one" "two" "three")', '(message "oops")', '', '("x" 3)']:
            self.output.write_text(f"(setq markdown-rewrites '(\n{row}\n)\n)\n")
            self.check(2)
        marker = self.root / "marker"
        self.output.write_text(f"""(setq markdown-rewrites '(
("valid" "/url")
)
)
(write-region "oops" nil "{marker}")
""")
        self.check(2)
        self.assertFalse(marker.exists())


if __name__ == "__main__":
    unittest.main()
