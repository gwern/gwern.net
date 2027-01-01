#!/usr/bin/env python3
"""The topics & icons of messages are the same in Utils.hs, bash.sh, & messages.py, and every message in Bash & Python has one. CC0.

(In Haskell, the compiler checks that.)"""
from pathlib import Path
import re
import sys
import unittest

BUILD = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(BUILD))
from messages import ICONS


class MessageIcons(unittest.TestCase):
    def test_tables_agree(self):
        bash = re.search(r"^_logIcon \(\) \{.*?^\}", (BUILD / "bash.sh").read_text(), re.M | re.S)[0]
        haskell = re.search(r"^messageIcon topic = .*?^$", (BUILD / "Utils.hs").read_text(), re.M | re.S)[0]
        self.assertEqual(dict(re.findall(r"^ +(\w+)\) +_icon=(\S+) ;;", bash, re.M)), ICONS)
        self.assertEqual({topic.lower(): icon for topic, icon in re.findall(r'^  (\w+) +-> "(.+)"$', haskell, re.M)}, ICONS)
        self.assertEqual(len(set(ICONS.values())), len(ICONS))

    def check(self, paths, call, topic):
        calls = 0
        for path in paths:
            for number, line in enumerate(path.read_text().splitlines(), 1):
                for found in re.finditer(call, "" if line.lstrip().startswith("#") else line):
                    calls += 1
                    name = re.match(topic, line[found.end():])
                    self.assertTrue(name and name[1] in ICONS, f"{path.name}:{number}: no known topic: {line.strip()}")
        self.assertGreater(calls, 20)

    def test_bash(self):
        self.check(BUILD.glob("*.sh"), r'\b(?:logError|logWarning|wrap (?:λ|\w+)) (?=\w* ?")', r'(\w+) "')

    def test_python(self):
        scripts = [path for path in [*BUILD.glob("*.py"), BUILD / "compressVideo", BUILD / "convertToJPG"] if path.name != "messages.py"]
        self.check(scripts, r"\blog_(?:error|warning)\(", r"'(\w+)', ")
        for path in scripts:  # errors are printed by `log_error`, so that they all have a topic, line number, & legible colors
            self.assertNotIn(r"\033[41", path.read_text(), path.name)


if __name__ == "__main__":
    unittest.main()
