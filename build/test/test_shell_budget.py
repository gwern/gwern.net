#!/usr/bin/env python3
"""Keep shell small: fail when a shell script or function outgrows the size at which it should be Python/Haskell.

The rule is in the style guide (</style-guide#when-not-to-use-bash>): Bash is for straight-line orchestration,
filter pipelines & interactive wrappers. Size is the one promotion trigger which can be checked mechanically: a script
over SCRIPT lines of code, or a function over FUNCTION, is program logic & gets rewritten, not extended.

Scripts & functions which were already over the limit when the rule was made (2026-12-20) are listed below with their
size then, as a ceiling: they may shrink but not grow, and an entry which no longer needs its exemption must be
deleted (so the lists only get shorter). `--list` prints the current sizes of everything over the limit.
"""
import re
import sys
import unittest

from test_shellcheck import ROOT, scripts

SCRIPT, FUNCTION = 100, 40  # lines of code: not blank, not a comment

OVERSIZED_SCRIPTS = {
    "build/convertToJPG": 110,
    "build/gwsed.sh": 209,
    "build/sync-status.sh": 103,
    "build/test/run-tests.sh": 101,
    "build/upload.sh": 323,
    "nginx/memoriam.sh": 162,
    "nginx/redirect/flatten-redirects.sh": 147,
}
OVERSIZED_FUNCTIONS = {
    "build/bash.sh:_gwern_search_grep": 42,
    "build/bash.sh:_gwern_search_rg": 41,
    "build/bash.sh:e": 84,
    "build/bash.sh:mvuri": 49,
    "build/bash.sh:pdf-append": 187,
    "build/sync.sh:convert_file": 60,
    "build/sync.sh:syntaxHighlight": 42,
    "build/upload.sh:_upload": 248,
}

# Not limited as scripts: a function library & a list of independent lints grow by small items, which are limited instead.
COLLECTIONS = {"build/bash.sh", "build/sync.sh"}

OPEN = re.compile(r"^( *)(?:function +)?([A-Za-z_λ][\w-]*) *\(\) *[{(](.*)$")
ONE_LINE = re.compile(r"[})];?\s*(#.*)?$")


def code(lines):
    return sum(1 for line in lines if line.strip() and not line.lstrip().startswith("#"))


def sizes(root=ROOT):
    """({script: lines of code}, {'script:function': lines of code}) for every tracked shell script."""
    files, functions = {}, {}
    for name in scripts(root):
        name = name[2:]
        lines = (root / name).read_text(errors="replace").splitlines()
        if name not in COLLECTIONS:
            files[name] = code(lines)
        for start, line in enumerate(lines):
            if (match := OPEN.match(line)) and not ONE_LINE.search(match[3]):
                close = re.compile("^" + match[1] + r"[})]")
                end = next((i for i in range(start + 1, len(lines)) if close.match(lines[i])), None)
                if end is not None and match[2] != "λ":  # (λ is redefined for each check, & always short)
                    key = f"{name}:{match[2]}"
                    functions[key] = max(functions.get(key, 0), code(lines[start:end + 1]))
    return files, functions


def problems(actual, limit, exempt, kind):
    for name, size in sorted(actual.items()):
        if size > exempt.get(name, limit):
            yield (f"{kind} {name} is {size} lines of code (limit {exempt.get(name, limit)}): move the logic to "
                   "Python/Haskell (see the style guide, 'When Not to Use Bash')")
    for name, ceiling in sorted(exempt.items()):
        if actual.get(name, 0) <= limit:
            yield f"{kind} {name} is gone or now within the limit of {limit}: delete its exemption (was {ceiling})"


class ShellBudgetTest(unittest.TestCase):
    def test_budget(self):
        files, functions = sizes()
        found = [*problems(files, SCRIPT, OVERSIZED_SCRIPTS, "script"),
                 *problems(functions, FUNCTION, OVERSIZED_FUNCTIONS, "function")]
        self.assertEqual(found, [], "\n" + "\n".join(found))

    def test_counting(self):
        lines = ["f () {", "  # comment", "", "  g() (", "    echo 1", "  )", "  echo 2", "}"]
        self.assertEqual(code(lines), 6)
        self.assertEqual(list(problems({"a": 5, "b": 3}, 4, {"b": 9, "c": 9}, "script")),
                         ["script a is 5 lines of code (limit 4): move the logic to Python/Haskell (see the style guide, "
                          "'When Not to Use Bash')",
                          "script b is gone or now within the limit of 4: delete its exemption (was 9)",
                          "script c is gone or now within the limit of 4: delete its exemption (was 9)"])


if __name__ == "__main__":
    if sys.argv[1:] == ["--list"]:
        for label, (actual, limit) in zip(("OVERSIZED_SCRIPTS", "OVERSIZED_FUNCTIONS"), zip(sizes(), (SCRIPT, FUNCTION))):
            print(label, "= {")
            for name, size in sorted(actual.items()):
                if size > limit:
                    print(f'    "{name}": {size},')
            print("}")
    else:
        unittest.main()
