#!/usr/bin/env python3
"""Run the actual backlink renderer's ID regressions; quiet on success.

The test is build/test/BacklinkTargetIDTest.hs, also the Cabal test-suite
`backlink-target-id-tests` (compiled; what build/test/run-tests.sh runs); this
script runs it through the interpreter, which needs no build.
"""

from pathlib import Path
import subprocess


ROOT = Path(__file__).resolve().parents[2]


if __name__ == "__main__":
    subprocess.run(
        ["ghc", "-ignore-dot-ghci", "-v0", "-package", "random", "-Wall", "-Werror",
         "-i" + str(ROOT / "build"),
         str(ROOT / "build/test/BacklinkTargetIDTest.hs"), "-e", "main"],
        cwd=ROOT, check=True)
