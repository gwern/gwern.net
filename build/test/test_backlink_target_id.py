#!/usr/bin/env python3
"""Run the actual backlink renderer's ID regressions; quiet on success."""

from pathlib import Path
import subprocess


ROOT = Path(__file__).resolve().parents[2]


if __name__ == "__main__":
    subprocess.run(
        ["ghc", "-ignore-dot-ghci", "-v0", "-package", "random", "-Wall", "-Werror",
         "-i" + str(ROOT / "build"),
         str(ROOT / "build/app/generateBacklinks.hs"),
         str(ROOT / "build/test/BacklinkTargetIDTest.hs"),
         "-e", "BacklinkTargetIDTest.testBacklinkTargetIDs Main.generateCaller"],
        cwd=ROOT, check=True)
