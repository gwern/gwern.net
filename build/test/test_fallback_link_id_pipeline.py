#!/usr/bin/env python3
"""Exercise the actual Hakyll transform tail and heading rewrite, quietly.

The test is build/test/FallbackLinkIDPipelineTest.hs, which calls the production
functions in the library module Page. It is also the Cabal test-suite
`fallback-link-id-pipeline-tests` (compiled; what build/test/run-tests.sh runs);
this script runs it through the interpreter, which needs no build.
"""

from pathlib import Path
import subprocess


ROOT = Path(__file__).resolve().parents[2]


def main():
    subprocess.run(
        ["runghc", "--ghc-arg=-package", "--ghc-arg=random",
         "--ghc-arg=-Wall", "--ghc-arg=-Werror", "-i" + str(ROOT / "build"),
         str(ROOT / "build/test/FallbackLinkIDPipelineTest.hs")],
        cwd=ROOT, check=True)


if __name__ == "__main__":
    main()
