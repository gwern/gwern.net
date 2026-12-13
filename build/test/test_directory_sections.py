#!/usr/bin/env python3
"""Tag-directory section IDs & entry deduplication, through the real producers.

The test is build/test/DirectorySectionTest.hs, which calls the production
functions in the library module GenerateDirectory. It is also the Cabal
test-suite `directory-section-tests` (compiled; what build/test/run-tests.sh
runs); this script runs it through the interpreter, which needs no build.
Quiet on success.
"""
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[2]


def main():
    result = subprocess.run(
        ['ghc', '-ignore-dot-ghci', '-v0', '-Wall', '-Werror', '-package', 'random', '-i' + str(ROOT / 'build'),
         str(ROOT / 'build/test/DirectorySectionTest.hs'), '-e', 'main'], cwd=ROOT,
        check=False, text=True, capture_output=True)
    if result.returncode:
        sys.stderr.write(result.stdout + result.stderr)
        return result.returncode
    if result.stderr:
        sys.stderr.write(result.stderr)
    if result.stdout:
        sys.stdout.write(result.stdout)
    return 0


if __name__ == '__main__':
    sys.exit(main())
