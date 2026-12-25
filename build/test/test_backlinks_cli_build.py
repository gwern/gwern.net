#!/usr/bin/env python3
"""Compile the current backlink CLI and run its disposable-site regressions.

Quiet on success; compiler diagnostics and fixture failures remain visible.
No installed executable or Cabal package database is required.
"""
from pathlib import Path
import subprocess
import sys
import tempfile


ROOT = Path(__file__).resolve().parents[2]


def main():
    with tempfile.TemporaryDirectory(prefix='gwern-backlink-cli-') as temporary:
        output = Path(temporary)
        executable = output / 'generateBacklinks'
        command = ['ghc', '-v0', '-Wall', '-Werror', '-package', 'random', '-threaded',
                   '-i' + str(ROOT / 'build'), '-outputdir', str(output),
                   '-main-is', 'GenerateBacklinks', str(ROOT / 'build/GenerateBacklinks.hs'), '-o', str(executable)]
        subprocess.run(command, cwd=ROOT, check=True)
        subprocess.run([sys.executable, str(ROOT / 'build/test/test_generate_backlinks_cli.py'),
                        str(executable)], cwd=ROOT, check=True)


if __name__ == '__main__':
    main()
