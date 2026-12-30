#!/usr/bin/env python3
"""Exercise thumbnail validation, actual Hakyll contexts and annotation scraping.

Requires the site's GHC packages and ImageMagick identify. Network access is
replaced by a curl fixture. Quiet on success; print diagnostics on failure.
"""
import os
from pathlib import Path
import re
import struct
import subprocess
import sys
import tempfile
import zlib

ROOT = Path(__file__).resolve().parents[2]


def png(width, height):
    def chunk(kind, data):
        return (struct.pack('>I', len(data)) + kind + data +
                struct.pack('>I', zlib.crc32(kind + data)))
    scanlines = (b'\0' + b'\xff\xff\xff' * width) * height
    return (b'\x89PNG\r\n\x1a\n' +
            chunk(b'IHDR', struct.pack('>IIBBBBB', width, height, 8, 2, 0, 0, 0)) +
            chunk(b'IDAT', zlib.compress(scanlines)) + chunk(b'IEND', b''))


def main():
    with tempfile.TemporaryDirectory(prefix='thumbnail-anchors-') as temporary:
        root = Path(temporary)
        for path, width, height in [
            ('doc/ai/nn/fully-connected/2021-power-poster.png', 3, 2),
            ('doc/hash#name.png', 5, 4), ('doc/percent%23.png', 7, 6),
            ('doc/naïve + space.png', 9, 8),
        ]:
            target = root / path
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_bytes(png(width, height))
        (root / 'doc/not-image.txt').write_text('Not an image.')
        binary = root / 'bin'
        binary.mkdir()
        curl = binary / 'curl'
        curl.write_text('#!/bin/sh\nset -e\ncat response.html\nprintf 200\n')
        curl.chmod(0o755)
        # With the compiled fixture's path as argument (a link of that name to `cabal list-bin test:tests-threaded`), run that;
        # otherwise interpret the fixture, which needs no build but takes far longer.
        command = [str(Path(sys.argv[1]).resolve())] if len(sys.argv) > 1 else [
            'ghc', '-ignore-dot-ghci', '-v0', '-XOverloadedStrings', '-package', 'random',
            '-Wall', '-Werror', '-i' + str(ROOT / 'build'),
            str(ROOT / 'build/test/ThumbnailAnchorTest.hs'), '-e', 'main']
        result = subprocess.run(
            command,
            cwd=root, env=dict(os.environ, PATH=str(binary) + os.pathsep + os.environ['PATH']),
            capture_output=True, text=True)
        if result.returncode or 'Warning' in result.stdout or 'does not exist' in result.stdout:
            raise SystemExit(result.stdout + result.stderr or 'Thumbnail regression failed')
        # The scraper logs each requested page on stderr.
        stderr = re.sub(r'\x1b\[[0-9;]*m', '', result.stderr)
        if not re.fullmatch(r'(\S+ Log \(Annotation\.Gwernnet\.scrapeWith:\d+\): scraping: "thumbnail-regression"\n){6}', stderr):
            raise SystemExit(result.stderr)


if __name__ == '__main__':
    main()
