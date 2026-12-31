#!/usr/bin/env python3
"""Check that nginx has a MIME type for every filename extension on the site, before uploading.

gwern.net.conf sets `default_type text/html` (for the extensionless pages), so a file whose extension
nginx does not know is served as an HTML page: browsers display gibberish instead of downloading it.
(2026-12-31: `.gpg` & `.npz` were. sync.sh's weekly check of the live site only samples files after upload.)

Usage: check-mime-types.py SITE_ROOT [STOCK_MIME_TYPES]
Prints each unlisted extension with an example, and exits 1 if there are any.
To fix, add the extension to the `types { }` block in gwern.net.conf.
"""
import os
from pathlib import Path
import re
import sys

CONF = Path(__file__).resolve().parent / 'gwern.net.conf'
# Mirrored websites: any extension can occur, and their pages expect whatever they get.
MIRRORS, UPLOADS = 'doc/www', 'misc'


def extensions(text):
    """The lowercased extensions listed in every non-empty `types { }` block."""
    text = re.sub(r'#.*', '', text)
    return {ext.lower()
            for block in re.findall(r'\btypes\s*\{([^}]*)\}', text)
            for entry in block.split(';')
            for ext in entry.split()[1:]}


def unlisted(root, known):
    """{extension: example path}, skipping what sync.sh does not upload (dotfiles) or serve as files (metadata/)."""
    found = {}
    for directory, subdirs, files in os.walk(root):
        relative = os.path.relpath(directory, root)
        subdirs[:] = sorted(d for d in subdirs if not d.startswith('.')
                            and d != 'dist-newstyle'  # Haskell builds: sync.sh runs `cabal clean` before uploading
                            and not (relative == '.' and d in ('metadata', '_site', '_cache'))
                            and not (relative == MIRRORS and d != UPLOADS))
        for name in files:
            stem, dot, ext = name.rpartition('.')
            if stem and dot and not name.startswith('.') and ext.lower() not in known:
                found.setdefault(ext.lower(), os.path.normpath(os.path.join(relative, name)))
    return found


def main():
    root = sys.argv[1]
    stock = Path(sys.argv[2] if len(sys.argv) > 2 else '/etc/nginx/mime.types')
    known = extensions(stock.read_text()) | extensions(CONF.read_text())
    if not {'html', 'pdf', 'md'} <= known:
        sys.exit('check-mime-types.py: could not parse the MIME type lists')
    bad = unlisted(root, known)
    for ext, example in sorted(bad.items()):
        print(f'.{ext} has no MIME type, so would be served as text/html: {example}'
              ' (add it to `types` in static/nginx/gwern.net.conf)', file=sys.stderr)
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
