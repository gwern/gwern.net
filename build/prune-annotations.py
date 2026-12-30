#!/usr/bin/env python3
"""Delete generated annotation fragments whose local file no longer exists. Usage (from the wiki root): prune-annotations.py [--dry-run]

metadata/annotation/{,backlink/,similar/,link-bibliography/}%2Fdoc%2Ffoo.pdf[%23page%3D2].{html,json} outlives a file
which is moved or deleted by anything but `gwmv`. The leftovers are published & checked like live annotations: on
2026-12-30, stale '#page=' links in 3 of them aborted a sync at its last step. Fragments are regenerated on demand,
so deleting them is safe. Only /doc/ files with an extension & tag indexes are judged; pages (no extension) are left alone.
"""
import os
import sys
from urllib.parse import unquote

ROOT = 'metadata/annotation'


def orphans(root=ROOT):
    for folder in ('', 'backlink', 'similar', 'link-bibliography'):
        directory = os.path.join(root, folder)
        if not os.path.isdir(directory):
            continue
        for name in sorted(os.listdir(directory)):
            stem, suffix = os.path.splitext(name)
            if suffix not in ('.html', '.json') or not name.startswith('%2Fdoc%2F'):
                continue
            # an encoded '#' starts the anchor, but check the whole name first in case a filename contains one:
            full = unquote(stem).lstrip('/')
            path = full.partition('#')[0]
            if (os.path.splitext(path)[1] or path.endswith('/index')) and not any(os.path.exists(p) for p in (full, path, path + '.md')):
                yield os.path.join(directory, name)


def main(args):
    if not os.path.isdir(ROOT) or not os.path.isdir('doc'):
        sys.exit('prune-annotations: run from the wiki root.')
    found = list(orphans())
    for path in found:
        print(path)
        if '--dry-run' not in args:
            os.unlink(path)
    if found:
        print(f'{len(found)} orphaned annotation fragments {"found" if "--dry-run" in args else "deleted"}.')


if __name__ == '__main__':
    main(sys.argv[1:])
