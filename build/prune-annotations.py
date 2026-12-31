#!/usr/bin/env python3
"""Delete generated annotation fragments whose local file no longer exists, which link to a nonexistent PDF or PDF page, or which are JSON without HTML. Usage (from the wiki root): prune-annotations.py [--dry-run]

metadata/annotation/{,backlink/,similar/,link-bibliography/}%2Fdoc%2Ffoo.pdf[%23page%3D2].{html,json} outlives a file
which is moved or deleted by anything but `gwmv`. The leftovers are published & checked like live annotations: on
2026-12-30, stale '#page=' links in 3 of them aborted a sync at its last step. Fragments are regenerated on demand,
so deleting them is safe. Only /doc/ files with an extension & tag indexes are judged; pages (no extension) are left alone.

Fragments are written only if missing, so one also keeps links which have since been fixed in the GTX. sync.sh checks the sources
right after this, so a broken '/doc/foo.pdf#page=N' which is only in a fragment is stale: delete it, to be rewritten from the
current source. (Not in backlink/: `generateBacklinks` writes those nightly, & a sync does not, so rerun that instead.)
"""
import os
import re
import sys
from pathlib import Path
from urllib.parse import unquote, urljoin, urlsplit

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


def unpaired(root=ROOT):
    """`.json` annotations without their `.html`: the periodic expiries (cron, sync.sh) delete only the `.html`. If the annotation
    still exists, both are rewritten; if it was removed or renamed, nothing else would ever delete the `.json`."""
    names = set(os.listdir(root))
    for name in sorted(names):
        if name.endswith('.json') and name[:-5] + '.html' not in names:
            yield os.path.join(root, name)


def stale(root=ROOT):
    """Fragments with a link to a local PDF which is missing or has fewer pages (& their other format)."""
    import pikepdf  # slow to import, & `orphans` does not need it
    from pdf_fragments import built_links
    pages = {}

    def broken(url):
        try:
            u = urlsplit(url)
            path = unquote(u.path).lstrip('/')
            if u.hostname != 'gwern.net' or not path.startswith('doc/') or not path.lower().endswith('.pdf'):
                return False
            if path not in pages:
                pages[path] = 0
                if os.path.exists(path):
                    with pikepdf.open(path) as pdf:
                        pages[path] = len(pdf.pages)
            page = re.search('(?:^|&)page=([0-9]+)', u.fragment)
            return pages[path] < (int(page[1]) if page else 1)
        except (ValueError, OSError, pikepdf.PdfError):
            return False  # unreadable: leave it for the real check to report

    site = Path.cwd()
    files = (site / root / folder / name for folder in ('', 'link-bibliography') if os.path.isdir(os.path.join(root, folder))
             for name in sorted(os.listdir(os.path.join(root, folder))) if name.endswith('.html'))
    found = {file for file, base, url, _, _ in built_links(site, files) if broken(urljoin(base, url))}
    for file in sorted(found):
        for path in (file, file.with_suffix('.json')):
            if path.exists():
                yield str(path.relative_to(site))


def main(args):
    if not os.path.isdir(ROOT) or not os.path.isdir('doc'):
        sys.exit('prune-annotations: run from the wiki root.')
    for kind, finder in (('orphaned', orphans), ('unpaired', unpaired), ('stale', stale)):
        prune(kind, list(finder()), '--dry-run' in args)


def prune(kind, found, dry_run):
    for path in found:
        print(path)
        if not dry_run:
            os.unlink(path)
    if found:
        print(f'{len(found)} {kind} annotation fragments {"found" if dry_run else "deleted"}.')


if __name__ == '__main__':
    main(sys.argv[1:])
