#!/usr/bin/env python3
"""Block a wiki commit which would break the metadata databases. Called by the wiki's .git/hooks/pre-commit.

When me/full/half.gtx are staged, run the checks which are fast & have a definite pass/fail, instead of first
hearing about it from the next sync: `checkMetadata` (blank fields, duplicate abstracts, tags), reference IDs
(2 papers by a 'Lee et al' in 1 year get the same ID, until 1 is given an `id`) & anchors of our own pages
('/page#anchor' must exist), curly-quote parity, and PDF '#page='
anchors, also for staged Markdown. They read the working tree. Skip with GTX_OK=1.
Written after 2026-12-30, when 17 commits of moved excerpts had passed no such check & a sync failed on them.
"""
import os
import subprocess
import sys

GTX = ['metadata/me.gtx', 'metadata/full.gtx', 'metadata/half.gtx']


def main():
    if os.environ.get('GTX_OK'):
        return 0
    root = subprocess.run(['git', 'rev-parse', '--show-toplevel'], check=True, capture_output=True, text=True).stdout.strip()
    os.chdir(root)
    staged = subprocess.run(['git', 'diff', '--cached', '--name-only', '--diff-filter=AM', '-z'],
                            check=True, capture_output=True, text=True).stdout.split('\0')
    gtx = [path for path in staged if path in GTX]
    sources = [path for path in staged if (path in GTX or path.endswith('.md')) and os.path.isfile(path)]
    checks = []
    if gtx:
        checks += [('checkMetadata', ['checkMetadata'], False),
                   ('reference IDs & page anchors', ['checkMetadata', '--reference-ids'], False),
                   ('quotation marks', ['python3', '-B', 'static/build/gtx-quote-checker.py', *gtx], True)]
    if sources:
        checks += [('PDF anchors', ['python3', '-B', 'static/build/pdf_fragments.py', '--sources', *sources], False)]
    failed = []
    for name, command, silent in checks:  # silent: the check reports by printing, not by its exit status
        # GIT_* set by `git commit` would mislead any git call inside a check
        env = {k: v for k, v in os.environ.items() if not k.startswith('GIT_')}
        result = subprocess.run(command, env=env, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, errors='replace')
        if result.returncode or (silent and result.stdout.strip()):
            failed.append(name)
            print('\n'.join(result.stdout.strip().splitlines()[-15:]), file=sys.stderr)
    if failed:
        print(f'pre-commit: commit refused, failed: {", ".join(failed)}. Fix, or skip with GTX_OK=1.', file=sys.stderr)
    return int(bool(failed))


if __name__ == '__main__':
    sys.exit(main())
