#!/usr/bin/env python3
"""Block a wiki commit which would break the metadata databases. Called by the wiki's .git/hooks/pre-commit.

When me/full/half.gtx are staged, run the checks which are fast & have a definite pass/fail, instead of first
hearing about it from the next sync: `checkMetadata` (blank fields, duplicate abstracts, tags), reference IDs
(2 papers by a 'Lee et al' in 1 year get the same ID, until 1 is given an `id`) & anchors of our own pages
('/page#anchor' must exist), curly-quote parity, `lintGTX`
(shifted records, malformed inflation-adjusted amounts), and PDF '#page='
anchors, also for staged Markdown. The quotation marks are checked in the staged files; the other checks read the
working tree, which may differ while several sessions edit it. Skip with GTX_OK=1.
Written after 2026-12-30, when 17 commits of moved excerpts had passed no such check & a sync failed on them.
"""
import os
import re
import subprocess
import sys
import tempfile

GTX = ['metadata/me.gtx', 'metadata/full.gtx', 'metadata/half.gtx']
# EXPERIMENTAL (2027-01-01), & possibly too dangerous to keep: also refuse a commit if `checkMetadata` logged an error (eg. unbalanced
# brackets) but exited with 0. As it reads the working tree, 1 bad annotation blocks every session's GTX commits until it is fixed,
# whoever wrote it. If that gets in the way, set this to False: the twice-daily cron job reports the same errors.
BLOCK_LOGGED_ERRORS = True
LOGGED_ERROR = re.compile(r'^.*Error \([^ ()]+:[0-9]+\): .*(?:\n  .*)*', re.MULTILINE)  # `Utils.logError`: a heading & indented values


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
    index = tempfile.TemporaryDirectory()  # the staged versions, under the same relative paths
    for path in gtx:
        os.makedirs(os.path.dirname(os.path.join(index.name, path)), exist_ok=True)
        with open(os.path.join(index.name, path), 'wb') as out:
            subprocess.run(['git', 'show', ':' + path], check=True, stdout=out)
    if gtx:
        checks += [('checkMetadata', ['checkMetadata'], False, root),
                   ('lintGTX', ['lintGTX'], False, root),
                   ('reference IDs & page anchors', ['checkMetadata', '--reference-ids'], False, root),
                   ('quotation marks', ['python3', '-B', os.path.join(root, 'static/build/gtx-quote-checker.py'), *gtx], True, index.name)]
    if sources:
        checks += [('PDF anchors', ['python3', '-B', 'static/build/pdf_fragments.py', '--sources', *sources], False, root)]
    failed = []
    for name, command, silent, cwd in checks:  # silent: the check reports by printing, not by its exit status
        # GIT_* set by `git commit` would mislead any git call inside a check
        env = {k: v for k, v in os.environ.items() if not k.startswith('GIT_')}
        result = subprocess.run(command, cwd=cwd, env=env, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, errors='replace')
        if result.returncode or (silent and result.stdout.strip()):
            failed.append(name)
            print('\n'.join(result.stdout.strip().splitlines()[-15:]), file=sys.stderr)
        elif BLOCK_LOGGED_ERRORS and command == ['checkMetadata'] and (errors := LOGGED_ERROR.findall(result.stdout)):
            failed.append('errors logged by checkMetadata (an experimental check; they may be in another session\'s edits)')
            print('\n'.join(line[:300] for line in '\n'.join(errors).splitlines()[:15]), file=sys.stderr)
    if failed:
        print(f'pre-commit: commit refused, failed: {", ".join(failed)}. Fix, or skip with GTX_OK=1.', file=sys.stderr)
    return int(bool(failed))


if __name__ == '__main__':
    sys.exit(main())
