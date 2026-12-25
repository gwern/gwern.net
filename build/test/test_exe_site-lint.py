"""`site-lint missing-files` reports links to absent local files from pages & annotations, & nothing else."""
import os
from pathlib import Path
import subprocess
import sys
import tempfile

exe = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory() as tmp:
    root = Path(tmp) / 'wiki'
    for path in ['metadata/me.gtx', 'metadata/full.gtx', 'metadata/half.gtx', 'metadata/auto.gtx',
                 'doc/new/a.pdf', 'doc/new/é b.pdf', 'fiction/bird.md', 'doc/tag/index.md']:
        (root / path).parent.mkdir(parents=True, exist_ok=True)
        (root / path).touch()
    abstract = '<p><a href="/doc/www/x.com/0.html">x</a> <a href="/fiction/bird">ok</a> <img src="/doc/gone.jpg"></p>'
    (root / 'metadata/half.gtx').write_text(
        f'---\n/doc/new/a.pdf\nTitle\nAuthor\n2020\n2021\n\n\n{abstract}\n'
        '---\n/doc/old/key.pdf\nTitle\nAuthor\n2020\n2021\n\n\n\n')
    (root / 'page.md').write_text('''
[moved](/doc/old/a.pdf#page=2) [again](https://gwern.net/doc/old/a.pdf) [page](/blog/2025/bird){.backlink-not} ![i](/doc/gone.jpg)
[ok](/doc/new/a.pdf#page=2 "T") [ok](/fiction/bird#x) [ok](/doc/tag/index) [ok](/doc/new/%C3%A9%20b.pdf) [ok](https://example.com/doc/no.pdf)
[ok](#here) [ok](/ref/foo-2020) `[code](/doc/no.pdf)` <!-- [comment](/doc/no.pdf) -->
''')
    result = subprocess.run([exe, 'missing-files', 'page.md'], cwd=root, env=dict(os.environ, HOME=tmp),
                            capture_output=True, text=True, timeout=60)
    assert result.returncode == 0, result.stderr
    assert result.stdout.splitlines() == [
        '/blog/2025/bird : page.md',
        '/doc/gone.jpg : page.md /doc/new/a.pdf',
        '/doc/old/a.pdf : page.md',
        '/doc/old/key.pdf : (annotation)',
        '/doc/www/x.com/0.html : /doc/new/a.pdf'], result.stdout + result.stderr
