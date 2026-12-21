"""Reference preflight uses the publication view and never installs an index."""
import os
from pathlib import Path
import subprocess
import sys
import tempfile

exe = Path(sys.argv[1]).resolve()


def row(url, author, date, misc='', abstract=''):
    return f'---\n{url}\nTitle\n{author}\n{date}\n2024-01-01\n{misc}\n\n{abstract}\n'


with tempfile.TemporaryDirectory() as tmp:
    wiki = Path(tmp) / 'wiki'
    db = wiki / 'metadata'
    ids = db / 'annotation' / 'id'
    ids.mkdir(parents=True)
    (wiki / 'doc' / 'test').mkdir(parents=True)
    (wiki / 'doc' / 'test' / 'index.md').touch()
    for name in ('all', 's'):
        (ids / (name + '.json')).write_text('{"keep":"previous"}\n')

    def check(success):
        def snapshot():
            return {p: (p.read_bytes(), p.stat().st_mtime_ns) for p in wiki.rglob('*') if p.is_file()}
        before = snapshot()
        result = subprocess.run([exe, '--reference-ids', '+RTS', '-N2', '-A2m', '-RTS'],
                                cwd=wiki, env=dict(os.environ, HOME=tmp),
                                text=True, capture_output=True, timeout=40)
        assert (result.returncode == 0) == success, result
        assert snapshot() == before, result
        return result.stderr

    # The local year is inferred only by the slow, production reader.
    # In one store the last occurrence wins. Across stores the first wins.
    paper = '/doc/test/2020-smith.pdf'
    other = 'https://example.org/paper'
    (db / 'me.gtx').touch()
    full = row(paper, 'Early', '2001', abstract='line one\nline two') + row(paper, 'Smith', '')
    (db / 'full.gtx').write_bytes(full.replace('\n', '\r\n').encode())
    (db / 'half.gtx').write_text(row(paper, 'Shadow', '2021'))
    auto = db / 'auto.gtx'
    auto.write_text(row(other, 'Smith', '2020'))
    error = check(False)
    assert 'Conflicting reference ID smith-2020' in error, error
    assert f'metadata/full.gtx:12 [generated] {paper}' in error, error
    assert f'metadata/auto.gtx:2 [generated] {other}' in error, error
    assert 'half.gtx' not in error and 'full.gtx:2 ' not in error, error

    auto.write_text(row(other, 'Smith', '2020', '[("id","smith-2020-publisher")]'))
    check(True)
    auto.write_text(row(other, 'Other', '2021', '[("id","smith-2020")]'))
    assert f'metadata/auto.gtx:2 [GTX id] {other}' in check(False)
