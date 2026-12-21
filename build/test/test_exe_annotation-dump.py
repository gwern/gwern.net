"""Exercise actual dump labels, including records hidden from substring searches."""
import os
from pathlib import Path
import subprocess
import sys
import tempfile

exe = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory() as tmp:
    root = Path(tmp)
    metadata = root / 'wiki' / 'metadata'
    metadata.mkdir(parents=True)

    def dump(*keys):
        result = subprocess.check_output([exe], input=''.join(p + '\n' for p in keys),
                                         text=True, cwd=root, env=dict(os.environ, HOME=tmp))
        return result.strip().splitlines()

    def record(key, title):
        return f"---\n/{key}\n{title}\nAuthor\n2020\n2021\n\n\nBody\n"

    def write(store, rows):
        (metadata / (store + '.gtx')).write_text(''.join(record(*r) for r in rows))

    write('me', [('one', 'Me')])
    write('full', [('one', 'Shadow'), ('two', 'Earlier'), ('two', 'Latest'), ('hidden', '')])
    write('half', [('three', 'Half'), ('hidden', 'Hidden shadow')])
    write('auto', [('four', 'Auto'), ('three', 'Lower')])
    lines = dump()
    assert len(lines) == 4 and sorted(line[0] for line in lines) == list('afhm'), lines
    assert all(title not in str(lines) for title in ['Shadow', 'Earlier', 'Hidden shadow', 'Lower'])
    result = dump('/one', '/two', '/three', '/four', '/hidden', '/missing', '/two')
    assert [r[0] for r in result[-6:-2]] == list('mfha') and 'Latest' in result[-5], result
    assert result[-2:] == ['/hidden []', '/missing []']
    write('half', [('three', 'Half'), ('four', 'Promoted')])
    assert dump('/four')[-1].startswith('h;')
    write('auto', [])
    assert 'Promoted' in dump('/four')[-1]
