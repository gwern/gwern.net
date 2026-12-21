"""No writes or service dependencies, including on a legacy empty corpus."""
from pathlib import Path
import json
import os
import subprocess
import sys
import tempfile

exe = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory() as tmp:
    root = Path(tmp)
    meta = root / 'metadata'
    meta.mkdir()
    for name in ['me', 'full', 'half', 'auto']:
        (meta / (name + '.gtx')).touch()
    def snapshot():
        return {p: p.read_bytes() for p in root.rglob('*') if p.is_file()}
    for header in (b'', b'GwernNetEmbeddingsV2\n'):
        (meta / 'embeddings.bin').write_bytes(header + bytes(8))
        before = snapshot()
        def run(*args):
            return subprocess.check_output([exe, *args], cwd=root, env=dict(os.environ, HOME=tmp, PATH=''))
        assert not run()
        assert json.loads(run('/unknown')) == {'url': '/unknown', 'eligible': False}
        assert snapshot() == before
