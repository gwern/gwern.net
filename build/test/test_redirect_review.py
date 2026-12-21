#!/usr/bin/env python3
"""Run both redirectGuesser modes on disposable local files and maps."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

exe = str(Path(sys.argv[1]).resolve())


def check(order):
    with tempfile.TemporaryDirectory() as home:
        root = Path(home) / 'wiki'
        conf = root / 'static/nginx/redirect'
        conf.mkdir(parents=True)
        for folder in order:
            (root / folder).mkdir()
            (root / folder / 'same.html').touch()
        (root / 'a/only.html').touch()
        (conf / 'move.conf').write_text(
            '"~^/bad$" "/z";\n"~^/bad~$" "/a";\n'
            '"~^/same$" "/shared"; # old\n"~^/same~$" "/shared";\n'
            '"~^/cat$" "/cats";\n"~^/bat$" "/bats";\n'
            '"~^/λambda$" "/math";\n"~^/old/only.html$" "/different";\n')
        (conf / 'broken.conf').write_text('')
        before = (conf / 'move.conf').read_bytes()

        def invoke(requests, *args):
            return subprocess.check_output([exe, *args], cwd=root, env=dict(os.environ, HOME=home),
                                           input=requests, text=True)

        requests = ['/missing/same.html', '/bad', '/same', '/old/only.html', '/missing/only.html',
                    '/hat', '/λambd', '/no-corresponding-route', '/bad']
        rows = [json.loads(s) for s in invoke('\n'.join(requests), '--review').splitlines()]
        assert [r['request'] for r in rows] == sorted(set(requests))
        matches = {r['request']: r for r in rows}
        for key, targets in [('/missing/same.html', ['/a/same.html', '/z/same.html']),
                             ('/bad', ['/a', '/z']), ('/hat', ['/bats', '/cats']),
                             ('/old/only.html', ['/a/only.html', '/different'])]:
            assert matches[key]['match'] == 'ambiguous', matches[key]
            assert [x['target'] for x in matches[key]['candidates']] == targets
        assert matches['/same']['match'] == 'unique'
        assert len(matches['/same']['candidates'][0]['evidence']) == 2
        assert matches['/missing/only.html']['candidates'][0]['evidence'] == [{'kind':'basename'}]
        assert matches['/no-corresponding-route']['match'] == 'missing'
        assert matches['/λambd']['candidates'][0]['evidence'] == [
            {'kind':'fuzzy', 'distance':1, 'rule':'"~^/λambda$"'}]
        assert invoke('/hat\n/old/only.html\n/no-corresponding-route\n') == (
            '"~^/no-corresponding-route$" "";\n'
            '"~^/old/only\\\\.html$" "/a/only.html";\n'
            '"~^/hat$" "/bats";\n')
        assert (conf / 'move.conf').read_bytes() == before
        return rows


if __name__ == '__main__':
    assert check(['z','a']) == check(['a','z'])
