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
            {'kind':'fuzzy', 'distance':1, 'file':'move.conf', 'line':7, 'rule':'"~^/λambda$"'}]
        assert invoke('/hat\n/old/only.html\n/no-corresponding-route\n') == (
            '"~^/no-corresponding-route$" "";\n'
            '"~^/old/only\\\\.html$" "/a/only.html";\n'
            '"~^/hat$" "/bats";\n')
        assert (conf / 'move.conf').read_bytes() == before
        assert [c["evidence"][0]["kind"] for c in matches["/bad"]["candidates"]] == ["normalized", "exact"]
        disabled = [
            '# "~^/commented$" "/bad";', '  \t# "~^/indented$" "/bad";',
            '"~^/missing-semicolon$" "/bad"', '"~^/extra$" "/bad"; nonsense',
            '"~^/gone$" "/404"; # intentionally gone', '"~^/error$" "404";',
            '"~^/dynamic$" "/bad/$1";', '"~^/unclosed$" "/bad;',
            '"~^/unterminated" "/bad";', 'default "/bad";',
        ]
        (conf / 'move.conf').write_text('\n'.join(disabled))
        rejected = ['/commented', '/indented', '/missing-semicolon', '/extra', '/gone',
                    '/error', '/dynamic', '/unclosed', '/unterminated']
        batch = '\n'.join(rejected)
        assert all(json.loads(s)['match'] == 'missing' for s in invoke(batch, '--review').splitlines())
        assert invoke(batch).splitlines() == [f'"~^{req}$" "";' for req in sorted(rejected)]

        # No final newline in the first file. Both maps must contribute evidence.
        left = ['  "~^/hash#part$"\t"/a#b" ; # retained',
                r'"~^/double\\.md$" "/double";', r'"~^/quoted\"path$" "/quote";',
                r'"~^/Melatonin\.md$" "/melatonin.md";']
        right = ['"~^/Catnip-surveys.*$" "/catnip-survey";', left[-1]]
        for name, lines in [('move', left), ('broken', right)]:
            (conf / (name + '.conf')).write_text('\n'.join(lines))
        batch = '/hash#part\n/double.md\n/quoted"path\n/Melatonin.md\n/Catnip-surveys'
        result = {r['request']:r for r in map(json.loads,invoke(batch, '--review').splitlines())}
        def candidate(path):
            assert result[path]['match'] == 'unique', result[path]
            return result[path]['candidates'][0]
        assert candidate('/hash#part')['target'] == '/a#b'
        assert candidate('/double.md')['evidence'][0]['kind'] == 'exact'
        assert candidate('/quoted"path')['evidence'][0]['kind'] == 'exact'
        evidence = candidate('/Melatonin.md')['evidence']
        assert len(evidence) == 2 and all(e['kind'] == 'exact' and e['rule'] == r'"~^/Melatonin\.md$"' for e in evidence)
        assert {(e['file'], e['line']) for e in evidence} == {('move.conf',4), ('broken.conf',2)}
        assert candidate('/Catnip-surveys')['evidence'][0]['kind'] == 'pattern'
        suggestions = invoke(batch).splitlines()
        assert '"~^/hash#part$" "/a#b" ; # retained' in suggestions
        assert r'"~^/Melatonin\\.md$" "/melatonin.md";' in suggestions
        assert '"~^/Catnip-surveys$" "/catnip-survey";' in suggestions
        # Check decoded destinations, before ranking. A candidate may loop
        # via an existing literal rule or another suggestion in this batch.
        (conf / 'move.conf').write_text('\n'.join([
            r'"~^/Melatonin\\.md$" "/melatonin.md";',
            '"~^/capital~$" "/Capital";',
            '"~^/dupe$" "/dupe";', '"~^/dupe~$" "/other";',
            '"~^/absolute$" "https://gwern.net/absolute#top";',
            r'"~^/query\\?x~$" "/query";',
            r'"~^/doc\\.pdf\\?x$" "/doc.pdf?y";',
            '"~^/round-trip$" "/source";', '"~^/source$" "/round-trip";',
            '"~^/first~$" "/second";', '"~^/second~$" "/first";',
            '"~^/almosts$" "/almost";', '"~^/Almost$" "/another";']))
        (conf / 'broken.conf').write_text('')
        batch = '\n'.join(['/melatonin.md','/capital','/dupe','/absolute','/query?x','/doc.pdf?x',
                           '/round-trip','/first','/second','/almost','/a/only.html','/a/same.html'])
        audited = {r['request']:r for r in map(json.loads,invoke(batch, '--review').splitlines())}
        for req in ['/absolute','/a/only.html','/doc.pdf?x','/melatonin.md','/round-trip','/first','/second']:
            r = audited[req]
            assert r['match'] == 'missing' and not r['candidates'], r
            assert {v['reason'] for v in r['rejected']} == (
                {'cycle'} if req in ['/round-trip','/first','/second'] else {'self'}), r
        for req, dest in [('/capital','/Capital'),('/dupe','/other'),('/query?x','/query'),
                          ('/almost','/another'),('/a/same.html','/z/same.html')]:
            r = audited[req]
            assert r['match'] == 'unique' and r['candidates'][0]['target'] == dest, r
        assert set(invoke(batch).splitlines()) == {
            '"~^/capital$" "/Capital";', '"~^/dupe$" "/other";', r'"~^/query\\?x$" "/query";',
            '"~^/almost$" "/another";', r'"~^/a/same\\.html$" "/z/same.html";'}
        # Each PDF rule also matches the other rule's query-bearing target.
        left = r'"~^/alpha-a\.pdf$" "/bravo.pdf?from=a";'
        right = r'"~^/bravo-b\.pdf$" "/alpha.pdf?from=b#page=2";'
        (conf / 'move.conf').write_text(left + '\n' + right)
        for batch in ['/alpha.pdf\n/bravo.pdf', '/bravo.pdf\n/alpha.pdf']:
            result = list(map(json.loads, invoke(batch, '--review').splitlines()))
            assert len(result) == 2 and all(not r['candidates'] and
                   r['rejected'][0]['reason'] == 'cycle' for r in result), result
            assert invoke(batch) == ''
        # Recognize a generated wildcard on disk too, but an existing
        # literal mapping for /bravo.pdf does not match its query.
        for pattern, blocked in [(r'/bravo\.pdf.*', True), (r'/bravo\.pdf', False),
                                 (r'/bravo\.pdf\?from=a', True)]:
            (conf / 'move.conf').write_text(left + '\n"~^' + pattern + '$" "/alpha.pdf#top";')
            assert bool(invoke('/alpha.pdf')) != blocked
        (conf / 'move.conf').write_text(left + '\n' + right.replace('/alpha.pdf?', '/third.pdf?'))
        assert len(invoke(batch).splitlines()) == 2
        return rows


if __name__ == '__main__':
    assert check(['z','a']) == check(['a','z'])
