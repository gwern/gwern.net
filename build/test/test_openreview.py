"""Exercise both OpenReview worker protocols with saved HTML, Tidy and jq."""
from pathlib import Path
import json
import os
import subprocess
import tempfile

worker = Path(__file__).resolve().parents[1] / 'openReviewAbstract.sh'
with tempfile.TemporaryDirectory() as temp:
    folder = Path(temp)
    fetch = folder / 'curl'
    fetch.write_text('#!/bin/sh\ncat response.html\n')
    fetch.chmod(0o700)
    env = dict(PATH=temp + os.pathsep + os.environ['PATH'], HOME=temp)

    def run(*args):
        return subprocess.check_output(['bash', worker, *args, 'https://openreview.net/forum?id=test'],
                                       cwd=temp, env=env, text=True, timeout=10)

    content = {'title': 'A Paper-', 'authors': ['A', 'B'], 'TL;DR': 'Short: why?',
               'abstract': 'First\nSecond\nThird', 'keywords': ['A', 'B']}
    for nested in [False, True]:
        fields = {k: {'value': v} if nested else v for k, v in content.items()}
        note = dict(content=fields, tmdate=1577836800000)
        data = json.dumps({'props': {'pageProps': {'forumNote': note}}})
        (folder / 'response.html').write_text(
            '<html><head><title>Test</title></head><body><script type="application/json">\n'
            + data + '\n</script></body></html>')
        assert json.loads(run('--json')) == dict(title='A Paper-', date='2020-01-01', authors=['A','B'],
            tldr='Short: why?', abstract=content['abstract'], keywords=['A','B'])
        assert run().splitlines() == ['A Paper-', 'A, B', '2020-01-01', 'Short: why?',
                                    'First Second Third', 'A, B']
