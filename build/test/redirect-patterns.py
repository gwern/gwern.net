#!/usr/bin/env python3
"""Check real redirectGuesser patterns with nginx; silent on success.

Requires the project's GHC packages and nginx on PATH. Never invokes the app's
main or scans the content tree; GHC evaluates the production mkPattern helper.
"""
import argparse
import http.client
import json
from pathlib import Path
import socket
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[2]
# (input to the producer, matching request targets, nonmatching near misses).
CASES = [
    ('/redirect-patterns/dot.name',
     ['/redirect-patterns/dot.name'], ['/redirect-patterns/dotXname']),
    ('/redirect-patterns/prefix.name.pdf?download=1',
     ['/redirect-patterns/prefix.name.pdf', '/redirect-patterns/prefix.name.pdf?download=1',
      '/redirect-patterns/prefix.name.pdf.extra'],
     ['/redirect-patterns/prefixXname.pdf', '/redirect-patterns/prefix.nameXpdf']),
    (r'/redirect-patterns/back\slash',
     [r'/redirect-patterns/back\slash'], ['/redirect-patterns/backslash', '/redirect-patterns/back']),
    ('/redirect-patterns/a"b',
     ['/redirect-patterns/a"b'], ['/redirect-patterns/ab']),
    ('/redirect-patterns/a+(b)[c]{2}^$|?x=1*~',
     ['/redirect-patterns/a+(b)[c]{2}^$|?x=1*~'],
     ['/redirect-patterns/aabcc?x=1', '/redirect-patterns/a+(b)[c]{2}^$|x=1*~']),
    ('/redirect-patterns/name%2Etxt',
     ['/redirect-patterns/name%2Etxt'], ['/redirect-patterns/name%2etxt', '/redirect-patterns/name.txt']),
    ('/redirect-patterns/query?b=1',
     ['/redirect-patterns/query?b=1'], ['/redirect-patterns/queryb=1', '/redirect-patterns/query?b=2']),
    (r'/redirect-patterns/literal\n',
     [r'/redirect-patterns/literal\n'], ['/redirect-patterns/literaln']),
]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--nginx', default='nginx')
    args = parser.parse_args()
    # JSON's ASCII strings use the same escapes as these Haskell string inputs.
    expression = 'mapM_ (putStrLn . mkPattern) ' + json.dumps([case[0] for case in CASES])
    producer = subprocess.run(
        ['ghc', '-ignore-dot-ghci', '-v0', '-package', 'random', '-package', 'parallel', '-Wall', '-Werror',
         '-i' + str(ROOT / 'build'), str(ROOT / 'build/app/Command/RedirectGuesser.hs'), '-e', expression],
        cwd=ROOT, capture_output=True, text=True, check=False)
    if producer.returncode:
        raise AssertionError('Production redirectGuesser failed:\n' + producer.stdout + producer.stderr)
    patterns = producer.stdout.splitlines()
    if len(patterns) != len(CASES):
        raise AssertionError(f'Unexpected producer output: {producer.stdout!r}')
    with tempfile.TemporaryDirectory(prefix='gwern-redirect-patterns-') as directory:
        with socket.socket() as reserve:
            reserve.bind(('127.0.0.1', 0))
            port = reserve.getsockname()[1]
        rules = '\n'.join(f'"~^{pattern}" "/matched-{i}";' for i, pattern in enumerate(patterns))
        config = Path(directory) / 'nginx.conf'
        config.write_text(f'''daemon off; master_process off; pid nginx.pid;
events {{}}
http {{
  access_log off;
  client_body_temp_path body; proxy_temp_path proxy; fastcgi_temp_path fastcgi;
  uwsgi_temp_path uwsgi; scgi_temp_path scgi;
  map $request_uri $redirect_pattern_result {{ default ""; {rules} }}
  server {{
    listen 127.0.0.1:{port};
    if ($redirect_pattern_result != "") {{ return 301 $redirect_pattern_result; }}
    return 204;
  }}
}}
''')
        command = [args.nginx, '-e', 'stderr', '-p', directory + '/', '-c', str(config)]
        syntax = subprocess.run(command + ['-t'], capture_output=True, text=True)
        if syntax.returncode:
            raise AssertionError('Generated patterns are invalid nginx configuration:\n' + syntax.stderr)
        with tempfile.TemporaryFile(mode='w+') as log:
            with subprocess.Popen(command, stdout=log, stderr=log) as server:
                try:
                    deadline = time.monotonic() + 10
                    while server.poll() is None:
                        try:
                            with socket.create_connection(('127.0.0.1', port), timeout=0.2):
                                break
                        except OSError:
                            if time.monotonic() >= deadline:
                                raise
                            time.sleep(0.02)
                    else:
                        log.seek(0)
                        raise AssertionError('nginx startup failed:\n' + log.read())
                    for i, (_, matches, misses) in enumerate(CASES):
                        for path, expected in [(p, (301, f'http://127.0.0.1:{port}/matched-{i}')) for p in matches] + [(p, (204, None)) for p in misses]:
                            connection = http.client.HTTPConnection('127.0.0.1', port, timeout=5)
                            try:
                                connection.request('GET', path)
                                response = connection.getresponse()
                                actual = response.status, response.getheader('Location')
                                response.read()
                                if actual != expected:
                                    raise AssertionError(f'{path!r} with pattern {patterns[i]!r}: {actual!r} != {expected!r}')
                            finally:
                                connection.close()
                finally:
                    server.terminate()


if __name__ == '__main__':
    main()
