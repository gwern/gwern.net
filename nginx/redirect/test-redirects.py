#!/usr/bin/env python3
"""Exercise redirect tables with real nginx, without TLS, Lua, or site content.

    python3 nginx/redirect/test-redirects.py [--nginx /path/to/nginx]

204 means the redirect map leaves a path alone, not that the live file exists.
With --site-root, also check every literal local target against the wiki checkout.
Fixtures assert the initial HTTP status and Location. Local destinations are
then followed for at most 12 hops to catch loops and malformed Locations.
"""
import argparse
import csv
import http.client
from pathlib import Path
import socket
import subprocess
import tempfile
import time
from urllib.parse import urljoin, urlsplit


def quote(value):
    return '"' + str(value).replace('\\', '\\\\').replace('"', '\\"') + '"'


class Server:
    def __init__(self, directory, binary, tables):
        self.directory = Path(directory)
        with socket.socket() as sock:
            sock.bind(('127.0.0.1', 0))
            self.port = sock.getsockname()[1]
        config = self.directory/'nginx.conf'
        config.write_text(f'''daemon off;
worker_processes 1;
pid {quote(self.directory/'nginx.pid')};
error_log stderr warn;
pcre_jit off;
events {{ worker_connections 64; }}
http {{
  access_log off;
  map_hash_bucket_size 128;
  large_client_header_buffers 4 32k;
  client_body_temp_path {quote(self.directory/'body')};
  proxy_temp_path {quote(self.directory/'proxy')};
  fastcgi_temp_path {quote(self.directory/'fastcgi')};
  uwsgi_temp_path {quote(self.directory/'uwsgi')};
  scgi_temp_path {quote(self.directory/'scgi')};
  map $request_uri $new_uri {{
    include {quote(tables/'move.conf')};
    include {quote(tables/'broken.conf')};
  }}
  server {{
    listen 127.0.0.1:{self.port};
    server_name gwern.net;
    if ($new_uri != "") {{ return 301 $new_uri; }}
    location / {{ return 204; }}
  }}
}}
''')
        self.log = (self.directory/'stderr.log').open('w+')
        self.process = subprocess.Popen([binary, '-p', str(self.directory), '-c', str(config)], stderr=self.log)
        try:
            for _ in range(100):
                if self.process.poll() is not None:
                    self.log.seek(0)
                    raise RuntimeError(self.log.read())
                try:
                    with socket.create_connection(('127.0.0.1', self.port), timeout=0.1):
                        return
                except OSError:
                    time.sleep(0.05)
            raise RuntimeError('nginx did not start within five seconds')
        except BaseException:
            self.close()
            raise

    def close(self):
        self.process.terminate()
        try:
            self.process.wait(timeout=5)
        except subprocess.TimeoutExpired:
            self.process.kill()
            self.process.wait()
        self.log.close()

    def request(self, path):
        connection = http.client.HTTPConnection('127.0.0.1', self.port, timeout=5)
        try:
            connection.request('HEAD', path, headers={'Host': 'gwern.net'})
            response = connection.getresponse()
            location = response.getheader('Location', '')
            prefix = f'http://gwern.net:{self.port}'
            if location.startswith(prefix + '/'):
                location = location[len(prefix):]
            return response.status, location
        finally:
            connection.close()

    def check(self, path, status, target):
        actual = self.request(path)
        if actual != (status, target):
            raise AssertionError(f'{path}: expected {(status, target)!r}; got {actual!r}')
        seen = {path}
        for _ in range(12):
            code, location = actual
            if code != 301:
                if code != 204:
                    raise AssertionError(f'{path}: local chain ended in HTTP {code}')
                return
            if not location.startswith(('/', 'https://', 'http://', 'ftp://', 'irc://', 'rsync://')) or location.startswith('//') or '\\' in location or any(c.isspace() for c in location):
                raise AssertionError(f'{path}: malformed Location {location!r}')
            url = urlsplit(urljoin('https://gwern.net' + path, location))
            if url.netloc != 'gwern.net' or url.scheme not in ('http', 'https'):
                return
            path = url.path + ('?' + url.query if url.query else '')
            if path in seen:
                raise AssertionError(f'redirect cycle at {path}')
            seen.add(path)
            actual = self.request(path)
        raise AssertionError(f'chain exceeds 12 hops: {path}')


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument('--nginx', default='nginx')
    ap.add_argument('--fixtures', type=Path, default=Path(__file__).with_name('redirect-regressions.tsv'))
    ap.add_argument('--site-root', type=Path, help='also check local targets against this wiki source tree')
    ap.add_argument('--known-missing', type=Path, help='exact pre-existing missing rules to report separately')
    args = ap.parse_args()
    if args.known_missing and not args.site_root:
        ap.error('--known-missing requires --site-root')
    if args.site_root and not args.site_root.is_dir():
        ap.error(f'not a site directory: {args.site_root}')
    tables = Path(__file__).resolve().parent
    with tempfile.TemporaryDirectory(prefix='redirect-test-') as directory:
        server = Server(directory, args.nginx, tables)
        try:
            with args.fixtures.open() as source:
                cases = list(csv.DictReader(source, delimiter='\t'))
            failures = []
            for case in cases:
                try:
                    server.check(case['request_uri'], int(case['status']), case['location'])
                except (AssertionError, OSError, http.client.HTTPException) as exc:
                    failures.append(str(exc))
            for failure in failures:
                print('FAIL:', failure)
            print(f'{len(cases) - len(failures)}/{len(cases)} redirect regressions passed')
            targets_failed = False
            if args.site_root:
                import sys
                sys.dont_write_bytecode = True
                from redirect_targets import lint
                targets_failed = lint(tables, args.site_root, server.request, args.known_missing)
            return int(bool(failures) or targets_failed)
        finally:
            server.close()


if __name__ == '__main__':
    raise SystemExit(main())
