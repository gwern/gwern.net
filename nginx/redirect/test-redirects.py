#!/usr/bin/env python3
"""Exercise redirect tables with real nginx, without TLS or site content.

    python3 nginx/redirect/test-redirects.py [--nginx /path/to/nginx]
    python3 nginx/redirect/test-redirects.py --fallback  # requires Lua and lfs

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
import sys
import tempfile
import time
from urllib.parse import urljoin, urlsplit


def quote(value):
    return '"' + str(value).replace('\\', '\\\\').replace('"', '\\"') + '"'


class Server:
    def __init__(self, directory, binary, tables, fallback=False):
        self.directory = Path(directory)
        with socket.socket() as sock:
            sock.bind(('127.0.0.1', 0))
            self.port = sock.getsockname()[1]
        config = self.directory/'nginx.conf'
        modules = ''
        handler = 'location / { return 204; }'
        if fallback:
            modules = '\n'.join(line for line in (tables.parent/'test.conf').read_text().splitlines()
                                if line.startswith('load_module '))
            site = (tables.parent/'gwern.net.conf').read_text()
            start = site.index('location @resolve404 {')
            handler = f'root {quote(self.directory/"site")}; error_page 404 @resolve404;\n'
            handler += site[start:site.index('\n}', start) + 2]
        config.write_text(f'''{modules}
daemon off;
master_process off;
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
    {handler}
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
            if response.status == 302 and response.getheader('Cache-Control') != 'no-store':
                raise AssertionError(f'{path}: cacheable temporary redirect')
            location = response.getheader('Location', '')
            prefix = f'http://gwern.net:{self.port}'
            if location.startswith(prefix + '/'):
                location = location[len(prefix):]
            return response.status, location
        finally:
            connection.close()

    def expect(self, path, status, target=''):
        actual = self.request(path)
        if actual != (status, target):
            raise AssertionError(f'{path}: expected {(status, target)!r}; got {actual!r}')
        return actual

    def check(self, path, status, target):
        actual = self.expect(path, status, target)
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


def check_fallback(server):
    root = server.directory/'site'
    folder = root/'doc'/'ai'/'music'
    folder.mkdir(parents=True)
    (root/'404').write_text('missing')
    (folder/'2020-01-01-a.txt').touch()
    (folder/'2020-01-01-b.txt').mkdir()
    (root/'2020-01-01-a.txt').touch()
    missing = '/doc/ai/music/2026-12-07-a.txt'
    target = '/doc/ai/music/2020-01-01-a.txt'

    expect = server.expect
    expect(missing, 302, target)
    expect(missing + '?download=1', 302, target)
    expect(target, 200)
    expect('/doc/ai/music/20200101-atxt', 301, target)
    expect('/doc/ai/music/2026-12-07-A.txt', 404)
    expect('/doc/ai/music/2026-12-07-a.pdf', 404)
    expect('/doc/ai/music/2026-12-07-b.txt', 404)
    expect('/doc/ai/music/2026-12-07-a.txt/extra', 404)
    expect('/doc/ai/MUSIC/2026-12-07-a.txt', 404)
    expect('/2026-12-07-a.txt', 404)
    for year in (2021, 2022):
        (folder/f'{year}-01-01-a.txt').touch()
        expect(missing, 404)
    (folder/Path(missing).name).touch()
    expect(missing, 200)
    print('404 fallback regressions passed')


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument('--nginx', default='nginx')
    ap.add_argument('--fallback', action='store_true')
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
        server = Server(directory, args.nginx, tables, args.fallback)
        try:
            if args.fallback:
                try:
                    check_fallback(server)
                except (AssertionError, OSError, http.client.HTTPException) as exc:
                    log = (server.directory/'stderr.log').read_text()
                    print(f'FAIL: {exc}\n\nnginx error log:\n{log}', file=sys.stderr)
                    if "module 'lfs' not found" in log:
                        print('Missing dependency: sudo apt install lua-filesystem', file=sys.stderr)
                    return 1
                return 0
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
                sys.dont_write_bytecode = True
                from redirect_targets import lint
                targets_failed = lint(tables, args.site_root, server.request, args.known_missing)
            return 1 if failures else 3 if targets_failed else 0  # 3: only missing local targets
        finally:
            server.close()


if __name__ == '__main__':
    raise SystemExit(main())
