"""Check literal redirect destinations against the Gwern.net source tree."""

from functools import lru_cache
from pathlib import Path
import re
import runpy
from urllib.parse import quote, unquote, urlsplit

# Keep the directive parser (including nginx escapes and line numbers) shared.
parse = runpy.run_path(str(Path(__file__).with_name('remove-duplicates.py')))['parse']
VARIABLE = re.compile(r'\$(?:[A-Za-z0-9_]|\{)')
ALIASES = {
    '/static/css/fonts.css': '/static/css/fonts-VERSIONED.css',
    '/static/css/head.css': '/static/css/head-VERSIONED.css',
    '/static/css/style.css': '/static/css/style-VERSIONED.css',
    '/static/js/head.js': '/static/js/head-GENERATED.js',
    '/static/js/script.js': '/static/js/script-GENERATED.js',
}
GENERATED = {'/sitemap.xml', '/style-guide-llms-full.md.txt'}  # written only to `_site/`, by sync.sh
CODE = set('R c css hs js patch diff py sh bash php conf opml md txt json jsonl gtx xml lean'.split())


# Only plain prefix substitutions from the site's location / rewrite list.
# The map takes priority over these. Do not guess at arbitrary nginx regexes.
PREFIX = re.compile(r'^\s*rewrite \^(/[\w/-]+/)\(\?<(\w+)>\.([*+])\)\$?\s+'
                    r'(/[\w/-]+/)\$\2 permanent;', re.MULTILINE)


def local_uri(value):
    """Keep the query for nginx matching. Fragments never reach the server."""
    url = urlsplit(value)
    if url.scheme not in ('', 'http', 'https'):
        return None
    if url.netloc:
        if url.hostname not in ('gwern.net', 'www.gwern.net'):
            return None
    elif not value.startswith('/'):
        return None
    if VARIABLE.search(url.path):
        return None
    return (url.path or '/') + ('?' + url.query if url.query else '')


def preview(source):
    """Source previews created by build/sync.sh, excluding mirrored archives."""
    if source.startswith(('doc/www/', 'static/build/test/fixtures/')):
        return False
    if source.endswith('.html'):
        return source.startswith('static/') or Path(source).parent == Path('metadata')
    if source.endswith(('index.md', 'jquery.min.js', 'mountimprobable.com/assets/app.js',
                        'metadata/backlinks.hs', 'metadata/archive.hs', 'sitemap.xml')):
        return False
    ext = Path(source).suffix[1:]
    return ext in CODE or (source.startswith('doc/') and ext in ('doc', 'docx', 'csv', 'ods', 'xls', 'xlsx'))


def exists(root, path):
    # Use the source of truth even if a deleted file remains in a stale _site.
    if path in GENERATED:
        return True
    if path.startswith('/ref/'):
        path = '/placeholder'
    name = ALIASES.get(path, path).lstrip('/')
    if not name or name.endswith('/'):
        name += 'index'
    elif (root / name).is_dir():
        name += '/index'
    if (root / name).is_file():
        return True
    if not name.startswith(('doc/www/', 'static/')) and (root / (name + '.md')).is_file():
        return True
    return name.endswith('.html') and preview(name[:-5]) and (root / name[:-5]).is_file()


def check_targets(tables, root, request, known=()):
    """Return (rule count, failures, used exceptions) in map include order."""
    config = tables.parent / 'gwern.net.conf'
    moves = PREFIX.findall(config.read_text(encoding='utf-8')) if config.is_file() else []

    @lru_cache(maxsize=None)
    def resolve(uri):
        seen = set()
        for _ in range(13):
            if uri in seen:
                return 'redirect cycle at ' + uri
            seen.add(uri)
            path = unquote(uri.partition('?')[0])
            if '..' in path.split('/') or '\0' in path:
                return 'invalid path ' + repr(path)
            if exists(root, path):
                return None
            # Only probe absent paths. Use the real map, including its PCRE
            # matching, case sensitivity, query strings and first-match order.
            code, location = request(quote(uri, safe="/!$&'()*+,;=:@%?[]"))
            if code == 204:
                for old, _, repeat, new in moves:
                    if uri.startswith(old) and (repeat == '*' or path != old):
                        uri = new + uri[len(old):]
                        break
                else:
                    return 'missing local file ' + repr(path)
                continue
            if code != 301:
                return f'HTTP {code} checking {uri}'
            # http.client reads header bytes as Latin-1. Our URLs are UTF-8.
            uri = local_uri(location.encode('latin-1').decode('utf-8'))
            if uri is None:
                return None
        return 'redirect chain exceeds 12 hops'

    count, failures, used = 0, [], set()
    for name in ('move.conf', 'broken.conf'):
        table = tables / name
        for entry in parse(table.read_text(encoding='utf-8'), str(table)):
            try:
                uri = local_uri(entry.value)
                if uri is None:
                    continue
                count += 1
                problem = resolve(uri)
            except (OSError, ValueError) as exc:
                problem = str(exc)
            if not problem:
                continue
            rule = (name, entry.key, entry.value)
            if rule in known and problem.startswith('missing local file '):
                used.add(rule)
            else:
                failures.append((rule, f'{table}:{entry.line}: {entry.key} -> {entry.value}: {problem}'))
    return count, failures, used


def lint(tables, root, request, baseline):
    known = set()
    if baseline:
        for i, line in enumerate(baseline.read_text(encoding='utf-8').splitlines(), 1):
            if not line or line.startswith('#'):
                continue
            rule = tuple(line.split('\t'))
            if len(rule) != 3 or rule in known:
                raise ValueError(f'{baseline}:{i}: invalid or duplicate exception')
            known.add(rule)
    count, failures, used = check_targets(tables, root, request, known)
    for _, failure in failures:
        print('FAIL:', failure)
    for rule in sorted(known - used):
        print(f'{baseline}: remove obsolete exception:', *rule)
    print(f'{count} local redirect rules checked, {len(failures)} failures, '
          f'{len(used)} known missing ({len({r[2] for r in used})} destinations)')
    return bool(failures)
