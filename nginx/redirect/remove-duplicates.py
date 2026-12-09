#!/usr/bin/env python3
"""Lint nginx map entries in include order, optionally pruning shadowed duplicates.

Usage: remove-duplicates.py [--allow-redundant] move.conf broken.conf
       remove-duplicates.py --prune-shadowed --in-place [--no-backup] FILE...

Keys are compared after nginx string unescaping (regexes remain case-sensitive).
This checks duplicate keys, not overlapping regular expressions. Pruning keeps
nginx's first occurrence, even when later targets conflict; inspect those
conflicts before pruning. Comments and unrelated entries are retained, including
other entries on the same line. Malformed/unsupported directives fail closed.

Exit status: 0 clean/pruned; 1 duplicates; 2 input/usage error. Python >= 3.9.
License: CC-0
"""
import argparse
from bisect import bisect_right
from collections import defaultdict
from dataclasses import dataclass
import os
from pathlib import Path
import re
import shutil
import sys
import tempfile

TOKEN = re.compile(r'''"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'|[^\s;{}"']+''')
ESCAPES = {'"': '"', "'": "'", '\\': '\\', 't': '\t', 'r': '\r', 'n': '\n'}


def unescape(token):
    if token[:1] in ('"', "'"):
        token = token[1:-1]
    return re.sub(r'\\(.)', lambda m: ESCAPES.get(m[1], m[0]), token)


@dataclass
class Entry:
    key: str
    value: str
    line: int
    start: int
    end: int


def parse(text, path='<input>'):
    """Parse the two-token directives used by our map tables, retaining spans."""
    entries = []
    newlines = [m.start() for m in re.finditer("\n", text)]
    pos = 0
    def error(at, message):
        line = bisect_right(newlines, at) + 1
        raise ValueError(f'{path}:{line}: {message}')
    def skip(at):
        while at < len(text):
            if text[at].isspace():
                at += 1
            elif text[at] == '#':
                end = text.find('\n', at)
                at = len(text) if end < 0 else end + 1
            else:
                break
        return at
    while (pos := skip(pos)) < len(text):
        start = pos
        tokens = []
        for _ in range(2):
            m = TOKEN.match(text, pos)
            if not m:
                error(pos, 'expected a map key and value followed by a semicolon')
            tokens.append(unescape(m[0]))
            pos = skip(m.end())
        if pos >= len(text) or text[pos] != ';':
            error(pos, 'expected semicolon after map value')
        pos += 1
        key, value = tokens
        if key != 'default' and not key.startswith(('~', '/')):
            error(start, f'unsupported map key {key!r} (pasted diff marker?)')
        # These values become Location headers. A missing authority delimiter or
        # leading slash can send nested requests to a different relative path.
        if re.match(r'(?i)^https?[:/]', value) and not re.match(r'(?i)^https?://', value):
            error(start, f'malformed HTTP(S) redirect destination {value!r}')
        if value and '$' not in value and not value.startswith('/') and not re.match(r'^[A-Za-z][A-Za-z0-9+.-]*:', value):
            error(start, f'static relative redirect destination {value!r}; use a leading slash or URI scheme')
        entries.append(Entry(key, value, bisect_right(newlines, start) + 1, start, pos))
    return entries


def prune(text, entries):
    """Remove only the selected directives, never their same-line neighbors."""
    for e in sorted(entries, key=lambda e: e.start, reverse=True):
        text = text[:e.start] + text[e.end:]
    return text


def main():
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    ap.add_argument('files', nargs='+', type=Path)
    ap.add_argument('--allow-redundant', action='store_true', help='report only conflicting targets')
    ap.add_argument('--prune-shadowed', action='store_true', help='keep the first occurrence of each key')
    ap.add_argument('--in-place', action='store_true')
    ap.add_argument('--no-backup', action='store_true')
    args = ap.parse_args()
    if args.prune_shadowed and not args.in_place:
        ap.error('--prune-shadowed requires --in-place')
    if len(set(p.resolve() for p in args.files)) != len(args.files):
        ap.error('input files must be distinct')
    try:
        texts = {}
        occurrences = defaultdict(list)
        for path in args.files:
            raw = path.read_bytes()
            if b'\r' in raw:
                raise ValueError(f'{path}: normalize line endings to Unix LF first')
            text = raw.decode('utf-8')
            texts[path] = text
            for entry in parse(text, str(path)):
                # Literal map keys ignore ASCII case. Regex spelling is exact.
                key = entry.key if entry.key.startswith('~') else entry.key.translate(str.maketrans('ABCDEFGHIJKLMNOPQRSTUVWXYZ', 'abcdefghijklmnopqrstuvwxyz'))
                occurrences[key].append((path, entry))
        duplicates = {k: v for k, v in occurrences.items() if len(v) > 1}
        if args.prune_shadowed:
            deletions = defaultdict(list)
            for group in duplicates.values():
                for path, entry in group[1:]:
                    deletions[path].append(entry)
            # Check all backups before modifying any input.
            if not args.no_backup:
                for path in deletions:
                    if path.with_name(path.name + '.bak').exists():
                        raise ValueError(f'{path}.bak already exists; remove it or use --no-backup')
            for path, entries in deletions.items():
                fd, name = tempfile.mkstemp(prefix=path.name + '.', dir=path.parent)
                try:
                    with os.fdopen(fd, 'w', encoding='utf-8', newline='') as out:
                        out.write(prune(texts[path], entries))
                    os.chmod(name, path.stat().st_mode)
                    if not args.no_backup:
                        shutil.copy2(path, path.with_name(path.name + '.bak'))
                    os.replace(name, path)
                finally:
                    if os.path.exists(name):
                        os.unlink(name)
            print(f'pruned {sum(map(len, deletions.values()))} shadowed entries', file=sys.stderr)
            return 0
        if args.allow_redundant:
            duplicates = {k: v for k, v in duplicates.items() if len({e.value for _, e in v}) > 1}
        for key, group in sorted(duplicates.items()):
            print(key)
            for i, (path, entry) in enumerate(group):
                print(f'  {"WINS" if i == 0 else "SHADOWED"}: {path}:{entry.line} -> {entry.value}')
            if len({e.value for _, e in group}) > 1:
                print('  NOTE: conflicting targets')
        if duplicates:
            print(f'duplicate redirect-map keys: {len(duplicates)}', file=sys.stderr)
        return int(bool(duplicates))
    except (OSError, UnicodeError, ValueError) as exc:
        print(f'ERROR: {exc}', file=sys.stderr)
        return 2


if __name__ == '__main__':
    sys.exit(main())
