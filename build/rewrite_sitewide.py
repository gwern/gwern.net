#!/usr/bin/env python3
"""Apply the ordered Config.Metadata.Sitewide rules to gwsed's NUL-delimited hits."""
import json
import os
from pathlib import Path
import subprocess
import sys


def parse_rules(tsv, batch=False):
    rules = []
    seen = set()
    for line in tsv.split(b"\n"):
        old, new = line.split(b"\t")
        # The hand-written cleanup blocks deliberately repeat some rules
        # and use empty replacements to remove tracking parameters.
        if not old or old in new or b"\r" in line or (not batch and (not new or old in seen)):
            raise ValueError(f"unsafe or duplicate site-wide rule {line!r}")
        seen.add(old)
        rules.append((old, new))
    return rules


def json_rules(rules):
    """The same rules for text inside a JSON string, where a quote is a backslash & quote."""
    def spell(text):
        return os.fsencode(json.dumps(os.fsdecode(text), ensure_ascii=False)[1:-1])
    return [(spell(old), spell(new)) for old, new in rules]


def rewrite(data, rules, archive):
    for old, new in rules:
        data = data.replace(old, new)
        if archive:  # Match gwsed's second pass over metadata/archive.hs.
            data = data.replace(old, new)
    return data


def transform(data, rules, archive):
    if len(data) < 128 * 1024:
        return rewrite(data, rules, archive)

    # Neither side can contain a newline. For a large GTX or Haskell file,
    # select matching lines once, then run every rule in order on those lines.
    # This preserves overlapping keys and matches introduced by earlier rules.
    keys = b"\n".join(old for old, _ in rules)
    result = subprocess.run(["grep", "-anF", "--", keys], input=data, stdout=subprocess.PIPE,
                            env=dict(os.environ, LC_ALL="C"))
    if result.returncode == 1:
        return data
    result.check_returncode()
    lines = data.split(b"\n")
    for hit in result.stdout.split(b"\n")[:-1]:
        index = int(hit.split(b":", 1)[0]) - 1
        lines[index] = rewrite(lines[index], rules, archive)
    return b"\n".join(lines)


def main():
    rules = parse_rules(os.fsencode(sys.argv[1]), batch=sys.argv[2:] == ["--batch"])
    archive = Path.home() / "wiki/metadata/archive.hs"
    annotations, in_json = Path.home() / "wiki/metadata/annotation", json_rules(rules)
    for name in sys.stdin.buffer.read().split(b"\0"):
        if not name:
            continue
        path = Path(os.fsdecode(name))
        original = path.read_bytes()
        updated = transform(original, in_json if path.parent == annotations and path.suffix == ".json" else rules, path == archive)
        if updated != original:
            if path.read_bytes() != original:
                sys.exit(f"gwsed: file changed during cleanup, skipping {path}")
            path.write_bytes(updated)


if __name__ == "__main__":
    main()
