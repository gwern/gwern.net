#!/usr/bin/python3 -I
"""Report which MP4s lack the faststart optimization; the backend of `mp4-check-faststart` in bash.sh.

    mp4_check_faststart.py [FILE.mp4 ...]    (default: every .mp4 in the current directory, version-sorted)

The moov atom is the MP4 'table of contents'; when it follows mdat (the actual media data), browsers must
download the entire file before playback can begin. Each such 'slow' file is printed on stdout, so the output
can be piped to `mp4-fix-faststart`; missing or unparseable files are warned about on stderr, where a summary
follows. The atom test is `media_safe.fast`, the same one which `mp4-fix-faststart` uses to decide what to remux.

Exit status: 0; 1 if there are no files to check.
"""
import os
import subprocess
import sys
from pathlib import Path

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from messages import log_error, log_warning

sys.path.insert(0, str(Path(__file__).resolve().parent))
import media_safe  # noqa: E402


def cwd_mp4s():
    names = [os.fsencode(os.path.join('.', entry.name)) for entry in os.scandir('.')
             if entry.is_file(follow_symlinks=False) and entry.name.lower().endswith('.mp4')]
    ordered = subprocess.run(['sort', '--version-sort', '--zero-terminated'], input=b''.join(n + b'\0' for n in names),
                             stdout=subprocess.PIPE, check=True).stdout
    return [os.fsdecode(name) for name in ordered.split(b'\0') if name]


def main(files):
    files = files or cwd_mp4s()
    if not files:
        log_error('file', 'no .mp4 files found in current directory')
        return 1
    slow = fast = 0
    for file in files:
        if not os.path.isfile(file):
            log_error('file', 'file not found', file)
            continue
        try:
            if media_safe.fast(Path(file)):
                fast += 1
            else:
                slow += 1
                print(file, flush=True)
        except media_safe.ERRORS:
            log_warning('media', 'could not determine atom order', file)
    print(f'---\n{len(files)} checked: {slow} slow (moov after mdat), {fast} already fast', file=sys.stderr)
    return 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
