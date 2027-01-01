"""Print messages in the format shared with `logError` & co. in Utils.hs & bash.sh, on stderr:

    ICON LEVEL (script.function:line): description: "value"

    from messages import log_error, log_warning
    log_error('file', 'file does not exist', path)

Error: something failed or was skipped. Warning: it was done, but needs a look. The caller's name & line are filled in.
The 1st argument is the topic, a key of `ICONS`. 1 value is printed on the same line, several on a line each.
`messages.py FILE` (run by sync-status.sh) counts, by topic, the lints which had findings in a sync's `lints.log`.
Each message is 1 write, so concurrent ones do not interleave.
"""
from collections import Counter
import json
import os
import re
import sys


# What a message is about: see `Topic` in Utils.hs.
ICONS = {'file': '💾', 'markup': '💔', 'media': '📷', 'metadata': '📚', 'progress': '⏩',
         'prose': '💬', 'system': '🔧', 'test': '🎯', 'url': '🔗', 'web': '🌍'}


def show(value):
    """Strings are quoted, so that an empty one or stray whitespace is visible; exceptions & multi-line output are not."""
    if isinstance(value, str) and '\n' not in value:
        return json.dumps(value, ensure_ascii=False)
    return str(value).rstrip('\n')


def _log(color, level, topic, description, values):
    frame = sys._getframe(2)
    code = frame.f_code
    where = os.path.splitext(os.path.basename(code.co_filename))[0] + '.' + code.co_name.strip('<>')
    shown = [show(value) for value in values]
    if len(shown) == 1 and '\n' not in shown[0]:
        text = ' ' + shown[0]
    else:
        text = ''.join('\n  ' + value.replace('\n', '\n  ') for value in shown)
    sys.stderr.write(f'{ICONS.get(topic, '❓')} \033[{color}m{level} ({where}:{frame.f_lineno}): {description}{":" if values else ""}\033[0m{text}\n')
    sys.stderr.flush()


def log_error(topic, description, *values):
    _log('41;97', 'Error', topic, description, values)


def log_warning(topic, description, *values):
    _log(33, 'Warning', topic, description, values)


def log_info(description, *values):
    _log(32, 'Log', 'progress', description, values)


# TODO (2027-01-01): only tested on made-up logs: after the next real sync, compare its last lines with its `lints.log`.
def lint_summary(path):
    """`💔 12  🔗 3`, most first. `wrap` (bash.sh) heads the findings of each lint with `## ICON Warning (FILE:LINE): …`."""
    with open(path, encoding='utf-8', errors='replace') as file:
        counts = Counter(re.findall(r'^## (\S+) Warning \([^ ]+:[0-9]+\): ', file.read(), re.MULTILINE))
    log_info('lints with findings', '  '.join(f'{icon} {n}' for icon, n in sorted(counts.items(), key=lambda item: (-item[1], item[0]))), path)


if __name__ == '__main__':
    lint_summary(sys.argv[1])
