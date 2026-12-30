"""Print messages in the format shared with `logError` & co. in Utils.hs & bash.sh, on stderr:

    ICON LEVEL (script.function:line): description: "value"

    from messages import log_error, log_warning
    log_error('file does not exist', path)

Error: something failed or was skipped. Warning: it was done, but needs a look. The caller's name & line are filled in.
1 value is printed on the same line, several on a line each. The icon is hashed from the description, so put whatever varies (filenames, exceptions) into the values.
Each message is 1 write, so concurrent ones do not interleave.
"""
import json
import os
import re
import sys
import zlib


def icon(message):
    """An animal & a food, hashed from a message without its digits: see `messageIcon` in Utils.hs."""
    number = zlib.crc32(re.sub('[0-9]', '', message).encode('utf-8', 'surrogateescape'))
    return chr(0x1F400 + number % 63) + chr(0x1F345 + number // 63 % 56)


def show(value):
    """Strings are quoted, so that an empty one or stray whitespace is visible; exceptions & multi-line output are not."""
    if isinstance(value, str) and '\n' not in value:
        return json.dumps(value, ensure_ascii=False)
    return str(value).rstrip('\n')


def _log(color, level, description, values):
    frame = sys._getframe(2)
    code = frame.f_code
    where = os.path.splitext(os.path.basename(code.co_filename))[0] + '.' + code.co_name.strip('<>')
    shown = [show(value) for value in values]
    if len(shown) == 1 and '\n' not in shown[0]:
        text = ' ' + shown[0]
    else:
        text = ''.join('\n  ' + value.replace('\n', '\n  ') for value in shown)
    sys.stderr.write(f'{icon(where + ": " + description)} \033[{color}m{level} ({where}:{frame.f_lineno}): {description}{":" if values else ""}\033[0m{text}\n')
    sys.stderr.flush()


def log_error(description, *values):
    _log(41, 'Error', description, values)


def log_warning(description, *values):
    _log(33, 'Warning', description, values)
