#!/usr/bin/env python3
# Find, & optionally repair, misencoded text in PDF metadata: UTF-8 which was misread as Windows-1252/Latin-1 by whatever made
# the PDF (Title "childrenâ€™s" for "children’s", Creator "EinÃ¶ther" for "Einöther"). `Annotation.PDF` scrapes these fields.
#
# A repair is made only if the *entire* field reinterprets as valid UTF-8, which properly-encoded text essentially never does
# (the same test as `Metadata.Title.fixMojibake`). Other damage (control or replacement characters) is only reported, as it must be fixed by hand.
# Digitally-signed PDFs are never modified. `exiftool` appends the change to the PDF, so it can be undone with `exiftool -PDF-update:all= FILE`.
#
# Usage: pdf-metadata-checker.py [--fix] FILE.pdf…
#        find doc/ -name '*.pdf' -print0 | xargs -0 pdf-metadata-checker.py
# Prints 1 line per problem; exits 1 if any are left unrepaired.
import json, re, shutil, subprocess, sys

FIELDS = ('Title', 'Author', 'Creator', 'Subject', 'Keywords')
SCRAPED = ('Title', 'Author', 'Creator')
WINDOWS_1252 = {ch: 0x80 + i for i, ch in enumerate('€\0‚ƒ„…†‡ˆ‰Š‹Œ\0Ž\0\0‘’“”•–—˜™š›œ\0žŸ') if ch != '\0'}
DAMAGE = re.compile('[\x00-\x08\x0b\x0c\x0e-\x1f\x7f-\x9f�]|â€|ï¿½')

def unmojibake(text):
    if not re.search('[\x80-\xff]', text): return text
    try: return bytes(ord(ch) if ch <= '\xff' else WINDOWS_1252[ch] for ch in text).decode('utf-8')
    except (KeyError, UnicodeDecodeError): return text

def is_signed(path): # as `is_signed_pdf` in bash.sh
    with open(path, 'rb') as f:
        if b'/ByteRange' in f.read(): return True
    if not shutil.which('pdfsig'): return False
    signatures = subprocess.run(['pdfsig', '-nocert', path], capture_output=True, text=True, errors='replace').stdout
    return len(re.findall('^Signature #', signatures, re.M)) > signatures.count('is not signed')

def metadata(paths):
    for i in range(0, len(paths), 200):
        out = subprocess.run(['exiftool', '-fast', '-json', '-struct', *('-' + field for field in FIELDS), '--', *paths[i:i+200]], capture_output=True, text=True).stdout
        yield from json.loads(out or '[]')

def check(entry):
    """Return (repairs {field: new value}, damaged [field])."""
    repairs, damaged = {}, []
    for field in FIELDS:
        value = entry.get(field)
        values = [str(v) for v in value] if isinstance(value, list) else [str(value)] if value is not None else []
        fixed = [unmojibake(v) for v in values]
        if any(DAMAGE.search(v) for v in fixed):
            if field in SCRAPED: damaged.append(field)
        elif fixed != values: repairs[field] = fixed
    return repairs, damaged

def main(args):
    fix = '--fix' in args; unrepaired = False
    for entry in metadata([a for a in args if a != '--fix']):
        path = entry['SourceFile']; repairs, damaged = check(entry)
        for field in damaged: print(f'{path}: {field} is damaged: {entry[field]!r}'); unrepaired = True
        if not repairs: continue
        done = False
        if fix and not is_signed(path):
            settings = [f'-{field}={value}' for field, values in repairs.items() for value in values]
            result = subprocess.run(['exiftool', '-quiet', '-m', '-P', '-overwrite_original', '-charset', 'UTF8', *settings, '--', path], capture_output=True, text=True)
            after = next(metadata([path]), {})
            done = result.returncode == 0 and not check(after)[0]
            if not done: print(f'{path}: exiftool could not repair it: {result.stderr.strip()}')
        unrepaired = unrepaired or not done
        for field, values in repairs.items(): print(f'{path}: {field}: {entry[field]!r} → {values}' + (' (fixed)' if done else ''))
    return 1 if unrepaired else 0

if __name__ == '__main__': sys.exit(main(sys.argv[1:]))
