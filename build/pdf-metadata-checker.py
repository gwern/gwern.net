#!/usr/bin/env python3
# Find, & optionally repair, misencoded text in PDF metadata: UTF-8 which was misread as Windows-1252/Latin-1 by whatever made
# the PDF (Title "childrenâ€™s" for "children’s", Creator "EinÃ¶ther" for "Einöther"). `Annotation.PDF` scrapes these fields.
#
# A repair is made only if the *entire* field reinterprets as valid UTF-8, which properly-encoded text essentially never does
# (the same test as `Metadata.Title.fixMojibake`). Other damage (control or replacement characters) is only reported, as it must be fixed by hand.
# Digitally-signed PDFs are never modified.
#
# The edit is made to a copy, which replaces the original only if its text survived. Some PDFs (eg. old JAMA scans) end with an xref section declaring
# a too-small '/Size 1': `exiftool` trusts it, numbers its new object 1, & so silently replaces the real object 1 (often a page's contents), while exiting 0.
# `qpdf --check` warns about such files, & they are first rebuilt with `pdftk`.
#
# With `--missing`, also report PDFs which lack a Title, Author, or publication date (XMP `Date`), or have a junk value there: /style-guide-files#pdfs
#
# Usage: pdf-metadata-checker.py [--fix] [--missing] FILE.pdf…
#        find doc/ -name '*.pdf' -print0 | xargs -0 pdf-metadata-checker.py
# Prints 1 line per problem; exits 1 if any are left unrepaired.
import json, os, re, shutil, subprocess, sys, tempfile

FIELDS = ('Title', 'Author', 'Creator', 'Subject', 'Keywords')
SCRAPED = ('Title', 'Author', 'Creator')
WINDOWS_1252 = {ch: 0x80 + i for i, ch in enumerate('€\0‚ƒ„…†‡ˆ‰Š‹Œ\0Ž\0\0‘’“”•–—˜™š›œ\0žŸ') if ch != '\0'}
DAMAGE = re.compile('[\x00-\x08\x0b\x0c\x0e-\x1f\x7f-\x9f�]|â€|ï¿½')

REQUIRED = {'Title': 'Title', 'Author': 'Author', 'XMP-dc:Date': 'Date'} # `exiftool` argument → JSON key
# Placeholders left by scanners & word processors: 'Untitled', 'NONE', 'Microsoft Word - Document3', 'doi:10.1016/j.cub.2004.11.039', 'bb14x81s.qxd'
JUNK = re.compile(r'\W*|untitled.*|none|unknown|(microsoft (word|powerpoint)|powerpoint presentation)\b.*|(doi:|pii:).*|\S+\.(docx?|dvi|indd|pdf|pptx?|ps|qxd|qxp|rtf|tex|tif)', re.I)

def missing(path):
    """The required fields which are empty or junk; XMP `Date` is the publication date, unlike `CreateDate`, which nearly every PDF has."""
    out = subprocess.run(['exiftool', '-fast', '-json', *('-' + field for field in REQUIRED), '--', path], capture_output=True, text=True).stdout
    entry = (json.loads(out or '[]') or [{}])[0]
    return [key for key in REQUIRED.values() if JUNK.fullmatch(str(entry.get(key, '')).strip())]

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

def run(*args): return subprocess.run(args, capture_output=True)
def structure(path): return run('qpdf', '--check', path).returncode # 0: valid; 3: warnings; 2: errors
def text(path): return run('pdftotext', path, '-').stdout

def write_metadata(path, settings):
    """Apply `exiftool` settings to a PDF, replacing it only if its contents are intact; return an error message, or None."""
    exiftool = lambda *args: run('exiftool', '-quiet', '-m', '-overwrite_original', '-charset', 'UTF8', *args)
    with tempfile.TemporaryDirectory(prefix='.pdf-metadata-', dir=os.path.dirname(os.path.abspath(path))) as tmp: # same filesystem, so `os.replace` is atomic
        new = os.path.join(tmp, 'new.pdf')
        if structure(path) == 0: shutil.copyfile(path, new)
        else:
            rebuilt = run('pdftk', path, 'cat', 'output', new)
            if rebuilt.returncode: return 'damaged PDF, which pdftk could not rebuild: ' + rebuilt.stderr.decode(errors='replace').strip()
            copied = exiftool('-all=', '-TagsFromFile', path, '-all:all', '--', new) # `pdftk cat` drops the metadata, & adds itself as Creator & today as CreateDate
            if copied.returncode: return 'could not copy the metadata to the rebuilt PDF: ' + copied.stderr.decode(errors='replace').strip()
        before = structure(new)
        edited = exiftool(*settings, '--', new)
        if edited.returncode: return 'exiftool failed: ' + edited.stderr.decode(errors='replace').strip()
        if structure(new) != before or text(new) != text(path): return 'the edit would damage the contents; left unchanged'
        shutil.copystat(path, new); os.replace(new, path)

def main(args):
    fix = '--fix' in args; unrepaired = False
    for entry in metadata([a for a in args if a not in ('--fix', '--missing')]):
        path = entry['SourceFile']; repairs, damaged = check(entry)
        if '--missing' in args and (fields := missing(path)): print(f'{path}: no usable {", ".join(fields)}'); unrepaired = True
        for field in damaged: print(f'{path}: {field} is damaged: {entry[field]!r}'); unrepaired = True
        if not repairs: continue
        done = False
        if fix and not is_signed(path):
            settings = [f'-{field}={value}' for field, values in repairs.items() for value in values]
            error = write_metadata(path, settings)
            done = not error and not check(next(metadata([path]), {}))[0]
            if not done: print(f'{path}: could not repair it: {error or "the metadata is still misencoded"}')
        unrepaired = unrepaired or not done
        for field, values in repairs.items(): print(f'{path}: {field}: {entry[field]!r} → {values}' + (' (fixed)' if done else ''))
    return 1 if unrepaired else 0

if __name__ == '__main__': sys.exit(main(sys.argv[1:]))
