#!/usr/bin/env python3
# Find, & optionally remove, the junk which ProQuest/UMI adds to theses:
#
# - cover pages: 'INFORMATION TO (ALL) USERS', 'UMI Number: 3366531', or a microfilm order label ('This dissertation has been microfilmed
#   exactly as received'). They usually come *after* the title page, so checking only page 1 misses them.
# - the stamp 'Reproduced with permission of the copyright owner. Further reproduction prohibited without permission.' at the foot of every page.
#   If a scan has no other text, the stamp makes `ocrmypdf --skip-text` skip every page as already done, so the thesis is never searchable.
#   Only such scans are reported. (Where there is a real text layer, the stamp is harmless.) They are OCRed after removing it.
#
# Removing cover pages shifts the `#page=` anchors of later pages, so fix any links to those by hand (`gtx-precommit.py` checks that anchors exist, not that they are right).
# The edit is made to a copy, which replaces the original only if the other pages render identically. Digitally-signed PDFs are never modified.
#
# Usage: pdf-proquest.py [--fix] FILE.pdf…
# Prints 1 line per problem; exits 1 if any are left unrepaired.
import importlib.util, os, re, shutil, subprocess, sys, tempfile

FIRST = 7 # pages to check for cover pages
STAMP = 'Reproduced with permission of the copyright owner. Further reproduction prohibited without permission.'
STAMP_CODE = re.compile(rb'\bBT\s(?:(?!\bET\b).)*?\(' + re.escape(STAMP.encode()).replace(rb'\ ', rb'\s+') + rb'\)\s*Tj\s*ET\b', re.S)
# Matched without whitespace or punctuation, as OCR garbles it ('UMI N um ber', 'INFORMATION TO U SER S'):
NOTICE = re.compile('INFORMATIONTO(ALL)?USERS.*(reproduction|reproduced|microfilm)|(UMI|ProQuest)Number.*(Allrightsreserved|Microform)', re.S)
LABEL = re.compile('UniversityMicrofilms|dissertationhasbeenmicrofilmed', re.I)

def run(*args): return subprocess.run(args, capture_output=True)

def pages(path, *options): # text of each page
    return run('pdftotext', *options, path, '-').stdout.decode(errors='replace').split('\f')[:-1]

def without_stamp(text): return ' '.join(text.split()).replace(STAMP, '')

def is_cover(text):
    text = without_stamp(text); words, squashed = len(text.split()), re.sub(r'[\W_]+', '', text)
    return bool(words < 450 and NOTICE.search(squashed) or words < 120 and LABEL.search(squashed))

def covers(path): return [i for i, page in enumerate(pages(path, '-l', str(FIRST)), 1) if is_cover(page)]

def stamped_scan(path):
    if STAMP not in ' '.join(' '.join(pages(path, '-l', '3')).split()): return False # quick check
    text = pages(path)
    return sum(len(without_stamp(page).split()) for page in text) < 10 * len(text)

def render(path, page, top=0.95): # the bottom of the page is cropped, for the stamp
    image = run('pdftoppm', '-r', '40', '-gray', '-f', str(page), '-l', str(page), path).stdout
    header = re.match(rb'P5\s+(\d+)\s+(\d+)\s+\d+\s', image)
    return header and (header[1], header[2], image[header.end():][:int(header[1]) * int(int(header[2]) * top)])

def unstamp(path, new):
    import pikepdf
    with pikepdf.open(path) as pdf:
        removed = 0
        for page in pdf.pages:
            page.contents_coalesce()
            code, n = STAMP_CODE.subn(b'', page.Contents.read_bytes()); removed += n
            if n: page.Contents = pdf.make_stream(code)
        pdf.save(new)
    return removed

def repair(path):
    """Remove the stamp (& OCR) or cover pages; return (description of what was done, error message)."""
    with tempfile.TemporaryDirectory(prefix='.pdf-proquest-', dir=os.path.dirname(os.path.abspath(path))) as tmp: # same filesystem, so `os.replace` is atomic
        current, done = path, []
        if stamped_scan(path):
            clean, ocred = os.path.join(tmp, 'clean.pdf'), os.path.join(tmp, 'ocr.pdf')
            if not unstamp(path, clean): return done, 'could not find the stamp in the page contents'
            ocr = run('nice', '-n', '19', 'ocrmypdf', '--skip-text', '--output-type', 'pdf', clean, ocred)
            if ocr.returncode: return done, 'ocrmypdf failed: ' + ocr.stderr.decode(errors='replace').strip()[-300:]
            # `ocrmypdf` drops some metadata. (`qpdf` keeps it all; copying it needlessly would split any keyword with a comma in it.)
            run('exiftool', '-quiet', '-m', '-overwrite_original', '-TagsFromFile', path, '-all:all', '--', ocred)
            current = ocred; done.append('removed the stamp & OCRed')
        total = len(pages(current)); junk = covers(current); kept = [i for i in range(1, total + 1) if i not in junk]
        if not kept: return [], 'nothing would be left'
        if junk:
            cut = os.path.join(tmp, 'cut.pdf')
            if run('qpdf', current, '--pages', '.', ','.join(map(str, kept)), '--', cut).returncode not in (0, 3): return [], 'qpdf failed' # 3: only warnings
            current = cut; done.append(f"removed cover page{'s' if len(junk) > 1 else ''} {', '.join(map(str, junk))}")
        if current == path: return [], None
        if len(pages(current)) != len(kept): return [], 'the edit lost pages; left unchanged'
        for i, page in enumerate(kept, 1):
            if (before := render(path, page)) is None or before != render(current, i): return [], f'the edit would change page {page}; left unchanged'
        shutil.copystat(path, current); os.utime(current); os.replace(current, path)
        return done, None

def signed(path):
    spec = importlib.util.spec_from_file_location('checker', os.path.join(os.path.dirname(os.path.abspath(__file__)), 'pdf-metadata-checker.py'))
    checker = importlib.util.module_from_spec(spec); spec.loader.exec_module(checker)
    return checker.is_signed(path)

def main(args):
    fix = '--fix' in args; unrepaired = False
    for path in (a for a in args if a != '--fix'):
        junk, stamp = covers(path), stamped_scan(path)
        if not junk and not stamp: continue
        found = [f"ProQuest/UMI cover page{'s' if len(junk) > 1 else ''} {', '.join(map(str, junk))}"] * bool(junk) + ['a scan whose only text is the ProQuest stamp'] * stamp
        done, error = ([], 'digitally signed') if fix and signed(path) else repair(path) if fix else ([], None)
        print(f"{path}: {'; '.join(found)}" + (f" (fixed: {'; '.join(done)})" if done and not error else f' (could not fix: {error})' if error else ''), flush=True)
        unrepaired = unrepaired or bool(error) or not done
    return 1 if unrepaired else 0

if __name__ == '__main__': sys.exit(main(sys.argv[1:]))
