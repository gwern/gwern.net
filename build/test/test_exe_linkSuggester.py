"""Test the actual generator and its Emacs reader on competing votes."""
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

with tempfile.TemporaryDirectory() as temp:
    root = Path(temp)
    (root / 'metadata').mkdir()
    examples = (
        ['[Spaced repetition](https://en.wikipedia.org/wiki/Spaced_repetition)'] * 4
        + ['[Quantaplum](/rare)'] * 4 + ['[quantaplum](/common)'] * 20
        + ['[Zorbflux](/one) [zorbflux](/two)'] * 4
        + ['[Dibbleflux](/double "Dibbleflux")'] * 2
        + ['[Gelbflux](/equal "gELBflux")'] * 4 + ['[gelbflux](/other)'] * 2
        + ['[Sigmafluxσ](/upper) [Sigmafluxς](/lower)'] * 4
        + ['[Prismflux](/both "Kaleidoflux")'] * 4)
    path = root / 'page.md'
    target = root / 'rules.el'

    def generate(lines):
        path.write_text('\n\n'.join(lines))
        subprocess.run([str(Path(sys.argv[1]).resolve()), target], input='page.md\n',
                       text=True, cwd=root, check=True, timeout=90)
        return target.read_text()

    rules = generate(examples)
    assert rules == generate(reversed(examples))
    for key, url in [('spaced repetition', '/spaced-repetition'), ('quantaplum', '/common'),
                     ('prismflux', '/both'), ('kaleidoflux', '/both')]:
        assert f'("{key}" "{url}")' in rules.lower(), key
    for key in ['palm', 'zorbflux', 'dibbleflux', 'gelbflux', 'sigmafluxσ', 'sigmafluxς']:
        assert f'("{key}" ' not in rules.lower(), key
    assert 'PaLM' in (root / 'metadata/linkSuggestions-deleted.hs').read_text()
    if shutil.which('emacs'):
        subprocess.run(['emacs', '-Q', '--batch', '-l', target, '--eval', '''
          (let ((case-fold-search t))
            (unless (and (string-match-p "Sigmafluxσ" "Sigmafluxς")
                         (equal (assoc-string "Spaced repetition" markdown-rewrites t)
                                '("spaced repetition" "/spaced-repetition")))
              (error "consumer disagrees with linkSuggester")))'''], check=True, cwd=root)
