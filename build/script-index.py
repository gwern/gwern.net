#!/usr/bin/env python3
"""script-index.py: list the scripts of a directory, with their 1-line descriptions, in a table in its README.

Usage: script-index.py [--check] DIRECTORY README     (default: this directory & its README.md)

The table replaces whatever is between the lines `<!-- script-index -->` & `<!-- /script-index -->` of the README.
`--check` writes nothing, & exits 1 if the table is out of date or a script has no description.

A description is the first sentence of the file's leading comment or docstring, without the script's name.
So that an index can be trusted to be complete, a script without one is an error: fix its header, or, if the file
is not ours to edit, add it to `DESCRIPTIONS`.

Author: Claude & Gwern Branwen
Date: 2026-12-31
License: CC-0
"""
import os
import re
import sys
from pathlib import Path

START, END = '<!-- script-index -->', '<!-- /script-index -->'
EXTENSIONS = ('.py', '.sh', '.php', '.js', '.R')
WIDTH = 220  # characters
# Said Achmiz's asset pipeline, run by `pre-commit.hook.php`, whose files have no descriptive header
DESCRIPTIONS = {
    'build_asset_versions.php': 'Asset pipeline: write the table of asset versions.',
    'build_body_includes.php': 'Asset pipeline: write the versioned includes of `<body>`.',
    'build_font_css.php': 'Asset pipeline: write the font CSS.',
    'build_functions.php': 'Asset pipeline: shared functions.',
    'build_head_includes.php': 'Asset pipeline: write the versioned includes of `<head>`.',
    'build_icon_sprite_file.php': 'Asset pipeline: combine the SVG icons into the sprite file.',
    'build_inlined_images.php': 'Asset pipeline: write the CSS variables which hold inlined images.',
    'build_mode_css.php': 'Asset pipeline: write the light & dark mode CSS.',
    'build_paths.php': 'Asset pipeline: shared paths.',
    'build_standalone_includes.php': 'Asset pipeline: write the includes of standalone pages.',
    'build_unified_assets.php': 'Asset pipeline: concatenate the CSS & JS into unified files.',
    'build_variables.php': 'Asset pipeline: shared variables.',
    'build_versioned_font_css.php': 'Asset pipeline: write the versioned font CSS.',
    'color-scheme-convert.php': 'Convert the colors of a CSS file to another color scheme (eg. for dark mode).',
    'gwtar.js': 'The JavaScript loader of the Gwtar single-file HTML archive format.',
    'pre-commit.hook.php': 'The Git pre-commit hook: rebuild the generated assets whose sources are staged.',
    'stringReplace': 'Replace a fixed string in files, in place: `stringReplace OLD NEW FILE…` (compiled Haskell; see `gwsed` for the whole site).',
    'svg_squeeze.php': 'Reduce the numeric precision of SVG files, to shrink them.',
    'svg_strip_background.php': 'Remove the background of SVG files.',
    'version_asset_links.php': 'Asset pipeline: add versions to the asset links in generated files.',
}
SKIP = re.compile(r'(#!|<\?php|set -|import |from .* import|shellcheck |(Author|Authors|Date|When|License|Revised|Copyright)\b|-\*-|.*coding[:=])')


def description(path):
    """The first sentence of the leading comment, or None."""
    if path.name in DESCRIPTIONS:
        return DESCRIPTIONS[path.name]
    data = path.read_bytes()[:6000]
    if b'\0' in data:
        return None  # compiled
    prose, block = [], ''  # `block`: the end of the docstring or `/*` comment which we are in
    for line in data.decode(errors='replace').splitlines():
        line = line.strip()
        opening = re.match(r'(r?"""|/\*+)', line)
        comment = block or opening or line.startswith(('#', '//'))
        if opening and not block:
            block = '*/' if line.startswith('/') else '"""'
            line = line[opening.end():]
        closes = bool(block) and block in line
        text = '' if line.startswith('#!') else re.sub(r'^(#+|//+|\*+/?)\s*', '', line.split(block)[0] if closes else line).strip()
        if prose and (not comment or not text or SKIP.match(text) or re.match(r'usage\b|- ', text, re.IGNORECASE)):
            break
        if comment and text and text != path.name and not SKIP.match(text):
            if re.match(r'usage\b', text, re.IGNORECASE):
                break
            prose.append(text)
        if closes:
            if prose:
                break
            block = ''
    text = ' '.join(prose)
    text = re.sub(r'^`?' + re.escape(path.name) + r'`?\s*[:-]?\s*', '', text)
    text = re.sub(r'^`?' + re.escape(path.stem) + r'`?:\s*', '', text)
    text = re.sub(r'\bUsage\b.*', '', text)
    sentence = re.match(r'(.*?[a-z0-9)`”"\]][.;])(\s|$)', re.sub(r'\b(eg|ie|vs|etc|cf)\.', r'\1․', text))
    text = (sentence[1] if sentence else text).replace('․', '.')
    text = re.sub(r'(\s+CC0)?[\s.;:]+$', '', text)
    if len(text) > WIDTH:
        text = text[:WIDTH].rsplit(' ', 1)[0] + '…'
    return text[:1].upper() + text[1:] if len(text) >= 12 else None


def scripts(directory):
    """The scripts of a directory; a symlink is listed only if it leads out of it."""
    for path in sorted(Path(directory).iterdir(), key=lambda path: path.name.lower()):
        if path.is_file() and not path.name.startswith('.') and (os.access(path, os.X_OK) or path.suffix in EXTENSIONS) \
           and path.suffix not in ('.hs', '.jar') and not (path.is_symlink() and path.resolve().parent == path.parent.resolve()):
            yield path


def table(directory):
    rows, missing = ['| Script | What it does |', '|---|---|'], []
    for path in scripts(directory):
        text = description(path)
        if text is None:
            missing.append(path.name)
        rows.append(f'| `{path.name}` | {(text or "").replace("|", chr(92) + "|")} |')
    return '\n'.join(rows), missing


def main(arguments):
    check = '--check' in arguments
    arguments = [argument for argument in arguments if argument != '--check']
    if len(arguments) not in (0, 2):
        sys.exit(__doc__.split('\n')[2])
    directory, readme = arguments or (Path(__file__).resolve().parent, Path(__file__).resolve().parent / 'README.md')
    text = Path(readme).read_text()
    if text.count(START) != 1 or text.count(END) != 1:
        sys.exit(f'script-index.py: {readme} needs exactly 1 `{START}` & 1 `{END}`')
    rows, missing = table(directory)
    before, rest = text.split(START)
    updated = f'{before}{START}\n{rows}\n{END}{rest.split(END)[1]}'
    for name in missing:
        print(f'{directory}/{name}: no description in its header', file=sys.stderr)
    if check and updated != text:
        print(f'{readme}: the table of scripts is out of date: run script-index.py', file=sys.stderr)
    elif updated != text:
        Path(readme).write_text(updated)
    return 1 if missing or (check and updated != text) else 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
