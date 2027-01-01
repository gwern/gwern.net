#!/usr/bin/env python3
"""Finish the JSON annotations in _site as sync.sh finishes their HTML versions. CC0.

    annotation_json.py FILE...

sync.sh rewrites the compiled HTML with sed & file-level tools, none of which work on HTML inside a JSON string (a class
attribute there is `class=\\"…\\"`). So decode each file, do the same steps in the same order on its HTML fields, & encode it again:

1. strip the empty self-links of highlighted code blocks (`cleanCodeblockSelflinks`)
2. compile math, by calling sync.sh's own exported `staticCompileMathJax` on a temporary HTML file. The style sheet which that needs
   is put in the field `mathjaxStyles`, as CSS without the <style> element
3. typography (`html_text_typography.py all`)
4. strip the classes which matter only to the build (`cleanClasses`), also from the title link's `class` field

A file is replaced atomically, only if it changed, & running this twice changes nothing. For the fields, see AnnotationJSON.hs.
Exit status: 1 if any file failed (it is left as it was, & named on stderr); the others are still done.
"""
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile

import html_text_typography

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from messages import log_error

HTML_FIELDS = ("title", "author", "tags", "backlinks", "similars", "linkBibliography", "abstract", "fileIncludes")
SELF_LINK = re.compile(r'<a href="#cb[0-9]+-[0-9]+" aria-hidden="true" tabindex="-1"(?:></a>| />)')
MATH = ('<span class="math inline"', '<span class="math display"')
COMPILED = '<span class="mjpage'
STYLE = re.compile(r'<style id="mathjax-styles"[^>]*>(.*?)</style>', re.S)
BUILD_CLASSES = frozenset("archive-not id-not link-annotated-not link-auto link-live-not link-modified-recently-not".split())
CLASS = re.compile(r'( ?)class="([^"]*)"')


def clean_classes(names):
    return " ".join(name for name in names.split(" ") if name not in BUILD_CLASSES)


def clean_class_attributes(html):
    def clean(match):
        if BUILD_CLASSES.isdisjoint(match[2].split(" ")):
            return match[0]
        names = clean_classes(match[2])
        return f'{match[1]}class="{names}"' if names else ""
    return CLASS.sub(clean, html)


def compile_math(fields):
    """Compile all the fields as 1 document, so they share 1 style sheet; return them & that style sheet."""
    # The parser moves anything before the first element out of <body>, hence the dummy.
    document = "<p></p>" + "".join(f"<!--field:{name}-->{html}<!--/field:{name}-->\n" for name, html in fields.items())
    with tempfile.TemporaryDirectory(prefix="annotation-math-") as directory:
        path = Path(directory) / "math.html"
        path.write_text(document, encoding="utf-8")
        subprocess.run(["bash", "-c", 'staticCompileMathJax "$1"', "bash", path], check=True, stdin=subprocess.DEVNULL)
        compiled = path.read_text(encoding="utf-8")
    result = {}
    for name in fields:
        start, end = f"<!--field:{name}-->", f"<!--/field:{name}-->"
        if compiled.count(start) != 1 or compiled.count(end) != 1:
            raise ValueError(f"field {name} was lost in the MathJax output")
        result[name] = compiled.split(start)[1].split(end)[0]
    style = STYLE.search(compiled)
    if not style:
        raise ValueError("no style sheet in the MathJax output")
    return result, style[1]


def finish(annotation):
    annotation = dict(annotation)
    fields = {name: SELF_LINK.sub("", annotation[name]) for name in HTML_FIELDS if name in annotation}
    if any(mark in html for html in fields.values() for mark in MATH) and not any(COMPILED in html for html in fields.values()):
        fields, annotation["mathjaxStyles"] = compile_math(fields)
    for name, html in fields.items():
        annotation[name] = clean_class_attributes(html_text_typography.transform(html, "all"))
    if "class" in annotation:
        annotation["class"] = clean_classes(annotation["class"])
        if not annotation["class"]:
            del annotation["class"]
    return annotation


def encode(annotation):
    """As aeson does: compact, with `<`, `>` & Unicode left literal, so that the files can be searched & rewritten (gwsed)."""
    return json.dumps(annotation, ensure_ascii=False, separators=(",", ":")) + "\n"


def process(path):
    source = path.read_text(encoding="utf-8")
    result = encode(finish(json.loads(source)))
    if result == source:
        return
    fd, temporary = tempfile.mkstemp(dir=path.parent, prefix=".annotation-json.")
    try:
        with open(fd, "w", encoding="utf-8") as handle:
            handle.write(result)
        os.chmod(temporary, path.stat().st_mode & 0o777)
        os.replace(temporary, path)
    except BaseException:
        os.unlink(temporary)
        raise


def main():
    failed = False
    for name in sys.argv[1:]:
        try:
            process(Path(name))
        except (OSError, ValueError, AttributeError, TypeError, subprocess.CalledProcessError) as error:
            log_error('metadata', 'could not process', f"{name}: {error}")
            failed = True
    sys.exit(failed)


if __name__ == "__main__":
    main()
