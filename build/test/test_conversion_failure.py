#!/usr/bin/env python3
"""Test sync.sh's actual MathJax conversion function without running the external converter.
(The LibreOffice previews moved to doc-preview.py: test_doc_preview.py.)

Quiet on success; --verbose prints a summary. Fixtures only use temporary files.
"""
import argparse
import os
from pathlib import Path
import re
import shlex
import stat
import subprocess
import sys
import tempfile


def require(condition, detail):
    if not condition:
        raise AssertionError(detail)


def definition(source, name):
    matches = re.findall(r'^    ' + name + r' ?\(\) \{\n[\s\S]*?^    \}', source, re.MULTILINE)
    require(len(matches) == 1, f'Expected exactly one production {name} definition')
    return matches[0]


def check(root):
    source = (root / 'build/sync.sh').read_text()
    math = definition(source, 'staticCompileMathJax')
    checks = 0
    with tempfile.TemporaryDirectory(prefix='gwern conversion tests ') as temporary:
        here = Path(temporary)
        env = dict(os.environ)
        mjpage = str(Path.home() / 'src/mathjax-node-page/bin/mjpage')
        # Bash permits a function at the exact hardcoded command path; HOME and source stay unchanged.
        math_stub = shlex.quote(mjpage) + r''' () {
 case "$MATH_MODE" in
 success) cat; printf '\n@font-face {x}\n<style type="text/css">.mjx-chtml{x}</style>\n';;
 partial) cat >/dev/null; printf '<html>partial'; return 7;;
 empty) cat >/dev/null;;
 failure) cat >/dev/null; printf 'deliberate renderer failure\n' >&2; return 7;;
 esac
};
'''
        math_command = 'set -e\n' + math_stub + math + '\nstaticCompileMathJax "$@"'
        input_file = here / 'math with spaces.html'
        original = '<html><body>Original <span class="math inline">x</span></body></html>'
        for mode in ('success', 'partial', 'empty', 'failure'):
            input_file.write_text(original); input_file.chmod(0o640)
            result = subprocess.run(['bash','-c',math_command,'test',str(input_file)], cwd=here,
                                    env=dict(env,MATH_MODE=mode),capture_output=True,text=True)
            if mode=='success':
                require(result.returncode==0 and not result.stdout and not result.stderr, result)
                require(original in input_file.read_text() and 'font-display: swap;' in input_file.read_text()
                        and 'id="mathjax-styles"' in input_file.read_text(), input_file.read_text())
                require(stat.S_IMODE(input_file.stat().st_mode)==0o640, 'MathJax changed permissions')
            else:
                require(result.returncode!=0 and result.stderr, result)
                require(input_file.read_text()==original, f'{mode} clobbered original HTML')
            require(not list(here.glob('.mathjax.*')), 'MathJax temporary file leaked')
            checks+=1
        binary=here/'bin'; binary.mkdir()
        for tool in ('sed','chmod','mv'):
            input_file.write_text(original)
            fake=binary/tool; fake.write_text('#!/bin/sh\nprintf "partial"\nprintf "deliberate failure\\n" >&2\nexit 7\n'); fake.chmod(0o755)
            result=subprocess.run(['bash','-c',math_command,'test',str(input_file)],cwd=here,
                                  env=dict(env,MATH_MODE='success',PATH=str(binary)+os.pathsep+env['PATH']),capture_output=True,text=True)
            require(result.returncode!=0 and 'deliberate failure' in result.stderr,result)
            require(input_file.read_text()==original,'Filter/publication failure clobbered HTML')
            require(not list(here.glob('.mathjax.*')), 'MathJax temporary file leaked')
            fake.unlink(); checks+=1
        for inputs in ([],[str(here/'missing.html')],[str(input_file),str(input_file)]):
            result=subprocess.run(['bash','-c',math_command,'test',*inputs],cwd=here,
                                  env=dict(env,MATH_MODE='success'),capture_output=True,text=True)
            require(result.returncode!=0 and result.stderr,result)
            require(input_file.read_text()==original,'Invalid inputs clobbered original')
            require(not list(here.glob('.mathjax.*')), 'MathJax temporary file leaked')
            checks+=1
    return checks


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--root',type=Path,default=Path(__file__).resolve().parents[2])
    parser.add_argument('--verbose',action='store_true')
    args=parser.parse_args()
    try:
        count=check(args.root.resolve())
    except (AssertionError,OSError,subprocess.SubprocessError) as error:
        print(f'Conversion regression failure: {error}',file=sys.stderr)
        return 1
    if args.verbose:print(f'Conversion failure preservation: {count} cases passed.')
    return 0


if __name__=='__main__':
    sys.exit(main())
