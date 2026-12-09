#!/usr/bin/env python3
"""Test sync.sh's actual conversion functions without running either external converter.

Quiet on success; --verbose prints a summary. Fixtures only use temporary files.
"""
import argparse
import json
import os
from pathlib import Path
import re
import shlex
import shutil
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


CONVERTER = r'''import json, os, sys, time
from pathlib import Path
from urllib.parse import urlsplit, unquote
args=sys.argv[1:]
out=Path(args[args.index('--outdir')+1]); source=Path(args[-1]); mode=os.environ['CONVERSION_MODE']
profile=next(a.split('=',1)[1] for a in args if a.startswith('-env:UserInstallation='))
assert Path(unquote(urlsplit(profile).path)).parent == out.parent
assert urlsplit(profile).scheme == 'file' and not urlsplit(profile).netloc
assert not any(c.isspace() for c in profile), profile
with open(os.environ['CONVERSION_LOG'],'a') as log:
    log.write(json.dumps({'out':str(out),'profile':profile,'input':str(source)})+'\n')
if mode=='concurrent':
    marker=Path(os.environ['BARRIER'])/source.suffix[1:]; marker.touch()
    end=time.monotonic()+5
    while len(list(marker.parent.iterdir())) < 2:
        assert time.monotonic()<end, 'concurrency barrier timed out'
        time.sleep(.01)
if mode in ('empty-success','empty-failure'):
    print('converter produced no output')
    sys.exit(0 if mode=='empty-success' else 7)
html=out/(source.stem+'.html')
html.write_text(source.read_text())
if mode.startswith('sidecar'):
    (out/(source.stem+'_html_1.png')).write_bytes(b'new sidecar')
if mode=='partial-failure':
    html.write_text('<html>partial')
    print('converter failed after writing output')
    sys.exit(7)
'''


def check(root):
    source = (root / 'build/sync.sh').read_text()
    math = definition(source, 'staticCompileMathJax')
    office = definition(source, 'convert_file')
    checks = 0
    with tempfile.TemporaryDirectory(prefix='gwern conversion tests ') as temporary:
        here = Path(temporary)
        fixture = here / 'converter.py'
        fixture.write_text(CONVERTER)
        env = dict(os.environ, CONVERTER_FIXTURE=str(fixture), CONVERSION_LOG=str(here/'calls.jsonl'))
        stub = 'timeout () { shift; "$@"; }; libreoffice () { python3 "$CONVERTER_FIXTURE" "$@"; };\n'
        office_command = 'set -e\n' + stub + office + '\nconvert_file "$@"'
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

        def run_office(name, mode, embed='false', extra=None):
            return subprocess.run(['bash','-c',office_command,'test',embed,name],cwd=here,
                                  env=dict(env,CONVERSION_MODE=mode,**(extra or {})),capture_output=True,text=True)

        for mode in ('empty-failure','partial-failure','empty-success','success'):
            name=f'doc/{mode} space/report.docx'; file=here/name; file.parent.mkdir(parents=True);file.write_text('complete '+mode)
            wrong=here/'_site/other/report.html';wrong.parent.mkdir(parents=True,exist_ok=True);wrong.write_text('unrelated complete HTML')
            result=run_office(name,mode,'true'); target=here/('_site/'+name+'.html')
            require(wrong.read_text()=='unrelated complete HTML','Stole unrelated same-stem HTML')
            if mode=='success':
                require(result.returncode==0 and not result.stdout and not result.stderr,result)
                require(target.read_text()==file.read_text(),'Wrong HTML published')
            else:
                require(result.returncode!=0 and result.stderr,result)
                require(not target.exists(),'Published failed/absent conversion')
            require(not list((here/'_site').rglob('.libreoffice.*')),'LibreOffice temporary directory leaked')
            checks+=1

        for collision in ('absent','identical','different'):
            name=f'doc/sidecar-{collision}/report.xls';file=here/name;file.parent.mkdir(parents=True);file.write_text('<img src="report_html_1.png">')
            target=here/('_site/'+name+'.html'); target.parent.mkdir(parents=True)
            sidecar=target.parent/'report_html_1.png'
            if collision!='absent':sidecar.write_bytes(b'new sidecar' if collision=='identical' else b'existing sidecar')
            result=run_office(name,'sidecar-'+collision)
            if collision=='different':
                require(result.returncode!=0 and 'collision' in result.stderr,result)
                require(sidecar.read_bytes()==b'existing sidecar' and not target.exists(),'Sidecar conflict overwrote existing data')
            else:
                require(result.returncode==0 and not result.stdout and not result.stderr,result)
                require(sidecar.read_bytes()==b'new sidecar' and target.read_text()==file.read_text(),'Lost sidecar or changed HTML references')
            require(not list((here/'_site').rglob('.libreoffice.*')),'LibreOffice temporary directory leaked')
            checks+=1

        # Simulate another writer publishing a sidecar between preflight and mv.
        fake=binary/'mv'
        fake.write_text('''#!/usr/bin/env python3
import os, subprocess, sys
from pathlib import Path
if sys.argv[-2].endswith('.png'):
    Path(sys.argv[-1]).write_text(os.environ['RACE_CONTENT'])
sys.exit(subprocess.run([os.environ['REAL_MV'],*sys.argv[1:]]).returncode)
''');fake.chmod(0o755)
        for content in ('new sidecar','other writer'):
            name='doc/race-'+content+'/report.xls';file=here/name;file.parent.mkdir(parents=True);file.write_text('<img src="report_html_1.png">')
            result=run_office(name,'sidecar-race',extra={'PATH':str(binary)+os.pathsep+env['PATH'],
                              'REAL_MV':shutil.which('mv'),'RACE_CONTENT':content})
            target=here/('_site/'+name+'.html');sidecar=target.parent/'report_html_1.png'
            require(sidecar.read_text()==content,'Overwrote concurrently published sidecar')
            if content=='new sidecar':
                require(result.returncode==0 and target.read_text()==file.read_text(),result)
            else:
                require(result.returncode!=0 and 'collision' in result.stderr and not target.exists(),result)
            require(not list((here/'_site').rglob('.libreoffice.*')),'Race temporary directory leaked')
            checks+=1
        fake.unlink()

        # A publication failure cannot advertise success or leave an incomplete final file.
        name='doc/publish-failure/report.docx';file=here/name;file.parent.mkdir(parents=True);file.write_text('complete conversion')
        fake.write_text('#!/bin/sh\nprintf "deliberate mv failure\\n" >&2\nexit 7\n');fake.chmod(0o755)
        result=run_office(name,'success',extra={'PATH':str(binary)+os.pathsep+env['PATH']})
        require(result.returncode!=0 and 'publication failed' in result.stderr,result)
        require(not (here/('_site/'+name+'.html')).exists(),'Published failed move')
        require(not list((here/'_site').rglob('.libreoffice.*')),'Publication temporary directory leaked')
        fake.unlink();checks+=1

        # Existing final output is a cache hit, including when the converter would fail.
        name='doc/cached/report.docx';target=here/('_site/'+name+'.html');target.parent.mkdir(parents=True);target.write_text('cached complete HTML')
        before=(here/'calls.jsonl').read_text();result=run_office(name,'empty-failure')
        require(result.returncode==0 and not result.stdout and not result.stderr,result)
        require(target.read_text()=='cached complete HTML' and (here/'calls.jsonl').read_text()==before,'Cache hit invoked converter or changed output')
        checks+=1

        # Same basename and directory, different input formats: each keeps its own converter result.
        barrier=here/'barrier';barrier.mkdir();jobs=[]
        for extension in ('docx','xlsx'):
            name='doc/concurrent/report.'+extension;file=here/name;file.parent.mkdir(parents=True,exist_ok=True);file.write_text(extension+' output')
            jobs.append((name,subprocess.Popen(['bash','-c',office_command,'test','false',name],cwd=here,
                         env=dict(env,CONVERSION_MODE='concurrent',BARRIER=str(barrier)),stdout=subprocess.PIPE,stderr=subprocess.PIPE,text=True)))
        for name,job in jobs:
            stdout,stderr=job.communicate(timeout=10)
            require(job.returncode==0 and not stdout and not stderr,(name,job.returncode,stdout,stderr))
            require((here/('_site/'+name+'.html')).read_text()==(here/name).read_text(),'Concurrent results crossed')
        calls=[json.loads(line) for line in (here/'calls.jsonl').read_text().splitlines()]
        require(len({c['out'] for c in calls})==len(calls),'Converter output directories reused')
        require(not list((here/'_site').rglob('.libreoffice.*')),'Concurrent temporary directories leaked')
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
