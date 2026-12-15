#!/usr/bin/env python3
"""Exercise embed.sh using only a dummy credential and local curl/sleep stubs.

No network or real credentials are used. Quiet on success; --verbose prints a count.
"""
import argparse
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


CURL = r'''#!/usr/bin/env python3
import json, os, sys
from pathlib import Path
args=sys.argv[1:]
assert args[args.index('--header',args.index('--header')+1)+1]=='Authorization: Bearer '+os.environ['OPENAI_API_KEY']
payload=json.loads(args[args.index('--data')+1])
assert payload['dimensions']==512
log=Path(os.environ['EMBED_LOG'])
count=len(log.read_text().splitlines())+1 if log.exists() else 1
with log.open('a') as f:f.write(json.dumps(payload)+'\n')
mode=os.environ['EMBED_MODE']
length={'error':{'code':'context_length_exceeded','message':'maximum context length exceeded'}}
success={'model':'text-embedding-3-large','data':[{'embedding':[0.25,-0.5]*256}]}
if mode.startswith('retry-'):
    response=length if count<=int(mode.split('-')[1]) else success
elif mode=='length':response=length
elif mode=='message-only':
    response={'error':{'message':'This model\'s maximum context length is 10 tokens'}} if count==1 else success
elif mode=='quota':response={'error':{'code':'insufficient_quota','message':'You exceeded your current quota'}}
elif mode=='quota-message':response={'error':{'message':'You exceeded your current quota'}}
elif mode=='invalid-request':response={'error':{'code':'invalid_request_error','message':'Invalid dimensions'}}
elif mode=='transport':
    print('deliberate transport failure',file=sys.stderr);sys.exit(28)
elif mode=='malformed':print('not JSON');sys.exit(0)
elif mode=='missing-vector':response={'model':'text-embedding-3-large'}
elif mode=='empty-vector':response={'model':'text-embedding-3-large','data':[{'embedding':[]}]}
elif mode in ('short-vector','long-vector','invalid-vector'):
    response=success
    vector=response['data'][0]['embedding']
    if mode=='short-vector':vector.pop()
    elif mode=='long-vector':vector.append(0)
    else:vector[-1]='bad'
else:response=success
print(json.dumps(response))
'''


def check(root):
    script=root/'build/embed.sh'
    cases=0
    with tempfile.TemporaryDirectory(prefix='gwern-embedding-regression-') as temporary:
        here=Path(temporary);binary=here/'bin';binary.mkdir()
        (binary/'curl').write_text(CURL);(binary/'curl').chmod(0o755)
        (binary/'sleep').write_text('#!/bin/sh\nprintf "sleep\\n" >> "$EMBED_SLEEP_LOG"\n')
        (binary/'sleep').chmod(0o755)
        dummy='DUMMY-EMBEDDING-KEY-NOT-A-CREDENTIAL'
        env=dict(os.environ,OPENAI_API_KEY=dummy,PATH=str(binary)+os.pathsep+os.environ['PATH'],
                 EMBED_LOG=str(here/'calls.jsonl'),EMBED_SLEEP_LOG=str(here/'sleeps.txt'),LC_ALL='C.UTF-8')

        def run(mode,text='x'*1000,stdin=False,trace=False):
            for name in ('calls.jsonl','sleeps.txt'):
                (here/name).unlink(missing_ok=True)
            args=['bash']+(['-x'] if trace else [])+[str(script)]+([] if stdin else [text])
            result=subprocess.run(args,input=text if stdin else '',env=dict(env,EMBED_MODE=mode),
                                  capture_output=True,text=True,timeout=10)
            calls=[json.loads(line) for line in (here/'calls.jsonl').read_text().splitlines()] if (here/'calls.jsonl').exists() else []
            sleeps=(here/'sleeps.txt').read_text().splitlines() if (here/'sleeps.txt').exists() else []
            assert dummy not in result.stdout+result.stderr and 'Authorization:' not in result.stderr, 'Credential traced'
            return result,calls,sleeps

        # Match oaAPIEmbed's existing pre-escaped argv contract, including Unicode.
        doc='a "quoted" line\nand Unicode 雪'
        escaped=doc.replace('\n','\\n').replace('"','\\"')
        for stdin,trace in ((False,False),(True,False),(False,True)):
            result,calls,sleeps=run('success',escaped,stdin,trace)
            assert result.returncode==0 and len(calls)==1 and calls[0]['input']==doc and not sleeps, result
            model,vector=result.stdout.split('\n',1)
            assert model=='text-embedding-3-large' and json.loads(vector)==[0.25,-0.5]*256,result
            if not trace:assert result.stderr=='',result
            cases+=1

        for failures in (1,5):
            result,calls,sleeps=run('retry-'+str(failures))
            assert result.returncode==0 and len(calls)==failures+1 and len(sleeps)==failures,result
            assert [len(c['input']) for c in calls]==list(range(1000,1000-100*(failures+1),-100)),calls
            assert json.loads(result.stdout.split('\n',1)[1])==[0.25,-0.5]*256,result
            assert result.stderr.count('truncating another')==failures,result
            cases+=1

        result,calls,sleeps=run('length')
        assert result.returncode!=0 and len(calls)==6 and len(sleeps)==5 and not result.stdout,result
        assert 'after truncating 500 characters' in result.stderr,result
        cases+=1
        result,calls,sleeps=run('length','x'*100)
        assert result.returncode!=0 and len(calls)==1 and not sleeps and not result.stdout,result
        cases+=1
        result,calls,sleeps=run('message-only')
        assert result.returncode==0 and len(calls)==2 and len(sleeps)==1,result
        cases+=1

        for mode in ('quota','quota-message','invalid-request','malformed','missing-vector','empty-vector','short-vector','long-vector','invalid-vector','transport'):
            result,calls,sleeps=run(mode)
            assert result.returncode!=0 and len(calls)==1 and not sleeps and not result.stdout and result.stderr,result
            if mode=='transport':assert result.returncode==28,result
            if mode.startswith('quota'):assert 'quota exceeded' in result.stderr.lower(),result
            cases+=1
        result,calls,sleeps=run('success','',stdin=True)
        assert result.returncode!=0 and not calls and not sleeps and not result.stdout,result
        cases+=1
    return cases


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--root',type=Path,default=Path(__file__).resolve().parents[2])
    parser.add_argument('--verbose',action='store_true')
    args=parser.parse_args()
    try:count=check(args.root.resolve())
    except (AssertionError,OSError,subprocess.SubprocessError,ValueError) as error:
        print(f'Embedding CLI regression failure: {error}',file=sys.stderr)
        return 1
    if args.verbose:print(f'Embedding CLI: {count} offline cases passed.')
    return 0


if __name__=='__main__':sys.exit(main())
