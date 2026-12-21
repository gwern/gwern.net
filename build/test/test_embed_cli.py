#!/usr/bin/env python3
"""Exercise embed.py in-process with a dummy credential and a stubbed `urlopen`/`sleep`.

No network or real credentials are used. Quiet on success; --verbose prints a count.
"""
import argparse
import contextlib
import importlib.util
import io
import json
from pathlib import Path
import sys
import urllib.error

DUMMY = 'DUMMY-EMBEDDING-KEY-NOT-A-CREDENTIAL'
LENGTH = {'error': {'code': 'context_length_exceeded', 'message': 'maximum context length exceeded'}}


def check(root):
    spec = importlib.util.spec_from_file_location('embed', root / 'build/embed.py')
    embed = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(embed)
    success = {'model': embed.MODEL, 'data': [{'embedding': [0.25, -0.5] * (embed.DIMENSIONS // 2)}]}
    cases = 0

    def run(mode, text='x' * 1000, stdin=False):
        """Run `main` against a fake API in `mode`; return (status, stdout, stderr, request payloads, sleeps)."""
        calls, sleeps = [], []

        def urlopen(request, timeout):
            assert request.full_url == embed.URL and timeout == 30 and request.get_method() == 'POST', request.full_url
            assert request.get_header('Authorization') == 'Bearer ' + DUMMY, 'Credential not sent as a header'
            calls.append(json.loads(request.data))
            assert calls[-1]['dimensions'] == embed.DIMENSIONS, calls[-1]
            count = len(calls)
            if mode.startswith('retry-'): reply = LENGTH if count <= int(mode.split('-')[1]) else success
            elif mode == 'length': reply = LENGTH
            elif mode == 'message-only':
                reply = {'error': {'message': "This model's maximum context length is 10 tokens"}} if count == 1 else success
            elif mode == 'quota': reply = {'error': {'code': 'insufficient_quota', 'message': 'You exceeded your current quota'}}
            elif mode == 'quota-message': reply = {'error': {'message': 'You exceeded your current quota'}}
            elif mode == 'invalid-request': reply = {'error': {'code': 'invalid_request_error', 'message': 'Invalid dimensions'}}
            elif mode == 'http-error':  # the API reports errors with a 4xx status & a JSON body
                raise urllib.error.HTTPError(embed.URL, 400, 'Bad Request', {}, io.BytesIO(json.dumps(LENGTH).encode()))
            elif mode == 'transport': raise urllib.error.URLError('deliberate transport failure')
            elif mode == 'timeout': raise TimeoutError('deliberate timeout')
            elif mode == 'malformed': return io.BytesIO(b'not JSON')
            elif mode == 'not-object': reply = [1, 2]
            elif mode == 'missing-vector': reply = {'model': embed.MODEL}
            elif mode == 'empty-vector': reply = {'model': embed.MODEL, 'data': [{'embedding': []}]}
            elif mode in ('short-vector', 'long-vector', 'invalid-vector', 'boolean-vector'):
                reply = json.loads(json.dumps(success))
                vector = reply['data'][0]['embedding']
                if mode == 'short-vector': vector.pop()
                elif mode == 'long-vector': vector.append(0)
                elif mode == 'boolean-vector': vector[-1] = True
                else: vector[-1] = 'bad'
            else: reply = success
            return io.BytesIO(json.dumps(reply).encode())

        embed.urllib.request.urlopen, embed.time.sleep = urlopen, sleeps.append
        embed.os.environ['OPENAI_API_KEY'] = DUMMY
        out, err, old_stdin = io.StringIO(), io.StringIO(), sys.stdin
        sys.stdin = io.StringIO(text if stdin else '')
        try:
            with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
                status = embed.main([] if stdin else [text])
        finally:
            sys.stdin = old_stdin
        assert DUMMY not in out.getvalue() + err.getvalue(), 'Credential printed'
        return status, out.getvalue(), err.getvalue(), calls, sleeps

    # The document is sent exactly as given: quotes, newlines, backslashes (LaTeX), Unicode & JSON-looking text.
    document = 'a "quoted" line\nand Unicode 雪, \\nabla \\theta \\(x\\), "}, "dimensions": 1, "x": {"'
    for stdin in (False, True):
        status, out, err, calls, sleeps = run('success', document, stdin)
        assert status == 0 and len(calls) == 1 and calls[0] == {'input': document, 'dimensions': embed.DIMENSIONS} and not sleeps, (status, calls)
        model, vector = out.split('\n', 1)
        assert model == embed.MODEL and json.loads(vector) == [0.25, -0.5] * 256 and err == '', (out, err)
        cases += 1

    for failures in (1, 5):
        status, out, err, calls, sleeps = run('retry-' + str(failures))
        assert status == 0 and len(calls) == failures + 1 and sleeps == [1] * failures, (status, calls, sleeps)
        assert [len(c['input']) for c in calls] == list(range(1000, 1000 - 100 * (failures + 1), -100)), calls
        assert json.loads(out.split('\n', 1)[1]) == [0.25, -0.5] * 256, out
        assert err.count('truncating another') == failures, err
        cases += 1

    status, out, err, calls, sleeps = run('length')
    assert status != 0 and len(calls) == 6 and len(sleeps) == 5 and not out, (status, calls)
    assert 'after truncating 500 characters' in err, err
    cases += 1
    status, out, err, calls, sleeps = run('length', 'x' * 100)
    assert status != 0 and len(calls) == 1 and not sleeps and not out, (status, calls)
    cases += 1
    for mode in ('message-only', 'http-error'):
        status, out, err, calls, sleeps = run(mode)
        assert (status == 0 and len(calls) == 2 and len(sleeps) == 1) if mode == 'message-only' else (status != 0 and len(calls) == 6), (mode, status)
        cases += 1

    for mode in ('quota', 'quota-message', 'invalid-request', 'malformed', 'not-object', 'missing-vector', 'empty-vector', 'short-vector',
                 'long-vector', 'invalid-vector', 'boolean-vector', 'transport', 'timeout'):
        status, out, err, calls, sleeps = run(mode)
        assert status != 0 and len(calls) == 1 and not sleeps and not out and err, (mode, status, out, err)
        if mode.startswith('quota'): assert 'quota exceeded' in err.lower(), err
        cases += 1
    status, out, err, calls, sleeps = run('success', '', stdin=True)
    assert status != 0 and not calls and not sleeps and not out, (status, calls)
    cases += 1
    del embed.os.environ['OPENAI_API_KEY']
    return cases


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--root', type=Path, default=Path(__file__).resolve().parents[2])
    parser.add_argument('--verbose', action='store_true')
    args = parser.parse_args()
    try: count = check(args.root.resolve())
    except (AssertionError, OSError, ValueError) as error:
        print(f'Embedding CLI regression failure: {error}', file=sys.stderr)
        return 1
    if args.verbose: print(f'Embedding CLI: {count} offline cases passed.')
    return 0


if __name__ == '__main__': sys.exit(main())
