#!/usr/bin/env python3
"""Quiet CLI regression: external image queries are part of the GTX key; a network-path reference ('//host/…') is no key."""
import pathlib
import subprocess
import tempfile

ROOT = pathlib.Path(__file__).resolve().parents[2]


def entry(url, note):
    return '\n'.join(['---', url, 'Original title', 'Original_Author', '1999',
                      '2000-01-02', '[("note","' + note + '")]', 'first/tag',
                      '<p>Keep this abstract byte-for-byte.</p>', ''])


def check(executable, batch):
    with tempfile.TemporaryDirectory() as directory:
        root = pathlib.Path(directory)
        metadata = root / 'metadata'
        metadata.mkdir()
        key = 'https://example.org/image.png?width=100'
        original = entry(key, 'selected') + entry('https://example.org/image.png?width=200', 'other')
        for name in ['me', 'full', 'half', 'auto']:
            (metadata / (name + '.gtx')).write_text(original if name == 'half' else '')
        if batch:
            edits = root / 'edits.tsv'
            edits.write_text(key + '#zoom\tinvert\ttrue\n')
            arguments = ['--batch', str(edits)]
        else:
            arguments = ['invert=true', key + '#zoom']
        command = [str(executable), '--root', str(root), *arguments]
        result = subprocess.run(command, capture_output=True, text=True)
        assert result.returncode == 0, result.stderr
        expected = original.replace('[("note","selected")]', '[("note","selected"),("invert","True")]')
        paths = sorted(metadata.glob('*.gtx'))
        assert (metadata / 'half.gtx').read_text() == expected, 'CLI edited a different image key or changed unrelated content'
        assert all(not p.read_bytes() for p in paths if p.name != 'half.gtx')
        snapshot = {p.name: (p.read_bytes(), p.stat().st_mtime_ns) for p in paths}
        again = subprocess.run(command, capture_output=True, text=True)
        assert again.returncode == 0, again.stderr
        assert snapshot == {p.name: (p.read_bytes(), p.stat().st_mtime_ns) for p in paths}, 'Repeated edit was not idempotent'
        if not batch:
            rejected = subprocess.run([str(executable), '--root', str(root), 'invert=true', '//example.org/image.png?width=100'],
                                      capture_output=True, text=True)
            assert rejected.returncode != 0, 'A network-path reference was accepted as a GTX key'
            assert snapshot == {p.name: (p.read_bytes(), p.stat().st_mtime_ns) for p in paths}, 'A rejected edit changed a database'


def main():
    with tempfile.TemporaryDirectory() as directory:
        output = pathlib.Path(directory)
        executable = output / 'changeMetadata'
        command = ['ghc', '-v0', '-Wall', '-Werror', '-i' + str(ROOT / 'build'),
                   '-outputdir', str(output), '-main-is', 'Command.ChangeMetadata',
                   str(ROOT / 'build/app/Command/ChangeMetadata.hs'),
                   '-o', str(executable)]
        subprocess.run(command, check=True)
        check(executable, batch=False)
        check(executable, batch=True)


if __name__ == '__main__':
    main()
