#!/usr/bin/env python3
# -*- coding: utf-8 -*-

# media-metadata.py: embed title/author/date metadata in an audio or video file, losslessly
# Author: Gwern Branwen
# Date: 2026-12-16
# License: CC-0
#
# Usage: $ media-metadata.py [--title TITLE] [--author AUTHORS] [--date YYYY[-MM[-DD]]] [--dry-run] FILE...
#        $ media-metadata.py --batch edits.tsv    # headerless TSV: FILE<TAB>TITLE<TAB>AUTHOR<TAB>DATE
#
# The audio/video equivalent of `exiftool -Title=… -Author=… -XMP-dc:Date=…` on a PDF (</style-guide-files#pdfs>): the embedded
# metadata is what `Annotation.Video` (</static/build/Annotation/Video.hs>) reads to create the file's annotation, so it should
# be kept in sync with the annotation & follow the same rules (HTML titles, canonical author names, publication date at the
# precision known).
#
# No single tool can write all of the container formats, so this dispatches on the extension:
#
# - MP4/M4A/MOV: `exiftool` (iTunes-style `ItemList` atoms + XMP Dublin Core)
# - MP3: `mid3v2` (ID3v2.4 `TIT2`/`TPE1`/`TDRC`; the lossy fixed-width Latin-1 ID3v1 tag is dropped)
# - WebM/MKV: `mkvextract`+`mkvpropedit` (segment title + global `TITLE`/`ARTIST`/`DATE_RELEASED` tags; other tags are kept)
# - everything else (AVI, WAV…): an `ffmpeg -codec copy` remux
#
# A field which is not given is left alone; a field given as the empty string is deleted.
# The file is edited as a temporary copy, which only replaces the original if every audio/video/subtitle stream still hashes
# identically (ie. only the container metadata changed, and nothing was re-encoded or dropped).

import argparse
import os
import re
import shutil
import subprocess
import sys
import tempfile
import xml.etree.ElementTree as ET

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from messages import log_error

DATE = re.compile(r'^[0-9]{4}(-[0-9]{2}(-[0-9]{2})?)?$')

def run(args, **kwargs):
    return subprocess.run(args, check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, **kwargs)

def stream_hash(path):
    """MD5 of each stream's packets: unchanged by a metadata-only edit."""
    out = run(['ffmpeg', '-nostdin', '-v', 'error', '-i', path, '-map', '0', '-c', 'copy', '-f', 'streamhash', '-hash', 'md5', '-']).stdout.decode()
    # attached pictures (cover art) are a 'video' stream to ffmpeg, and are legitimately rewritten by some taggers; they are still listed, so a dropped cover is caught.
    return sorted(out.split())

def edit_mp4(path, title, author, date):
    args = ['exiftool', '-quiet', '-overwrite_original']
    if title is not None:
        args += ['-ItemList:Title=' + title, '-XMP-dc:Title=' + title]
    if author is not None:
        # 1 list item per author in XMP `dc:creator`; `ItemList:Author` is cleared so that it cannot disagree with `Artist`
        args += ['-ItemList:Artist=' + author, '-ItemList:Author=', '-XMP-dc:Creator=']
        args += ['-XMP-dc:Creator=' + a for a in author.split(', ') if a]
    if date is not None:
        # '#' = write the raw value: exiftool otherwise rejects partial dates like '1997-05' for the `©day` atom
        args += ['-XMP-dc:Date=' + date, '-ItemList:ContentCreateDate#=' + date]
    run(args + [path])

def edit_mp3(path, title, author, date):
    args = ['mid3v2', '--delete-v1']
    for frame, value in (('TIT2', title), ('TPE1', author), ('TDRC', date)):
        if value is None:
            continue
        if value == '':
            run(['mid3v2', '--delete-frames=' + frame, path])
        else:
            args += ['--' + frame, value]
    if date is not None: # obsolete ID3v2.3 date frames, which would otherwise shadow or contradict `TDRC`
        run(['mid3v2', '--delete-frames=TYER,TDAT,TIME,TORY,TDOR', path])
    run(args + [path])

def edit_matroska(path, title, author, date):
    with tempfile.TemporaryDirectory() as tmp:
        xml = os.path.join(tmp, 'tags.xml')
        run(['mkvextract', path, 'tags', xml])
        if os.path.exists(xml) and os.path.getsize(xml) > 0:
            tree = ET.parse(xml)
            root = tree.getroot()
        else:
            root = ET.Element('Tags')
            tree = ET.ElementTree(root)
        # the global tag = a <Tag> whose <Targets> names no track/edition/chapter/attachment
        def is_global(tag):
            targets = tag.find('Targets')
            return targets is None or not any(child.tag.endswith('UID') for child in targets)
        global_tag = next((t for t in root.findall('Tag') if is_global(t)), None)
        if global_tag is None:
            global_tag = ET.SubElement(root, 'Tag')
            ET.SubElement(global_tag, 'Targets')
        # DATE/DATE_RECORDED are removed when a date is set, so that there is exactly 1 date to read back
        for names, value in ((('TITLE',), title), (('ARTIST',), author), (('DATE_RELEASED', 'DATE', 'DATE_RECORDED'), date)):
            if value is None:
                continue
            for simple in list(global_tag.findall('Simple')):
                if (simple.findtext('Name') or '').upper() in names:
                    global_tag.remove(simple)
            if value != '':
                simple = ET.SubElement(global_tag, 'Simple')
                ET.SubElement(simple, 'Name').text = names[0]
                ET.SubElement(simple, 'String').text = value
        tree.write(xml, encoding='utf-8', xml_declaration=True)
        args = ['mkvpropedit', '--quiet', path, '--tags', 'all:' + xml]
        if title is not None:
            args += ['--edit', 'info'] + (['--set', 'title=' + title] if title != '' else ['--delete', 'title'])
        run(args)

def edit_ffmpeg(path, title, author, date):
    out = path + '.remux' + os.path.splitext(path)[1]
    args = ['ffmpeg', '-nostdin', '-v', 'error', '-y', '-i', path, '-map', '0', '-c', 'copy', '-map_metadata', '0']
    for key, value in (('title', title), ('artist', author), ('date', date)):
        if value is not None:
            args += ['-metadata', key + '=' + value]
    run(args + [out])
    os.replace(out, path)

EDITORS = {'.mp4': edit_mp4, '.m4a': edit_mp4, '.m4v': edit_mp4, '.mov': edit_mp4,
           '.mp3': edit_mp3,
           '.webm': edit_matroska, '.mkv': edit_matroska, '.mka': edit_matroska}

def edit(path, title, author, date, dry_run=False):
    if not os.path.isfile(path):
        raise ValueError('not a file: ' + path)
    if date and not DATE.match(date):
        raise ValueError(f'date must be YYYY[-MM[-DD]], not {date!r}: {path}')
    for name, value in (('title', title), ('author', author)):
        if value is not None and (value != value.strip() or '\n' in value or '\t' in value):
            raise ValueError(f'{name} has stray whitespace: {value!r}: {path}')
    if title is None and author is None and date is None:
        return False
    if dry_run:
        print(f'{path}\t{title!r}\t{author!r}\t{date!r}')
        return False
    extension = os.path.splitext(path)[1].lower()
    before = stream_hash(path)
    # work on a sibling copy (same filesystem, so the final replace is atomic), keeping the real extension so tools recognize it
    fd, tmp = tempfile.mkstemp(prefix='.media-metadata-', suffix=extension, dir=os.path.dirname(os.path.abspath(path)))
    os.close(fd)
    try:
        shutil.copy2(path, tmp)
        EDITORS.get(extension, edit_ffmpeg)(tmp, title, author, date)
        after = stream_hash(tmp)
        if before != after:
            raise RuntimeError(f'stream hashes changed, refusing to replace {path}:\n  before: {before}\n  after:  {after}')
        shutil.copymode(path, tmp)
        os.replace(tmp, path)
    finally:
        for leftover in (tmp, tmp + '.remux' + extension):
            if os.path.exists(leftover):
                os.remove(leftover)
    return True

def main():
    parser = argparse.ArgumentParser(description='Losslessly embed title/author/date metadata in audio/video files.')
    parser.add_argument('--title')
    parser.add_argument('--author')
    parser.add_argument('--date')
    parser.add_argument('--batch', help="headerless TSV of FILE<TAB>TITLE<TAB>AUTHOR<TAB>DATE ('-' = stdin); every field of a row is set, an empty one being deleted")
    parser.add_argument('--dry-run', action='store_true')
    parser.add_argument('files', nargs='*')
    args = parser.parse_args()

    jobs = [(f, args.title, args.author, args.date) for f in args.files]
    if args.batch:
        handle = sys.stdin if args.batch == '-' else open(args.batch, encoding='utf-8')
        for n, line in enumerate(handle, 1):
            line = line.rstrip('\n')
            if not line or line.startswith('#'):
                continue
            fields = line.split('\t')
            if len(fields) != 4:
                sys.exit(f'{args.batch}:{n}: expected 4 tab-separated fields, got {len(fields)}')
            jobs.append(tuple(fields))
    if not jobs:
        parser.error('no files given')

    failures = 0
    for path, title, author, date in jobs:
        try:
            if edit(path, title, author, date, args.dry_run):
                print('tagged: ' + path)
        except (ValueError, RuntimeError, subprocess.CalledProcessError) as error:
            failures += 1
            detail = error.stderr.decode(errors='replace').strip() if isinstance(error, subprocess.CalledProcessError) and error.stderr else ''
            log_error('media', 'could not tag', path, f'{error} {detail}')
    sys.exit(1 if failures else 0)

if __name__ == '__main__':
    main()
