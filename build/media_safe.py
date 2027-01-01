#!/usr/bin/python3 -I
"""Content validation and guarded media transformations. Use absolute local files only.

JPEG/PNG checks require djpeg, pngcheck and Pillow. fix-xmp shares check_image_stream.
"""
import argparse
import contextlib
import datetime
import fcntl
import hashlib
import json
import os
import re
import shutil
import stat
import struct
import subprocess
import sys
import tempfile
from dataclasses import dataclass
from pathlib import Path

IMAGES = {'.jpg', '.jpeg', '.png', '.gif', '.webp', '.bmp', '.avif'}
VIDEOS = {'.mp4', '.mov', '.mkv', '.webm', '.avi', '.flv', '.wmv', '.mpg', '.mpeg', '.m4v', '.swf'}
MIME = {'image/jpeg':'jpeg', 'image/png':'png', 'image/gif':'gif', 'image/webp':'webp',
        'image/bmp':'bmp', 'image/x-ms-bmp':'bmp', 'image/avif':'avif'}
MOV = {'mov','mp4','m4a','3gp','3g2','mj2'}
CONTAINERS = {'mp4':MOV,'m4v':MOV,'mov':MOV,'webm':{'webm'},'mkv':{'matroska'},
              'avi':{'avi'},'flv':{'flv'},'wmv':{'asf'},'mpg':{'mpeg','mpegvideo'},
              'mpeg':{'mpeg','mpegvideo'},'swf':{'swf'}}
FF = ['ffmpeg','-nostdin','-hide_banner','-v','error','-xerror','-protocol_whitelist','file']
PROBE = ['ffprobe','-v','error','-protocol_whitelist','file']
ERRORS = (ValueError, OSError, EOFError, SyntaxError, struct.error, subprocess.SubprocessError)


def require(ok, detail):
    if not ok:
        raise ValueError(detail)


def identity(path):
    s = path.lstat()
    require(stat.S_ISREG(s.st_mode) and s.st_size, f'empty, symlink or non-regular file {path}')
    return s.st_dev, s.st_ino, s.st_size, s.st_mtime_ns, s.st_ctime_ns


def digest(path):
    with path.open('rb') as f:
        return hashlib.file_digest(f, 'sha256').hexdigest()


def run(argv, *, source=None, video=False):
    with contextlib.ExitStack() as stack:
        stdin = stack.enter_context(source.open('rb')) if source else subprocess.DEVNULL
        result = subprocess.run(argv, stdin=stdin, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                timeout=21600 if video else 600)
    # ImageMagick 6 reports some Photoshop XMP as malformed. Ignore this exact
    # warning only. Never suppress JPEG stream warnings or a nonzero exit.
    messages = result.stderr.decode(errors='replace').strip().splitlines()
    if argv[0] == 'convert':
        messages = [m for m in messages if not re.search(
            r'ParseError missing > @ warning/xml-tree\.c/NewXMLTree/\d+\.$', m)]
    if argv[0] == 'pngcheck' and result.returncode:
        # pngcheck also writes diagnostics to stdout when reading from stdin.
        messages.extend(result.stdout[:450].decode(errors='replace').splitlines())
    if result.returncode or messages:
        raise ValueError(f'{argv[0]} failed ({result.returncode}) ' + ' '.join(messages)[:450])
    return result.stdout


def magick(path, fmt, *args):
    # stdin avoids ImageMagick filename expansion, including brackets and @.
    return run(['convert', fmt+':-', *args], source=path)


@dataclass(frozen=True)
class Raster:
    fmt: str
    width: int
    height: int
    frames: int
    opaque: bool  # strictly: every pixel has full alpha
    alpha: float = 1.0  # lowest alpha of any pixel, 0--1; measured only for stills


# Outside a segment, FF 00 is stuffed data, FF FF is padding and D0-D7
# are restart markers. Never search inside an APP segment (EXIF thumbnails).
_SCAN_MARKER = re.compile(rb'\xff[^\x00\xff\xd0-\xd7]')


def jpeg_boundary(data):
    """After strict decoding, require the first actual EOI at physical EOF."""
    require(data.startswith(b'\xff\xd8'), 'invalid JPEG signature')
    pos = 2
    while pos < len(data):
        require(data[pos] == 255, 'invalid JPEG marker boundary')
        while pos < len(data) and data[pos] == 255:
            pos += 1
        require(pos < len(data), 'truncated JPEG marker')
        code = data[pos]
        pos += 1
        if code == 0xd9:
            require(pos == len(data), f'{len(data)-pos} trailing bytes after JPEG EOI')
            return
        require(code not in (0, 1) and not 0xd0 <= code <= 0xd8, 'unexpected JPEG marker')
        length = int.from_bytes(data[pos:pos+2], 'big')
        require(2 <= length <= len(data)-pos, 'invalid JPEG segment length')
        pos += length
        if code == 0xda:
            marker = _SCAN_MARKER.search(data, pos)
            require(marker is not None, 'missing JPEG end marker')
            pos = marker.start()
    raise ValueError('missing JPEG end marker')


def decoded_frames(path, fmt):
    # Force full pixel decoding. Some ImageMagick versions ignore animation.
    try:
        from PIL import Image
    except ImportError as exc:
        raise ValueError('Pillow is required for full decoding') from exc
    try:
        return load_frames(path, fmt, Image)
    except (Image.DecompressionBombError, IndexError, OverflowError) as exc:
        raise ValueError(f'cannot decode {fmt} frames: {exc}') from exc


def load_frames(path, fmt, Image):
    with Image.open(path) as im:
        require(im.format.lower() == fmt, 'conflicting image signatures')
        im.verify()
    with Image.open(path) as im:
        width, height = im.size
        count = getattr(im, 'n_frames', 1)
        for i in range(count):
            im.seek(i)
            im.load()
    if count == 1 and fmt == 'webp':
        require(b'ANMF' not in path.read_bytes(), 'animation marker present but decoder saw one frame')
    return Raster(fmt, width, height, count, False)


def png_streams(path, frames):
    """Verify zlib end markers too. A decoder can stop at the last row
    without noticing a missing checksum. Bound each inflate call's output.
    pngcheck has already verified the container, chunk lengths and CRCs.
    """
    import zlib
    decoder = None
    count = 0
    animated = False
    with path.open('rb') as src:
        src.seek(8)
        while True:
            size, tag = struct.unpack('>I4s', src.read(8))
            if tag in (b'fcTL', b'IEND') and decoder is not None:
                require(decoder.eof, 'incomplete PNG compressed stream')
                decoder = None
            if tag == b'IEND':
                require(size == 0 and len(src.read(5)) == 4, 'invalid PNG end or trailing bytes')
                break
            if tag == b'acTL':
                animated = True
            if tag not in (b'IDAT', b'fdAT'):
                src.seek(size + 4, os.SEEK_CUR)
                continue
            if tag == b'fdAT':
                require(animated and size >= 4, 'invalid PNG frame data')
                src.seek(4, os.SEEK_CUR)  # APNG sequence number
                size -= 4
            if decoder is None:
                decoder = zlib.decompressobj()
                count += 1
            while size:
                block = src.read(min(65536, size))
                require(block, 'truncated PNG data')
                size -= len(block)
                while block:
                    try:
                        decoder.decompress(block, 1048576)
                    except zlib.error as exc:
                        raise ValueError(f'invalid PNG compressed stream: {exc}') from exc
                    require(not decoder.unused_data, 'extra data inside PNG compressed stream')
                    block = decoder.unconsumed_tail
            src.seek(4, os.SEEK_CUR)
    require(count == frames, 'PNG stream and decoded frame counts differ')
    require(not animated or frames > 1, 'animation marker present but decoder saw one frame')



def check_image_stream(path, fmt):
    """Shared source and output check. Never relax checks during suffix correction."""
    path = Path(path)
    if fmt == 'jpeg':
        # A tolerant decoder may fill in missing data and still return a signature.
        run(['djpeg', '-strict', '-outfile', os.devnull], source=path)
        jpeg_boundary(path.read_bytes())
    elif fmt == 'png':
        # Check chunk order, lengths, CRCs (including IEND) and compressed data.
        # Feed stdin so no filenames are interpreted as switches or patterns.
        with path.open('rb') as stream:
            require(stream.seek(0, os.SEEK_END) >= 20, 'truncated PNG')
            stream.seek(-12, os.SEEK_END)
            require(stream.read() == b'\0\0\0\0IEND\xaeB\x60\x82',
                    'invalid PNG IEND or trailing bytes')
        run(['pngcheck', '-q'], source=path)
        result = decoded_frames(path, fmt)
        png_streams(path, result.frames)
        return result


def image(path, allow_mismatch=False):
    mime = run(['file','-b','--mime-type','--',str(path)]).strip().decode()
    fmt = MIME.get(mime)
    require(fmt, f'unsupported image content {mime}')
    png_frames = check_image_stream(path, fmt)
    ext = path.suffix.lower().lstrip('.')
    if not allow_mismatch:
        require(fmt == ('jpeg' if ext=='jpg' else ext), f'extension disagrees with {mime}')
    if fmt in ('gif', 'png', 'webp'):
        frames = png_frames if fmt == 'png' else decoded_frames(path, fmt)
        if frames.frames > 1:
            return frames
    raw = magick(path,fmt,'-format','%w %h %[opaque]\\n','-write','info:', 'null:').decode().splitlines()
    require(len(raw)==1, 'unexpected image count')
    width,height,opaque = raw[0].split()
    require(int(width)>0 and int(height)>0, 'invalid dimensions')
    if opaque.lower()=='true':
        return Raster(fmt,int(width),int(height),1,True)
    alpha = float(magick(path,fmt,'-alpha','extract','-format','%[fx:minima]','info:'))
    return Raster(fmt,int(width),int(height),1,False,alpha)


def video(path):
    info = json.loads(run([*PROBE,'-show_format','-show_streams','-show_chapters','-of','json',str(path)],video=True))
    tracks = info.get('streams',[])
    require(any(s.get('codec_type')=='video' and not s.get('disposition',{}).get('attached_pic')
                for s in tracks), 'missing video track')
    containers = set(info.get('format',{}).get('format_name','').split(','))
    require(containers & CONTAINERS.get(path.suffix[1:].lower(), set()), 'wrong video container')
    progress = run([*FF,'-err_detect','explode','-i',str(path),'-map','0:v','-map','0:a?',
                    '-progress','pipe:1','-nostats','-f','null','-'],video=True)
    values = re.findall(rb'^frame=(\d+)',progress,re.M)
    require(values and int(values[-1]) and b'progress=end' in progress, 'no decoded video frames')
    return info


def validate(path, allow_mismatch=False):
    before = identity(path)
    ext = path.suffix.lower()
    if ext in IMAGES:
        result = image(path, allow_mismatch)
    else:
        require(ext in VIDEOS, f'unrecognized media extension {ext}')
        result = video(path)
    require(identity(path)==before,'source changed during decode')
    return result


@contextlib.contextmanager
def locked(folder):
    fd = os.open(folder, os.O_RDONLY|os.O_DIRECTORY|os.O_NOFOLLOW)
    try:
        fcntl.flock(fd,fcntl.LOCK_EX)
        yield
    finally:
        os.close(fd)


def sync(folder):
    fd = os.open(folder, os.O_RDONLY|os.O_DIRECTORY)
    try:
        os.fsync(fd)
    finally:
        os.close(fd)


def install(tmp, target, source, before, *, replace=False, remove=False):
    """Temp is on target filesystem. Check inode and decoded output before publishing."""
    identity(tmp)
    shutil.copystat(source, tmp)
    expected = digest(tmp)
    with tmp.open('rb') as f:
        os.fsync(f.fileno())
    with locked(target.parent):
        require(identity(source)==before, 'source changed while processing')
        if replace:
            require(target==source,'replacement requires identical source path')
            os.replace(tmp,target)
        else:
            os.link(tmp,target)
        sync(target.parent)
        require(digest(target)==expected, 'installed digest differs')
        if remove:
            require(target!=source and identity(source)==before, 'source changed, leaving both files')
            source.unlink()
            sync(source.parent)


# Image editors & generators often export stray pixels of alpha 252--254 of 255, which no one can see
# but which make `%[opaque]` false. JPEG conversion ignores them; resizing & cropping remain strict.
MIN_JPEG_ALPHA = 250/255


def jpeg_obstacle(raster):
    """Why this image cannot become a JPEG, or '' if it can."""
    if raster.frames>1:
        return f'animated ({raster.frames} frames)'
    if not raster.opaque and raster.alpha < MIN_JPEG_ALPHA - 1e-4:  # tolerate rounding in the printed minimum
        return f'has transparency (min alpha {int(raster.alpha*100)}%)'
    return ''


def jpeg_candidate(path, raster, tmp):
    obstacle = jpeg_obstacle(raster)
    if obstacle:
        return obstacle
    quality = int(os.environ.get('QUALITY','95'))
    minimum = int(os.environ.get('MIN_JPEG_SAVINGS','10'))
    require(1<=quality<=100 and 0<=minimum<100, 'invalid JPEG quality or savings threshold')
    magick(path,raster.fmt,'-alpha','off','-quality',str(quality),'jpeg:'+str(tmp))
    out = image(tmp)
    require((out.width,out.height,out.frames)==(raster.width,raster.height,1),'JPEG geometry changed')
    if tmp.stat().st_size * 100 > path.stat().st_size * (100-minimum):
        return f'saving below {minimum}%'
    return ''


def harmless_png_chunk(tag, data, has_profile):
    """Is this a metadata chunk which pngcheck rejects, but which can be dropped without changing the image?"""
    if tag == b'tIME' and len(data) == 7:  # eg. year 0, from some image editors
        year, month, day, hour, minute, second = struct.unpack('>H5B', data)
        try:
            datetime.datetime(year, month, day, hour, minute, min(second, 59))  # PNG allows leap seconds
        except ValueError:
            return True
    # WORKAROUND (2027-01-01, pngcheck 3.0.3): it does not know `cICP`, the color space chunk of PNG 3rd edition (2025).
    # Redundant only beside an ICC profile, & not for HDR (transfer functions 16 & 18: PQ & HLG). Expires: when pngcheck accepts it.
    return tag == b'cICP' and len(data) == 4 and has_profile and data[1] not in (16, 18)


def repair_png(path, dry):
    """Drop such chunks in place. Everything else is kept byte for byte, & is still checked strictly.
    Returns the names of the chunks dropped (or, if `dry`, which would be)."""
    before = identity(path)
    data = path.read_bytes()
    if not data.startswith(b'\x89PNG\r\n\x1a\n'):
        return []
    chunks, pos = [], 8
    while pos < len(data):
        if pos + 12 > len(data):
            return []  # malformed: left for the strict check to report
        size, tag = struct.unpack_from('>I4s', data, pos)
        chunks.append((tag, data[pos:pos+12+size]))
        pos += 12 + size
    has_profile = any(tag == b'iCCP' for tag, _ in chunks)
    bad = [harmless_png_chunk(tag, chunk[8:-4], has_profile) for tag, chunk in chunks]
    dropped = [tag.decode() for (tag, _), b in zip(chunks, bad) if b]
    if dropped:
        with tempfile.TemporaryDirectory(prefix='.png-', dir=path.parent) as d:
            tmp = Path(d)/'image.png'
            tmp.write_bytes(data[:8] + b''.join(chunk for (_, chunk), b in zip(chunks, bad) if not b))
            check_image_stream(tmp, 'png')
            if not dry:
                install(tmp, path, path, before, replace=True)
    return dropped


def to_jpeg(path, dry):
    dropped = repair_png(path, dry)
    if dropped and dry:
        return 'repair PNG, dropping ' + ' '.join(dropped)
    before = identity(path)
    r = image(path,True)
    require(r.fmt in ('jpeg','png','webp','gif'),'unsupported conversion')
    target = path.with_suffix('.jpg')
    if target==path:
        require(r.fmt=='jpeg','non-JPEG data named .jpg')
        return 'already JPEG'
    obstacle = jpeg_obstacle(r)
    if obstacle:
        return 'preserved source, '+obstacle
    require(not os.path.lexists(target),f'target exists {target}')
    if r.fmt=='jpeg':
        if not dry:
            with locked(path.parent):
                require(identity(path)==before,'source changed')
                os.link(path,target)
                sync(path.parent)
                path.unlink()
                sync(path.parent)
        return 'rename JPEG without encoding'
    with tempfile.TemporaryDirectory(prefix='.jpg-',dir=path.parent) as d:
        tmp = Path(d)/'image.jpg'
        skip = jpeg_candidate(path,r,tmp)
        if skip:
            return 'preserved source, '+skip
        if not dry:
            install(tmp,target,path,before,remove=True)
    return 'convert to '+str(target)


def resize_or_crop(path, op, dry=False):
    before = identity(path)
    r = image(path)
    if r.frames!=1 or not r.opaque:
        return 'preserved animation or transparency'
    require(r.fmt in ('jpeg','png'), 'expected JPEG or PNG')
    if op=='crop':
        geo = magick(path,r.fmt,'-virtual-pixel','edge','-blur','0x5','-fuzz','1%',
                     '-trim','-format','%wx%h%O','info:').decode()
        match = re.fullmatch(r'(\d+)x(\d+)\+(\d+)\+(\d+)',geo)
        require(match,'ambiguous or empty crop')
        width,height,x,y=map(int,match.groups())
        require(width>0 and height>0 and x+width<=r.width and y+height<=r.height,'invalid crop rectangle')
        if (width,height)==(r.width,r.height):
            return 'unchanged geometry'
        transform = ['-crop',geo,'+repage']
    else:
        mw,mh = int(os.environ.get('MAX_WIDTH',2300)),int(os.environ.get('MAX_HEIGHT',4100))
        require(mw>0 and mh>0,'invalid resize bounds')
        if r.width<=mw and r.height<=mh:
            return 'within bounds'
        transform = ['-resize',f'{mw}x{mh}>']
    if dry:
        return ' '.join(transform)
    with tempfile.TemporaryDirectory(prefix='.geometry-',dir=path.parent) as d:
        tmp = Path(d)/('result'+path.suffix)
        old = digest(path)
        magick(path,r.fmt,*transform,r.fmt+':'+str(tmp))
        out = image(tmp)
        require(out.frames==1 and out.opaque and out.fmt==r.fmt, 'unexpected output type')
        if op=='crop':
            require((out.width,out.height)==(width,height),'crop dimensions changed')
        else:
            scale = min(mw/r.width,mh/r.height)
            require(out.width<=mw and out.height<=mh and abs(out.width-r.width*scale)<=1 and
                    abs(out.height-r.height*scale)<=1,'incorrect resize dimensions')
            if tmp.stat().st_size>=before[2]:
                return 'preserved source, no size saving'
        new = digest(tmp)
        install(tmp,path,path,before,replace=True)
        return (f'{r.width}x{r.height} -> {out.width}x{out.height}, '
                f'{before[2]} -> {path.stat().st_size} bytes, SHA256 {old} -> {new}')


def gif_candidate(src, r, tmp):
    require(r.fmt=='gif' and r.frames>1, 'expected an animated GIF')
    # Retain the existing companion encoding. The original GIF always survives.
    run([*FF,'-n','-i',str(src),'-c:v','libx264','-crf','23','-preset','slower',
         '-pix_fmt','yuv420p','-movflags','+faststart','-an',
         '-vf','scale=trunc(iw/2)*2:trunc(ih/2)*2',str(tmp)],video=True)
    info = video(tmp)
    prior = json.loads(run([*PROBE,'-show_format','-of','json',str(src)]))
    duration = float(prior.get('format',{}).get('duration',0))
    track = info['streams'][0]
    require(track.get('codec_name')=='h264' and track.get('width')==r.width//2*2 and
            track.get('height')==r.height//2*2 and int(track.get('nb_frames',0))>1,
            'GIF companion failed stream checks')
    require(duration>0 and abs(float(info['format']['duration'])-duration)<=0.2,
            'GIF companion duration changed')


def fast(path):
    size = path.stat().st_size
    with path.open('rb') as f:
        while f.tell()+8<=size:
            pos=f.tell()
            length,name=struct.unpack('>I4s', f.read(8))
            if length==1:
                raw=f.read(8)
                require(len(raw)==8,'incomplete atom')
                length=int.from_bytes(raw,'big')
            elif length==0:
                length=size-pos
            require(f.tell()<=pos+length<=size,'invalid atom size')
            if name in (b'moov',b'mdat'):
                return name==b'moov'
            f.seek(pos+length)
    raise ValueError('missing moov and mdat')


def packet_hashes(path):
    # Include per-packet timestamps and payloads. Interleaving can change.
    result={}
    with tempfile.TemporaryFile() as errors:
        args=[*PROBE,'-show_packets','-show_data_hash','sha256','-show_entries',
              'packet=stream_index,pts_time,dts_time,duration_time,size,data_hash',
              '-of','compact=p=0',str(path)]
        with subprocess.Popen(args,stdout=subprocess.PIPE,stderr=errors) as process:
            current = None
            for line in process.stdout:
                if line.startswith(b'stream_index='):
                    current = line.split(b'|',1)[0]
                result.setdefault(current,hashlib.sha256()).update(line)
            code=process.wait()
        require(code==0 and not errors.tell() and result,'packet verification failed')
    return {k:v.digest() for k,v in result.items()}


def remux(path, dry):
    before = identity(path)
    info=video(path)
    if fast(path):
        return 'already fast'
    if dry:
        return 'would move moov before mdat'
    with tempfile.TemporaryDirectory(prefix='.faststart-',dir=path.parent) as d:
        tmp=Path(d)/'result.mp4'
        run([*FF,'-n','-i',str(path),'-map','0','-c','copy','-map_metadata','0',
             '-map_chapters','0','-movflags','+faststart',str(tmp)],video=True)
        after=video(tmp)
        def tracks(record):
            fields=('codec_type','codec_name','width','height','pix_fmt','sample_rate',
                    'channels','sample_aspect_ratio','color_transfer','disposition')
            return [[s.get(k) for k in fields]for s in record['streams']]
        require(fast(tmp) and tracks(info)==tracks(after) and info.get('chapters')==after.get('chapters'),
                'faststart changed the stream layout or chapters')
        require(packet_hashes(path)==packet_hashes(tmp),'packet data or timestamps changed')
        install(tmp,path,path,before,replace=True)
    return 'verified faststart'


def process(path,op,dry):
    path=path.absolute()
    before=identity(path)
    if op=='validate':
        validate(path)
        return 'decoded'
    if op=='jpeg':
        return to_jpeg(path,dry)
    if op in ('resize','crop'):
        return resize_or_crop(path,op,dry)
    if op=='faststart':
        require(path.suffix.lower()=='.mp4', 'expected MP4')
        return remux(path,dry)
    if op=='gif':
        require(path.suffix.lower()=='.gif', 'expected GIF')
        r=image(path)
        require(r.fmt=='gif','expected GIF')
        if r.frames==1:
            return 'static GIF'
        target=path.with_suffix('.mp4')
        require(not os.path.lexists(target),'MP4 already exists')
        if not dry:
            with tempfile.TemporaryDirectory(prefix='.gif-',dir=path.parent) as d:
                tmp=Path(d)/'result.mp4'
                gif_candidate(path,r,tmp)
                install(tmp,target,path,before)
        return 'companion '+str(target)


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('operation',choices=['validate','jpeg','resize','crop','gif','faststart'])
    parser.add_argument('--dry-run',action='store_true')
    parser.add_argument('--verbose',action='store_true')
    parser.add_argument('files',nargs='+',type=Path)
    args=parser.parse_args()
    failed=False
    for path in args.files:
        try:
            msg=process(path,args.operation,args.dry_run)
            if args.dry_run or args.verbose or args.operation not in ('jpeg','resize') or 'SHA256' in msg:
                print(('Preview ' if args.dry_run else '')+f'{path}  {msg}')
        except ERRORS as exc:
            print(f'{path}  {exc}',file=sys.stderr)
            failed=True
    return int(failed)


if __name__=='__main__':
    sys.exit(main())
