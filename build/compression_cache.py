#!/usr/bin/env python3
"""Per-file completion records for compress{JPG,PNG,GIF,Video,PDF}. CC0.

Check after preflight. Only COMPRESS_NEW=1 (new uploads, extracted assets,
posters or manual ingestion) may add embedded metadata. Ordinary scans only
read it. PDF uses a disposable user xattr. COMPRESS_RETRY=1 ignores hits.

check FILE prints "hit", an identity token for a later write, or nothing.
record FILE TOKEN marks a retained original only if it is still the input.
output FILE TOKEN marks a private, validated replacement before mv.
A cache failure must never prevent the normal compression decision.
"""
import hashlib
import json
import os
from pathlib import Path
import shutil
import stat
import struct
import subprocess
import sys
import tempfile
import zlib

CONFIG = Path(__file__).with_name("gwern-compression.config")
XATTR = "user.gwern.compressPDF"
XMP = "XMP-gwern:CompressionCheck"
PNG = b"GwernCompressionCheck\0"
GIF = b"\x21\xff\x0bGWERNCOM001\x20"  # GIF89a Application Extension, one 32-byte sub-block
PNG_END = bytes.fromhex("0000000049454e44ae426082")
# Bump the relevant version when changing an encoder or acceptance policy.
VERSIONS = {".jpg": "jpg1", ".png": "png1", ".mp4": "mp4-1", ".pdf": "pdf1"}
VIDEO_OPTIONS = ("CRF", "AUDIO_BITRATE", "SIZE_REDUCTION_THRESHOLD", "MIN_SSIM",
                 "MAX_DURATION_DRIFT", "COMPRESS_VIDEO_LOCAL")


def require(condition):
    if not condition:
        raise ValueError("ineligible for compression metadata")


def identity(path):
    s = path.lstat()
    require(stat.S_ISREG(s.st_mode) and s.st_size)
    return f"{s.st_dev}:{s.st_ino}:{s.st_size}:{s.st_mtime_ns}:{s.st_ctime_ns}"


def run(*args, stdin=None):
    result = subprocess.run(args, stdin=stdin or subprocess.DEVNULL, capture_output=True,
                            check=True, timeout=180)
    require(not result.stderr)
    return result.stdout


def digest(data):
    return hashlib.sha256(data).digest()


def pdf(path, token=None):
    # Bind even edits preserving the old size and mtime. Use the same descriptor
    # for hashing and setting the xattr so a rename cannot tag a different file.
    with path.open("rb") as src:
        if token is None:
            old = os.getxattr(src.fileno(), XATTR)
        fingerprint = VERSIONS[".pdf"].encode() + b":" + hashlib.file_digest(src, "sha256").hexdigest().encode()
        if token is None:
            return old == fingerprint
        require(identity(path) == token and os.path.samestat(os.fstat(src.fileno()), path.lstat()))
        os.setxattr(src.fileno(), XATTR, fingerprint)


def png_parts(data):
    # Keep the tEXt chunk immediately after IHDR. Hash everything else, including
    # the palette and transparency (ImageDataHash alone does not cover them).
    require(data.startswith(b"\x89PNG\r\n\x1a\n\0\0\0\rIHDR") and data.endswith(PNG_END))
    if not data.startswith(b"tEXt" + PNG, 37):
        return data, b""
    n = int.from_bytes(data[33:37], "big")
    require(len(PNG) < n <= 256)
    chunk = data[37:41+n]
    require(zlib.crc32(chunk) == int.from_bytes(data[41+n:45+n], "big"))
    return data[:33] + data[45+n:], chunk[4+len(PNG):]


def png_value(data, trial):
    # Gwtar also tries converting PNG to JPEG, independently of compressPNG.
    kind = VERSIONS[".png"] + ("+jpeg1" if trial else "")
    return kind.encode() + b":" + digest(data).hex().encode()


def gif_parts(data):
    require(data[:6] in (b"GIF87a", b"GIF89a") and data.endswith(b";"))
    n = len(GIF) + 32 + 2
    if data[-n:].startswith(GIF) and data.endswith(b"\0;"):
        return data[:-n] + b";", data[-34:-2]
    return data, b""


def jpeg_info(path):
    # JPEG cache hits are common in large batches. Read the standard APP1 XMP
    # packet directly instead of starting a second ExifTool after GPS preflight.
    # Include coding tables as well as scans. A caption edit can preserve a hit.
    from xml.etree import ElementTree
    data = path.read_bytes()
    require(data.startswith(b"\xff\xd8") and data.endswith(b"\xff\xd9"))
    header = b"http://ns.adobe.com/xap/1.0/\0"
    prop = "{https://gwern.net/ns/1.0/}CompressionCheck"
    pos = 2
    values = []
    while pos + 4 <= len(data) and data[pos:pos+1] == b"\xff" and (224 <= data[pos+1] <= 239 or data[pos+1] == 254):
        length = int.from_bytes(data[pos+2:pos+4], "big")
        end = pos + 2 + length
        require(length >= 2 and end < len(data))
        # Don't insert metadata into JUMBF (including signed C2PA) or multi-picture files.
        require(data[pos+1] != 235 and not data.startswith(b"MPF\0", pos+4))
        if data[pos+1] == 225 and data.startswith(header, pos+4):
            packet = data[pos+4+len(header):end]
            if b"CompressionCheck" in packet:
                require(b"<!DOCTYPE" not in packet)
                try:
                    xmp = ElementTree.fromstring(packet)
                except ElementTree.ParseError as error:
                    raise ValueError("invalid XMP") from error
                values.extend(node.attrib[prop] for node in xmp.iter() if prop in node.attrib)
                values.extend(node.text for node in xmp.iter(prop))
        pos = end
    require(len(values) <= 1)
    return (values or [""])[0], VERSIONS[".jpg"] + ":" + digest(memoryview(data)[pos:]).hex()


def inspect_xmp(path):
    # Stock ExifTool must accept the file without the writer configuration.
    row, = json.loads(run("exiftool", "-config", "", "-j", "-G1", "-s", "-validate",
                          "-warning", "-error", "-FileType", "-api", "ImageHashType=SHA256",
                          "-ImageDataHash", "-"+XMP, "-MPFVersion", "-MotionPhoto",
                          "-JUMBF:all", "-ImageWidth", "-ImageHeight", "-Orientation", path))
    require(row.pop("ExifTool:Validate", "") == "OK" and "ExifTool:Warning" not in row
            and "ExifTool:Error" not in row and len(row.get("File:ImageDataHash", "")) == 64)
    require(row.get("File:FileType") == {".jpg": "JPEG", ".mp4": "MP4"}[path.suffix.lower()])
    require(not any(k.startswith(("JUMBF:", "MPF:")) or k.endswith(":MotionPhoto") for k in row))
    row.pop("SourceFile", None)
    marker = row.pop(XMP, "")
    if path.suffix.lower() == ".mp4":
        # Include stream properties such as rotation, frame rate and HDR signalling.
        row["streams"] = json.loads(run("ffprobe", "-v", "warning", "-show_streams",
                                        "-show_chapters", "-of", "json", path))
        row["options"] = [os.getenv(name, "") for name in VIDEO_OPTIONS]
    value = digest(json.dumps(row, sort_keys=True).encode()).hex()
    return marker, VERSIONS[path.suffix.lower()] + ":" + value


def matches(path, conversion=False):
    if path.suffix.lower() == ".pdf":
        return pdf(path)
    if path.suffix.lower() == ".gif":
        with path.open("rb") as src:
            src.seek(-len(GIF)-34, os.SEEK_END)
            if src.read(len(GIF)) != GIF:
                return False
        data, old = gif_parts(path.read_bytes())
        return bool(old) and old == digest(data)
    if path.suffix.lower() == ".png":
        with path.open("rb") as src:
            if not src.read(80).startswith(b"tEXt" + PNG, 37):
                return False
        data, old = png_parts(path.read_bytes())
        return bool(old) and (old == png_value(data, True) or
                              (not conversion and old == png_value(data, False)))
    if path.suffix.lower() == ".jpg":
        marker, expected = jpeg_info(path)
    else:
        marker, expected = inspect_xmp(path)
    return marker == expected


def write_candidate(path, tmp):
    if path.suffix.lower() == ".png":
        data, _ = png_parts(path.read_bytes())
        require(PNG not in data and b"caBX" not in data)
        value = png_value(data, os.getenv("COMPRESS_PNG_TRIAL") == "1")
        chunk = b"tEXt" + PNG + value
        block = struct.pack(">I", len(chunk)-4) + chunk + struct.pack(">I", zlib.crc32(chunk))
        tmp.write_bytes(data[:33] + block + data[33:])
        with tmp.open("rb") as src:
            run("pngcheck", "-q", stdin=src)
    elif path.suffix.lower() == ".gif":
        data, _ = gif_parts(path.read_bytes())
        require(GIF not in data and b"C2PA" not in data)
        data = b"GIF89a" + data[6:]  # Application Extensions require 89a
        tmp.write_bytes(data[:-1] + GIF + digest(data) + b"\0;")
        run("gifsicle", "--info", tmp)
    else:
        # ImageDataHash must match before and after the metadata edit.
        _, media = inspect_xmp(path)
        value = jpeg_info(path)[1] if path.suffix.lower() == ".jpg" else media
        run("exiftool", "-config", CONFIG, "-api", "Compact=AllSpace,Shorthand",
            "-"+XMP+"="+value, "-o", tmp, path)
        require(inspect_xmp(tmp) == (value, media))
        if path.suffix.lower() == ".jpg":
            require(jpeg_info(tmp) == (value, value))
        return
    require(matches(tmp))
    require(run("exiftool", "-config", "", "-s3", "-validate", "-warning", "-error", tmp).strip() == b"OK")


def record(path, token):
    require(identity(path) == token)
    if path.suffix.lower() == ".pdf":
        pdf(path, token)
        return
    s = path.lstat()
    require(os.getenv("COMPRESS_NEW") == "1" and s.st_nlink == 1 and s.st_uid == os.geteuid()
            and os.access(path, os.W_OK) and not s.st_mode & (stat.S_ISUID | stat.S_ISGID))
    with tempfile.TemporaryDirectory(dir=path.parent, prefix=".compression-") as folder:
        tmp = Path(folder) / ("marked" + path.suffix.lower())
        write_candidate(path, tmp)
        require(tmp.stat().st_size <= s.st_size + 4096)
        if tmp.stat().st_gid != s.st_gid:
            os.chown(tmp, -1, s.st_gid)
        shutil.copystat(path, tmp)
        require(identity(path) == token)
        os.replace(tmp, path)


ERRORS = (OSError, ValueError, TypeError, AttributeError, LookupError, subprocess.SubprocessError)


def check(path, action="check"):
    """'hit', an identity token for a later `record`/`output`, or ''. (For importers: the compress* tools.)"""
    before = identity(path)
    if os.getenv("COMPRESS_RETRY") != "1":
        try:
            if matches(path, action == "conversion") and identity(path) == before:
                return "hit"
        except (OSError, ValueError, AttributeError, LookupError, subprocess.SubprocessError):
            pass
    if action == "check" and (os.getenv("COMPRESS_NEW") == "1" or path.suffix.lower() == ".pdf"):
        return before
    return ""


def main(action, filename, token=""):
    path = Path(filename).absolute()
    require(path.suffix.lower() in (*VERSIONS, ".gif"))
    if action in ("check", "conversion"):
        result = check(path, action)
        if result:
            print(result)
    elif action == "upgrade" and path.suffix.lower() == ".png":
        before = identity(path)
        if matches(path) and not matches(path, conversion=True):
            record(path, before)
    elif action in ("record", "output") and token:
        record(path, token if action == "record" else identity(path))


def quietly(action, filename, token=""):
    """`main` for importers, returning what it would print. Unsupported xattrs, dirty inputs, missing dependencies or
    failed checks leave the original alone, and a later invocation can safely try again: a cache failure must never
    prevent the normal compression decision."""
    path = Path(filename).absolute()
    try:
        if action in ("check", "conversion"):
            require(path.suffix.lower() in (*VERSIONS, ".gif"))
            return check(path, action)
        main(action, filename, token)
    except ERRORS:
        if os.getenv("COMPRESS_DEBUG") == "1":
            raise
    return ""


if __name__ == "__main__":
    try:
        main(*sys.argv[1:])
    except ERRORS:
        if os.getenv("COMPRESS_DEBUG") == "1":
            raise
