#!/usr/bin/env python3
"""video-poster.py: make sure every video has its 2 filmstrip 'poster' preview images
Author: Gwern Branwen
Date: 2024-02-16 (as a loop in `sync.sh`; the large poster 2026-01-07; one Python program since 2026-12-20)
License: CC-0

    $ cd ~/wiki/ && video-poster.py [JOBS]   # JOBS videos at a time (default: 14)

For every '*.mp4'/'*.webm'/'*.avi' under the current directory which lacks them, write next to it:

1. `$VIDEO-poster.jpg`: a 3×3 filmstrip at the video's own dimensions.

   Problem: embedded videos (eg. <https://gwern.net/lorem-multimedia#video>) all look like generic small black
   rectangles. The user has no idea what one is until they click to begin downloading the (possibly huge) video file.
   This also causes layout shift as the `<video>` element expands to the proper size of the video. We would like the
   user to see, on load, a preview of the video displayed as a still image. Even if uninformative, this solves the
   layout shift problem.

   Solution: the `poster="foo.jpg"` attribute of the HTML `<video>` element. Its value is the URL of an image file, to
   be shown as a preview (and used for layout sizing of the video element) prior to the user clicking to download &
   play the video.

   Original approach: extract a single frame (eg. frame 5). Problem: a single frame is often uninformative: it might
   be black, a transition, or otherwise unrepresentative. Videos are temporally extended but a single thumbnail
   discards the entire temporal dimension.

   Improved approach: a 3×3 filmstrip grid sampling 9 frames evenly across the video's duration. This restores
   temporal information to the thumbnail: the user can see the video's progression at a glance. The output dimensions
   match the original video's (each cell is 1⁄3 size, tiled 3×3 = original). A 2px black grid separates the cells
   for visual clarity. Very short videos (≤0.5s) fall back to the first frame, since there is insufficient temporal
   content to sample meaningfully.

   Note: because posters can be large (eg. /face loads >1MB of posters), and because `<img>` lazy-loading does not
   apply to posters (due to poorly-conceived standards <https://github.com/whatwg/html/issues/6636> which
   short-sightedly implemented `poster=` as a hack without thinking about how this is reinventing `<img>` badly), we
   do not actually use `poster=` per se. We instead store it in a data attribute, `data-video-poster`, and
   hand-implement lazy-loading with IntersectionObservers.

2. `$VIDEO-poster-large.jpg`: a 5×5 filmstrip under a line of metadata, shown on hover.

   Problem: the 3×3 poster provides a preview and fixes layout shift, but on hover users may want more detail before
   committing to all the time watching & downloading a (potentially large) video file.

   Solution: a larger 5×5 filmstrip (25 frames vs 9) with the video file's metadata as a text overlay. It is loaded
   on hover via JS, giving users better temporal coverage (25 samples vs 9), larger thumbnails for detail visibility
   (350px cells vs original⁄3), and a metadata bar: filepath, duration, sound, dimensions, file size, codec, bitrate,
   and frame-rate if high (≥48; standard frame-rates are omitted as unremarkable).

   Unlike the regular poster, the large poster need not match the video's dimensions (no layout shift concern on
   hover), so it is a fixed ~1,750px wide for comfortable viewing. Very short videos (≤1s) fall back to a single
   enlarged frame.

   TODO: turn into regular annotations and use video LLMs to transcribe & summarize video content using full
   Gwern.net context. As a medium-term hack, the frontend JS special-cases knowledge of '$VIDEO-poster-large.jpg',
   but the right thing long-term would be to make videos annotated (ie. `.video-annotated` etc) and then on hover
   simply pop up the annotation, which happens to transclude a filmstrip, as well as everything else like
   ffmpeg-sourced metadata, summary, transcription of audio etc.

Videos under 'doc/www/' (local archives of other websites) are skipped: nothing sets a poster on them, so they would
just waste space. A poster which exists is never regenerated: delete it to have it redone.

Each poster is built in a private temporary directory and renamed into place whole, so the readers running alongside
(the thumbnailer, Hakyll's image-dimension lookup, rsync) never see a partial JPG, and a failure leaves no file behind
(an empty or truncated poster would exist & so never be retried). It is then compressed in place as a new image
(`compressJPG --new`); if that fails the uncompressed poster stays, & the failure is reported.

Exit status: 0 if every video now has both posters, compressed; 1 if any step failed for any video (each failure is
reported, & does not stop the other videos); 2 on a usage error.

Requires: ffmpeg/ffprobe, ImageMagick (`convert`) with the font 'IBM-Plex-Mono-Bold', `compressJPG`.
"""
import concurrent.futures
import json
import os
import re
import subprocess
import sys
import tempfile
import threading
from fractions import Fraction
from pathlib import Path

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from messages import log_error

BUILD = Path(__file__).resolve().parent
SQUARE = "scale=iw*sar:ih,setsar=1"  # non-square pixels (anamorphic video) → the shape it is displayed at
CELL_WIDTH = 350                     # 5×5 grid ≈ 1,750px wide
CODECS = {"h264": "H.264", "avc1": "H.264", "hevc": "H.265", "h265": "H.265", "vp8": "VP8", "vp9": "VP9", "av1": "AV1"}


class Failure(Exception):
    """The poster could not be made; nothing was written."""


def green(message):
    print(f"\033[32m{message}\033[0m", flush=True)


def run(*argv):
    """Run a tool & return its stdout; raise `Failure` (with the end of its stderr) if it is missing or fails."""
    argv = [str(a) for a in argv]
    try:
        result = subprocess.run(argv, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    except FileNotFoundError as error:
        raise Failure(f"required command not found: {argv[0]}") from error
    if result.returncode:
        raise Failure(f"{argv[0]} failed (exit {result.returncode}): {result.stderr.decode(errors='replace').strip()[-500:]}")
    return result.stdout


def probe(video):
    """The fields of `ffprobe`'s report which the posters use; a field the file lacks is '' (or `None`: duration)."""
    try:
        report = json.loads(run("ffprobe", "-v", "error", "-show_format", "-show_streams", "-of", "json", video))
    except ValueError as error:
        raise Failure(f"ffprobe reported no JSON: {error}") from error
    streams, container = report.get("streams", []), report.get("format", {})
    picture = next((stream for stream in streams if stream.get("codec_type") == "video"), {})
    duration = str(container.get("duration", ""))
    return {"duration": Fraction(duration) if re.fullmatch(r"[0-9]+(\.[0-9]+)?", duration) else None,
            "width": picture.get("width", ""), "height": picture.get("height", ""),
            "codec": picture.get("codec_name", ""), "bitrate": str(container.get("bit_rate", "")),
            "rate": picture.get("r_frame_rate", ""),
            "sound": any(stream.get("codec_type") == "audio" for stream in streams)}


def sampling(frames, duration):
    """An `fps=` filter sampling `frames` evenly over the video (truncated to 6 decimals), or '' if it is too short."""
    micro = int(Fraction(frames * 10**6) / duration) if duration else 0
    return f"fps={micro // 10**6}.{micro % 10**6:06d}," if micro else ""


def frame(video, filters, image):
    run("ffmpeg", "-y", "-i", video, "-vf", filters, "-frames:v", "1", image)
    if not image.is_file() or not image.stat().st_size:
        raise Failure("ffmpeg wrote no image")


def small(video, info, image):
    """The 3×3 filmstrip (10 samples, of which the first 9 fill the grid), or the first frame of a ≤0.5s video."""
    duration = info["duration"]
    rate = sampling(10, duration) if duration and duration > Fraction(1, 2) else ""
    frame(video, f"{rate}{SQUARE},scale=iw/3:ih/3,tile=3x3:nb_frames=9:padding=2:color=black" if rate
          else f"select=eq(n\\,0),{SQUARE}", image)


def file_size(size):
    # NOTE: whole units, of the size truncated to 1 decimal & then rounded half-to-even (1.49GB → '1GB', 1.5GB → '2GB',
    # 2.5GB → '2GB'): the rounding of the original `printf '%.0f' "$(bc <<< "scale=1; …")"`, kept so captions agree.
    for unit, name in ((1 << 30, "GB"), (1 << 20, "MB")):
        if size >= unit:
            return f"{size * 10 // unit / 10:.0f}{name}"
    return f"{size // 1024}KB"


def frame_rate(rate):
    """Whole frames per second of an ffprobe rational ('60000/1001' → 59); 0 if unknown ('0/0')."""
    try:
        numerator, denominator = (int(part) for part in rate.split("/"))
    except ValueError:
        return 0
    return numerator // denominator if denominator > 0 else 0


def caption(video, info, size):
    """The metadata line: '/doc/x.mp4  |  1:05  |  sound  |  1280×720  |  12MB  |  H.264  |  1.5Mbps  |  60fps'."""
    path = "/" + video.removeprefix("./")
    if len(path) > 80:
        path = "..." + path[-77:]
    length = "?"
    if info["duration"] is not None:
        seconds = int(info["duration"])
        length = f"{seconds // 60}:{seconds % 60:02d}" if seconds >= 60 else f"{seconds}s"
    fields = [path, length, "sound" if info["sound"] else "no sound", f"{info['width']}×{info['height']}",
              file_size(size), CODECS.get(info["codec"], info["codec"])]
    if info["bitrate"].isdigit():
        fields.append(f"{int(info['bitrate']) // 100_000 / 10:.1f}Mbps")
    if frame_rate(info["rate"]) >= 48:
        fields.append(f"{frame_rate(info['rate'])}fps")
    return "  |  ".join(fields)


def large(video, info, image):
    """The 5×5 filmstrip (26 samples, of which the first 25 fill the grid), or the first frame of a ≤1s video,
    enlarged to the same size; with the metadata line in a 60px black bar on top."""
    width, height = info["width"], info["height"]
    cell = CELL_WIDTH * height // width if width and height and width > 0 and height > 0 else 197  # default: 16:9
    duration = info["duration"]
    rate = sampling(26, duration) if duration and duration > 1 else ""
    strip = image.with_name("strip.jpg")
    frame(video, f"{rate}{SQUARE},scale={CELL_WIDTH}:{cell},tile=5x5:nb_frames=25:padding=3:color=black" if rate
          else f"select=eq(n\\,0),{SQUARE},scale={CELL_WIDTH * 5}:{cell * 5}", strip)
    # ImageMagick expands '%' escapes ('%f', '%w'…) & backslash sequences in the text: neutralize any in the filename.
    text = caption(video, info, os.stat(video).st_size).replace("\\", "\\\\").replace("%", "%%")
    run("convert", strip, "-gravity", "North", "-background", "#000000", "-splice", "0x60",
        "-font", "IBM-Plex-Mono-Bold", "-pointsize", "24", "-fill", "white", "-annotate", "+0+13", text, image)
    if not image.is_file() or not image.stat().st_size:
        raise Failure("convert wrote no image")


def publish(image, poster):
    """Move the finished image into place atomically (the temporary directory may be on another filesystem)."""
    temporary = Path(f"{poster.parent}/.{os.getpid()}-{threading.get_native_id()}.poster-tmp")
    try:
        with temporary.open("xb") as output:
            output.write(image.read_bytes())
            output.flush()
            os.fsync(output.fileno())
        os.replace(temporary, poster)
    except OSError as error:
        raise Failure(f"could not write {poster}: {error}") from error
    finally:
        temporary.unlink(missing_ok=True)


def compress(poster):
    """Compress a new poster in place; a failure leaves it as it is."""
    result = subprocess.run([str(BUILD / "compressJPG"), "--new", str(poster)], stdin=subprocess.DEVNULL,
                            stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    report = result.stdout.decode(errors="replace").strip()
    if result.returncode:
        raise Failure(f"compressJPG failed (exit {result.returncode}); the poster is left uncompressed: {report[-500:]}")
    if report:
        print(report, flush=True)


KINDS = (("-poster.jpg", small, "filmstrip poster"), ("-poster-large.jpg", large, "large filmstrip poster"))


def posters(video):
    """Make whichever posters `video` lacks, reporting any failure. Returns an exit status."""
    missing = [(Path(video + suffix), make, name) for suffix, make, name in KINDS if not os.path.isfile(video + suffix)]
    if not missing:
        return 0
    try:
        info = probe(video)
    except Failure as failure:
        log_error('media', "could not generate filmstrip posters", str(video), failure)
        return 1
    status = 0
    for poster, make, name in missing:
        green(f"Generating {name} for {video}…")
        try:
            with tempfile.TemporaryDirectory(prefix="video-poster-") as folder:
                image = Path(folder) / "poster.jpg"
                make(video, info, image)
                publish(image, poster)
            compress(poster)
        except Exception as error:  # whatever went wrong with this poster, the others are still to be done
            log_error('media', f"could not {'compress' if poster.is_file() else 'generate'} {name}", str(video), error)
            status = 1
    return status


def videos():
    """Every video file under the current directory, as './…' paths, outside any 'doc/www/'."""
    found = []
    for folder, folders, names in os.walk("."):
        folders[:] = [name for name in folders if "doc/www/" not in f"{folder}/{name}/"]
        found += [path for path in (f"{folder}/{name}" for name in names if name.endswith((".mp4", ".webm", ".avi")))
                  if os.path.isfile(path) and not os.path.islink(path)]
    return sorted(found)


def main(arguments):
    if len(arguments) > 1 or not all(argument.isdigit() and int(argument) for argument in arguments):
        print("Usage: video-poster.py [JOBS]", file=sys.stderr)
        return 2
    with concurrent.futures.ThreadPoolExecutor(max_workers=int(arguments[0]) if arguments else 14) as pool:
        return max(pool.map(posters, videos()), default=0)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
