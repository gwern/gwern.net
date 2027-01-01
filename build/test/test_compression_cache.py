#!/usr/bin/env python3
"""Exercise the real marker writers on disposable media. No archive access. CC0."""
from pathlib import Path
import base64
import hashlib
import importlib.util
import io
import json
import os
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile

import pikepdf
from PIL import Image, ImageChops, ImageDraw

BUILD = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(BUILD))
import compression_cache as cache


def test_compression_cache():
    with tempfile.TemporaryDirectory(prefix="compression tests ") as temp:
        here = Path(temp)
        tools = here / "bin"
        tools.mkdir()
        env = dict(PATH=str(tools) + os.pathsep + os.environ["PATH"], HOME=temp,
                   TMPDIR=temp, SHELL="/bin/bash", COMPRESS_DEBUG="1")

        def stub(name, body):
            path = tools / name
            path.write_text("#!/bin/bash\nset -eu\n" + body + "\n")
            path.chmod(0o700)

        def run(*args, status=0, **options):
            p = subprocess.run(args, cwd=temp, env=dict(env, **options),
                               stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=90)
            assert p.returncode == status and b"Traceback" not in p.stderr, (args, p)
            return p.stdout

        def calls(name):
            p = here / name
            return len(p.read_text().splitlines()) if p.exists() else 0

        new = {"COMPRESS_NEW": "1"}
        # Real format validation, cheap deterministic stand-ins for the optimizers.
        stub("pngnq", '''echo attempt >> png.log
cp -- "$3" "${3%.png}-nq8.png"
[[ ! -f broken ]]''')
        stub("optipng", "exit 0")
        stub("jpegtran", 'echo attempt >> jpg.log; cp -- "$7" "$6"')
        stub("mogrify", "exit 0")
        img = Image.new("RGB", (32, 32), "orange")
        png = here / "new image.png"
        img.save(png)
        original = png.read_bytes()
        # Ordinary scans, failed commands (even with a partial output) and
        # invalid batches must never cause a marker-only edit.
        run(BUILD/"compressPNG", png)
        run(BUILD/"compressPNG", png, "missing.png", status=1, **new)
        (here/"broken").touch()
        run(BUILD/"compressPNG", png, status=1, **new)
        (here/"broken").unlink()
        assert png.read_bytes() == original and calls("png.log") == 2
        run(BUILD/"compressPNG", png, **new)
        assert cache.matches(png) and not cache.matches(png, conversion=True)
        assert cache.png_parts(png.read_bytes())[0] == original
        run(BUILD/"compressPNG", png)
        assert calls("png.log") == 3
        run(BUILD/"compressPNG", png, COMPRESS_RETRY="1")
        assert calls("png.log") == 4
        # Editing the image but retaining its old tEXt must invalidate the marker.
        other = io.BytesIO()
        Image.new("RGB", img.size, "blue").save(other, format="PNG")
        tagged = png.read_bytes()
        png.write_bytes(tagged[:len(tagged)-len(original)+33] + other.getvalue()[33:])
        assert not cache.matches(png)
        run(BUILD/"compressPNG", png, **new)
        assert cache.matches(png) and calls("png.log") == 5
        # Races and unavailable validators leave the source alone.
        token = cache.identity(png)
        png.write_bytes(original)
        run("python3", "-I", BUILD/"compression_cache.py", "record", png, token, COMPRESS_NEW="1", COMPRESS_DEBUG="0")
        assert png.read_bytes() == original
        stub("pngcheck", 'echo "warning" >&2')
        run(BUILD/"compressPNG", png, COMPRESS_NEW="1", COMPRESS_DEBUG="0")
        assert png.read_bytes() == original
        (tools/"pngcheck").unlink()

        jpg = here/"photo.jpg"
        img.save(jpg, comment=b"existing caption")
        run(BUILD/"compressJPG", "--new", jpg)
        with Image.open(jpg) as photo:
            assert photo.info["comment"] == b"existing caption"
        assert cache.matches(jpg)
        run(BUILD/"compressJPG", jpg)
        assert calls("jpg.log") == 1
        # GPS preflight must still run even on a hit.
        stub("exiftool", 'echo photo.jpg')
        run(BUILD/"compressJPG", jpg, status=3)
        (tools/"exiftool").unlink()
        assert calls("jpg.log") == 1
        gif = here/"motion.gif"
        img.save(gif, save_all=True, append_images=[Image.new("RGB", img.size, "green")],
                 loop=2, duration=[120, 230], comment=b"caption")
        run(BUILD/"compressGIF", gif, **new)
        assert cache.matches(gif)
        with Image.open(gif) as animation:
            assert animation.n_frames == 2 and animation.info["loop"] == 2
            assert animation.info["duration"] == 120 and animation.info["comment"] == b"caption"
            animation.seek(1)
            assert animation.info["duration"] == 230

        # The packer must upgrade a standalone PNG marker only after testing
        # conversion. Re-inline the bytes, reject any repeated conversion or encode.
        if shutil.which("php"):
            stub("convert", 'echo attempt >> convert.log; cp -- photo.jpg "$4"')
            stub("compare", 'echo 20 >&2; exit 1')
            run(BUILD/"compressPNG", png, **new)
            assert cache.matches(png)
            def pack(name, assets):
                html = b"<html>" + b"".join(
                    b'<img src="data:image/'+kind+b';base64,'+base64.b64encode(blob)+b'">'
                    for kind, blob in zip([b"png", b"jpeg", b"gif"], assets)) + b"</html>"
                (here/(name+".html")).write_bytes(html)
                run("php", BUILD/"deconstruct_singlefile.php", "--create-gwtar", "--add-fec-data=0",
                    "./"+name+".html")
                data = (here/(name+".gwtar.html")).read_bytes()
                meta = json.loads(data.split(b"let assets = ", 1)[1].split(b"</script>", 1)[0])
                offset = int(re.search(rb'let overhead = parseInt\("(\d+)"', data)[1])
                with tarfile.open(fileobj=io.BytesIO(data[offset:]), mode="r:") as tar:
                    result = []
                    for member in tar.getmembers()[1:]:
                        blob = tar.extractfile(member).read()
                        info = meta[Path(member.name).name]
                        assert info["size"] == len(blob) and info["hash"] == hashlib.sha256(blob).hexdigest()
                        result.append(blob)
                    return result
            attempts = calls("png.log")
            first = pack("first", [png.read_bytes(), jpg.read_bytes(), gif.read_bytes()])
            assert b"png1+jpeg1:" in first[0] and len(first) == 3
            assert pack("again", first) == first
            assert calls("convert.log") == calls("jpg.log") == 1 and calls("png.log") == attempts

        # A cached video depends on both the media and the encoder settings.
        if shutil.which("ffmpeg") and shutil.which("ffprobe"):
            movie = here/"movie.MP4"
            run("ffmpeg", "-nostdin", "-v", "error", "-f", "lavfi", "-i",
                "color=size=64x64:rate=4:duration=1", "-c:v", "mpeg4", "-threads", "1", movie)
            helper = ["python3", "-I", BUILD/"compression_cache.py"]
            token = run(*helper, "check", movie, CRF="26", **new).strip().decode()
            run(*helper, "record", movie, token, CRF="26", **new)
            assert run(*helper, "check", movie, CRF="26").strip() == b"hit"
            assert not run(*helper, "check", movie, CRF="25")

        # PDF cache is independent of the embedded-marker opt-in.
        pdf = here/"scan.pdf"
        with pikepdf.new() as doc:
            doc.add_blank_page()
            doc.docinfo["/Subject"] = "x" * 4400
            doc.save(pdf)
            doc.docinfo["/Subject"] = "x" * 54000
            doc.save(here / "big.pdf")
        shutil.copyfile(pdf, here / "small.pdf")
        try:
            os.setxattr(pdf, "user.test", b"supported")
        except (AttributeError, OSError):
            return
        stub("pdfsig", "exit 0")
        stub("pdfinfo", "echo Pages: 1")
        stub("pdftotext", 'if [[ ! -e redo ]]; then printf "%s" "'+'a'*300+'"; fi')
        stub("ocrmypdf", '''echo attempt >> pdf.log
cp -- "${@: -2:1}" "${@: -1}"
if [[ "$1" == --redo-ocr ]]; then exit 124; fi
exit "${OCR_STATUS:-0}"''')
        untouched = pdf.read_bytes()
        run(BUILD/"compressPDF", pdf, OCR_STATUS="124")
        run(BUILD/"compressPDF", pdf, OCR_STATUS="7", status=7)
        (here/"redo").touch()
        run(BUILD/"compressPDF", pdf)
        (here/"redo").unlink()
        assert cache.XATTR not in os.listxattr(pdf)
        run(BUILD/"compressPDF", pdf)
        run(BUILD/"compressPDF", pdf)
        assert calls("pdf.log") == 5 and pdf.read_bytes() == untouched and cache.matches(pdf)
        pdf.write_bytes(untouched.replace(b"xxx", b"xxz", 1))
        run(BUILD/"compressPDF", pdf)
        assert calls("pdf.log") == 6
        os.removexattr(pdf, cache.XATTR)
        pdf.write_bytes(untouched + b"/ByteRange")
        run(BUILD/"compressPDF", pdf)
        assert calls("pdf.log") == 6 and cache.XATTR not in os.listxattr(pdf)

        # OCR which adds >1,000 words is kept if the PDF grows by ≤30%, but not beyond. (`pdf_words` = characters / 5.)
        stub("pdftotext", 'if [[ "$1" == *candidate* ]]; then printf "%s" "'+'a'*6000+'"; fi')
        stub("exiftool", "exit 0")
        stub("ocrmypdf", '''cp -- "${@: -2:1}" "${@: -1}"
head -c "$GROWTH" /dev/zero >> "${@: -1}"''')
        for growth, kept in [(110000, False), (1400, True)]:
            pdf.write_bytes(untouched)
            run(BUILD/"compressPDF", pdf, GROWTH=str(growth), COMPRESS_RETRY="1")
            assert (pdf.stat().st_size == len(untouched) + growth) == kept, growth

        # A PDF which shrinks but still has no text is also redone; if that fails, the smaller one is kept.
        stub("ocrmypdf", '''cp small.pdf "${@: -1}"
if [[ "$1" == --redo-ocr ]]; then echo redone >> "${@: -1}"; touch redone; exit "$REDO"; fi''')
        stub("pdftotext", 'if [[ "$1" == *candidate* && -e redone ]]; then printf "%s" "'+'a'*6000+'"; fi')
        for redo, tail in [("0", b"redone\n"), ("1", b"")]:
            shutil.copyfile(here / "big.pdf", pdf)
            run(BUILD/"compressPDF", pdf, REDO=redo, COMPRESS_RETRY="1")
            assert (here/"redone").exists() and pdf.read_bytes() == untouched + tail
            (here/"redone").unlink()

        # If PDF/A conversion bloats the OCRed PDF, ordinary PDF output is tried.
        stub("ocrmypdf", '''cp -- "${@: -2:1}" "${@: -1}"
if [[ "$1" == --redo-ocr ]]; then touch redone; [[ "$*" == *"--output-type pdf"* ]] || head -c 200000 /dev/zero >> "${@: -1}"; fi''')
        pdf.write_bytes(untouched)
        assert "Not replacing" not in str(run(BUILD/"compressPDF", pdf, COMPRESS_RETRY="1"))
        assert (here/"redone").exists() and pdf.stat().st_size == len(untouched)
        (here/"redone").unlink()

        spec = importlib.util.spec_from_file_location("compress", BUILD/"compress.py")
        compress = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(compress)
        for case, expected in [((0, 1001, 100000, 130000), True), ((0, 1001, 100000, 200001), False), ((0, 1001, 100000, 200000), True),
                               ((0, 1001, 10**7, 13 * 10**6), True), ((0, 1001, 10**7, 13 * 10**6 + 1), False),
                               ((0, 1000, 100000, 120000), False), ((0, 1, 100000, 110000), True),
                               ((500, 500, 100000, 90000), False)]:
            assert compress.worth_text(*case) == expected, case


def test_changed_page():
    spec = importlib.util.spec_from_file_location("compress", BUILD/"compress.py")
    compress = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(compress)
    page = Image.new("L", (612, 792), 255)
    draw = ImageDraw.Draw(page)
    for y in range(72, 720, 12):  # lines of 'text'
        for x in range(72, 540, 30):
            draw.rectangle((x, y, x + 24, y + 5), fill=0)
    def damaged(box, color=255):
        image = page.copy()
        ImageDraw.Draw(image).rectangle(box, fill=color)
        return image
    with tempfile.TemporaryDirectory() as temp:
        def pdf(name, *images):
            images[0].save(Path(temp)/name, save_all=True, append_images=images[1:], resolution=72)
            return Path(temp)/name
        old = pdf("old.pdf", page, page)
        for second, expected in [(page, None), (page.convert("1"), None), (ImageChops.offset(page, 4, 4), None),
                                 (damaged((0, 0, 612, 792)), 2), (damaged((0, 0, 306, 792)), 2), (damaged((0, 594, 612, 792)), 2),
                                 (damaged((200, 200, 350, 350), 0), 2), (ImageChops.invert(page), 2), (page.resize((792, 612)), 2)]:
            assert compress.changed_page(old, pdf("new.pdf", page, second)) == expected, expected
        assert compress.changed_page(old, pdf("new.pdf", page)) == 2


if __name__ == "__main__":
    test_compression_cache()
    test_changed_page()
