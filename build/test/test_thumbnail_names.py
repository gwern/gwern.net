#!/usr/bin/env python3
"""Non-ASCII image names: the thumbnail names `sync.sh` writes must be those `misc.js` requests.

GridSite's `urlencode` silently turned every non-ASCII byte into '%FF' (2024-07–2026-12).
Runs the real shell functions & the real JS, with a fake `convert`.
"""
from pathlib import Path
import os
import re
import subprocess
import tempfile
import unittest
from urllib.parse import quote

STATIC = Path(__file__).resolve().parents[2]
NAMES = ["plain-1.jpg", "a+b c.png", "é.jpg", "宇多田ヒカル-桜流し.mp4-poster.jpg"]
KANJI = "新世紀エヴァンゲリオン劇場版ＣＭ集" * 2  # 34 characters * 9 = 306 bytes escaped
LONG, LONG_POSTER = KANJI + ".jpg", KANJI + ".mp4-poster.jpg"


def functions():
    source = (STATIC / "build/sync.sh").read_text()
    found = re.findall(r"^    urlencodeLines\(\) \{.*?^    export -f generate_thumbnail$", source, re.M | re.S)
    assert len(found) == 1, "cannot find the thumbnail functions in sync.sh"
    return 'logError() { echo "ERROR: $*"; }\n' + found[0] + "\n"


def thumbnail(names, convert):
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        (root / "convert").write_text("#!/bin/sh\n" + convert + "\n")
        (root / "convert").chmod(0o755)
        run = subprocess.run(
            ["bash", "-c", functions() + 'for f in "$@"; do generate_thumbnail "$f"; done', "_"]
            + ["./doc/" + name for name in names],
            cwd=root, env=dict(os.environ, PATH=f"{root}:{os.environ['PATH']}"), capture_output=True, text=True)
        return {p.name for p in root.glob("metadata/thumbnail/256px/*")}, run.stdout, run.stderr


class ThumbnailNames(unittest.TestCase):
    def test_disk_names(self):
        made, _, err = thumbnail(NAMES, 'touch "$4"')
        self.assertEqual(err, "")
        self.assertEqual(made, {quote("/doc/" + name, safe="") for name in NAMES})

    def test_too_long(self):
        made, out, err = thumbnail([LONG, LONG_POSTER], 'touch "$4"')
        self.assertEqual((made, err), (set(), ""))
        self.assertEqual(out.count("ERROR: "), 1)  # video posters are skipped quietly
        self.assertNotIn("poster", out)

    def test_failed_convert_is_not_reported_as_success(self):
        self.assertNotIn("Generated", thumbnail(NAMES[:1], "exit 1")[1])

    def test_sitemap_encoding(self):
        run = subprocess.run(["bash", "-c", functions() + "urlencodeLines /"], text=True, capture_output=True,
                             input="".join(f"doc/{name}\n" for name in NAMES), check=True)
        self.assertEqual(run.stdout.splitlines(), [quote("doc/" + name) for name in NAMES])

    def test_frontend_requests_same_names(self):
        script = r"""
const fs = require("fs"), [dir, ...paths] = process.argv.slice(1);
const enc = fs.readFileSync(dir + "/utility.js", "utf8").match(/function fixedEncodeURIComponent[\s\S]*?\n}/)[0];
const images = fs.readFileSync(dir + "/misc.js", "utf8").match(/^Images = \{[\s\S]*?\n};/m)[0];
global.location = { hostname: "gwern.net" };
global.URLFromString = s => new URL(s, "https://gwern.net");
(0, eval)(enc + "\n" + images);
for (const p of paths)
    console.log(decodeURIComponent(Images.thumbnailURLForImageURL(new URL("https://gwern.net" + p)).pathname));
"""
        run = subprocess.run(["node", "-e", script, str(STATIC / "js")] + [quote("/doc/" + name) for name in NAMES],
                             text=True, capture_output=True, check=True)
        self.assertEqual(run.stdout.splitlines(),
                         ["/metadata/thumbnail/256px/" + quote("/doc/" + name, safe="") for name in NAMES])


if __name__ == "__main__":
    unittest.main()
