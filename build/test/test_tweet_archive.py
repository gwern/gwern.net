#!/usr/bin/env python3
"""Offline tests of `tweetArchive.py`: the markup which `content.js` parses, escaping, media limits & failure statuses. Silent on success."""
from pathlib import Path
import json
import re
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import tweetArchive as T  # noqa: E402

PNG = b"\x89PNG" + b"x" * 100


def tweet(number, text="Hello & <b>bye</b>", facets=(), **more):
    return {"type": "status", "id": str(number), "url": f"https://x.com/user/status/{number}", "text": text,
            "raw_text": {"text": text, "display_text_range": [0, len(text)], "facets": list(facets)},
            "author": {"screen_name": "user", "name": "A <img src=x> & B", "avatar_url": "https://pbs.twimg.com/a_200x200.jpg"},
            "created_timestamp": 1645466621, "likes": 1234, "media": {}, **more}


def fake(url, limit=0, path=None):
    code, body, kind = 200, PNG, "image/png"
    if "gone" in url: code, body, kind = 404, b"", ""
    elif "embed" in url: body, kind = b"<html>", "text/html"
    elif ".mp4" in url: body, kind = b"v" * (T.GIF_MAX + 1 if "big" in url else 50), "video/mp4"
    if path is None: return code, body, kind
    if code == 200: Path(path).write_bytes(body)
    return code, b"", kind


def render(main, thread=()):
    return T.Page(fake).render({"status": main, "thread": list(thread), "code": 200})


def status_of(api, oembed=(200, b"", "")):
    """The failure status of `snapshot()`, given the 2 servers' answers."""
    real, T.fetch = T.fetch, lambda url, limit=0: api if url.startswith(T.API) else oembed
    try:
        T.snapshot("http://localhost:8081/user/status/20")
    except T.TweetError as error:
        return error.status
    finally:
        T.fetch = real
    return 0


page = render(tweet(20))
title = re.search("<title>(.*?)</title>", page)[1]
assert re.match(r"^(.+?) \((@.+?)\):", title)[2] == "@user" and "&lt;" not in title.split(" (@")[0], title
body = page.split('class="main-tweet"')[1].split('<div class="after-tweet">')[0]
assert '<div class="tweet-content" dir="auto">Hello &amp; &lt;b&gt;bye&lt;/b&gt;</div>' in body
assert ">21 Feb 2022</a></span>" in body and 'class=username href="https://x.com/user">@user<' in body
assert 'class="attachments"' not in body and "1,234 likes" in body
assert "<script" not in page.replace('<script type="application/json"', "") and page.count("</script>") == 1
stored = re.search(r'id="tweet-json">(.*?)</script>', page, re.S)[1]
assert json.loads(stored)["status"]["text"] == "Hello & <b>bye</b>"

# facets: code-point offsets (after an emoji), wrong offsets, a dangerous URL, a leading @-mention & a trailing media link
text = "@bob 😀 see https://t.co/a now https://t.co/m"
facets = [{"type": "mention", "indices": [0, 4], "original": "bob"},
          {"type": "url", "indices": [11, 25], "original": "https://t.co/a", "replacement": "https://e.org/?a=1&b=\"2", "display": "e.org/…"},
          {"type": "media", "indices": [30, 44], "original": "https://t.co/m"}]
cut = tweet(21, text, facets)
cut["raw_text"]["display_text_range"] = [5, 29]
assert T.text_html(cut) == ('😀 see <a href="https://e.org/?a=1&amp;b=&quot;2">e.org/…</a> now', ["bob"]), T.text_html(cut)
facets[1]["indices"] = [13, 27]
assert T.text_html(cut)[0].startswith('😀 see <a href="https://e.org/'), T.text_html(cut)
facets[1]["replacement"] = "javascript:alert(1)"
assert "<a" not in T.text_html(cut)[0]

# media: a quoted tweet's never goes in `.attachments`; an oversized video is linked from its poster; a missing image is a link
photo = {"type": "photo", "url": "https://pbs.twimg.com/media/X.jpg?name=orig", "altText": 'a "cat"'}
video = lambda name: {"type": "video", "url": f"https://v.org/{name}.mp4", "thumbnail_url": "https://pbs.twimg.com/t.jpg", "duration": 1}
quoting = render(tweet(22, quote=tweet(23, media={"all": [photo]})))
assert 'class="attachments"' not in quoting and 'class="quote-media"' in quoting and 'alt="a &quot;cat&quot;"' in quoting
unsaved = render(tweet(25, media={"all": [video("small")]}))  # nowhere to save to
assert "<video" not in unsaved and '<a href="https://v.org/small.mp4"><img' in unsaved
assert '<a href="https://pbs.twimg.com/media/gone.jpg">[image]</a>' in render(tweet(26, media={"all": [{**photo, "url": "https://pbs.twimg.com/media/gone.jpg"}]}))

# large media is saved beside the page, under absolute paths, & replaces it only when complete
import os, tempfile  # noqa: E401,E402
home = os.getcwd()


def stored(*media, get=fake):
    """The page & the saved files (name → size) for a tweet with these media."""
    with tempfile.TemporaryDirectory() as scratch:
        os.chdir(scratch)
        try:
            data = {"status": tweet(40, media={"all": list(media)})}
            T.store(lambda assets: T.Page(get, T.Assets(assets.directory, assets.final, get)).render(data), "doc/www/localhost/abc")
            assert not [name for name in os.listdir("doc/www/localhost") if name.startswith(".")]
            files = {p.name: p.stat().st_size for p in Path("doc/www/localhost").glob("abc/*")}
            return Path("doc/www/localhost/abc.html").read_text(), files
        finally:
            os.chdir(home)


page, files = stored(video("small"), video("gone"), video("embed"), {**video("big"), "type": "gif"}, {**video("tiny"), "type": "gif"},
                     {**photo, "width": 4000, "height": 100}, {**photo, "url": photo["url"].replace("X", "Y"), "width": 1200, "height": 100})
assert files == {"abc-asset-0.mp4": 50, "abc-asset-1.mp4": T.GIF_MAX + 1, "abc-asset-2.png": len(PNG)}, files
assert '<source src="/doc/www/localhost/abc/abc-asset-0.mp4" type="video/mp4">' in page and 'controls preload="none" poster="data:' in page
assert '<a href="https://v.org/gone.mp4"><img' in page and '<a href="https://v.org/embed.mp4"><img' in page
assert page.count('class="gif"') == 2 and 'src="data:video/mp4;' in page
assert page.count('<a class="still-image" href="/doc/www/localhost/abc/abc-asset-2.png"><img src="data:') == 1
assert "img-src 'self' data:; media-src 'self' data:" in page and stored(photo)[1] == {}
formats = lambda *rates: {**video("x"), "formats": [{"container": "mp4", "bitrate": r, "url": f"https://v.org/{r}.mp4"} for r in rates]}
kept = []


def sized(url, limit=0, path=None):
    """Each video is as many bytes as its name says, against a `VIDEO_MAX` of 100."""
    size = re.search(r"(\d+)\.mp4", url)
    if size and int(size[1]) > limit: return 413, b"", "video/mp4"
    if size: kept.append(int(size[1]))
    return fake(url, limit, path)


real, T.VIDEO_MAX = T.VIDEO_MAX, 100
for rates, best in (((1, 30, 20), 30), ((90, 1000), 90), ((2000, 1000), 1000)):  # the best within the limit, else the smallest
    kept.clear()
    assert "<video" in stored(formats(*rates), get=sized)[0] and kept == [best], kept
T.VIDEO_MAX = real
real, T.PAGE_MAX = T.PAGE_MAX, 0
assert '<img src="/doc/www/localhost/abc/abc-asset-1.png"' in stored(photo)[0]  # 0 is the avatar
T.PAGE_MAX = real

# threads: in order around the main tweet, with unavailable tweets kept as notices
threaded = render(tweet(31), [tweet(30, "first"), tweet(31), {"type": "tombstone", "id": "32", "message": "Private"}, tweet(33, "last")])
places = [threaded.index(s) for s in (">first<", 'class="main-tweet"', ">Private<", ">last<")]
assert places == sorted(places)

# only a deletion confirmed by X is permanent (2); everything else can be retried (7)
answer = lambda data: (200, json.dumps(data).encode(), "application/json")
missing = (404, b"", "")
assert status_of(missing, missing) == 2
assert status_of(missing, (200, b"{}", "")) == 7
assert status_of(answer({"status": {"type": "tombstone"}}), (403, b"", "")) == 2
assert status_of((403, b"", ""), missing) == 7
assert status_of((200, b"<html>", "")) == 7
assert status_of(answer({"status": tweet(99)})) == 7
assert status_of(answer({"status": {"type": "status", "id": "20"}})) == 7
assert not T.URL_PATTERN.fullmatch("http://localhost:8081/user") and not T.URL_PATTERN.fullmatch("https://x.com/user/status/20")

# `linkArchive.py` sends tweets here (never to curl or Docker), under the name `LinkArchive.hs` expects, and passes on the status
import linkArchive as L  # noqa: E402
with tempfile.TemporaryDirectory() as scratch:
    os.chdir(scratch)
    try:
        url, stem = "http://localhost:8081/user/status/20", "doc/www/localhost/abc"
        T.fetch = lambda url, limit=0, path=None: answer({"status": tweet(20)}) if url.startswith(T.API) else fake(url, limit, path)
        assert L.capture(url, stem, False, url) == stem + ".html" and os.listdir("doc/www/localhost") == ["abc.html"]
        T.fetch = lambda url, limit=0: missing
        try:
            L.capture(url, "doc/www/localhost/def", False, url)
            raise SystemExit("a deleted tweet was archived")
        except L.Failure as failure:
            assert failure.status == 2 and os.listdir("doc/www/localhost") == ["abc.html"]
        for other in ("/user", "/user/with_replies", "/search?q=a", "/hashtag/a", "/user/status/", ""):  # not tweets: fail for good, without a request
            T.fetch = L.probe = lambda *args, **options: sys.exit("requested a page which cannot be archived")
            try:
                L.capture("http://localhost:8081" + other, "doc/www/localhost/def", False, "")
                raise SystemExit("archived a non-tweet")
            except L.Failure as failure:
                assert failure.status == 2, other
    finally:
        os.chdir(home)
