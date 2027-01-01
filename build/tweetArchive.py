#!/usr/bin/env python3
"""tweetArchive.py: render a tweet (& its thread) to a static HTML snapshot, for `linkArchive.py`
Author: Gwern Branwen
Date: 2026-12-22
License: CC-0

WORKAROUND (2026-12-22): replaces our local Nitter + SingleFile, because Nitter is dead (X Corp cease-and-desists of
2026-08-24; repo archived 2026-10-09). `Config/LinkArchive.hs` still rewrites `https://x.com/$USER/status/$ID` to
`http://localhost:8081/$USER/status/$ID`; nothing listens there now, and that URL is only a name: `linkArchive.py`
intercepts it & calls `snapshot()`, which gets the tweet from the FxTwitter API (<https://docs.fxembed.com/>; no login;
documented limit of 1,000 requests/minute/IP).
WARNING: do not change that rewrite. Snapshots are named by the SHA-1 of the rewritten URL, so
`LinkArchive.checksumIsValid` would reject every existing snapshot & queue it for re-archiving.

The page imitates the Nitter markup which `content.js` (`Content.contentTypes.tweet`) parses for tweet popups:

- `<title>`: `NAME (@USER): …`
- the first of each of these inside `.main-tweet`: `a.username` (`href`), `img.avatar` (`src`), `.tweet-date` (text which
  `Date.parse` understands), `.tweet-content` (HTML; `\\n\\n` separates paragraphs), and `.attachments` (its `img`/`video`)

So `.attachments` is used only for a tweet's own media, never a quoted tweet's: otherwise, a popup of a tweet without
media would show the quoted tweet's media as its own. (Nitter had that bug.)

The page has no scripts. It inlines only what is needed to look right: 1,200px images, video posters & small GIFs. The
rest is saved, at full quality, as files beside the page, named like those of `deconstruct_singlefile.php`
(`doc/www/localhost/$SHA1/$SHA1-asset-$N.mp4`), and is downloaded only on request: videos when played (`preload="none"`),
originals of larger images when the image is clicked. These paths must be absolute, because `content.js` copies the
`img`/`video` into whatever page the reader is on. `sync.sh` exempts them from its lossy JPG recompression.
The API's JSON is kept in an inert `<script type="application/json">`, so that a snapshot can be re-rendered later.

`linkArchiveCheck.py` is not run on these pages: it rejects pages of <12 words, and phrases like 'access denied', both of
which are normal in tweets. `snapshot()` instead fails unless it got the tweet which was asked for.

If FxTwitter dies too, in order of preference (researched & tested 2027-01-01 on 30 tweets which FxTwitter had archived):

1. vxTwitter, `https://api.vxtwitter.com/i/status/$ID`: a separate free service (<https://github.com/dylanpdx/BetterTwitFix>, active);
   no login. 29 of 30 texts were identical, long ones included, & the 30th was cut (2,852 of 3,626 characters). It has all photos &
   videos, polls, & 1 level of quoted tweet. It lacks the rest of the thread, & the body of 'articles' (only title, preview & image).
   Its fields differ (`mediaURLs`, `qrt`, `user_screen_name`…), so `get_tweet()` would have to convert them to FxTwitter's.
   WARNING: for a deleted tweet it returns HTTP 200 & an HTML page, not a 404; so 'not JSON' means 'ask oEmbed', as now.
   It lists a link card's image among the media.
2. Our own FxTwitter: FxEmbed is MIT-licensed & active, & its Docker image serves the same API at `http://localhost:8787`, so only `API`
   would change (<https://docs.fxembed.com/deployment/>). Not tried. Its docs say that it works without an X account, but with lower
   rate limits & no NSFW tweets; an account would risk a ban. It helps if their server is shut down, not if X blocks the method.
3. The official X API: $0.005 per tweet read, no minimum (<https://docs.x.com/x-api/getting-started/pricing>), so all ~2,800 tweets would
   cost ~$14, & the usual few a week, cents. It needs a developer account & a new parser, but is the only one which X cannot object to.
4. For videos only: `yt-dlp` (worked on the 1 tried). For a few important tweets: save the page from a logged-in browser with `mvuri`.

Not usable: `cdn.syndication.twimg.com/tweet-result` (HTTP 403 for all 30); oEmbed (text only, no media; but it is X's own, so it is what
confirms deletions); the Internet Archive (had none of the 3 checked, under `/i/status/` URLs).
X's cease-and-desists of 2026-08 named Nitter & XCancel; no report was found of any against FxTwitter or vxTwitter.

Usage: normally through `linkArchive.py`; to preview a rendering, `tweetArchive.py 1495821544370708486 > tweet.html`
"""
import base64
import html
import json
import os
import re
import shutil
import sys
import time
import urllib.error
import urllib.request
from datetime import datetime, timezone

API = "https://api.fxtwitter.com/2/thread/"
OEMBED = "https://publish.x.com/oembed?url=https://twitter.com/i/status/"
USER_AGENT = "linkArchive/1.0"
URL_PATTERN = re.compile(r"http://localhost:8081/[^/?#]+/status(?:es)?/([0-9]{2,20})(?:[/?#].*)?")
GIF_MAX = 4_000_000     # bytes; the largest GIF (really a silent looping MP4) to inline
VIDEO_MAX = 250_000_000 # bytes; prefer a lower quality to a video larger than this (only hour-long ones are)
IMAGE_SIZE = 1200       # pixels; the longest side of the inlined version (Twitter's 'medium')
DISK_MIN = 5_000_000_000 # bytes; do not save media if the disk would have less than this left
PAGE_MAX = 12_000_000   # bytes of media to inline in 1 page (base64 adds a third)

STYLE = """
:root{color-scheme:light dark}
body{margin:0;background:light-dark(#fff,#0f0f0f);color:light-dark(#111,#f8f8f2);font:16px/1.4 Helvetica,Arial,sans-serif}
a{color:light-dark(#0b57a4,#ff6c60);text-decoration:none}a:hover{text-decoration:underline}
.conversation{max-width:600px;margin:0 auto;padding:10px}
.timeline-item{padding:12px;border-bottom:1px solid light-dark(#ccc,#3e3e35)}
.main-tweet{background:light-dark(#f4f4f4,#161616)}.main-tweet .tweet-content{font-size:18px}
.tweet-header{display:flex;gap:10px;align-items:center}
.tweet-name-row{display:flex;flex:1;flex-wrap:wrap;justify-content:space-between;gap:4px 10px;align-items:center}
.fullname{font-weight:bold;color:inherit;overflow-wrap:anywhere}
.username,.tweet-date a,.tweet-stats,.tweet-published,.replying-to{color:light-dark(#666,#999)}
.avatar{width:48px;height:48px;border-radius:50%}.avatar.mini{width:20px;height:20px;vertical-align:middle}
.tweet-content,.quote-text,.community-note,.article{white-space:pre-wrap;overflow-wrap:anywhere;margin:8px 0}
.attachment img,.attachment video,.quote-media img,.quote-media video,.card img{max-width:100%;height:auto;border-radius:6px}
.quote,.card,.poll,.community-note,.unavailable-box{border:1px solid light-dark(#ccc,#3e3e35);border-radius:8px;padding:10px;margin:10px 0}
.tweet-stats{display:flex;gap:18px;font-size:14px}
"""


class TweetError(Exception):
    """Could not archive; `status` is as in `linkArchive.py`: 1 = network, 2 = tweet is gone, 7 = temporary server problem."""

    def __init__(self, status, why):
        super().__init__(why)
        self.status, self.why = status, why


def fetch(url, limit=50_000_000, path=None):
    """GET a URL, retrying temporary failures; returns (HTTP status, body, content type), or raises `TweetError`.
    With PATH, the body is written there instead, unless the server says that it is over LIMIT (status 413)."""
    for pause in (2, 10, 30, None):
        try:
            with urllib.request.urlopen(urllib.request.Request(url, headers={"User-Agent": USER_AGENT}), timeout=60) as response:
                kind = response.headers.get_content_type()
                if path is None:
                    return response.status, response.read(limit + 1), kind
                size = int(response.headers.get("Content-Length") or 0)
                if size > limit:
                    return 413, b"", kind
                if shutil.disk_usage(os.path.dirname(path)).free < size + DISK_MIN:
                    raise TweetError(7, f"disk is nearly full: did not save {url}")
                with open(path, "wb") as out:
                    shutil.copyfileobj(response, out, 1 << 20)
                if size and os.path.getsize(path) != size:  # `copyfileobj` does not notice a dropped connection
                    raise OSError("truncated download")
                return response.status, b"", kind
        except TweetError:
            raise
        except urllib.error.HTTPError as error:
            if error.code != 429 and error.code < 500:
                return error.code, b"", ""
            failure = TweetError(7, f"HTTP status {error.code}: {url}")
        except OSError as error:  # includes `URLError`, timeouts & connection resets
            failure = TweetError(1, f"{error}: {url}")
        except Exception as error:  # `http.client.HTTPException`: truncated or garbled responses
            failure = TweetError(1, f"{error!r}: {url}")
        if pause is None:
            raise failure
        time.sleep(pause)


def get_tweet(tweet_id):
    """The API's JSON for a tweet & its thread."""
    code, body, _ = fetch(API + tweet_id)
    try:
        data = json.loads(body) if code == 200 else {}
    except ValueError as error:
        raise TweetError(7, "API returned invalid JSON") from error
    status = data.get("status") or {}
    if status.get("type") == "status":
        if str(status.get("id")) != tweet_id:
            raise TweetError(7, f"API returned another tweet: {status.get('id')}")
        return data
    if code not in (200, 404):
        raise TweetError(7, f"API HTTP status {code}")
    # A 'gone' verdict is permanent (`Right Nothing`), so do not trust FxTwitter alone, which might only have lost access: ask X.
    official = fetch(OEMBED + tweet_id)[0]
    if official in (403, 404):
        raise TweetError(2, "tweet is deleted, private or suspended (FxTwitter & X agree)")
    raise TweetError(7, f"FxTwitter has no such tweet, but X's oEmbed says HTTP {official}")


def e(text):
    """Escape for HTML text & quoted attributes. (Twitter's text may arrive already escaped, so unescape it first.)"""
    return html.escape(html.unescape(str(text or "")), quote=True)


def link(url, body, attributes=""):
    """`body` must be HTML already. A non-web URL (`javascript:`) is dropped."""
    return f'<a{attributes} href="{e(url)}">{body}</a>' if re.match("https?://", url or "") else body


def text_html(tweet):
    """The text as HTML, and the users being replied to: cut Twitter's leading @-mentions & trailing media link, and expand links."""
    raw = tweet.get("raw_text") or {}
    text = raw.get("text") or tweet.get("text") or ""
    start, end = raw.get("display_text_range") or [0, len(text)]
    quoted = str((tweet.get("quote") or {}).get("id") or "none")
    out, replied, position = [], [], start
    for facet in sorted(raw.get("facets") or [], key=lambda f: f["indices"]):
        (i, j), kind, original = facet["indices"], facet["type"], facet.get("original") or ""
        if kind not in ("bold", "italic") and original and original.lower() not in text[i:j].lower():  # the offsets are occasionally wrong
            i = text.lower().find(original.lower(), position)
            if i < 0:
                continue
            j = i + len(original)
            if kind in ("mention", "hashtag", "symbol", "cashtag") and i > 0:
                i -= 1  # include the '@'
        if kind == "mention" and j <= start:
            replied.append(original)
        if i < position or (i >= end and kind != "media"):
            continue
        shown = e(text[i:j])
        if kind == "media":
            new = ""
        elif kind == "url":
            target = facet.get("replacement") or original
            new = "" if re.search(rf"/status/{quoted}\b", target) else link(target, e(facet.get("display") or target))
        elif kind == "mention":
            new = link("https://x.com/" + original, shown)
        elif kind == "hashtag":
            new = link("https://x.com/hashtag/" + urllib.request.quote(original), shown)
        elif kind in ("bold", "italic"):
            tag = {"bold": "b", "italic": "i"}[kind]
            new = f"<{tag}>{shown}</{tag}>"
        else:
            new = shown
        out += [e(text[position:i]), new]
        position = j
    out.append(e(text[position:max(end, position)]))
    return "".join(out).strip(), replied


class Assets:
    """Saves media files into DIRECTORY, to be served from `/$FINAL/`, where FINAL is `doc/www/$HOST/$SHA1`."""
    EXTENSIONS = {"video/mp4": "mp4", "image/jpeg": "jpg", "image/png": "png", "image/webp": "webp", "image/gif": "gif"}

    def __init__(self, directory, final, get=None):
        self.directory, self.final, self.get, self.saved = directory, final, get or fetch, {}

    def save(self, url, limit=float("inf")):
        """The absolute path URL will be served from; None if it is gone, not media, or over LIMIT."""
        if url not in self.saved:
            os.makedirs(self.directory, exist_ok=True)
            partial = os.path.join(self.directory, ".partial")
            code, _, kind = self.get(url, limit, partial)
            self.saved[url] = None
            if code == 200 and kind in self.EXTENSIONS and os.path.getsize(partial) > 0:
                number = sum(path is not None for path in self.saved.values())
                name = f"{os.path.basename(self.final)}-asset-{number}.{self.EXTENSIONS[kind]}"
                os.replace(partial, os.path.join(self.directory, name))
                self.saved[url] = f"/{self.final}/{name}"
            elif os.path.exists(partial):
                os.remove(partial)
        return self.saved[url]

    def video(self, item):
        """Save the best quality of a video which is within `VIDEO_MAX`, else the lowest."""
        # NOTE: go by the server's sizes; the API's bitrates are only nominal, & can be off by 7× (a 27-minute screencast is 66MB, not 450MB)
        files = [f for f in item.get("formats") or [] if f.get("container") == "mp4"] or [{"url": item.get("url")}]
        urls = [f["url"] for f in sorted(files, key=lambda f: f.get("bitrate") or 0, reverse=True) if f["url"]]
        found = next(filter(None, (self.save(url, VIDEO_MAX) for url in urls)), None)
        if not found and urls:
            del self.saved[urls[-1]]
            found = self.save(urls[-1])
        return found


class Page:
    """Renders 1 page, inlining media until `PAGE_MAX`, and saving the rest to ASSETS (if None, linking to the originals)."""

    def __init__(self, get=None, assets=None):
        self.get, self.assets, self.left, self.cache = get or fetch, assets, PAGE_MAX, {}

    def data_uri(self, url, limit=PAGE_MAX):
        """URL as a `data:` URI; None if it is gone or too big."""
        if url not in self.cache:
            limit = min(limit, self.left)
            code, body, kind = self.get(url, limit) if limit > 0 else (0, b"", "")
            usable = code == 200 and 0 < len(body) <= limit and re.match(r"(image|video)/[\w.+-]+$", kind)
            if usable:
                self.left -= len(body)
            self.cache[url] = f"data:{kind};base64,{base64.b64encode(body).decode()}" if usable else None
        return self.cache[url]

    def image(self, url, alt="", attributes="", original=False):
        """An <img>, or a link if it cannot be saved; with ORIGINAL, the image links to its full-size version."""
        # ask for a reasonable size (1,200px) instead of the original, which can be many megabytes:
        found = re.fullmatch(r"(https://pbs\.twimg\.com/media/[\w-]+)\.\w+(?:\?.*)?", url or "")
        choices = ([found[1] + "?format=webp&name=medium"] if found else []) + ([url] if url else [])
        source = next(filter(None, map(self.data_uri, choices)), None)
        if not source and self.assets:  # over `PAGE_MAX`
            source = next(filter(None, map(self.assets.save, choices)), None)
        if not source:
            return link(url, "[image]")
        shown = f'<img{attributes} src="{source}" alt="{e(alt)}">'
        full = self.assets.save(url) if original and self.assets else None
        return f'<a class="still-image" href="{full}">{shown}</a>' if full else shown

    def video(self, item):
        gif, poster = item.get("type") == "gif", item.get("thumbnail_url")
        source = self.data_uri(item["url"], GIF_MAX) if gif and item.get("url") else None
        if not source and self.assets:
            source = self.assets.video(item)
        if not source:
            return link(item.get("url"), self.image(poster, "video (not archived; click to open the original)"))
        poster_data = poster and self.data_uri(poster)
        poster_html = f' poster="{poster_data}"' if poster_data else ""
        mode = ' class="gif" autoplay muted loop controls' if gif else ' controls preload="none"'
        return f'<video{mode}{poster_html}><source src="{source}" type="video/mp4"></video>'

    def photo(self, item):
        larger = max(item.get("width") or 0, item.get("height") or 0) > IMAGE_SIZE
        return self.image(item.get("url"), item.get("altText"), original=larger)

    def media(self, tweet, outer):
        items = (tweet.get("media") or {}).get("all") or []
        rows = [f'<div class="attachment">{self.video(m) if m.get("type") in ("video", "gif") else self.photo(m)}</div>'
                for m in items]
        return f'<div class="{outer}">{"".join(rows)}</div>\n' if rows else ""

    def names(self, tweet, mini=False):
        author = tweet["author"]
        user, name = author["screen_name"], " ".join((author.get("name") or "").split()) or author["screen_name"]
        home = "https://x.com/" + user
        avatar = self.image((author.get("avatar_url") or "").replace("_200x200.", "_bigger."), "", f' class="avatar{" mini" if mini else ""}"')
        date = datetime.fromtimestamp(tweet["created_timestamp"], timezone.utc)
        row = (f'<div class="fullname-and-username">{avatar + " " if mini else ""}{link(home, e(name), " class=fullname")} '
               f'{link(home, "@" + e(user), " class=username")}</div>\n'
               f'<span class="tweet-date">{link(tweet["url"], date.strftime("%-d %b %Y"), date.strftime(chr(32) + "title=" + chr(34) + "%b %-d, %Y · %-I:%M %p UTC" + chr(34)))}</span>')
        row = f'<div class="tweet-name-row">{row}</div>'
        return row if mini else f'<div class="tweet-header">{link(home, avatar, " class=tweet-avatar")}\n{row}</div>'

    def extras(self, tweet):
        out = ""
        if tweet.get("poll"):
            rows = "".join(f'<div>{e(c.get("percentage"))}% {e(c.get("label"))}</div>' for c in tweet["poll"].get("choices") or [])
            out += f'<div class="poll">{rows}<div>{e(tweet["poll"].get("total_votes"))} votes</div></div>\n'
        card = tweet.get("card")
        if card:
            picture = (card.get("image") or {}).get("url") if isinstance(card.get("image"), dict) else card.get("image")
            body = (self.image(picture) if picture else "") + f'<div><b>{e(card.get("title"))}</b></div><div>{e(card.get("description"))}</div>'
            out += f'<div class="card">{link(card.get("url"), body)}</div>\n'
        article = tweet.get("article")
        if article:
            blocks = "\n\n".join(b.get("text") or "" for b in (article.get("content") or {}).get("blocks") or [])
            out += f'<div class="article"><b>{e(article.get("title"))}</b>\n\n{e(blocks or article.get("preview_text"))}</div>\n'
        if tweet.get("community_note"):
            out += f'<div class="community-note"><b>Community note:</b> {e(tweet["community_note"].get("text"))}</div>\n'
        return out

    def quote(self, tweet):
        if tweet.get("type") != "status":
            return self.unavailable(tweet)
        return (f'<div class="quote">{self.names(tweet, mini=True)}\n<div class="quote-text" dir="auto">{text_html(tweet)[0]}</div>\n'
                f'{self.media(tweet, "quote-media")}{self.extras(tweet)}</div>\n')

    def unavailable(self, tweet):
        return f'<div class="unavailable-box">{link(tweet.get("url"), e(tweet.get("message") or "This tweet is unavailable"))}</div>\n'

    def tweet(self, tweet):
        if tweet.get("type") != "status":
            return f'<div class="timeline-item unavailable">{self.unavailable(tweet)}</div>\n'
        text, replied = text_html(tweet)
        if not replied and (tweet.get("replying_to") or {}).get("screen_name"):
            replied = [tweet["replying_to"]["screen_name"]]
        to = " ".join(link("https://x.com/" + user, "@" + e(user)) for user in replied)
        stats = " ".join(f"<span>{tweet[key]:,} {key}</span>" for key in ("replies", "reposts", "quotes", "likes", "views")
                         if isinstance(tweet.get(key), int))
        return (f'<div class="timeline-item"><div class="tweet-body">\n{self.names(tweet)}\n'
                + (f'<div class="replying-to">Replying to {to}</div>\n' if to else "")
                + f'<div class="tweet-content" dir="auto">{text}</div>\n{self.media(tweet, "attachments")}{self.extras(tweet)}'
                + (self.quote(tweet["quote"]) if tweet.get("quote") else "")
                + f'<div class="tweet-stats">{stats}</div>\n</div></div>\n')

    def render(self, data, now=None):
        status = data["status"]
        main = self.tweet(status)  # first, so that it has first claim on `PAGE_MAX`
        thread = [t for t in data.get("thread") or [] if t]
        place = next((i for i, t in enumerate(thread) if str(t.get("id")) == str(status["id"])), None)
        before, after = (thread[:place], thread[place + 1:]) if place is not None else ([], [])
        earlier, later = ("".join(map(self.tweet, part)) for part in (before, after))
        author = status["author"]
        # NOTE: `content.js` inserts the title's NAME into the popup as raw HTML, so it must contain no markup characters:
        name = html.unescape(" ".join((author.get("name") or "").split())) or author["screen_name"]
        name = name.translate({ord("<"): "‹", ord(">"): "›", ord("&"): "＆"})
        summary = " ".join(html.unescape(status.get("text") or "").split())
        now = now or datetime.now(timezone.utc)
        archived = json.dumps(data, ensure_ascii=False).replace("<", "\\u003c")
        return f"""<!DOCTYPE html>
<html lang="{e(status.get('lang') or 'en')}"><head><!--
 Page saved with tweetArchive.py (FxTwitter API)
 url: {e(status['url']).replace('--', '%2D%2D')}
 saved date: {now:%Y-%m-%d %H:%M:%S} UTC
--><meta charset="utf-8">
<title>{e(name)} (@{e(author['screen_name'])}): "{e(summary[:280])}"</title>
<meta name="viewport" content="width=device-width, initial-scale=1.0">
<meta http-equiv="content-security-policy" content="default-src 'none'; img-src 'self' data:; media-src 'self' data:; style-src 'unsafe-inline'">
<link rel="canonical" href="{e(status['url'])}">
<style>{STYLE}</style></head>
<body><div class="conversation"><div class="main-thread">
<div class="before-tweet">{earlier}</div>
<div id="m" class="main-tweet">{main}</div>
<div class="after-tweet">{later}</div>
</div></div>
<script type="application/json" id="tweet-json">{archived}</script>
</body></html>
"""


def snapshot(url, assets=None):
    """The HTML snapshot of a rewritten tweet URL. (Raises `TweetError`.)"""
    data = get_tweet(URL_PATTERN.fullmatch(url)[1])
    try:
        return Page(assets=assets).render(data)
    except (KeyError, TypeError, AttributeError) as error:
        raise TweetError(7, f"unexpected API response: {error!r}") from error


def store(make, stem):
    """Write `$STEM.html` & its media directory `$STEM/`, once both are complete. MAKE is given an `Assets` & returns the HTML."""
    directory, name = os.path.split(stem)
    os.makedirs(directory, exist_ok=True)
    page, media = f"{directory}/.{name}.unchecked.html", f"{directory}/.{name}.unchecked"
    shutil.rmtree(media, ignore_errors=True)  # left by an interrupted run
    try:
        text = make(Assets(media, stem))
        with open(page, "w", encoding="utf-8", errors="surrogateescape", newline="") as out:
            out.write(text)
        if os.path.isdir(media) and os.listdir(media):
            shutil.rmtree(stem, ignore_errors=True)
            os.replace(media, stem)
        os.replace(page, stem + ".html")
    finally:
        shutil.rmtree(media, ignore_errors=True)
        if os.path.exists(page):
            os.remove(page)
    return stem + ".html"


if __name__ == "__main__":
    if len(sys.argv) != 2 or not re.fullmatch("[0-9]{2,20}", sys.argv[1]):
        sys.exit("Usage: tweetArchive.py TWEET-ID > FILE.html")
    try:
        sys.stdout.write(snapshot(f"http://localhost:8081/i/status/{sys.argv[1]}"))
    except TweetError as failed:
        sys.exit(f"tweetArchive.py: {failed.why}")
