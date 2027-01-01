#!/usr/bin/env python3
"""linkArchive.py: archive a URL through SingleFile and link locally
Author: Gwern Branwen
Date: 2020-02-07 (as the Bash script `linkArchive.sh`; Python since 2026-12-20)
License: CC-0

Archive URLs/PDFs via SingleFile for use with LinkArchive.hs: serialize the page to static HTML and move it to the wiki's
`./doc/www/$DOMAIN/$SHA1($URL).html`; if the MIME type indicates a PDF, download & host that locally instead.
For detailed background on how this is used & the overall design, see </static/build/LinkArchive.hs> &
<https://gwern.net/archiving#preemptive-local-archiving>. Run from the wiki root (the directory containing `doc/www/`).

Arguments:
1. URL: archive this URL normally & preview it in a web browser, or return the existing archive file path
2. --no-preview URL: archive normally and *don't* preview it, or return the existing archive file path
3. --check URL: simply check if a file path already exists, and return it, or the empty string if it doesn't; never does
   any archiving or previewing
4. --dry-run URL: return what would be the file path of a URL if we were to archive it as HTML (`….html`), or `….*` if
   some archive of it already exists.
   This is useful for inserting archive files manually when we do not want to use 'upload.py' to host them as regular
   documents. (For example, we might want to mirror a dangerous web page as part of the local-archive system, but *not*
   expose it to all & sundry. Or we might simply be dealing with very finicky URLs we have to archive manually in some
   way, but which we don't want to do all the work of a full regular hosted document—Twitter links especially; for
   example, we might need to pull a URL out of the IA or Archive.is.)
   WARNING: because --dry-run does no IO, we cannot know if the remote URL might actually be a PDF, and would be stored
   at '$HASH.pdf' instead of '$HASH.html'. The caller is required to know what filetype it is dealing with, and to
   change the extension as appropriate.
   $ linkArchive.py --dry-run "https://x.com/JohSch314/status/1913121983279095831"
   doc/www/x.com/8e93ed7854e0d7d8323cdbc667f946fee6f98d3d.html

The path (relative to the wiki root, plus the URL's `#fragment` if any) is printed to stdout without a newline, and
nothing else ever is; diagnostics go to stderr.

    $ linkArchive.py 'http://www.jacurutu.com/viewtopic.php?p=101694'
    doc/www/www.jacurutu.com/718b0de585ef3dcd778a196fb2b8c842b42c7bc2.html
    $ linkArchive.py 'http://www.jacurutu.com/viewtopic.php?p=101694#p101694'
    doc/www/www.jacurutu.com/718b0de585ef3dcd778a196fb2b8c842b42c7bc2.html#p101694

An archiving run is up to 4 attempts:
1. the live URL;
   (A tweet, `http://localhost:8081/$USER/status/$ID`, is instead rendered from an API by `tweetArchive.py`.)
2. the live URL once more, more patiently, if the failure looks transient (network error, rate-limit/5xx, or a snapshot
   which was rejected: slow pages & bot-check interstitials often clear on a second visit);
3. the newest Internet Archive copy of the URL, then one from the middle of its captured lifetime
   (`linkArchiveCheck.py --wayback`), if the page is dead or cannot be archived live. An IA copy is saved under the
   *original* URL's path, and must pass the same checks as any snapshot.

Exit status: 0 = success (also a `--check` miss, which prints nothing); else that of the failed attempts: the last
transient one if any source failed transiently, otherwise the live URL's.
1/3 = curl failed; 2 = dead (404/410/other 4xx); 7 = rate-limited or server error; 4 = bad PDF; 5 = snapshot rejected;
6 = snapshot empty; 8 = not attempted, because the Internet Archive is refusing us, so try another day. 97 = not run from the wiki root; 98/99 = bad arguments.

The Internet Archive is overburdened, & blocks clients which hurry it (2026-12-31: 8 captures at once got us blocked within minutes, failing
29 links). So all processes together make 1 capture (or index lookup) from it at a time, `IA_PAUSE` seconds apart; and once it refuses a
connection or answers 429, none contacts it again for `IA_BLOCKED` seconds: see `internet_archive`.

Snapshot quality control: a snapshot which 'succeeded' can still be worthless (bot-check interstitials, soft-404s,
login walls, homepage redirects, parked domains, cookie banners frozen over the text, pages blanked by their own saved
JS, truncated PDFs). So every fresh snapshot must pass `linkArchiveCheck.py` (static + rendered checks) before it is
moved into place; a rejected snapshot is deleted & reported as 'Unsuccessful' with the reasons, exactly like a 404.
See that file for the catalogue of failure modes.

Requires: Python 3 standard library; coreutils (`timeout`, `nice`), curl, wget, docker + a SingleFile image tagged
`singlefile`; beside this file, `linkArchiveCheck.py` (which see for its own requirements) & `linkArchive-killsticky.js`;
optionally `compressPDF`, and for previews `x-www-browser` & `php` (`deconstruct_singlefile.php`).
"""
import contextlib
import fcntl
import hashlib
import math
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time
import uuid
from pathlib import Path

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from messages import log_error, log_warning

BUILD = Path(__file__).resolve().parent
CHECKER = str(BUILD / "linkArchiveCheck.py")
USER_AGENT = "Mozilla/5.0 (X11; Ubuntu; Linux x86_64; rv:125.0) Gecko/20100101 Firefox/124.0"
CURL = ["timeout", "80s", "curl", "--max-filesize", "200000000", "--silent"]
MINIMUM = 1024  # bytes; anything smaller is never a real page (a bare 'Access Denied', an empty capture), so stays eligible for recapture
IA_PAUSE = 30  # seconds between the end of one use of the Internet Archive & the start of the next
IA_BLOCKED = 3600  # seconds to leave it alone after it refuses us
OPTIONS = {"--check", "--no-preview", "--dry-run"}


class Failure(Exception):
    """A failed attempt: the exit status which reports it, and why."""

    def __init__(self, status, why=""):
        self.status, self.why = status, why


def run(argv, **options):
    """Run an external tool; returns (exit status, captured output if any). (A missing tool is `timeout`'s exit 127.)"""
    with subprocess.Popen(argv, stdin=subprocess.DEVNULL, **options) as process:
        try:
            output = process.communicate()[0]
        except BaseException:  # killed or interrupted: have `timeout` stop the tool (& Docker its container) instead of orphaning it
            process.terminate()
            raise
    return process.returncode, output


def probe(url, variable, *options):
    """Ask curl for one `--write-out` variable of URL (following redirects); None if the request failed."""
    status, output = run([*CURL, "--user-agent", USER_AGENT, "-H", "Accept: */*", *options, "--write-out", f"%{{{variable}}}",
                 "-L", "-o", "/dev/null", url], stdout=subprocess.PIPE, text=True)
    if status == 7 and is_ia(url):  # could not connect
        raise Failure(8, "the Internet Archive refused the connection")
    return output if status == 0 else None


def is_ia(url):
    return re.match(r"https?://web\.archive\.org/", url) is not None


@contextlib.contextmanager
def internet_archive():
    """Wait for our turn to use the Internet Archive; `Failure` 8, without contacting it, if it has recently refused us."""
    path = Path.home() / ".cache/gwernnet/internet-archive.lock"  # holds the time of the next permitted use
    path.parent.mkdir(parents=True, exist_ok=True)
    with open(path, "a+", encoding="ascii") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        lock.seek(0)
        wait = math.ceil(float(lock.read() or 0) - time.time())
        if wait > IA_PAUSE:
            raise Failure(8, f"the Internet Archive refused us recently; not trying again for {wait}s")
        if wait > 0:
            time.sleep(wait)
        pause = IA_PAUSE
        try:
            yield
        except Failure as failure:
            if failure.status == 8:
                pause = IA_BLOCKED
            raise
        finally:
            lock.truncate(0)
            lock.write(str(time.time() + pause))


def existing(stem):
    """The archive file already saved for STEM (`$STEM.html`, `$STEM.pdf`…), if any."""
    directory, prefix = os.path.split(stem + ".")
    try:
        names = sorted(os.listdir(directory))
    except OSError:
        return None
    paths = (f"{directory}/{name}" for name in names if name.startswith(prefix))
    return next((path for path in paths if os.path.isfile(path)), None)


def save_pdf(url, stem, work, requested):
    """Download URL as a PDF to `$STEM.pdf`."""
    target = f"{work}/download.pdf"
    run(["timeout", "--kill-after=1800s", "1400s", "wget", f"--user-agent={USER_AGENT}", "--quiet", "--output-file=/dev/null",
         url, f"--output-document={target}"])
    # Servers lie, and a former PDF URL may have linkrotted or changed to a HTML landing page:
    # is it a complete, parseable PDF (not a truncated download or an error page with a `.pdf` name)?
    # A Wayback CDX candidate can lack the fragment on the originally requested URL.
    status, problems = run([CHECKER, "--url", requested, target], stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, errors="replace")
    if status != 0:
        raise Failure(4, problems.rstrip("\n"))
    saved = stem + ".pdf"
    os.makedirs(os.path.dirname(saved), exist_ok=True)
    shutil.move(target, saved)
    # OCR & optimize. The PDF is archived either way, so the optional compression's failure is not ours. (`compressPDF`
    # preserves metadata & refuses to 'compress' a PDF to 50× its original size, as happened with one Arxiv PDF.)
    try:
        run(["compressPDF", saved], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
            env={**os.environ, "GWERN_PDF_FRAGMENT": requested.partition("#")[2]})
    except OSError:
        pass
    return saved


def save_html(url, stem, patient, work):
    """Snapshot URL with SingleFile to `$STEM.html`, if the snapshot passes `linkArchiveCheck.py`."""
    target = f"{work}/snapshot.html"
    # Some websites break snapshots if any JS is left in them: the content will display briefly, but then the JS will
    # refresh to an error page. This can be poorly written JS or deliberate anti-archiving. For such websites, we need
    # SingleFile to remove JS from the snapshot entirely. However, we cannot simply match on the domain, because a major
    # offender here is Substack, which is often used under a custom domain and not just 'foo.substack.com' subdomains.
    # So we must do a quick cheap fingerprint check.
    page = run([*CURL, url], stdout=subprocess.PIPE)[1]
    substack = ".substack.com" in url or any(mark in page for mark in (b"https://substackcdn.com", b"https://your.substack.com"))
    # For every other site, scripts are kept by default (some pages need them to display), and removed *per-snapshot*
    # only when needed: if the saved snapshot renders broken with its scripts (they re-run when it is opened from
    # `/doc/www/`, and can blank the page, throw 'Application error', or client-side-route to a homepage/404) but renders
    # fine without them, `linkArchiveCheck.py --repair` strips them from that one file. (In the 2026-12 audit this was
    # the largest single cause of broken snapshots.)
    # https://github.com/gildas-lormeau/SingleFile/blob/master/cli/README.MD (ArchiveBox didn't work out)
    # NOTE: `linkArchive-killsticky.js` is run by SingleFile just before serialization to delete cookie/consent bars,
    # sign-up modals & other fixed-position overlays (and un-stick sticky headers), which otherwise are frozen over the
    # text forever in a static snapshot.
    # NOTE: '--network=host' lets SingleFile inside Docker 'see' servers on localhost. It was for our local Nitter; tweets
    # are archived by `save_tweet` instead since 2026-12-22, so it could be dropped if nothing else needs it.
    # NOTE: `timeout` (not a Python-side timeout, which could only SIGKILL the client) so that Docker gets a SIGTERM
    # to pass on to the container. But that is not enough: `npx` (the container's PID 1) ignores the SIGTERM, even under
    # `--init`, and the SIGKILL 30s later kills only the Docker *client*, orphaning the container, which then runs forever
    # (2026-12-27: one had been burning CPU for 5 days). So we name the container and always force-remove it afterwards.
    container = f"linkArchive-{uuid.uuid4().hex}"
    try:
        with open(target, "wb") as snapshot:
            run(["timeout", "--kill-after=30s", "400s", "nice", "--adjustment=19",
                 "docker", "run", "--rm", "--name", container, "--cpus", "2", "--network=host", "--stop-timeout=15",
                 "--volume", f"{BUILD}/linkArchive-killsticky.js:/linkArchive-killsticky.js:ro",
                 "singlefile", url, "--compress-CSS",
                 "--block-scripts", "true" if substack else "false", "--block-videos", "false", "--block-audios", "false",
                 "--browser-script", "/linkArchive-killsticky.js",
                 "--user-agent", USER_AGENT,
                 # a second, more patient attempt waits longer for the page to load & settle before capturing:
                 "--browser-load-max-time", "60000" if patient else "30000",
                 "--browser-wait-delay", "8000" if patient else "0",
                 "--load-deferred-images-max-idle-time", "3000",
                 "--max-resource-size", "100",
                 "--browser-wait-until", "networkIdle",
                 "--browser-height", "10000"], stdout=snapshot)
    finally:  # (normally `--rm` has already removed it, and this harmlessly fails)
        run(["timeout", "--kill-after=5s", "60s", "docker", "rm", "--force", container], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    if os.path.getsize(target) < MINIMUM:
        raise Failure(6, "snapshot empty or under 1kB")
    # Check for bad snapshots which nevertheless returned validly (error pages, walls, wrong pages, overlays, blank
    # renders…). The check renders the snapshot in the host's Chromium, which (as a snap) cannot read `/tmp/`, so we
    # stage the candidate inside the archive directory under a hidden name which no `$HASH.*` lookup can match, and only
    # rename it once it passes.
    # `--vision` asks a vision LLM (OA API; skipped with a warning if `$OPENAI_API_KEY` is unset) about a screenshot of
    # any snapshot which passes the local checks.
    # `--repair`: if (and only if) the snapshot fails the checks as saved, retry on a copy with its scripts removed, and
    # keep that if it passes.
    directory, name = os.path.split(stem)
    staged = f"{directory}/.{name}.unchecked.html"
    os.makedirs(directory, exist_ok=True)
    try:
        shutil.move(target, staged)
        status, problems = run([CHECKER, "--repair", "--probe", "--vision", "--url", url, staged],
                               stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, errors="replace")
        if status != 0:
            raise Failure(5, "bad snapshot: " + problems.rstrip("\n"))
        os.replace(staged, stem + ".html")
    finally:  # however this attempt ends (rejected, killed, or Ctrl-C), leave neither the staged file nor an empty domain directory:
        if os.path.exists(staged):
            os.remove(staged)
        try:
            os.rmdir(directory)
        except OSError:
            pass
    return stem + ".html"


def save_tweet(url, stem):
    """Render a tweet from the FxTwitter API to `$STEM.html` (& large media to `$STEM/`): see `tweetArchive.py`, which does its own checks."""
    import tweetArchive  # only when needed: every other URL works without it
    try:
        return tweetArchive.store(lambda assets: tweetArchive.snapshot(url, assets), stem)
    except tweetArchive.TweetError as error:
        raise Failure(error.status, error.why) from error


def capture(url, stem, patient, requested):
    """One attempt to archive URL under STEM; returns the path saved, or raises `Failure`."""
    # Tweets: `Config/LinkArchive.hs` rewrites `x.com` to a local Nitter, which no longer exists; the URL is only a name now.
    if re.match(r"http://localhost:8081/[^/?#]+/status(es)?/[0-9]{2,20}([/?#]|$)", url):
        return save_tweet(url, stem)
    # Other X pages (profiles, searches, hashtags) need a login, and FxTwitter cannot render them: a permanent failure (2), so that
    # `LinkArchive.hs` stops retrying them. (Not done in `Config.LinkArchive.whiteList`, which would also hide the ~50 profiles &
    # searches which Nitter did archive.)
    if re.match(r"http://localhost:8081([/?#]|$)", url):
        raise Failure(2, "an X page which is not a tweet cannot be archived")
    # 404? NOTE: Infuriatingly, Nitter domains will lie to curl when we use `--head` requests to be bandwidth-efficient,
    # and will return 404 hits for *everything*. So we have to do a full request just to be sure we aren't being lied to
    # about the status. (Jerks.)
    status = probe(url, "http_code", "--compressed", "-H", "Accept-Language: en-US,en;q=0.5")
    if status is None:
        raise Failure(1)
    # A client/server error means there is nothing worth snapshotting: gone for good (404/410 etc), or for now (429
    # rate-limits & 5xx, which the driver retries).
    # Exception: 401/403 are what bot-blockers (Reddit, Cloudflare, Akamai…) answer to `curl` for pages which a real
    # browser gets fine, so they prove nothing; we go on to the browser capture, and leave it to `linkArchiveCheck.py`
    # to reject the snapshot if it really is a wall.
    if status == "429" and is_ia(url):
        raise Failure(8, "the Internet Archive is rate-limiting us")
    if re.fullmatch("429|5[0-9][0-9]", status):
        raise Failure(7, f"HTTP status: {status}")
    if re.fullmatch("4[0-9][0-9]", status) and status not in ("401", "403"):
        raise Failure(2, f"HTTP status: {status}")
    # Remote HTML, which might actually be a PDF:
    mime = probe(url, "content_type", "--head")
    if mime is None:
        raise Failure(3)
    # a private scratch directory: 2 concurrent archivings of the same URL must not write the same download
    with tempfile.TemporaryDirectory(prefix="linkArchive-") as work:
        if "application/pdf" in mime or any(mark in url for mark in (".pdf", "_pdf", "#pdf", "/pdf/")):
            return save_pdf(url, stem, work, requested)
        return save_html(url, stem, patient, work)


def archive(url, stem):
    """Try each source of URL in turn. Returns (0, path saved, URL it was fetched from), or (exit status, None, None)."""
    statuses = []

    def attempt(source, patient):
        # NOTE: http://export.arxiv.org/help/robots (rewritten only here, to keep the directories & URLs as expected, like `/doc/www/arxiv.org/`)
        if source.startswith("https://arxiv.org/"):
            source = source.replace("arxiv.org", "export.arxiv.org", 1)
        try:
            with internet_archive() if is_ia(source) else contextlib.nullcontext():
                return capture(source, stem, patient, url), source
        except Failure as failure:
            log_warning('web', f"attempt failed ({failure.why})" if failure.why else "attempt failed", source, os.path.basename(stem))
            statuses.append(failure.status)
            return None, None

    saved, source = attempt(url, False)
    if not saved and statuses[0] in (1, 3, 5, 6, 7):
        log_warning('web', f"retrying (attempt exited {statuses[0]})", url)
        time.sleep(20)
        saved, source = attempt(url, True)
    if not saved and not is_ia(url) and not url.startswith("http://localhost:"):
        copies = ""
        try:
            with internet_archive():
                status, copies = run([CHECKER, "--wayback", url], stdout=subprocess.PIPE, text=True)
            if status != 0:  # not the same as having no copies: else, a dead page would be given up on for good
                raise Failure(7, "the Internet Archive's index is unreachable")
        except Failure as failure:
            log_warning('web', f"no Internet Archive lookup ({failure.why})", url)
            statuses.append(failure.status)
        for copy in copies.split():
            log_warning('web', "trying Internet Archive copy", copy, url)
            saved, source = attempt(copy, True)
            if saved:
                break
    if saved:
        return 0, saved, source
    # If no fallback succeeded, report a retryable failure if any source failed transiently. Otherwise retain the live rejection.
    transient = [status for status in statuses if status not in (2, 4)]
    return (transient[-1] if transient else statuses[0]), None, None


def preview(path, anchor, url):
    """Open original vs archived in the web browser so the user can check that it preserved OK, or if it needs to be
    handled manually or the domain blacklisted."""
    # We use `deconstruct_singlefile.php` to either turn into Gwtar archive files (see <https://gwern.net/gwtar>) or
    # explode >5MB .html files from the original monolithic static linearized HTML to a normal HTML file which loads
    # files (put into a subdirectory) including images lazily; this helps avoid the problem where a page may have 100MB+
    # of images/videos, and so opening the SingleFile snapshot at all entails downloading & rendering *all* of it,
    # because it's all inlined into the .html file as data-URI text (which adds insult to injury by adding a lot of
    # text-encoding overhead, bloating it further). This is good for archiving and ensuring all the assets are there, and
    # so it's good to use the monolith as an intermediate, but then maybe parsing it back out to a normal HTML is the
    # version readers ought to actually see…
    try:
        if os.path.getsize(path) >= 5000000:
            run(["php", str(BUILD / "deconstruct_singlefile.php"), "--save-original=0", f"./{path}"], stdout=sys.stderr)
        # detached & silenced: the browser must neither write into our stdout (the result) nor hold our caller's pipe open
        subprocess.Popen(["x-www-browser", f"./{path}{anchor}", url], stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL,
                         stderr=subprocess.DEVNULL, start_new_session=True)
    except OSError as error:
        log_warning('system', "no preview", error)


def main(argv):
    options = [arg for arg in argv if arg in OPTIONS]
    urls = [arg for arg in argv if arg not in OPTIONS]
    if len(argv) not in (1, 2) or any(arg.startswith("-") for arg in urls):
        print("Must have either 1 or 2 arguments (ie. 'url', '--check url', '--no-preview url', or '--dry-run url'), "
              f"one of which is a URL. Received: {' '.join(argv)}", file=sys.stderr)
        return 98
    # NOTE: anchor-handling is tricky. We need to drop everything after '#' because it's technically not part of the
    # filepath/URL—it's only relevant to the web browser. A web browser visiting a URL like "https://foo.com/bar.html#1"
    # is visiting the file "bar.html", *not* "bar.html#1". But we still need to return it as part of the final rewritten path/URL.
    url = urls[0] if len(urls) == 1 else ""
    base, mark, fragment = url.partition("#")
    domain = re.split("[/:]", base)[3] if re.match("https?://", base) else ""
    if domain in ("", ".", ".."):
        print(f"No URL argument in arguments? {' '.join(argv)}", file=sys.stderr)
        return 99
    # Match the existing archive keys, including the newline in the hash input.
    stem = f"doc/www/{domain}/" + hashlib.sha1(os.fsencode(base) + b"\n").hexdigest()
    found = existing(stem)

    if "--dry-run" in options:
        print(stem + (".*" if found else ".html"), end="")
        return 0
    if "--check" in options or (found and os.path.getsize(found) >= MINIMUM):
        if found:  # A miss must return no bytes, even when the URL has a fragment.
            if "--check" not in options and found.endswith(".pdf") and re.search(r"(?:^|&)(?:page|nameddest)=", fragment):
                # The same physical file can be reused for a new, invalid destination.
                status, _ = run([CHECKER, "--url", url, found], stdout=subprocess.DEVNULL)
                if status:
                    return 4
            print(found + mark + fragment, end="")
        return 0
    if not os.path.isdir("doc/www"):
        log_error('file', "no ./doc/www/ here: must be run from the wiki root")
        return 97

    signal.signal(signal.SIGTERM, lambda *_: sys.exit(143))  # so that a kill also cleans up the scratch & staged files
    status, saved, source = archive(url, stem)
    if status != 0:
        return status
    if found and found != saved:  # a tiny corrupt archive of another type would shadow the new one in every later lookup
        os.remove(found)
    if "--no-preview" not in options and saved.endswith(".html"):
        preview(saved, mark + fragment, source)
    # everything successful, so return the filepath of the final result to our caller:
    print(saved + mark + fragment, end="")
    return 0


if __name__ == "__main__":
    try:
        sys.exit(main(sys.argv[1:]))
    except KeyboardInterrupt:
        sys.exit(130)
