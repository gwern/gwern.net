#!/usr/bin/python3 -I
"""gwsed: fixed-string rewrites across the Gwern.net source corpus (code, generated snippets, GTX & Markdown).

    gwsed OLD NEW                edit & verify the sources now, then rewrite the generated annotations in order
    gwsed 'OLD<TAB>NEW'          the same, as 1 quoted TSV pair
    gwsed OLD redirected to NEW  the same, as pasted from the W3C validator
    gwsed --wait                 finish pending annotation edits & report failures; use before consuming generated HTML
    gwsed --sitewide             apply the shared cleanup rules (`Config.Metadata.Sitewide`) synchronously in 1 batch
    gwsed --batch OLD NEW ...    apply ordered literal pairs from sync.sh, including deletions (empty NEW)
    gwsed --batch-prose OLD NEW ...  the same for prose & markup rules: like `--sitewide`, skips Haskell code
    GWSED_SYNC=1 gwsed OLD NEW   wait for earlier edits & do the entire rewrite in the foreground

Exit status: 0 done (a miss is not an error); 1 a search, replacement or lock failed, or `--wait` & the synchronous
modes found recorded background errors; 2 usage (not 2 different non-empty strings on 1 line; `--batch` without
OLD NEW pairs, or with a rule which is empty, has a tab/line-break, or whose NEW contains its OLD); 3 the unsafe
rewrite `http://https://` → `https://`.

A plain HTTP → HTTPS upgrade of 1 URL (NEW is OLD with every `http:` → `https:`) is widened to the whole host
before locking, as `gwhttp` in bash.sh does: `http://HOST` → `https://HOST`, so 1 call updates every URL there.

Scopes (ripgrep, fixed strings, run in ~/wiki so rooted globs are relative to it; hits are filtered by the
substring blacklists below & sorted). Searching finishes before any write.
- `sources`: `*.md`, `/{metadata,haskell,static}/**/*.{gtx,hs,html}` & `~/*.md`, without `/static/build/test/`
  & `/metadata/annotation/`;
- `all` (GWSED_SYNC) & `sitewide` (the union of all rule keys, in 1 search): the same with the annotations;
- `annotations`: `*.{md,gtx,hs,html}` under `metadata/annotation/` (nothing if that is missing or a symlink);
- `json`: `metadata/annotation/*.json` (not `id/`), done whenever the annotations are. There the strings are spelled as in JSON
  (`"` is `\\"`), as a raw replacement with a quote would leave a file which no longer parses;
- `verify`: the case-insensitive report after a source rewrite, over more file types, of the remaining
  case variants of OLD, with grep's highlighting, each line cut to 2,548 bytes.
Never searched: `/metadata/backlinks.hs` (rewriting a target without its group key invalidates the generated
graph) & `metadata/changeMetadata-backup-*/` (recovery copies must survive later literal, batch & site-wide edits).

Keep `metadata/annotation/` in the rewrite, even though its HTML is generated. Normal builds call
`writeAnnotationFragments` in missing-only mode. LinkMetadata.hs checks whether the popup file exists, without
comparing its metadata or renderer version. In app/hakyll.hs, `staticBulk` copies that HTML into the site. A URL
changed in GTX can thus survive in other popups that cite it, even after the next build. Periodic expiry is too
late. `--annotation-rebuild` refreshes popups. Backlinks, similar links & link bibliographies have separate
generators; those files are skipped only in the case-variant report.

A literal rewrite runs `stringReplace OLD NEW FILES…` (in-place, not atomic), then for the sources an explicit
second pass over `metadata/archive.hs` & the case-variant report. Adding `#deepmind` to a URL that already has it
can double the suffix: when NEW contains `OLD#fragment`, 2 cleanup passes `#fragment#fragment` → `#fragment`
follow in the same scope, under the same lock.

Prose rules skip Haskell code (`CODE`), where a string or comment is not prose: on 2026-12-25 the rule for backwards
quotes was found to be editing a message in lintMarkdown.hs, breaking its test after each sync. The generated or
data `/metadata/*.hs` are still cleaned. URLs in code do need updating, so `--batch` & `gwsed OLD NEW` include it.

`--sitewide`/`--batch`: sync.sh used to discard the diagnostics from hundreds of individual gwsed calls. One
fixed-string search finds the union of possible targets; a later rule can only gain a match in a file that an
earlier rule already changed. The hits go to `rewrite_sitewide.py` with the rules (from `sitewide-rewrites.hs`
or the arguments).

Locking & the annotation queue, in `~/.local/state/gwsed` (0700; shared with any Bash gwsed still running):
- `sources.lock` (flock) serialises source edits & is held through publication of the corresponding job. Even a
  source miss must run the annotation search (eg. an HTML-only replacement).
- The source search & replacement hold the Haskell writers' lock (`Metadata.GTXLock`: `flock(2)` on the directory
  `~/wiki/metadata` itself), released before queueing or forking the annotation worker.
- Jobs are `%012d.job` files of 2 NUL-terminated strings (never code), written as `new` & renamed.
- `annotations.lock` keeps A→B, B→C in order even if the second worker starts first. The worker takes it without
  blocking (a burst of edits needs only 1 worker) & after releasing it rechecks for jobs published while it was
  busy, including arrivals between the last directory listing & the unlock. It is detached: own session, HUP
  ignored, no lock or descriptor of the caller's kept, stdin/stdout `/dev/null`, stderr appended to `errors`;
  otherwise command substitutions & the next source edit would block.
- The job being run is `active`. A killed worker may already have edited some files, so its `active` job is
  reported as interrupted & never replayed (it might be a self-containing replacement, eg. adding a fragment).
- A failed job's stderr (`diagnostics`) & a `Failed annotation rewrite` line are appended to `errors`. `--wait`
  (a barrier: it also drains jobs left behind by an interrupted shell) reports them once, keeps them as
  `last-error.log`, & fails the caller before a build.
"""
import contextlib
import fcntl
import glob
import json
import os
import re
import signal
import subprocess
import sys

HOME = os.path.expanduser('~')
WIKI = os.path.join(HOME, 'wiki')
METADATA = os.path.join(WIKI, 'metadata')
ANNOTATIONS = os.path.join(METADATA, 'annotation')
ARCHIVE = os.path.join(METADATA, 'archive.hs')
STATE = os.path.join(HOME, '.local/state/gwsed')
ERRORS = os.path.join(STATE, 'errors')
ACTIVE = os.path.join(STATE, 'active')
DIAGNOSTICS = os.path.join(STATE, 'diagnostics')

# Blacklist temporary files and the rule lists that would rewrite themselves.
EXCLUDE = ['.#', 'static/js/tablesorter.js', 'Config/Metadata/Format.hs', 'Config/Metadata/Sitewide.hs', 'Metadata/URLCruft.hs']
EXCLUDE_SEARCH = EXCLUDE + ['auto.hs', 'metadata/annotation/', 'backlink/']
EXCLUDE_SEARCH_AND_REPLACE = EXCLUDE + [
    'Config/LinkArchive.hs', 'Config/Metadata/Author.hs', 'Config/Metadata/Title.hs', 'Typography.hs', 'Metadata/Format.hs',
    'include/inlined-head.html', 'include/inlined-standalone.html', 'static/build/test/', 'static/build/sitewide-rewrites.hs',
    'Metadata/TagEdit.hs',
    # parsers whose string literals are parts of URLs; on 2026-12-30 sync.sh's 'youtu.be' & '.full-text' rules were found to have broken both:
    'build/Transclude.hs', 'Metadata/DOI.hs',
    # test fixtures, whose URLs are fixed inputs (often deliberately 'bad' ones) & not references to keep current:
    'Config/LinkLiveTestcases.', 'lorem-link.md']  # not: 'static/includes/', 'Utils.hs'
CODE = re.compile(rb'/(static|haskell)/.*\.(hs|tsv)\Z', re.DOTALL)  # skipped by the prose rules, below ~/wiki
JSON = ['-g', '/metadata/annotation/*.json']  # (`*` does not match the '/' of `id/`)
NEVER = ['-g', '!/metadata/backlinks.hs', '-g', '!**/metadata/changeMetadata-backup-*/**']
SOURCES = ['-g', '*.md', '-g', '/{metadata,haskell,static}/**/*.{gtx,hs,html}', '-g', '/static/build/Config/**/*.tsv', '-g', '!/static/build/test/']
VERIFY = ['--ignore-case', '-g', '*.md', '-g', '*.md.txt', '-g', '*.html', '-g', '!**/doc/**/*.html',
          '-g', '/{metadata,haskell}/**/*.{hs,gtx}', '-g', '/static/**/*.{js,css,hs,conf,gtx}', '-g', '/static/build/Config/**/*.tsv',
          '-g', '!**/metadata/annotation/', '-g', '!**/backlink/']
RG = ['rg', '--no-config', '--hidden', '--no-ignore', '--threads', '8', '--encoding', 'none', '--text',
      '--files-with-matches', '--null', '--fixed-strings']
ANNOTATION_SCOPES = ('annotations', 'json')
COMMAND_LINE = 120_000  # bytes of file names per stringReplace/grep call (xargs's default limit is 128KiB)
REPORT_WIDTH = 2548


class SearchFailed(Exception):
    pass


def write(fd, data):
    """Unbuffered, so nothing is duplicated into the worker; a reader which went away must not abort a rewrite."""
    try:
        while data:
            data = data[os.write(fd, data):]
    except OSError:
        pass


def warn(text):
    write(2, os.fsencode(text) + b'\n')


def status(code):
    return 128 - code if code < 0 else code


def json_text(text):
    """How `text` is spelled inside a JSON string (by both aeson & Python)."""
    return json.dumps(text, ensure_ascii=False)[1:-1]


def search(scope, needle):
    """The sorted files (bytes) of a scope which contain `needle` (if that is bytes: any line of it)."""
    globs, exclude, root, extra = SOURCES, EXCLUDE_SEARCH_AND_REPLACE, WIKI + '/', []
    if scope in ANNOTATION_SCOPES:
        if not os.path.isdir(ANNOTATIONS) or os.path.islink(ANNOTATIONS):
            return []
        globs, root = JSON if scope == 'json' else ['-g', '*.{md,gtx,hs,html}'], ANNOTATIONS
    elif scope == 'verify':
        globs, exclude = VERIFY, EXCLUDE_SEARCH
    else:
        if scope == 'sources':
            globs = globs + ['-g', '!/metadata/annotation/']
        extra = sorted(path for path in glob.glob(os.path.join(glob.escape(HOME), '*.md')) if os.path.isfile(path))
    several = isinstance(needle, bytes)
    query = ['--file', '-', '--'] if several else ['--', needle]
    try:  # ripgrep returns 1 for a clean miss; anything else may be a partial listing
        found = subprocess.run(RG + globs + NEVER + query + [root] + extra, cwd=WIKI, stdout=subprocess.PIPE,
                               **({'input': needle} if several else {'stdin': subprocess.DEVNULL}))
    except (OSError, ValueError) as error:
        warn(f'gwsed: {error}')
        raise SearchFailed from error
    if found.returncode not in (0, 1):
        raise SearchFailed
    blacklist = [os.fsencode(part) for part in exclude]
    return sorted(path for path in found.stdout.split(b'\0') if path and not any(part in path for part in blacklist))


def batches(files):
    """Split a file list as `xargs` would, to stay below the kernel's limit on a command line."""
    batch, size = [], 0
    for path in files:
        if batch and size + len(path) + 1 > COMMAND_LINE:
            yield batch
            batch, size = [], 0
        batch.append(path)
        size += len(path) + 1
    if batch:
        yield batch


def each_batch(command, files, **options):
    """Run `command FILES…` per batch as `xargs` did: go on after an ordinary failure, stop at 255, a signal or a missing tool."""
    ok = True
    for batch in batches(files):
        try:
            process = subprocess.Popen(command + batch, stdin=subprocess.DEVNULL, **options)
        except (OSError, ValueError) as error:
            warn(f'gwsed: {command[0]}: {error}')
            return False
        yield process
        code = process.wait()
        ok = ok and code == 0
        if code < 0 or code == 255:
            break
    yield ok


def replace(old, new, files):
    *_, ok = each_batch(['stringReplace', old, new], files)
    return ok


def report(old):
    """Print the lines which still hold a case variant of `old`, highlighted by grep & cut as `cut --characters=1-2548` did."""
    try:
        files = search('verify', old)
    except SearchFailed:
        return False
    for process in each_batch(['grep', '--fixed-strings', '--ignore-case', '--color=always', '--with-filename', '--', old],
                              files, stdout=subprocess.PIPE):
        if isinstance(process, bool):
            return process
        for line in process.stdout:
            write(1, line.removesuffix(b'\n')[:REPORT_WIDTH] + b'\n')


def rewrite(scope, old, new):
    """Run 1 literal rewrite in a scope, & with the annotations in their JSON; False if anything failed (some files may then already be rewritten)."""
    if not rewrite_scope(scope, old, new):
        return False
    return scope not in ('annotations', 'all') or rewrite_scope('json', json_text(old), json_text(new))


def rewrite_scope(scope, old, new):
    try:
        files = search(scope, old)
    except SearchFailed:
        warn(f'Search failed; not rewriting {scope}.')
        return False
    if not files:
        if scope == 'sources':
            warn('No matches in sources. Checking annotations in the background.')
        elif scope == 'all':
            warn('No matches; exiting while doing nothing.')
        return True
    if scope not in ANNOTATION_SCOPES:
        write(1, b'Replacing in: ' + b''.join(path + b'\n' for path in files))
    if not replace(old, new, files):
        return False
    if scope not in ANNOTATION_SCOPES and not (replace(old, new, [os.fsencode(ARCHIVE)]) and report(old)):
        return False
    if re.search(re.escape(old) + '#.', new, re.DOTALL):
        doubled = '#' + new.rpartition('#')[2]
        return rewrite_scope(scope, doubled * 2, doubled) and rewrite_scope(scope, doubled * 2, doubled)
    return True


def rewrite_sitewide(arguments):
    """`--sitewide`, `--batch OLD NEW …` or `--batch-prose OLD NEW …`: 1 search for every key, then `rewrite_sitewide.py` on the hits; an exit status."""
    if not os.path.isdir(WIKI):
        warn(f'gwsed: {WIKI}: not a directory')
        return 1
    options = [] if arguments[0] == '--sitewide' else ['--batch']
    try:
        if options:
            pairs = arguments[1:]
            if not pairs or len(pairs) % 2:
                warn('gwsed: expected OLD NEW pairs')
                return 2
            rules = list(zip(pairs[::2], pairs[1::2]))
            if any(not old or re.search('[\t\r\n]', old + new) or old in new for old, new in rules):
                warn('gwsed: invalid literal rule')
                return 2
            rules = os.fsencode('\n'.join(f'{old}\t{new}' for old, new in rules))
        else:
            listed = subprocess.run(['runghc', '-i./static/build', './static/build/sitewide-rewrites.hs'], cwd=WIKI,
                                    stdin=subprocess.DEVNULL, stdout=subprocess.PIPE)
            if listed.returncode != 0:
                return 1
            rules = listed.stdout.replace(b'\0', b'').rstrip(b'\n')
        if not rules:
            warn('gwsed: empty site-wide rule list')
            return 1
        try:
            keys = [line.split(b'\t')[0] for line in rules.split(b'\n')]
            files = search('sitewide', b''.join(key + b'\n' for key in keys))
            files += search('json', b''.join(os.fsencode(json_text(os.fsdecode(key))) + b'\n' for key in keys))
        except SearchFailed:
            warn('gwsed: site-wide search failed before rewriting')
            return 1
        if arguments[0] != '--batch':
            files = [path for path in files if not CODE.match(path.removeprefix(os.fsencode(WIKI)))]
        if not files:
            return 0
        return status(subprocess.run([sys.executable, './static/build/rewrite_sitewide.py', rules] + options, cwd=WIKI,
                                     input=b''.join(path + b'\0' for path in files)).returncode)
    except (OSError, ValueError) as error:
        warn(f'gwsed: {error}')
        return 1


# Locks & the annotation queue

def flock(path, flags=os.O_WRONLY | os.O_APPEND | os.O_CREAT, nonblock=False):
    """An exclusive `flock(2)` (the lock of `flock(1)` & `Metadata.GTXLock`, not a POSIX record lock); None if busy."""
    fd = os.open(path, flags, 0o600)
    try:
        fcntl.flock(fd, fcntl.LOCK_EX | (fcntl.LOCK_NB if nonblock else 0))
    except BlockingIOError:
        os.close(fd)
        return None
    except BaseException:
        os.close(fd)
        raise
    return fd


def with_gtx_lock(action, *arguments):
    """Match the Haskell writers' directory flock. Cover discovery as well as replacement."""
    try:
        fd = flock(METADATA, os.O_RDONLY)
    except OSError as error:
        warn(f'gwsed: {METADATA}: {error.strerror}')
        return 1
    try:
        return action(*arguments)
    finally:
        os.close(fd)


def shell_quote(text):
    """Bash's `printf %q`, which the messages in `errors` have always used."""
    if not text:
        return "''"
    if any(ord(c) < 0x20 or 0x7f <= ord(c) < 0xa0 or 0xdc80 <= ord(c) <= 0xdcff for c in text):
        named = {'\a': '\\a', '\b': '\\b', '\t': '\\t', '\n': '\\n', '\v': '\\v', '\f': '\\f', '\r': '\\r', '\x1b': '\\E',
                 '\\': '\\\\', "'": "\\'"}
        return "$'" + ''.join(named.get(c) or (c if c.isascii() and c.isprintable() or (ord(c) >= 0xa0 and not 0xdc80 <= ord(c) <= 0xdcff)
                                               else ''.join(f'\\{byte:03o}' for byte in os.fsencode(c))) for c in text) + "'"
    return ''.join('\\' + c if c in ' !"$&\'()*,;<>?[\\]^`{|}' or (c == '#' and i == 0) or (c == '~' and (i == 0 or text[i - 1] in '=:'))
                   else c for i, c in enumerate(text))


def read_job(path):
    with open(path, 'rb') as file:
        fields = file.read().split(b'\0')
    return [os.fsdecode(field) for field in (fields[:-1] if fields[-1] == b'' else fields)]


def append_errors(data):
    with open(os.open(ERRORS, os.O_WRONLY | os.O_APPEND | os.O_CREAT, 0o600), 'wb') as file:
        file.write(data)  # (not `write`: a failure which cannot be recorded must stop the drain)


def record(event, rule):
    """1 line per pair of strings, as the shell's `printf '… %q → %q\\n' "${rule[@]}"` printed a malformed job."""
    rule = rule + [''] * (len(rule) % 2 or (2 if not rule else 0))
    append_errors(b''.join(os.fsencode(f'{event} annotation rewrite: {shell_quote(old)} → {shell_quote(new)}\n')
                           for old, new in zip(rule[::2], rule[1::2])))


@contextlib.contextmanager
def stderr_to(path):
    """Send this process's & its children's stderr to a (truncated) file meanwhile."""
    fd, saved = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600), os.dup(2)
    os.dup2(fd, 2)
    os.close(fd)
    try:
        yield
    finally:
        os.dup2(saved, 2)
        os.close(saved)


def jobs():
    return sorted(glob.glob(os.path.join(glob.escape(STATE), '*.job')))


def queue_annotation(old, new):
    pending, last = jobs(), '0'
    if pending:
        last = os.path.basename(pending[-1]).removesuffix('.job')
        if not re.fullmatch('[0-9]+', last):
            raise ValueError(f'unexpected job file {pending[-1]}')
    fresh = os.path.join(STATE, 'new')
    fd = os.open(fresh, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
    try:
        data = os.fsencode(old) + b'\0' + os.fsencode(new) + b'\0'
        if os.write(fd, data) != len(data):
            raise OSError('short write')
    finally:
        os.close(fd)
    os.rename(fresh, os.path.join(STATE, f'{int(last) + 1:012d}.job'))


def drain_annotations(nonblock=False):
    """Run the queued annotation rewrites in order; False if the lock is busy (`nonblock`) or the queue is unusable."""
    try:
        lock = flock(os.path.join(STATE, 'annotations.lock'), nonblock=nonblock)
        if lock is None:
            return False
        try:
            if os.path.isfile(ACTIVE):
                record('Interrupted', read_job(ACTIVE))
                os.remove(ACTIVE)
            for job in jobs():
                os.rename(job, ACTIVE)
                rule, ok = read_job(ACTIVE), False
                if len(rule) == 2:
                    try:
                        with stderr_to(DIAGNOSTICS):
                            ok = rewrite('annotations', *rule)
                    except (OSError, ValueError) as error:
                        warn(f'gwsed: {error}')
                if not ok:
                    if os.path.exists(DIAGNOSTICS):  # (as before, a stale one for a malformed job)
                        with open(DIAGNOSTICS, 'rb') as file:
                            append_errors(file.read())
                    record('Failed', rule)
                os.remove(ACTIVE)
        finally:
            os.close(lock)
    except OSError as error:
        warn(f'gwsed: {error}')
        return False
    return True


def wait_annotations():
    """The barrier: drain, then report recorded failures once, keeping them in `last-error.log`."""
    if not drain_annotations():
        return 1
    try:
        if os.path.exists(ERRORS) and os.path.getsize(ERRORS) > 0:
            latest = os.path.join(STATE, 'last-error.log')
            os.rename(ERRORS, latest)
            with open(latest, 'rb') as file:
                write(2, file.read())
            return 1
    except OSError as error:
        warn(f'gwsed: {error}')
        return 1
    return 0


def start_worker(sources_lock):
    """Fork the detached annotation worker (see the header); returns in the caller at once."""
    stderr = os.open(ERRORS, os.O_WRONLY | os.O_APPEND | os.O_CREAT, 0o600)
    child = os.fork()
    if child:
        os.close(stderr)
        os.waitpid(child, 0)
        return
    code = 1
    try:
        os.setsid()
        if os.fork():
            os._exit(0)
        signal.signal(signal.SIGHUP, signal.SIG_IGN)
        null = os.open(os.devnull, os.O_RDWR)
        os.dup2(null, 0)
        os.dup2(null, 1)
        os.dup2(stderr, 2)
        os.closerange(3, max(os.sysconf('SC_OPEN_MAX'), sources_lock + 1))
        while drain_annotations(nonblock=True) and jobs():
            pass
        code = 0
    except BaseException as error:  # the caller is gone: `errors` is the only place left to say so
        warn(f'gwsed: annotation worker: {error!r}')
    finally:
        os._exit(code)


def run_rewrite(arguments):
    """Serialise source edits and publish jobs atomically. `[]` is `--wait`."""
    try:
        previous = os.umask(0o077)
        try:
            os.makedirs(STATE, exist_ok=True)
        finally:
            os.umask(previous)
        sources_lock = flock(os.path.join(STATE, 'sources.lock'))
    except OSError as error:
        warn(f'gwsed: {error}')
        return 1
    if not arguments:
        return wait_annotations()
    if arguments[0] in ('--batch', '--batch-prose', '--sitewide'):
        return wait_annotations() or with_gtx_lock(rewrite_sitewide, arguments)
    if os.environ.get('GWSED_SYNC') == '1':
        return wait_annotations() or with_gtx_lock(lambda: 0 if rewrite('all', *arguments) else 1)
    try:
        if os.path.getsize(ERRORS) > 0:
            warn('gwsed: background errors. Run gwsed --wait for details.')
    except OSError:
        pass
    if with_gtx_lock(lambda: 0 if rewrite('sources', *arguments) else 1) != 0:
        return 1
    try:
        queue_annotation(*arguments)
    except (OSError, ValueError) as error:
        warn(f'gwsed: {error}\ngwsed: could not queue annotation rewrite.')
        return 1
    try:
        start_worker(sources_lock)
    except OSError as error:
        warn(f'gwsed: could not start the annotation worker ({error}); `gwsed --wait` will run the queued rewrite.')
        return 1
    return 0


def literal(old, new):
    if old == new:
        warn('Expected two different strings, a TSV pair, or --wait.')
        return 2
    if not old or re.search('[\r\n]', old + new):
        warn('Empty search string or line break in arguments; not rewriting.')
        return 2
    if (old, new) == ('http://https://', 'https://'):
        warn('Unsafe rewrite specified, erroring out.')
        return 3
    # Delegate plain HTTP upgrades to the whole domain before locking (`gwhttp`: the host after any `user@`,
    # by the same loose pattern), so a single invocation updates every URL on that host.
    if 'http://' in old and 'https://' in new and new == old.replace('http:', 'https:'):
        host = 'http://' + re.sub(r'[^/]*//([^@]*@)?([^:/]*).*', r'\2', old, count=1)
        if old != host:
            return literal(host, host.replace('http:', 'https:'))
    return run_rewrite([old, new])


def main(arguments):
    signal.signal(signal.SIGINT, signal.SIG_DFL)  # die as the shell script did, releasing the locks
    if arguments == ['--sitewide'] or arguments[:1] in (['--batch'], ['--batch-prose']):
        return run_rewrite(arguments)
    if arguments == ['--wait']:
        return run_rewrite([])
    if len(arguments) == 1 and '\t' in arguments[0]:  # one quoted TSV pair is equivalent to two separate arguments
        old, new = arguments[0].split('\t', 1)
        if not old or not new or re.search('[\t\r\n]', new) or re.search('[\r\n]', old):
            warn('Expected exactly two nonempty tab-separated fields on one line.')
            return 2
        arguments = [old, new]
    if len(arguments) == 4 and arguments[1:3] == ['redirected', 'to']:  # "OLD redirected to NEW" from the W3C validator
        arguments = [arguments[0], arguments[3]]
    if len(arguments) != 2:
        warn('Expected two different strings, a TSV pair, or --wait.')
        return 2
    return literal(*arguments)


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
