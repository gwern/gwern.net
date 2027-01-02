#!/usr/bin/python3 -I
"""Split an overloaded tag: retag & retitle its items, add the new tags, & move the files, from a directory of decisions

    tag-split.py check PLAN                check the decisions, count each tag, & write PLAN/{moves,pages}.tsv & PLAN/affected.txt
    tag-split.py apply PLAN                `check`, then do it all
    tag-split.py verify PLAN               compare the result with the decisions & with the backup
    tag-split.py metadata PLAN SRC DST     edit only the GTX files of the directory SRC, writing them to DST

The checklist for a split is "Splitting a tag" in the Manual of Style (style-guide-annotations); this does the mechanical
half. PLAN is a private scratch directory, of tab-separated files (only `tags.tsv` & `items.tsv` are required):

- `tags.tsv`: `TAG  DISPLAY NAME  ALIASES  SHORTCUTS`, the last 2 space-separated. A shortcut `foo` makes `/foo` redirect to
  the tag page. A tag which already exists has an empty display name, & is listed only to give it aliases: when a new
  tag makes a short name ambiguous, pin the name so.
- `items.tsv`: `URL  EDITS`, like `/doc/a/x.pdf  -a +a/b +c`. The order matters: a file which must move goes to the
  directory of its 1st `+` tag. Ancestors of a tag are dropped, so `+a/b` implies `-a`.
- `fields.tsv`: `URL  TITLE  AUTHOR  DATE`; empty fields are left alone. An item whose metadata was only automatic
  (`auto.gtx`, untracked) moves to `half.gtx`. If its surname & year are now those of another item, it gets an explicit ID.
- `renames.tsv`: `OLD TAG  NEW TAG`: a tag which moves with all its sub-tags, items & files, like `a/b  a/c/b`. Its names &
  aliases follow it, & the old path remains as an alias & a redirect. Edits in `items.tsv` use the new path, except `-`.
- `crosstags.tsv`: `TAG  TAG`: the page of each is tagged with the other.
- `files.tsv`: `OLD  NEW`, for a file which should be renamed, or go elsewhere than to its 1st new tag.

What is easy to get wrong by hand, & is therefore done or checked here:

- A file's directory is an implicit tag: a file in `doc/a/` which loses `a`, or gets `a/b`, still shows `a` until it is
  moved. `auto.gtx` does not list the implicit tag; the other files may.
- A tag exists only once `doc/TAG/index.md` does, so those (generated, ignored by git) are created first.
- Moves are by `gwmv --batch`, which wants every file whose name extends that of a moved one (video posters).
- `gwsed` does not rewrite the lists of expected redirects (`redirect-regressions.tsv`, `site_live.tsv`), nor that of the
  items whose DOI was checked (`crossref-checked.txt`).
  Nor does it search hosted HTML (`doc/**/*.html`): links there are left to the redirects.
- Nothing is changed while `sync.sh` runs, or if any check fails. The GTX files are first copied to PLAN/backup/.

It neither builds, nor tests, nor commits. Afterwards: build & run the tests, regenerate the directories of
PLAN/affected.txt with `generateDirectory`, run `checkMetadata`. To commit only your own changes when the GTX files
also have someone else's, run `metadata` on those of HEAD. CC0.
"""
import collections
import contextlib
import fcntl
import html
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import time

BUILD = Path(__file__).resolve().parent
sys.path.insert(0, str(BUILD))
from messages import log_error, log_info, log_warning  # noqa: E402

WIKI = Path.home() / 'wiki'
METADATA = WIKI / 'metadata'
TAGS = WIKI / 'static/build/Config/Tags.hs'
REDIRECTS = WIKI / 'static/nginx/redirect'
TRACKED = ('me', 'full', 'half')  # in order of precedence; then `auto`
URL, TITLE, AUTHOR, DATE, CREATED, KV, TAGLINE, ABSTRACT = range(8)
NAME = re.compile(r'\n  , \("([^"]+)", +"([^\n]*)"\)(?=\n)')
STOPWORDS = set('the a an of and to in on re r was is not i with for s t at some these do this if how by'.split())


def table(path, columns):
    """The rows of a TSV, padded with empty fields."""
    rows = [line.split('\t') for line in path.read_text().split('\n') if line.strip()] if path.exists() else []
    for row in rows:
        if len(row) > columns:
            raise SystemExit(f'{path}: more than {columns} fields: {row}')
    return [[field.strip() for field in row] + [''] * (columns - len(row)) for row in rows]


def parse(text):
    """GTX records are joined by `---` lines; only the 1st begins with its own."""
    return text.split('\n---\n')


def fields(record):
    return record.removeprefix('---\n').split('\n')


def read(path):
    if not path.exists():
        return ''
    with open(path, encoding='utf-8', newline='') as file:  # `newline`: change no line endings
        return file.read()


def write(path, text):
    temporary = path.with_name(path.name + '.tmp')
    with open(temporary, 'w', encoding='utf-8', newline='') as file:
        file.write(text)
    if path.exists():
        shutil.copymode(path, temporary)
    os.replace(temporary, path)


def directory(url):
    """The implicit tag of a file."""
    match = re.match(r'/doc/(.+)/[^/]+$', url.split('#')[0])
    return match[1] if match and not match[0].endswith('/index') else None


def plain(title):
    return html.unescape(re.sub(r'<[^>]+>', '', title))


def records(texts):
    """URL → (file, fields), by precedence."""
    found = {}
    for name in (*TRACKED, 'auto'):
        for record in parse(texts.get(name, '')):
            line = fields(record)
            if len(line) > TAGLINE:
                found.setdefault(line[URL], (name, line))
    return found


def all_tags(url, line):
    return set(line[TAGLINE].split()) | ({directory(url)} - {None})


def prune(tags):
    return {tag for tag in tags if not any(other.startswith(tag + '/') for other in tags)}


def slug(text):
    return re.sub(r'[^a-z0-9]+', '-', text.lower().replace('’', '')).strip('-')


def citation(author, date):
    """The surnames & year of the automatic ID, or ''."""
    names = [re.sub(r'\[.*?\]|\(.*?\)|#.*', '', name).strip() for name in plain(author).split(', ')]
    names = [name.split(' ')[-1] for name in names if name]
    if not names or not date:
        return ''
    return slug(names[0] + '-et-al' if len(names) > 2 else '-'.join(names)) + '-' + date[:4]


class Plan:
    def __init__(self, path):
        self.path = Path(path)
        for name in ('tags.tsv', 'items.tsv'):
            if not (self.path / name).is_file():
                raise SystemExit(f'{self.path / name} does not exist.')
        self.backup = self.path / 'backup'
        self.tags = {tag: (name, aliases.split(), shortcuts.split())
                     for tag, name, aliases, shortcuts in table(self.path / 'tags.tsv', 4)}
        self.new = [tag for tag, (name, _, _) in self.tags.items() if name]
        rows = table(self.path / 'items.tsv', 2)
        self.items = {url: edits.split() for url, edits in rows}
        self.fields = {row[0]: row[1:] for row in table(self.path / 'fields.tsv', 4)}
        self.crosstags = [tuple(row) for row in table(self.path / 'crosstags.tsv', 2)]
        self.files = {old: new for old, new in table(self.path / 'files.tsv', 2)}
        self.renames = dict(table(self.path / 'renames.tsv', 2))
        self.repeated = [url for url, n in collections.Counter(row[0] for row in rows).items() if n > 1]
        # The metadata as it was before `apply`, so that every command says the same after it as before it.
        source = self.backup if self.backup.exists() else METADATA
        self.before = {name: read(source / f'{name}.gtx') for name in (*TRACKED, 'auto')}
        self.old = records(self.before)
        pages = [url[5:-6] for url in self.old if re.fullmatch(r'/doc/.+/index', url)]
        pages += [str(page.parent.relative_to(WIKI / 'doc')) for old in self.renames for page in (WIKI / 'doc' / old).rglob('index.md')]
        self.pages = {f'/doc/{tag}/index': f'/doc/{self.renamed(tag)}/index' for tag in pages if self.renamed(tag) != tag}
        for url, (_, line) in self.old.items():
            if any(self.renamed(tag) != tag for tag in all_tags(url, line)):
                self.items.setdefault(url, [])
        self.names = {self.renamed(tag): name for tag, name in NAME.findall(read(TAGS))} | {tag: self.tags[tag][0] for tag in self.new}
        self.moves = {}

    def renamed(self, tag):
        old = next((old for old in self.renames if (tag + '/').startswith(old + '/')), None)
        return self.renames[old] + tag[len(old):] if old else tag

    def new_tags(self, url, current):
        edits = self.items.get(url, [])
        tags = current - {edit[1:] for edit in edits if edit[0] == '-'} | {edit[1:] for edit in edits if edit[0] == '+'}
        new = {self.renamed(tag) for tag in tags}
        return prune(new) if edits or new != tags else tags

    def plan_moves(self):
        """Every file whose directory is no longer one of its tags, with the files whose names extend its own."""
        moves, problems = dict(self.files), []
        for url, edits in self.items.items():
            old, folder = url.split('#')[0], directory(url)
            if not folder or old in moves or (old != url and old in self.items) or url not in self.old:
                continue
            tags = self.new_tags(url, all_tags(url, self.old[url][1]))
            if folder in tags:
                continue
            target = self.renamed(folder) if self.renamed(folder) in tags else next((edit[1:] for edit in edits if edit[0] == '+'), None)
            if not target:
                problems.append(f'{old} loses the tag of its directory, & has no new one: say in files.tsv where it goes')
                continue
            moves[old] = f'/doc/{target}/{os.path.basename(old)}'
        for old, new in list(moves.items()):  # a transcript: the URL of `/doc/a/x.md` is `/doc/a/x`
            if not re.search(r'\.[a-z0-9]+$', old) and any(os.path.isfile(f'{WIKI}{path}.md') for path in (old, new)):
                self.pages[old] = new
                moves[f'{old}.md'] = f'{moves.pop(old)}.md'
        for tag in self.renames:  # including files without metadata
            for path in sorted((WIKI / 'doc' / tag).rglob('*')):
                if path.is_file() and path.name != 'index.md':
                    old = '/' + str(path.relative_to(WIKI))
                    moves.setdefault(old, f'/doc/{self.renamed(directory(old))}/{path.name}')
        for old, new in list(moves.items()):  # video posters, etc.
            folder, name = os.path.split(old)
            if os.path.isdir(f'{WIKI}{folder}'):
                for other in os.listdir(f'{WIKI}{folder}'):
                    if other.startswith(name) and other != name:
                        moves.setdefault(f'{folder}/{other}', new + other[len(name):])
        self.moves = moves
        return problems

    def moved(self, url):
        path, hash_, fragment = url.partition('#')
        return self.moves.get(path, self.pages.get(path, path)) + hash_ + fragment

    def check(self):
        """Every problem, as a list."""
        problems = [f'{url} is in items.tsv twice' for url in self.repeated]
        known = {str(path.parent.relative_to(WIKI / 'doc')) for path in (WIKI / 'doc').rglob('index.md')} if (WIKI / 'doc').exists() else set()
        problems += [f'{old} (renames.tsv) is not a tag' for old in self.renames if not self.backup.exists() and old not in known]
        problems += [f'{new} (renames.tsv) exists already' for new in self.renames.values() if not self.backup.exists() and new in known]
        known = {self.renamed(tag) for tag in known} | set(self.new)
        used = {edit[1:] for edits in self.items.values() for edit in edits if edit[0] == '+'}
        used |= {tag for pair in self.crosstags for tag in pair} | set(self.tags)
        problems += [f'the tag {tag} does not exist, & is not named in tags.tsv' for tag in sorted(used - known)]
        problems += [f'{tag} is not lowercase letters, digits & hyphens' for tag in self.new if not re.fullmatch(r'[a-z0-9-]+(/[a-z0-9-]+)*', tag)]
        for url, edits in self.items.items():
            problems += [f'{url}: {edit!r} is not `+tag` or `-tag`' for edit in edits if edit[0] not in '+-']
            if url not in self.old:
                problems.append(f'{url} has no metadata')
                continue
            tags = all_tags(url, self.old[url][1])
            problems += [f'{url} does not have the tag {edit[1:]}' for edit in edits if edit[0] == '-' and edit[1:] not in tags]
            if not self.new_tags(url, tags):
                problems.append(f'{url} would have no tags')
        problems += [f'{url} (fields.tsv) has no metadata' for url in self.fields if url not in self.old]
        problems += [f'{url}: {date!r} is not a date' for url, (_, _, date) in self.fields.items() if not re.fullmatch(r'(\d{4}(-\d\d){0,2})?', date)]
        problems += self.plan_moves()
        if not self.backup.exists():
            problems += self.check_names() + self.check_moves()
        return problems

    def check_moves(self):
        problems = [f'{old} does not exist' for old in self.moves if not os.path.isfile(f'{WIKI}{old}')]
        problems += [f'{new} exists already' for new in self.moves.values() if os.path.exists(f'{WIKI}{new}')]
        return problems + [f'{new} is the target of {n} files' for new, n in collections.Counter(self.moves.values()).items() if n > 1]

    def check_names(self):
        source, problems = read(TAGS), []
        existing = {self.renamed(tag): name for tag, name in NAME.findall(source)}
        problems += [f'{tag} has a display name already' for tag in self.new if tag in existing]
        shown = collections.Counter([*existing.values(), *(self.tags[tag][0] for tag in self.new)])
        problems += [f'the display name {self.tags[tag][0]!r} is used twice' for tag in self.new if shown[self.tags[tag][0]] > 1]
        aliases = collections.Counter(alias for _, names, _ in self.tags.values() for alias in names)
        problems += [f'the alias {alias} is given to {n} tags' for alias, n in aliases.items() if n > 1]
        for tag in self.new:
            last = tag.split('/')[-1]
            rivals = [other for other in self.names if other != tag and other.split('/')[-1] == last]
            if rivals and last not in aliases and not (WIKI / 'doc' / last / 'index.md').exists() and not re.search(rf'\("{re.escape(last)}" *, *"', source):
                problems.append(f'`{last}` could now mean {tag} or {" or ".join(rivals)}: pin it, as an alias of one of them')
        rules = self.rules()
        for _, _, shortcuts in self.tags.values():
            for shortcut in shortcuts:
                taken = next((rule for regex, rule in rules if regex.match('/' + shortcut)), None)
                if taken or (WIKI / f'{shortcut}.md').exists() or (WIKI / shortcut).exists():
                    problems.append(f'/{shortcut} is taken: {taken or "it is a page"}')
        return problems

    @staticmethod
    def rules():
        found = []
        for rule in re.findall(r'^"~\^.*$', read(REDIRECTS / 'move.conf') + '\n' + read(REDIRECTS / 'broken.conf'), re.MULTILINE):
            if '" "/404' in rule:  # a catch-all for junk URLs: shortcuts go before it
                continue
            with contextlib.suppress(re.error):  # a few use syntax which Python lacks
                found.append((re.compile(rule.split('" "')[0][2:]), rule))
        return found

    def ids(self):
        """Explicit IDs for the items whose new author or date makes their automatic ID that of another item."""
        lines = {url: self.edited(url, list(line)) for url, (_, line) in self.old.items() if not url.endswith('/index')}
        same, used, ids = collections.defaultdict(list), set(), {}
        for url, line in lines.items():
            used |= set(re.findall(r'"id","([^"]+)"', line[KV]))
            if base := citation(line[AUTHOR], line[DATE]):
                same[base].append(url)
        for base, urls in same.items():
            for url in urls if len(urls) > 1 else []:
                if not any(self.fields.get(url, ['', '', ''])[1:]) or '"id"' in lines[url][KV]:
                    continue
                words = [word for word in slug(plain(lines[url][TITLE])).split('-') if word not in STOPWORDS][:3] or ['item']
                name = candidate = '-'.join([base, *words])
                count = 1
                while candidate in used:
                    count += 1
                    candidate = f'{name}-{count}'
                used.add(candidate)
                ids[url] = candidate
        return ids

    def edited(self, url, line):
        for index, value in zip((TITLE, AUTHOR, DATE), self.fields.get(url, [])):
            if value:
                line[index] = value
        if url in self.fields and line[CREATED] and line[DATE] and line[CREATED] < line[DATE]:
            line[CREATED] = line[DATE] # never blank it: the next sync would stamp the old item with today's date, as new
        return line

    def retag(self, texts):
        """The GTX files `texts` (name → contents) with every edit except the moves, which change URLs, not records."""
        ids, output = self.ids(), {name: parse(text) for name, text in texts.items()}
        promoted = [url for url in self.fields if self.old[url][0] == 'auto']

        def edit(url, line, name):
            line = self.edited(url, line)
            if url in ids:
                line[KV] = line[KV] or f'[("id","{ids[url]}")]'
            if url in self.items:
                explicit, folder = set(line[TAGLINE].split()), directory(url)
                tags = self.new_tags(url, all_tags(url, line))
                if folder and (name == 'auto' or folder not in explicit):
                    tags -= {directory(self.moved(url))}
                line[TAGLINE] = ' '.join(sorted(tags))
            return line

        for name, rows in output.items():
            kept = []
            for record in rows:
                line = fields(record)
                url = line[URL]
                if name == 'auto' and url in promoted:
                    continue
                if len(line) > TAGLINE and (url in self.items or url in self.fields):
                    record = ('---\n' if record.startswith('---\n') else '') + '\n'.join(edit(url, line, name))
                kept.append(record)
            output[name] = kept
        have = {fields(record)[URL] for record in output['half']}
        # The last record ends the file with a newline, so new ones go before it.
        output['half'][-1:-1] = ['\n'.join(edit(url, list(self.old[url][1]), 'auto')) for url in promoted if url not in have]
        self.crosstag(output)
        return {name: '\n---\n'.join(rows) for name, rows in output.items()}

    def crosstag(self, output):
        """Tag pages have records too, usually automatic; those become hand-made, keeping their text (a table of contents)."""
        before = {new: old for old, new in self.pages.items()}
        for pair in self.crosstags:
            for tag, other in (pair, pair[::-1]):
                url = before.get(f'/doc/{tag}/index', f'/doc/{tag}/index')
                found = next(((name, i) for name in TRACKED for i, record in enumerate(output.get(name, [])) if fields(record)[URL] == url), None)
                if not found:
                    line = list(self.old[url][1]) if url in self.old else [url, '', '', '', time.strftime('%Y-%m-%d'), '', '', '']
                    line[TITLE] = line[TITLE] if line[TITLE].startswith('‘') else f'‘{self.names.get(tag, tag.split("/")[-1])}’ tag'
                    output['half'].insert(len(output['half']) - 1, '\n'.join(line))
                    found = ('half', len(output['half']) - 2)
                    if 'auto' in output:
                        output['auto'] = [record for record in output['auto'] if fields(record)[URL] != url]
                name, i = found
                line = fields(output[name][i])
                line[TAGLINE] = ' '.join(sorted(prune(set(line[TAGLINE].split()) | {other})))
                output[name][i] = ('---\n' if output[name][i].startswith('---\n') else '') + '\n'.join(line)

    def name_tags(self, source):
        """Tags.hs with the display names (a tag must come before its ancestors, or last if they have none) & aliases."""
        tags = sorted({tag for old in self.renames for tag in re.findall(rf'"({re.escape(old)}(?:/[a-z0-9/-]+)?)"', source)})
        source = re.sub(r'"([a-z0-9/-]+)"', lambda match: f'"{self.renamed(match[1])}"', source)
        for tag in sorted(self.new, key=lambda tag: (tag.count('/'), tag)):
            named = list(NAME.finditer(source))
            ancestors = [match for match in named if tag.startswith(match[1] + '/')]
            position = max(ancestors, key=lambda match: len(match[1])).start() if ancestors else named[-1].end()
            source = f'{source[:position]}\n  , ("{tag}", "{self.tags[tag][0]}"){source[position:]}'
        lines, skipped = [f'   -- synonyms & pinned short names from the {time.strftime("%Y-%m-%d")} split of {self.root()}'], []
        for tag, aliases in [(tag, aliases) for tag, (_, aliases, _) in self.tags.items()] + [(self.renamed(tag), [tag]) for tag in tags]:
            for alias in aliases:
                if re.search(rf'\("{re.escape(alias)}" *, *"', source):
                    skipped.append(alias)
                    continue
                entry = f', ("{alias}", "{tag}")'
                if len(lines) == 1 or len(lines[-1]) + len(entry) > 170:
                    lines.append('  ')
                lines[-1] += ' ' + entry
        if skipped:
            log_warning('metadata', 'aliases which already exist (or are in a test) were left as they are', *skipped)
        start = source.index('\ntagsShort2LongRewrites =')
        end = source.index('\n   ]\n', start)
        return source[:end] + ('\n' + '\n'.join(lines) if len(lines) > 1 else '') + source[end:]

    def root(self):
        """The tag being split: that which most items lose."""
        lost = collections.Counter(edit[1:] for edits in self.items.values() for edit in edits if edit[0] == '-')
        return lost.most_common(1)[0][0] if lost else 'existing tags'

    def shortcuts(self, conf):
        """move.conf with the shortcuts, above its 1st rule: nginx uses the 1st which matches."""
        lines = [f'"~^/{re.escape(name)}$" "/doc/{tag}/index";\n' for tag, (_, _, names) in self.tags.items() for name in names]
        lines += [f'"~^{re.escape(url.removesuffix("/index"))}{"(/(index.*)?)?" if url.endswith("/index") else "([?#].*)?"}$" "{new}";\n'
                  for url, new in self.pages.items()]
        first = re.search(r'^"~\^', conf, re.MULTILINE)
        position = first.start() if first else len(conf)
        return conf[:position] + ''.join(lines).replace('\\-', '-') + conf[position:]

    def path_lists(self):
        """Lists of paths, by column. Of an expected redirect, a canonical path (204) & a target move with the file; an old path stays."""
        for path, target in ((REDIRECTS / 'redirect-regressions.tsv', 2), (BUILD / 'site_live.tsv', 2), (METADATA / 'crossref-checked.txt', 1)):
            lines = read(path).split('\n')
            for i, line in enumerate(lines):
                cells = line.split('\t')
                if line.startswith('#') or len(cells) <= target:
                    continue
                for column in [target] + ([0] if cells[1] == '204' else []) + ([1] if cells[0] == 'mime' else []):
                    for prefix in ('', 'https://gwern.net'):
                        if cells[column].startswith(prefix + '/'):
                            cells[column] = prefix + self.moved(cells[column][len(prefix):])
                lines[i] = '\t'.join(cells)
            if path.exists() and '\n'.join(lines) != read(path):
                write(path, '\n'.join(lines))

    def affected(self):
        """Every tag whose page changes."""
        tags = set(self.new) | {tag for pair in self.crosstags for tag in pair} | {tag.rsplit('/', 1)[0] for tag in self.new if '/' in tag}
        for url in self.items:
            old = all_tags(url, self.old[url][1])
            tags |= old if url in self.fields or self.moved(url) != url else old ^ self.new_tags(url, old)
            tags |= self.new_tags(url, old) if url in self.fields else set()
        return sorted({self.renamed(tag) for tag in tags} | {new[5:-6] for new in self.pages.values() if new.endswith('/index')})

    def report(self):
        counts = collections.Counter(tag for url, (_, line) in self.old.items() if not url.endswith('/index')
                                     for tag in self.new_tags(url, all_tags(url, line)))
        log_info('items per tag', *(f'{n:4} {tag}' for tag, n in sorted(counts.items())
                                    if tag in self.new or (tag + '/').startswith(self.root() + '/')))
        if small := [f'{tag} ({counts[tag]})' for tag in self.new if counts[tag] < 10]:
            log_warning('metadata', 'new tags with <10 items: fold them into their parents, unless they have sub-tags', *small)

    def apply(self):
        if self.backup.exists():
            raise SystemExit(f'{self.backup} exists, so this plan was already applied.')
        processes = subprocess.run(['ps', '-eo', 'args'], stdout=subprocess.PIPE, text=True, check=True).stdout
        if re.search(r'^(/bin/)?bash (\S*/)?sync\.sh', processes, re.MULTILINE):
            raise SystemExit('sync.sh is running: wait for it.')
        lock = os.open(METADATA, os.O_RDONLY)  # as GTX.hs does
        fcntl.flock(lock, fcntl.LOCK_EX)
        try:
            live = {name: read(METADATA / f'{name}.gtx') for name in (*TRACKED, 'auto')}
            if live != self.before:
                raise SystemExit('The metadata changed since it was checked: try again.')
            result, tags, conf = self.retag(live), self.name_tags(read(TAGS)), self.shortcuts(read(REDIRECTS / 'move.conf'))
            self.backup.mkdir()
            for name in result:
                shutil.copy2(METADATA / f'{name}.gtx', self.backup)
            renamed = [self.renamed(str(page.parent.relative_to(WIKI / 'doc'))) for old in self.renames for page in (WIKI / 'doc' / old).rglob('index.md')]
            for tag in [*self.new, *renamed]:
                page = WIKI / 'doc' / tag / 'index.md'
                page.parent.mkdir(parents=True, exist_ok=True)
                page.touch()
            for name, text in result.items():
                write(METADATA / f'{name}.gtx', text)
            write(TAGS, tags)
            write(REDIRECTS / 'move.conf', conf)
        finally:
            os.close(lock)  # before gwmv, which rewrites the same files
        if self.moves:
            moved = subprocess.run([sys.executable, '-I', '-B', str(BUILD / 'gwmv.py'), 'mv', '--batch', str(self.path / 'moves.tsv')]).returncode
            if moved != 0:
                raise SystemExit(f'Everything is retagged, but `gwmv --batch {self.path}/moves.tsv` failed ({moved}): see above, fix it & rerun that.')
        self.path_lists()
        if self.pages:
            self.rename_pages()

    def rename_pages(self):
        """What gwmv does not do: point the links & redirects to tag pages & transcripts at the new ones, & delete the old tags."""
        for conf in (REDIRECTS / 'move.conf', REDIRECTS / 'broken.conf'):
            text = re.sub(r'(?<=" ")(/doc/[^"#]+)(?=[#"])', lambda match: self.pages.get(match[1], match[1]), read(conf))
            # Targets like `/doc/a/` or `/doc/a/$1`:
            write(conf, re.sub(r'(?<=" "/doc/)([a-z0-9/-]+)(?=/[^/"]*")', lambda match: self.renamed(match[1]), text))
        conf = WIKI / 'static/nginx/gwern.net.conf'
        if conf.exists():
            write(conf, re.sub(r'(?<= /doc/)([a-z0-9/-]+)(?=/\$old )', lambda match: self.renamed(match[1]), read(conf)))
        pairs = [path for pair in sorted(self.pages.items(), reverse=True) for path in pair]
        if subprocess.run(['gwsed', '--batch', *pairs]).returncode != 0:
            raise SystemExit('Everything is moved, but `gwsed` failed to rewrite the links to the pages.')
        for old in self.renames:
            folder = WIKI / 'doc' / old
            for path in sorted(folder.rglob('index.md')):
                path.unlink()
            for path in sorted([folder, *folder.rglob('*')], reverse=True):
                if path.is_dir():
                    path.rmdir()

    def verify(self):
        now, problems = records({name: read(METADATA / f'{name}.gtx') for name in (*TRACKED, 'auto')}), []
        for url, (_, line) in self.old.items():
            new = self.moved(url)
            if new not in now:
                problems.append(f'{new} has lost its metadata')
            elif url in self.items:
                # An excerpt (`x.pdf#page=2`) also gets the tag of its file's new directory.
                want, have = self.new_tags(url, all_tags(url, line)) | ({directory(new)} - {None} if '#' in url else set()), all_tags(new, now[new][1])
                if want != have:
                    problems.append(f'{new}: has {sorted(have)}, not {sorted(want)}')
        problems += [f'{new} does not exist' for new in self.moves.values() if not os.path.isfile(f'{WIKI}{new}')]
        problems += [f'doc/{old} still exists' for old in self.renames if (WIKI / 'doc' / old).exists()]
        return problems + [f'{old} still has metadata' for old in (*self.moves, *self.pages) if old in now]


def main(arguments):
    if len(arguments) not in (2, 4) or arguments[0] not in ('check', 'apply', 'verify', 'metadata') or (len(arguments) == 4) != (arguments[0] == 'metadata'):
        raise SystemExit('Usage: tag-split.py check|apply|verify PLAN, or tag-split.py metadata PLAN SRC DST (see the top of the file)')
    command, plan = arguments[0], Plan(arguments[1])
    if command == 'metadata':
        plan.plan_moves()
        source, target = map(Path, arguments[2:])
        names = [name for name in (*TRACKED, 'auto') if (source / f'{name}.gtx').exists()]
        for name, text in plan.retag({name: read(source / f'{name}.gtx') for name in names}).items():
            write(target / f'{name}.gtx', text)
        return 0
    problems = plan.check()
    if command == 'verify':
        problems += plan.verify()
    if problems:
        log_error('metadata', f'{len(problems)} problems' + ('; nothing was changed' if command == 'apply' else ''), *problems)
        return 1
    if command != 'verify':
        if not plan.backup.exists():
            write(plan.path / 'moves.tsv', ''.join(f'{old}\t{new}\n' for old, new in plan.moves.items()))
            write(plan.path / 'pages.tsv', ''.join(f'{old}\t{new}\n' for old, new in sorted(plan.pages.items(), reverse=True)))
            write(plan.path / 'affected.txt', ''.join(f'doc/{tag}/\n' for tag in plan.affected()))
        plan.report()
    if command == 'apply':
        plan.apply()
        problems = plan.verify()
        if problems:
            log_error('metadata', 'applied, but', *problems)
            return 1
    log_info(f'{command}: no problems; {len(plan.items)} items, {len(plan.new)} new tags, {len(plan.moves)} files to move' if command == 'check'
             else f'{command}: no problems')
    return 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
