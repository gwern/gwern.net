#!/usr/bin/python3 -I
"""memoriam.py: generate a `X-Clacks-Overhead` HTTP header nginx configuration line based on day-of-year & list of deceased.
Author: Gwern Branwen
Date: 2024-02-24
License: CC-0

    memoriam.py [--date MM-DD] [--table FILE]

memoriam.py is intended for generating HTTP headers (<https://en.wikipedia.org/wiki/List_of_HTTP_header_fields>) which
memorialize a dead person. (For other exotic HTTP headers seen in the wild, see
<http://www.nextthing.org/archives/2005/08/07/fun-with-http-headers>
<https://www.pingdom.com/blog/fun-and-unusual-http-response-headers/>.)
It was based on a Terry Pratchett steampunk anecdote about optical telegraph signaling semaphore towers, and
originally introduced to commemorate Terry Pratchett's death:
<http://xclacksoverhead.org/home/about> <https://www.reddit.com/r/discworld/comments/2yt9j6/gnu_terry_pratchett/>
<https://www.theguardian.com/books/shortcuts/2015/mar/17/terry-pratchetts-name-lives-on-in-the-clacks-with-hidden-web-code>
<http://www.gnuterrypratchett.com/> <https://news.ycombinator.com/item?id=31348217>

The traditional `X-Clacks-Overhead` is hardwired to "Terry Pratchett" (which also substantially simplifies
implementation). I generalize it to multiple people, with the obvious choice of commemorating death-date (picking
randomly for tiebreakers).

For efficiency, the header is hardwired into a 1-line nginx configuration file, which is called from the main nginx
configuration. (nginx doesn't seem to have a reasonable 'native' way to do it, and shelling out to an executable like
a Perl would cost at least 50ms.) The nginx header looks like `add_header X-Clacks-Overhead "$AUTHOR";`, and the call
is `include /etc/nginx/conf.d/memoriam.conf;`.
The separate memorial configuration file is simply overwritten each day by a root cron job, and nginx config reloaded:

    0 5 * * * rm /etc/nginx/conf.d/memoriam.conf ; /home/gwern/gwern.net/static/nginx/memoriam.py > /etc/nginx/conf.d/memoriam.conf && systemctl reload nginx

Thus, the header will change each day at 0 runtime cost while still being fairly straightforward to implement.
The actual selection is done by this script, which only prints to stdout; the database is `memoriam.tsv` beside it.
(Death-less days are handled automatically: nothing is printed, the memorial configuration file is empty, and so the
nginx inclusion simply does nothing, and no header is set.)

That cron line has a weakness: the old file is removed & the new one truncated *before* the script runs, so when the
script fails (eg. a typo in the table), the file is left empty and, as `&&` then skips the reload, nginx goes on
serving yesterday's name from memory until anything else reloads or restarts it, when the header vanishes; and were
the file not created at all, the `include` of a missing file would stop nginx from starting. Nothing tests the
configuration either. Safer (generate beside it; only on success swap it in, keeping the previous file; put that back
if the whole configuration does not pass `nginx -t`; reload only if it does; any failure is mailed by cron):

    0 5 * * * c=/etc/nginx/conf.d/memoriam.conf; /home/gwern/gwern.net/static/nginx/memoriam.py > $c.new && cp -p $c $c.old && mv $c.new $c && { /usr/sbin/nginx -t -q || { mv $c.old $c; false; }; } && systemctl reload nginx

Example:

    $ ./memoriam.py --date 02-15
    add_header X-Clacks-Overhead "Richard Feynman";

Options (for testing & preview): `--date MM-DD` instead of today's date in America/New_York; `--table FILE` instead
of `memoriam.tsv`.

The table (format documented at its top: `MM-DD`, tab, names separated by ", "; `#` comments) is validated in full
before anything is printed, whatever the date: every problem is reported on stderr and the exit status is 1, with no
output. Problems: a line which is not `MM-DD<tab>names`; a date which does not exist (02-30; 02-29 does); a date
listed twice; a name which is empty or padded with whitespace; a name listed twice, anywhere ("Duplicate value
found"); and a name which cannot be an nginx header value (a control character, or `$`, which nginx would expand as
a variable & cannot escape). `"` & `\\` in a name are backslash-escaped for the nginx string. Names are emitted as
raw UTF-8, whatever the locale (cron's is usually `C`); nginx sends the bytes as they are, and the 404 page's
easter egg (</404>), which reads the header back to display 'RIP NAME', decodes them as UTF-8.

Exit status: 0 (a line, or nothing on a death-less day); 1 invalid or unreadable table; 2 usage.

Requires: Python >= 3.8, standard library only, as the server's Python may be older than the development machine's:
so no `zoneinfo` (3.9); the date comes from `TZ=America/New_York` + `time.tzset()`, as the Bash original's
`TZ="America/New_York" date +%m-%d` did (like it, falling back silently to UTC on a system without the tz database).

Default configuration is for Gwern Branwen, listing major influences on him.
"""
import argparse
import datetime
import os
import random
import re
import sys
import time
from pathlib import Path

TABLE = Path(__file__).resolve().parent / "memoriam.tsv"
DAY = re.compile(r"\d\d-\d\d")


def valid_date(day):
    if not DAY.fullmatch(day):
        return False
    try:
        datetime.date(2000, int(day[:2]), int(day[3:]))  # a leap year
    except ValueError:
        return False
    return True


def parse(text, label="memoriam.tsv"):
    """→ ({'MM-DD': [name, …]}, [problem, …])"""
    table, problems, seen = {}, [], set()
    for number, line in enumerate(text.split("\n"), 1):
        if not line.strip() or line.startswith("#"):
            continue
        where = f"{label}:{number}: "
        day, tab, names = line.partition("\t")
        if not (DAY.fullmatch(day) and tab and names.strip()) or "\t" in names:
            problems.append(f"{where}malformed line (expected 'MM-DD<tab>Name, Name'): {line!r}")
            continue
        if not valid_date(day):
            problems.append(f"{where}impossible date: {day}")
        if day in table:
            problems.append(f"{where}Duplicate date found: {day}")
        table[day] = table.get(day, []) + names.split(", ")
        for name in names.split(", "):
            if not name or name != name.strip():
                problems.append(f"{where}empty or whitespace-padded name in {names!r}")
            elif "$" in name or any(ord(c) < 32 or 127 <= ord(c) < 160 for c in name):
                problems.append(f"{where}name cannot be an nginx header value (control character or '$'): {name!r}")
            elif name in seen:
                problems.append(f"{where}Duplicate value found: {name}")
            seen.add(name)
    return table, problems


def today():
    os.environ["TZ"] = "America/New_York"
    time.tzset()
    return time.strftime("%m-%d")


def header(name):
    return 'add_header X-Clacks-Overhead "%s";\n' % name.replace("\\", "\\\\").replace('"', '\\"')


def main(argv=None, rng=random):
    parser = argparse.ArgumentParser(description="Print the nginx `add_header X-Clacks-Overhead` line for someone who died on today's date.")
    parser.add_argument("--date", metavar="MM-DD", help="instead of today's date (America/New_York)")
    parser.add_argument("--table", metavar="FILE", type=Path, default=TABLE, help="instead of memoriam.tsv")
    args = parser.parse_args(argv)
    if args.date is not None and not valid_date(args.date):
        parser.error(f"--date: not a date as MM-DD: {args.date!r}")
    try:
        table, problems = parse(args.table.read_text(encoding="utf-8"), args.table.name)
    except (OSError, UnicodeDecodeError) as failure:
        table, problems = {}, [f"{args.table}: {failure}"]
    if problems:
        print("\n".join(problems), file=sys.stderr)
        return 1
    names = table.get(args.date or today())
    if names:  # if today's date has multiple names, pick one at random
        sys.stdout.buffer.write(header(rng.choice(names)).encode("utf-8"))
        sys.stdout.flush()
    return 0


if __name__ == "__main__":
    sys.exit(main())
