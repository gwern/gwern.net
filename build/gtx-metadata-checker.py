#!/usr/bin/env python3
# gtx-metadata-checker.py: check the metadata fields of GTX annotation databases for impossible or needlessly missing dates.
# Usage: gtx-metadata-checker.py metadata/*.gtx
# Checks (see /style-guide-annotations#metadata-fields):
# - 'created' earlier than the publication date (an annotation cannot predate the work: set it to the date)
# - publication date in the future
# - no publication date, although the URL contains one ('/2017/07/28/'), except in web archives (where it may be the snapshot's)
# Exit status: 0 = no findings; 1 = findings, printed one per line; 2 = usage error.
import datetime, re, sys

URL_DATE = re.compile(r'^https?://[^?#]*?/((?:19|20)\d\d)/(0[1-9]|1[0-2])/(0[1-9]|[12]\d|3[01])/')

def check(url, date, created, today):
    if date and created:
        n = min(len(date), len(created)) # dates may be only 'YYYY' or 'YYYY-MM'
        if created[:n] < date[:n]: yield f'created {created} is earlier than date {date}'
    if date > today: yield f'date {date} is in the future'
    m = URL_DATE.match(url)
    if not date and m and 'archive.' not in url and '/uploads/' not in url: yield f'no date, but the URL has {"-".join(m.groups())}'

def main():
    if len(sys.argv) < 2: print('usage: gtx-metadata-checker.py FILE.gtx…', file=sys.stderr); return 2
    today = (datetime.date.today() + datetime.timedelta(days=1)).isoformat() # timezones
    found = False
    for path in sys.argv[1:]:
        with open(path, encoding='utf-8') as f: lines = f.read().split('\n')
        for i in [0] * (lines[0] != '---') + [i + 1 for i, l in enumerate(lines) if l == '---']: # record: URL, title, author, date, created, key-values, tags, abstract
            if i + 4 >= len(lines) or not lines[i]: continue
            for problem in check(lines[i], lines[i + 3].strip(), lines[i + 4].strip(), today):
                found = True; print(f'{path}:{i + 1}: {lines[i]}: {problem}')
    return 1 if found else 0

if __name__ == '__main__': sys.exit(main())
