#!/usr/bin/env python3
"""strip_login.py: blank the login details of whoever saved a web page out of the saved HTML
Author: Claude-5.6-opus
Date: 2027-01-01
License: CC-0

A page saved from one's own web browser (SingleFile etc) also saves the accounts one was logged into: most often an embedded
YouTube player, whose settings include the viewer's name, email address, account ID & picture, and session tokens; also Google's
account button, and Facebook comment boxes ('Posting as…') & 'Like' boxes (which list one's friends). A real name next to the
wrong page is a privacy leak, and is invisible in the rendered page. (`linkArchive.py` uses a fresh browser with no accounts, so
this is only needed for pages saved by hand: `mvuri.py` runs it on every one.)

    strip_login.py [--check] FILE…    clean each FILE in place, printing those changed (--check: only print them, & exit 1 if any)

The details are recognized by the names of the fields which hold them, so no account needs to be listed here. Once a page has
revealed the viewer's email address, account ID, or name, all other copies in it are blanked too (of a name, only if it is a
whole quoted string), except in links to a profile or `mailto:` (those are the page's own content: the viewer may be one of its commenters).
Every value is overwritten by 'x's (or '0's) of the *same length*, so that offsets into the file stay correct & scripts still parse.

Exit status: 0 done; 1 `--check` found something; 2 a file could not be read or written.
"""
import argparse
import os
import re
import stat
import sys
import tempfile

# SingleFile nests frames as attributes inside attributes, so a quote may be escaped several times over:
QUOTE = rb'(?:\\*(?:"|&(?:amp;)*(?:quot|#34);)|\\+x22|\\+u0022)'
SLASH = rb'(?:\\*/|%2F|\\+x2f)'


def field(names):
    """`"NAME": "VALUE"`, at any level of escaping. (Group 1 is the quote, group 2 the value.)
    NOTE: no pattern may *begin* with `QUOTE`, which would be tried at every byte of a page, & is 10× slower."""
    return re.compile(rb'(?:' + names + rb')' + QUOTE + rb'\s*:\s*(' + QUOTE + rb')(.{1,3000}?)\1', re.S)


EMAIL = rb'[\w.+-]+@[\w-]+\.[\w.-]*\w'
EMAILS = [re.compile(rb'(?:(?:user_display_email|oPEP7c)' + QUOTE + rb'\s*:\s*' + QUOTE + rb'|og-profile-acct' + QUOTE
                     + rb'?\s+content=' + QUOTE + rb'?|Google Account: [^<>"]{0,80}\()(' + EMAIL + rb')')]
NAMES = [re.compile(rb'(?:user_display_name|userDisplayName)' + QUOTE + rb'\s*:\s*(' + QUOTE + rb')([^<>"&\\]{2,80})\1'),
         re.compile(rb'(Google Account): ([^<>"&(]{2,80}?)\s*\(')]
IDS = [re.compile(rb'(?:datasyncId|DATASYNC_ID|USER_SESSION_ID|DELEGATED_SESSION_ID|S06Grb|qDCSke|W3Yyqf)' + QUOTE + rb'\s*:\s*' + QUOTE
                  + rb'([0-9]{15,24})')]
SECRETS = [  # the last group is what to blank
    field(rb'user_display_(?:name|image|email|channel_handle)|user(?:DisplayName|DisplayImage|ChannelHandle)'),
    field(rb'SNlM0e|XSRF_TOKEN|ID_TOKEN|DELEGATED_SESSION_ID|VISITOR_DATA|visitorData'),
    re.compile(rb'(?:Watch later|Subscribed?|Unsubscribe) as ([^<>"&\\]{2,80})(?=["&\\])'),
    re.compile(rb'Google Account: ([^<>"&(]{2,80}?)\s*(?=\()'),
    re.compile(rb'Watch later as [^<>]{2,80}? data-tooltip-image=' + QUOTE + rb'?(https?:[^\s<>"&\\]+)'),
    re.compile(rb'accounts\.google\.com' + SLASH + rb'(SignOutOptions|Logout|AddSession|ListAccounts)'),
    re.compile(rb'class=' + QUOTE + rb'?commentasName' + QUOTE + rb'?>([^<]+)'),
    re.compile(rb'class=' + QUOTE + rb'?commentasID' + QUOTE + rb'?[^<>]*? value=' + QUOTE + rb'?([0-9]+)'),
    re.compile(rb'class=' + QUOTE + rb'?viewerProfileHref' + QUOTE + rb'?[^<>]*? href=' + QUOTE + rb'?https?://[\w.]*facebook\.com/([^\s<>"&]+)'),
]
FACEPILE = re.compile(rb'pluginFacepileItem.{0,6000}?(?=pluginFacepileItem|</ul|</div|$)', re.S)
FRIEND = re.compile(rb'(?: (?:title|alt)=(' + QUOTE + rb')(.{1,100}?)\1| href=' + QUOTE + rb'?https?://[\w.]*facebook\.com/([^\s<>"&]+))')


# Without any of these, there is nothing to find (most pages: so this makes checking the whole archive much faster):
MARKERS = (b'user_display_', b'userDisplay', b'userChannelHandle', b'oPEP7c', b'og-profile-acct', b'Google Account: ', b'atasyncId', b'DATASYNC_ID',
           b'SESSION_ID', b'S06Grb', b'qDCSke', b'W3Yyqf', b'SNlM0e', b'XSRF_TOKEN', b'ID_TOKEN', b'VISITOR_DATA', b'visitorData', b'atch later as ',
           b'ubscribe', b'accounts.google.com', b'commentas', b'viewerProfileHref', b'pluginFacepileItem')


def blank(value):
    return re.sub(rb'[A-Za-z]|[^\x00-\x7f]', b'x', re.sub(rb'[0-9]', b'0', value))


def strip(page):
    """The page (bytes) without the login details; always of the same length."""
    if not any(marker in page for marker in MARKERS):
        return page
    original, page = page, bytearray(page)

    def erase(match):
        """Blank the last group which matched."""
        start, end = match.span(match.lastindex)
        page[start:end] = blank(original[start:end])

    for pattern in SECRETS:
        for match in pattern.finditer(original):
            erase(match)
    for pile in FACEPILE.finditer(original):
        for match in FRIEND.finditer(original, *pile.span()):
            erase(match)
    emails = {match[1] for pattern in EMAILS for match in pattern.finditer(original)}
    accounts = {match[1] for pattern in IDS for match in pattern.finditer(original)}
    names = {match[2] for pattern in NAMES for match in pattern.finditer(original)}
    pictures = set()
    for email in emails:
        # Google's list of accounts: a picture, `"NAME","EMAIL"`
        for match in re.finditer(rb'(' + QUOTE + rb'),(' + QUOTE + rb')' + re.escape(email) + rb'\2', original):
            before = original[max(0, match.start() - 600):match.start()]
            names.update(re.findall(QUOTE + rb'([^<>"&\\;,]{2,80})$', before))
            pictures.update(re.findall(rb'googleusercontent\.com/a/([\w-]{20,})', before))
        # Google's settings put the account's token 2 strings after the email address:
        for match in re.finditer(rb'(?<!mailto:)(?<![\w.+-])' + re.escape(email) + rb'(?![\w-])(?:(' + QUOTE + rb'),\1{2},\1([\w-]{20,}))?', original):
            page[match.start():match.start() + len(email)] = blank(email)
            if match[2]:
                page[match.start(2):match.end(2)] = blank(match[2])
    for name in names:  # only where it is a whole string, not in the text
        for match in re.finditer(re.escape(name), original):
            quote = re.search(QUOTE + rb'$', original[max(0, match.start() - 60):match.start()])
            if quote and original.startswith(quote[0], match.end()):
                page[match.start():match.end()] = blank(name)
    for picture in pictures:
        for match in re.finditer(re.escape(picture), original):
            page[match.start():match.end()] = blank(picture)
    for account in accounts:
        for match in re.finditer(rb'(?<![0-9])' + account + rb'(?![0-9])', original):
            if not re.search(rb'(?:plus|profiles)\.google\.com' + SLASH + rb'(?:u' + SLASH + rb'[0-9]+' + SLASH + rb')?$', original[max(0, match.start() - 60):match.start()]):
                page[match.start():match.end()] = b'0' * len(account)
    return bytes(page)


def rewrite(path, page):
    """Replace the file in 1 rename, keeping its permissions."""
    handle, name = tempfile.mkstemp(prefix='.', suffix='.strip_login-tmp', dir=os.path.dirname(path) or '.')
    try:
        with os.fdopen(handle, 'wb') as output:
            output.write(page)
        os.chmod(name, stat.S_IMODE(os.stat(path).st_mode))
        os.replace(name, path)
    except BaseException:
        os.unlink(name)
        raise


def main():
    parser = argparse.ArgumentParser(description='Blank the login details of whoever saved a web page out of the saved HTML.')
    parser.add_argument('--check', action='store_true', help='change nothing')
    parser.add_argument('files', nargs='+')
    options = parser.parse_args()
    found = failed = False
    for path in options.files:
        try:
            with open(path, 'rb') as file:
                page = file.read()
            clean = strip(page)
            if clean != page:
                found = True
                if not options.check:
                    rewrite(path, clean)
                print(path)
        except OSError as error:
            failed = True
            print(f'strip_login: {error}', file=sys.stderr)
    return 2 if failed else 1 if found and options.check else 0


if __name__ == '__main__':
    sys.exit(main())
