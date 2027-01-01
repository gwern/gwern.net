#!/usr/bin/env python3
"""strip_login.py blanks the viewer's account out of a saved page, & nothing else. CC0."""
from pathlib import Path
import importlib.util
import subprocess
import sys
import tempfile
import unittest

TOOL = Path(__file__).resolve().parents[1] / 'strip_login.py'
SPEC = importlib.util.spec_from_file_location('strip_login', TOOL)
tool = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(tool)

EMAIL, ACCOUNT, TOKEN = 'jane.doe@example.com', '123456789012345678901', 'AJeA7inpY9tidG99UzX2uUVKr'
PLAYER = ('{"datasyncId":"%s||","user_display_name":"Jane Doe","user_display_image":"https://yt3.example/a\\u003ds88",'
          '"user_display_email":"%s","video_id":"YlAWtEAJl9g"}' % (ACCOUNT, EMAIL))


class StripLogin(unittest.TestCase):
    def clean(self, page):
        result = tool.strip(page.encode()).decode()
        self.assertEqual(len(result.encode()), len(page.encode()))
        self.assertEqual(tool.strip(result.encode()).decode(), result)  # idempotent
        return result

    def test_player_at_every_level_of_escaping(self):
        for escape in (lambda s: s, lambda s: s.replace('"', '&quot;'), lambda s: s.replace('"', '&amp;amp;quot;'),
                       lambda s: s.replace('\\', '\\\\').replace('"', '\\"'),
                       lambda s: s.replace('\\', '\\\\').replace('"', '\\"').replace('"', '&amp;quot;')):
            result = self.clean(f'<iframe srcdoc="{escape(PLAYER)}">')
            for secret in ('Jane', 'Doe', 'jane.doe', ACCOUNT, 'yt3.example'):
                self.assertNotIn(secret, result)
            self.assertIn('YlAWtEAJl9g', result)

    def test_google_account_button_and_settings(self):
        result = self.clean(f'<meta name=og-profile-acct content={EMAIL}><a aria-label="Google Account: Jane Doe ({EMAIL})" '
                            f'href="https://accounts.google.com/SignOutOptions?hl=en">x</a>[1,"0","{EMAIL}","","{TOKEN}",0]')
        for secret in ('Jane', EMAIL, 'SignOut', TOKEN):
            self.assertNotIn(secret, result)

    def test_other_copies_of_the_name(self):
        result = self.clean(PLAYER + '[["x"],"Jane Doe"] <p>Jane Doe wrote this.</p>')
        self.assertIn('["x"],"xxxx xxx"]', result)
        self.assertIn('<p>Jane Doe wrote this.</p>', result)

    def test_google_account_list(self):
        picture = 'https://lh3.googleusercontent.com/a/ACg8ocI8tE6weJhewb4LE_DkYw'
        result = self.clean(f'{{"oPEP7c":"{EMAIL}"}}' + f'["{picture}=s83"],["Jane Doe","{EMAIL}"]'.replace('"', '&quot;') + picture)
        for secret in ('Jane', EMAIL, 'ACg8ocI8tE6weJhewb4LE'):
            self.assertNotIn(secret, result)

    def test_tooltips(self):
        result = self.clean('<button title="Watch later as Jane Doe" data-tooltip-image=https://yt3.example/abc></button>')
        self.assertNotIn('Jane', result)
        self.assertNotIn('abc', result)

    def test_facebook(self):
        result = self.clean('<input class="commentasID" name="commentas" value="24417"><span class="commentasName">Jane Doe</span>'
                            '<a class="viewerProfileHref" href="https://www.facebook.com/jane.doe">'
                            '<li class="pluginFacepileItem"><a title="John Roe" href="https://www.facebook.com/john.roe"><img alt="John Roe"></a></ul>'
                            '<a title="A Page" href="https://www.facebook.com/page">')
        for secret in ('24417', 'Jane', 'jane.doe', 'John', 'john.roe'):
            self.assertNotIn(secret, result)
        self.assertIn('title="A Page" href="https://www.facebook.com/page"', result)

    def test_content_by_the_viewer_is_kept(self):
        comment = f'<a href=https://plus.google.com/{ACCOUNT}/posts>Jane Doe</a> <a href=https://profiles.google.com/u/0/{ACCOUNT}>J</a> <a href="mailto:{EMAIL}">'
        self.assertTrue(self.clean(comment + PLAYER).startswith(comment))
        self.assertEqual(self.clean(comment), comment)

    def test_cli(self):
        with tempfile.TemporaryDirectory() as directory:
            page, plain = Path(directory, 'page.html'), Path(directory, 'plain.html')
            page.write_text(PLAYER)
            plain.write_text('<p>Nothing</p>')
            page.chmod(0o644)

            def run(*arguments):
                done = subprocess.run([sys.executable, TOOL, *arguments], capture_output=True, text=True)
                return done.returncode, done.stdout

            self.assertEqual(run('--check', page, plain), (1, f'{page}\n'))
            self.assertEqual(page.read_text(), PLAYER)
            self.assertEqual(run(page, plain), (0, f'{page}\n'))
            self.assertNotIn('Jane', page.read_text())
            self.assertEqual(page.stat().st_mode & 0o777, 0o644)
            self.assertEqual(run('--check', page, plain), (0, ''))
            self.assertEqual(run(Path(directory, 'missing'))[0], 2)
            self.assertEqual(len(list(Path(directory).iterdir())), 2)


if __name__ == '__main__':
    unittest.main()
