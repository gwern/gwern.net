#!/usr/bin/env python3
"""Render default.html's shared template syntax and test native HTML contexts.

Uses Pandoc's template engine for the full file, plus the production thumbnail
conversion expression. This avoids loading the entire Hakyll site compiler.
The structural checks do not depend on a validator's scripting-mode defaults.
Quiet on success; requires runghc and the site's existing Pandoc dependencies.
"""

from html.parser import HTMLParser
import io
import json
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[2]
SOCKS = ('<strong>Homer</strong>: “Aw, $20? I wanted a peanut!”<br>'
         '<strong>Homer’s Brain</strong>: “$20 can buy <em>many</em> peanuts.”<br>'
         '<strong>Homer</strong>: “Explain how!”<br>'
         '<strong>Homer’s Brain</strong>: “Money can be exchanged for goods and services.”')


class Capture(HTMLParser):
    VOID = {'area', 'base', 'br', 'col', 'embed', 'hr', 'img', 'input',
            'link', 'meta', 'param', 'source', 'track', 'wbr'}

    def __init__(self):
        super().__init__(convert_charrefs=True)
        self.stack = []
        self.tags = []
        self.styles = []

    def handle_starttag(self, tag, attrs):
        self.tags.append((tag, attrs, tuple(self.stack)))
        if tag not in self.VOID:
            self.stack.append(tag)

    def handle_endtag(self, tag):
        if tag in self.stack:
            self.stack = self.stack[:len(self.stack) - 1 - self.stack[::-1].index(tag)]

    def handle_data(self, data):
        if self.stack and self.stack[-1] == 'style':
            self.styles.append(data)


class TemplateHTMLTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        source = (ROOT / 'build/app/hakyll.hs').read_text()
        field = source.split('thumbnailTextField ::', 1)[1].split('\nprogressField ::', 1)[0]
        expression = re.search(r'Just t -> return \((.+)\)', field)[1]
        cls.values = [SOCKS, '<code>A "quoted" image</code> &amp; &lt;literal&gt;',
                      'A &amp; B&#39;s image', 'First<br>second', '',
                      'Credit: <https://example.com/a?b=1&amp;c=2>. Image: </doc/image.jpg>.',
                      'Unclosed <em>label &amp; "quoted" text']
        program = '''{-# LANGUAGE OverloadedStrings #-}
module Main where
import Utils (plainHTMLMetadata)
import Text.Blaze.Html (toHtml)
import Text.Blaze.Html.Renderer.String (renderHtml)
import Text.DocTemplates (compileTemplate, renderTemplate, Template)
import Text.DocLayout (render)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy.Char8 as B
import System.Environment (getArgs)
escapeHtml :: String -> String
escapeHtml = renderHtml . toHtml
thumbnailText :: String -> String
thumbnailText t = ''' + expression + '''
main :: IO ()
main = do
  [templatePath, valuesPath] <- getArgs
  source <- T.readFile templatePath
  compiled <- compileTemplate templatePath source :: IO (Either String (Template T.Text))
  template <- either fail pure compiled
  values <- read <$> readFile valuesPath :: IO [String]
  let output t index = render Nothing $ renderTemplate template $ object
        [ "title-plain" .= ("Fixture" :: String), "title" .= ("Fixture" :: String)
        , "thumbnail" .= ("/fixture.png" :: String), "thumbnail-escaped" .= ("/fixture.png" :: String), "thumbnail-text" .= t
        , "thumbnail-text-escaped" .= thumbnailText t, "index" .= index
        , "body" .= ("<div id=\\"markdownBody\\"><p>Body</p>" :: String) ]
  mapM_ (B.putStrLn . encode) [output t index | t <- values, index <- [False, True]]
'''
        with tempfile.TemporaryDirectory() as directory:
            fixture = Path(directory) / 'TemplateFixture.hs'
            fixture.write_text(program)
            values = Path(directory) / 'values.txt'
            # JSON string literals are also Haskell string literals for these
            # fixtures, with UTF-8 kept literal rather than JSON's \\u escapes.
            values.write_text(json.dumps(cls.values, ensure_ascii=False))
            result = subprocess.run(['runghc', '--ghc-arg=-package', '--ghc-arg=random', '--ghc-arg=-package', '--ghc-arg=blaze-html', '--ghc-arg=-package', '--ghc-arg=doctemplates', '--ghc-arg=-package', '--ghc-arg=doclayout', '-i' + str(ROOT / 'build'), str(fixture),
                                     str(ROOT / 'template/default.html'), str(values)],
                                    check=False, text=True, capture_output=True)
        if result.returncode:
            raise RuntimeError(result.stderr or result.stdout)
        if result.stderr:
            sys.stderr.write(result.stderr)
        cls.rendered = [json.loads(line) for line in result.stdout.splitlines()]

    def test_thumbnail_text_is_one_plain_escaped_attribute(self):
        expected = ['Homer: “Aw, $20? I wanted a peanut!” Homer’s Brain: “$20 can buy many peanuts.” '
                    'Homer: “Explain how!” Homer’s Brain: “Money can be exchanged for goods and services.”',
                    'A “quoted” image & <literal>', 'A & B’s image', 'First second', '',
                    'Credit: <https://example.com/a?b=1&c=2>. Image: </doc/image.jpg>.',
                    'Unclosed <em>label & "quoted" text']
        for i, html in enumerate(self.rendered):
            parser = Capture()
            parser.feed(html)
            tags = [(attrs, path) for tag, attrs, path in parser.tags
                    if tag == 'meta' and ('property', 'og:image:alt') in attrs]
            with self.subTest(value=self.values[i // 2], index=bool(i % 2)):
                if not self.values[i // 2]:
                    self.assertEqual(tags, [])
                    continue
                self.assertEqual(len(tags), 1)
                attrs, path = tags[0]
                self.assertEqual(path, ('html', 'head'))
                self.assertEqual(len(attrs), 2)
                self.assertEqual(' '.join(dict(attrs)['content'].split()), expected[i // 2])
                if i // 2 < 5:
                    self.assertNotRegex(dict(attrs)['content'], r'</?(?:strong|em|code|br)\b')
                if i // 2 == 1:
                    self.assertIn('image &amp; &lt;literal&gt;', html)

    def test_no_script_styles_are_in_head_and_warnings_in_body(self):
        for i, html in enumerate(self.rendered):
            parser = Capture()
            parser.feed(html)
            styles = [path for tag, _, path in parser.tags if tag == 'style']
            self.assertEqual(styles, [('html', 'head', 'noscript')])
            css = ' '.join(''.join(parser.styles).split())
            self.assertEqual(css, '#navbar { margin-top: 7em; } '
                             '@media all and (max-width: 649px) { #navbar { margin-top: 10em; } }')
            warnings = {dict(attrs)['id']: path for _, attrs, path in parser.tags
                        if dict(attrs).get('id', '').startswith('noscript-warning-')}
            self.assertEqual(set(warnings), {'noscript-warning-header'} if i % 2 else
                             {'noscript-warning-header', 'noscript-warning-footer'})
            for path in warnings.values():
                self.assertIn('body', path)
                self.assertIn('noscript', path)


if __name__ == '__main__':
    output = io.StringIO()
    result = unittest.TextTestRunner(stream=output).run(
        unittest.defaultTestLoader.loadTestsFromTestCase(TemplateHTMLTest))
    if not result.wasSuccessful():
        sys.stderr.write(output.getvalue())
        sys.exit(1)
