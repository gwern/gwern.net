#!/usr/bin/env python3
"""Exercise production native-metadata expressions in the complete template.

The author fixture begins after canonicalization, at authorEscapedField's input.
Rich visible title/description/author contexts are separate from these fields.
Quiet on success; preserve compiler warnings and failures.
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


class Capture(HTMLParser):
    def __init__(self):
        super().__init__(convert_charrefs=True)
        self.tags = []
        self.in_title = False
        self.title = ''

    def handle_starttag(self, tag, attrs):
        self.tags.append((tag, attrs))
        self.in_title = tag == 'title'

    def handle_endtag(self, tag):
        if tag == 'title':
            self.in_title = False

    def handle_data(self, text):
        if self.in_title:
            self.title += text


class NativeMetadataTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        source = (ROOT / 'build/app/hakyll.hs').read_text()
        for registration in ['escapedMetadataField "thumbnail" "thumbnail-escaped"',
                             'escapedMetadataField "thumbnail-css" "thumbnail-css-escaped"']:
            if registration not in source:
                raise AssertionError('Missing production context: ' + registration)

        def field(name, end):
            body = source.split(name + ' ::', 1)[1].split('\n' + end + ' ::', 1)[0]
            return re.search(r'Just (\w+) -> return \((.+)\)', body).groups()

        title_var, title = field('titlePlainField', 'thumbnailTextField')
        thumb_var, thumb = field('thumbnailTextField', 'escapedMetadataField')
        literal_var, literal = field('escapedMetadataField', 'progressField')
        unicode = re.search(r'^unicodeHTMLMetadata = (.+)$', source, re.M)[1]
        author = re.search(r'^ (.+) <\$> lookupAuthorCanonical item$', source, re.M)[1]
        desc = re.search(r'^\s+return \$ (escapeHtml \$ unicodeHTMLMetadata desc)$', source, re.M)[1]
        tags = re.search(r'Just tags -> return \$ (.+)',
                         source.split('fieldsTagPlain ::', 1)[1].split('\ncheck ::', 1)[0])[1]
        cls.values = ['Local </doc/example.pdf> &amp; "quoted"',
                      'Credit <https://example.com/a?x=1&amp;y=2>',
                      'Incomplete <em>label &amp; text',
                      '<em>A &amp; B</em>', 'Literal &amp;lt;tag&amp;gt;',
                      '**Bold** and *italic*', 'A &amp; B&#39;s title']
        program = '''{-# LANGUAGE OverloadedStrings #-}
module Main where
import Utils (plainHTMLMetadata, preserveHTMLMetadata, balancedHTMLFragment)
import Utext (rawMarkdown2Utext)
import Data.List (intercalate)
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
unicodeHTMLMetadata :: String -> String
unicodeHTMLMetadata = ''' + unicode + '''
renderTitle ''' + title_var + ' = ' + title + '''
renderThumbnail ''' + thumb_var + ' = ' + thumb + '''
renderLiteral ''' + literal_var + ' = ' + literal + '''
renderAuthor = ''' + author + '''
renderDescription desc = ''' + desc + '''
renderTags tags = ''' + tags + '''
main :: IO ()
main = do
  [templatePath, valuesPath] <- getArgs
  source <- T.readFile templatePath
  compiled <- compileTemplate templatePath source :: IO (Either String (Template T.Text))
  template <- either fail pure compiled
  values <- read <$> readFile valuesPath :: IO [String]
  let thumbnail = "/doc/a&b\\".png" :: String
      css = "wide\\" data-extra=\\"value&literal;" :: String
      tags = ["science/a&b", "a\\" data-extra=\\"value", "literal&amp;tag"] :: [T.Text]
      output t = render Nothing $ renderTemplate template $ object
        [ "title-plain" .= renderTitle t, "title-escaped" .= renderDescription t
        , "description-escaped" .= renderDescription t, "author-escaped" .= renderAuthor t
        , "title" .= ("Visible title" :: String), "author-HTML" .= ("Visible author" :: String)
        , "thumbnail" .= thumbnail, "thumbnail-escaped" .= renderLiteral thumbnail
        , "thumbnail-css-escaped" .= renderLiteral css, "tags-plain" .= renderTags tags
        , "thumbnail-text" .= t, "thumbnail-text-escaped" .= renderThumbnail t
        , "body" .= ("<div id=\\"markdownBody\\"><p>Body</p>" :: String) ]
  mapM_ (B.putStrLn . encode) [(output t, unicodeHTMLMetadata t,
                               T.unpack $ rawMarkdown2Utext $ T.pack t,
                               balancedHTMLFragment $ T.pack t) | t <- values]
'''
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory)
            fixture = path / 'NativeMetadata.hs'
            fixture.write_text(program)
            values = path / 'values.txt'
            values.write_text(json.dumps(cls.values, ensure_ascii=False))
            result = subprocess.run(['runghc', '--ghc-arg=-package', '--ghc-arg=random', '--ghc-arg=-package', '--ghc-arg=blaze-html', '--ghc-arg=-package', '--ghc-arg=doctemplates', '--ghc-arg=-package', '--ghc-arg=doclayout', '-i' + str(ROOT / 'build'), str(fixture),
                                     str(ROOT / 'template/default.html'), str(values)],
                                    check=False, capture_output=True, text=True)
        if result.returncode:
            raise RuntimeError(result.stderr or result.stdout)
        if result.stderr:
            sys.stderr.write(result.stderr)
        cls.rows = [json.loads(line) for line in result.stdout.splitlines()]

    def test_ambiguous_native_text_survives_all_renderers(self):
        expected = ['Local </doc/example.pdf> & "quoted"',
                    'Credit <https://example.com/a?x=1&y=2>',
                    'Incomplete <em>label & text']
        keys = {'title', 'citation_title', 'og:title', 'twitter:title', 'description',
                'og:description', 'author', 'citation_author', 'og:image:alt'}
        for i, (html, unicode, _, balanced) in enumerate(self.rows[:3]):
            parsed = Capture()
            parsed.feed(html)
            found = {}
            for tag, attrs in parsed.tags:
                attributes = dict(attrs)
                key = attributes.get('name', attributes.get('property'))
                if tag == 'meta' and key in keys:
                    self.assertEqual(len(attrs), 2)
                    found[key] = attributes['content']
                if tag == 'link' and attributes.get('type') == 'text/markdown':
                    self.assertEqual(attributes['title'],
                                     'Markdown source of ‘' + expected[i] + '’ page')
            self.assertFalse(balanced)
            self.assertEqual(unicode, expected[i])
            self.assertEqual(found, dict.fromkeys(keys, expected[i]))
            self.assertEqual(parsed.title, '“' + expected[i] + '”, by ' + expected[i] + ' · Gwern.net')

    def test_complete_markup_keeps_existing_unicode_styling(self):
        for html, unicode, previous, balanced in self.rows[3:]:
            self.assertTrue(balanced)
            self.assertEqual(unicode, previous)
            parsed = Capture()
            parsed.feed(html)
            attributes = [dict(attrs) for tag, attrs in parsed.tags if tag == 'meta']
            desc = next(a['content'] for a in attributes if a.get('name') == 'description')
            self.assertEqual(desc, unicode)
        self.assertEqual(self.rows[4][1], 'Literal &lt;tag&gt;')
        self.assertNotEqual(self.rows[3][1], 'A & B')  # Emphasis still uses Utext.

    def test_literal_attribute_fields_escape_without_decoding(self):
        for html, *_ in self.rows:
            parsed = Capture()
            parsed.feed(html)
            expected = {'og:image': 'https://gwern.net/doc/a&b".png',
                        'gwern:thumbnail:css-classes': 'wide" data-extra="value&literal;',
                        'keywords': 'science/a&b, a" data-extra="value, literal&amp;tag'}
            found = {}
            for tag, attrs in parsed.tags:
                attributes = dict(attrs)
                key = attributes.get('name', attributes.get('property'))
                if tag == 'meta' and key in expected:
                    self.assertEqual(len(attrs), 2)
                    found[key] = attributes['content']
            self.assertEqual(found, expected)


if __name__ == '__main__':
    output = io.StringIO()
    result = unittest.TextTestRunner(stream=output).run(
        unittest.defaultTestLoader.loadTestsFromTestCase(NativeMetadataTest))
    if not result.wasSuccessful():
        sys.stderr.write(output.getvalue())
        sys.exit(1)
