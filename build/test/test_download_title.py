#!/usr/bin/env python3
"""Offline byte/HTML fixtures and the real shell entry point with mocked curl."""

import codecs
import gzip
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


BUILD = Path(__file__).resolve().parents[1]
FIXTURES = Path(__file__).resolve().parent / "fixtures/title-decoding"
SPEC = importlib.util.spec_from_file_location("download_title", BUILD / "download_title.py")
TITLE = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(TITLE)


def title(body, content_type=""):
    return TITLE.extract_title(TITLE.decode_html(body, {"content-type": content_type}))


class DownloadTitleTest(unittest.TestCase):
    def test_utf8_japanese_is_not_latin1(self):
        expected = "inゼリー inゼリー・inバープロテイン"
        body = f"<title>{expected}</title>".encode()
        self.assertEqual(title(body), expected)
        self.assertEqual(title(body, "text/html; charset=UTF-8"), expected)

    def test_actual_legacy_html_entity_and_exactly_one_unescape(self):
        body = (FIXTURES / "evamonkey-title.html").read_bytes()
        self.assertEqual(title(body), "Editor’s note, Manga Volume 1 - Eva Monkey, an Evangelion Fan Website")
        self.assertEqual(title(b"<title>&amp;#146; &amp;amp; &lt;tag&gt; &#128; &#146;</title>"),
                         "&#146; &amp; <tag> € ’")

    def test_archived_japanese_requires_an_encoding_declaration(self):
        for fixture, expected in [("story25.shift_jis.html", "夏への扉"),
                                  ("story26.shift_jis.html", "まごころを、君に")]:
            with self.subTest(fixture=fixture):
                body = (FIXTURES / fixture).read_bytes()
                self.assertEqual(title(body, "text/html; charset=Shift_JIS"), expected)
                self.assertEqual(title(b'<meta charset="windows-31j">' + body), expected)
                with self.assertRaisesRegex(TITLE.TitleError, "cannot decode HTML as utf-8"):
                    title(body)  # The original responses really omitted charset.

    def test_bom_precedes_http_and_meta(self):
        document = '<meta charset="windows-1252"><title>日本語</title>'
        for bom, encoding in [(codecs.BOM_UTF8, "utf-8"),
                              (codecs.BOM_UTF16_LE, "utf-16-le"),
                              (codecs.BOM_UTF16_BE, "utf-16-be")]:
            with self.subTest(encoding=encoding):
                self.assertEqual(title(bom + document.encode(encoding), "text/html; charset=unknown"), "日本語")

    def test_final_http_charset_precedes_meta_and_redirect_charset(self):
        raw = (b"HTTP/1.1 200 Connection established\r\n\r\n"
               b"HTTP/2 302\r\nContent-Type: text/html; charset=UTF-8\r\n\r\n"
               b"HTTP/2 200\r\nContent-Type: text/html; charset=Shift_JIS\r\n\r\n"
               b"Content-Type: text/html; charset=windows-1252\r\n")
        headers = TITLE.final_headers(raw)
        body = b'<meta charset="UTF-8">' + (FIXTURES / "story25.shift_jis.html").read_bytes()
        self.assertEqual(TITLE.extract_title(TITLE.decode_html(body, headers)), "夏への扉")
        headers = TITLE.final_headers(b"HTTP/2 302\r\nContent-Type: text/html; charset=Shift_JIS\r\n\r\nHTTP/2 200\r\n\r\n")
        self.assertEqual(TITLE.extract_title(TITLE.decode_html("<title>日本語</title>".encode(), headers)), "日本語")

    def test_meta_charset_pragma_and_fake_declarations(self):
        body = (b'<!-- <meta charset="UTF-8"> -->'
                b'<script>"<meta charset=UTF-8>"</script>'
                b'<meta content="text/html; charset=Shift_JIS">'  # lacks required pragma
                b'<meta content="text/html; charset=windows-1252" http-equiv="Content-Type">'
                b'<title>Editor\x92s note</title>')
        self.assertEqual(title(body), "Editor’s note")
        self.assertEqual(title(b'<meta charset="UTF-16"><title>UTF-8 default</title>'), "UTF-8 default")

    def test_html_encoding_aliases_and_rejected_codecs(self):
        for label in ("ISO-8859-1", "latin1", "US-ASCII", "windows-1252"):
            self.assertEqual(title(b"<title>Editor\x92s note</title>", f"text/html; charset={label}"), "Editor’s note")
        for label in ("made-up", "utf-7", "unicode_escape", "rot_13"):
            with self.subTest(label=label), self.assertRaises(TITLE.TitleError):
                title(b"<title>Do not guess</title>", f"text/html; charset={label}")
        with self.assertRaises(TITLE.TitleError):
            title(b'<meta charset="made-up"><title>Do not guess</title>')

    def test_title_is_rcdata_and_other_raw_contexts_are_opaque(self):
        body = (b'<!-- <title>fake</title> --><script>"<title>fake</title>"</script>'
                b'<style><title>fake</title></style><textarea><title>fake</title></textarea>'
                b'<title>Literal <em>x</em> <!-- text --> &lt;/title&gt;</title>'
                b'<title>second title ignored</title>')
        self.assertEqual(title(body), "Literal <em>x</em> <!-- text --> </title>")
        self.assertEqual(title(b"<title/>Real title</title>"), "Real title")
        self.assertEqual(title(b"<plaintext></plaintext><title>Not a title</title>"), "")

    def test_missing_unterminated_and_invalid_bytes(self):
        self.assertEqual(title(b"<p>No title here</p>"), "")
        self.assertEqual(title(b"<title></title>"), "")
        with self.assertRaisesRegex(TITLE.TitleError, "unterminated"):
            title(b"<title>Missing close")
        with self.assertRaisesRegex(TITLE.TitleError, "cannot decode"):
            title(b"<title>Bad UTF-8: \xff</title>", "text/html; charset=UTF-8")
        with self.assertRaisesRegex(TITLE.TitleError, "HTTP status is 404"):
            TITLE.final_headers(b"HTTP/2 404\r\nContent-Type: text/html\r\n\r\n")

    def test_controls_are_rejected_before_whitespace_normalization(self):
        for value, code in [("\0", "U+0000"), ("\x7f", "U+007F"), ("\x85", "U+0085"),
                            ("\x92", "U+0092"), ("&#129;", "U+0081"),
                            ("&#1;", "U+0001"), ("&#x0;", "U+0000"), ("&#127;", "U+007F")]:
            with self.subTest(code=code), self.assertRaisesRegex(TITLE.TitleError, code.replace("+", r"\+")):
                title(f"<title>Bad{value}title</title>".encode())
        self.assertEqual(title("<title> \n日本語\t &amp;\r\nmore\f text kept </title>".encode()),
                         "日本語 & more text kept")
        self.assertEqual(title(b"<title>&amp;#1; &#146;&#x94;&#128;&#133;</title>"), "&#1; ’”€…")

    def shell(self, body, headers, *, failure=False, compressed=False, urls=None):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / "body").write_bytes(gzip.compress(body) if compressed else body)
            (root / "headers").write_bytes(headers)
            curl = root / "curl"
            curl.write_text("#!" + sys.executable + "\n" + '''
import gzip,json,os,pathlib,sys
root=pathlib.Path(os.environ['TITLE_FIXTURE'])
args=sys.argv[1:]
required=['--compressed','--fail','--location','--show-error','--max-time','--max-filesize']
assert all(flag in args for flag in required),args
paths={key:args[args.index(key)+1] for key in ['--dump-header','--output','--url']}
(root/'arguments.json').write_text(json.dumps(paths))
if os.environ['TITLE_FAILURE']=='1':
    print('curl fixture HTTP error',file=sys.stderr)
    sys.exit(22)
pathlib.Path(paths['--dump-header']).write_bytes((root/'headers').read_bytes())
body=(root/'body').read_bytes()
if os.environ['TITLE_COMPRESSED']=='1':body=gzip.decompress(body)
pathlib.Path(paths['--output']).write_bytes(body)
''')
            curl.chmod(0o755)
            env = dict(os.environ, PATH=str(root) + os.pathsep + os.environ["PATH"],
                       TITLE_FIXTURE=str(root), TITLE_FAILURE=str(int(failure)),
                       TITLE_COMPRESSED=str(int(compressed)), PYTHONUTF8="0", LC_ALL="C")
            result = subprocess.run(["bash", str(BUILD / "download-title.sh"),
                                     *(urls or ["https://example.org/title"])],
                                    env=env, capture_output=True)
            paths = json.loads((root / "arguments.json").read_text())
            self.assertFalse(Path(paths["--output"]).parent.exists(), "temporary download was not cleaned up")
            return result

    def test_shell_interface_redirect_headers_gzip_and_utf8_stdout(self):
        headers = (b"HTTP/2 302\r\nContent-Type: text/html; charset=windows-1252\r\n\r\n"
                   b"HTTP/2 200\r\nContent-Type: text/html; charset=UTF-8\r\nContent-Encoding: gzip\r\n\r\n")
        result = self.shell("<title>日本語 &#146;</title>".encode(), headers, compressed=True)
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, "日本語 ’".encode(), b""))

    def test_shell_reports_failure_without_emitting_error_page_title(self):
        body = b"<title>Server failure title must not be cached</title>"
        result = self.shell(body, b"HTTP/2 500\r\n\r\n", failure=True)
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(result.stdout, b"")
        self.assertIn(b"https://example.org/title", result.stderr)

    def test_shell_reports_decoder_failure_with_url_and_no_title(self):
        result = self.shell("<title>Bad\x92title</title>".encode(), b"HTTP/2 200\r\n\r\n")
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(result.stdout, b"")
        self.assertIn(b"https://example.org/title", result.stderr)
        self.assertIn(b"U+0092", result.stderr)

    def test_shell_non_html_response_has_no_title_and_no_error(self):
        result = self.shell(b"CWS\x05\xff\x92\x00", b"HTTP/2 200\r\nContent-Type: application/x-shockwave-flash\r\n\r\n")
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, b"", b""))

    def test_multiple_url_interface_is_preserved(self):
        result = self.shell(b"<title>one</title>", b"HTTP/2 200\r\n\r\n",
                            urls=["https://example.org/one", "https://example.org/two"])
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, b"oneone", b""))


if __name__ == "__main__":
    if "--quiet-success" in sys.argv:
        import io
        sys.argv.remove("--quiet-success")
        output = io.StringIO()
        result = unittest.main(testRunner=unittest.TextTestRunner(stream=output), exit=False).result
        if not result.wasSuccessful():
            sys.stderr.write(output.getvalue())
            sys.exit(1)
    else:
        unittest.main()
