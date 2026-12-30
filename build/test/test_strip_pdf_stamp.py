"""Tests for strip-pdf-stamp.py: remove only recognized publisher download stamps."""
import importlib.util
import tempfile
import unittest
from pathlib import Path

import pikepdf

spec = importlib.util.spec_from_file_location("stamp", Path(__file__).parents[1] / "strip-pdf-stamp.py")
stamp = importlib.util.module_from_spec(spec)
spec.loader.exec_module(stamp)

WILEY = (rb" 13652990, 2026, 6, Downloaded from https://onlinelibrary.wiley.com/doi/10.1111/nan.70104, Wiley Online Library on "
         rb"[29/10/2026]. See the Terms and Conditions \(https://onlinelibrary.wiley.com/terms-and)Tj (-conditions\) on Wiley Online "
         rb"Library for rules of use; OA articles are governed by the applicable Creative Commons License")


OXFORD = (b" Q\nq\nq\n/Artifact << /Type /Watermark /Subtype /Watermark >> BDC\n0.4 0.4 0.4 rg\nBT\n"
          b"/Xi12 8 Tf\n0 -1 1 0 408.69 503.47 Tm\n"
          b"(Downloaded from academic.oup.com/qje/article/141/3/2363/8676046 by guest on 20 December 2026)Tj\n"
          b"1 0 0 1 0 0 Tm\nET\nEMC\nQ\nQ\n")


def text(s):
    return b"BT /F1 9 Tf 50 50 Td (" + s + b")Tj ET\n"


class StripStamp(unittest.TestCase):
    def run_on(self, content, form=None):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "a.pdf"
            pdf = pikepdf.new()
            page = pdf.add_blank_page()
            if form is not None:
                x = pdf.make_stream(form)
                x.Type, x.Subtype, x.BBox = pikepdf.Name.XObject, pikepdf.Name.Form, [0, 0, 600, 800]
                page.obj.Resources = pikepdf.Dictionary(XObject=pikepdf.Dictionary(Xi2=x))
            page.obj.Contents = pdf.make_stream(content)
            pdf.save(path)
            before = path.read_bytes()
            n = stamp.strip(path)
            with pikepdf.open(path) as out:
                xs = out.pages[0].resources.get("/XObject", {})
                got = out.pages[0].obj.Contents.read_bytes() + b"".join(x.read_bytes() for _, x in xs.items())
            self.assertEqual([p.name for p in Path(d).iterdir()], ["a.pdf"])
            if n == 0:
                self.assertEqual(path.read_bytes(), before)
            return n, got

    def test_informa(self):
        old = (b"BT\n/F1 8 Tf\n0 1 -1 0 8 245.92 Tm\n(Expert Opin. Investig. Drugs Downloaded from informahealthcare.com "
               b"by Example Library on 11/05/12)Tj\n1 0 0 1 0 0 Tm\nET\n")
        notice = b"BT\n/F1 8 Tf\n0 1 -1 0 16 385.45 Tm\n(For personal use only.)Tj\nET\n"
        for form, count in [(old, 1), (old.replace(b"Expert Opin. Investig. Drugs ", b""), 1),
                            (old.replace(b"0 1 -1 0 8", b"1 0 0 1 8"), 0),
                            (old.replace(b".com ", b".com.example "), 0),
                            (old.replace(b"11/05/12", b"11/05/12 and more text"), 0), (notice, 0)]:
            with self.subTest(form=form):
                n, got = self.run_on(text(b"Article"), form)
                self.assertEqual(n, count)
                self.assertEqual(b"informahealthcare" in got, b"informahealthcare" in form and not count)
                self.assertIn(b"Article", got)
                if form == notice:
                    self.assertIn(b"For personal use only.", got)

    def test_oxford_overlay(self):
        old = (OXFORD.replace(b"/Artifact << /Type /Watermark /Subtype /Watermark >> BDC\n", b"")
               .replace(b"EMC\n", b"").replace(b"academic.", b"https://academic.")
               .replace(b"guest", b"Example Library user"))
        for overlay, count in [(OXFORD, 1), (old, 1),
                               (OXFORD.replace(b"oup.com/", b"oup.com.example/"), 0),
                               (OXFORD.replace(b"0 -1 1 0", b"1 0 0 1"), 0),
                               (OXFORD.replace(b"2026)", b"2026. Some other text)"), 0),
                               (OXFORD + text(b"More content"), 0)]:
            with self.subTest(overlay=overlay), tempfile.TemporaryDirectory() as d:
                path = Path(d) / "a.pdf"
                body = text(b"Downloaded from academic.oup.com/qje/article/1 by guest on 20 December 2026")
                with pikepdf.new() as pdf:
                    page = pdf.add_blank_page()
                    page.obj.Contents = pikepdf.Array([pdf.make_stream(b"q\n"), pdf.make_stream(body),
                                                        pdf.make_stream(overlay)])
                    pdf.save(path)
                before = path.read_bytes()
                self.assertEqual(stamp.strip(path), count)
                if not count:
                    self.assertEqual(path.read_bytes(), before)
                with pikepdf.open(path) as out:
                    parts = out.pages[0].Contents
                    self.assertEqual(parts[1].read_bytes(), body)
                    self.assertEqual(parts[-1].read_bytes(), b" Q\n" if count else overlay)
                after = path.read_bytes()
                self.assertEqual(stamp.strip(path), 0)
                self.assertEqual(path.read_bytes(), after)

    def test_deleted(self):
        for args in ((text(b"Body") + b"q /Xi2 Do Q", text(WILEY)), (text(b"Body") + text(WILEY),)):
            n, got = self.run_on(*args)
            self.assertEqual(n, 1)
            self.assertNotIn(b"Downloaded", got)
            self.assertTrue(b"(Body)" in got or b"<426f6479>" in got) # (a rewritten page has hexadecimal strings)

    def test_variants(self):
        by = WILEY.replace(b"nan.70104, ", b"nan.70104 by Nes, Example Central Office, ")
        for s in (by, WILEY.replace(b"13652990, 2026, 6", b"1546427x, 0"), WILEY.replace(b"2026, 6", b"2016, S2")):
            self.assertNotEqual(s, WILEY)
            self.assertEqual(self.run_on(text(b"Body") + text(s))[0], 1)

    def test_kept(self):
        for s in (b"Data were Downloaded from https://example.com/ in 2016", b"See: " + WILEY, WILEY + b" And more text"):
            n, got = self.run_on(text(s))
            self.assertEqual(n, 0)
            self.assertIn(b"Downloaded", got)

    def test_sidebars(self):
        for name, line in [
            ("Taylor & Francis", b"Downloaded by [Example University] at 04:35 21 November 2014"),
            ("Taylor & Francis", b"Downloaded By: [Example Library] At: 02:07 1 July 2008"),
            ("Emerald", rb"Downloaded by Example Library At 09:38 23 October 2018 \(PT\)"),
            ("Science", b"Downloaded from https://www.science.org at Example on May 11, 2024"),
            ("Royal Society", b"Downloaded from https://royalsocietypublishing.org/ on 13 June 2023"),
            ("PNAS", b"Downloaded from https://www.pnas.org by Example on July 3, 2022 from IP address 192.0.2.1."),
            ("AHA", b"Downloaded from http://ahajournals.org by on March 25, 2020"),
            ("Oxford", b"Downloaded from https://academic.oup.com/xyz/1 by guest on 21 January 2021"),
            ("ACS", rb"Downloaded via EXAMPLE LIBRARY on February 28, 2019 at 23:58:52 \(UTC\)."),
        ]:
            with self.subTest(name=name):
                margin = b"BT /F1 8 Tf 0 1 -1 0 10 160 Tm (" + line + b")Tj ET\n"
                self.assertEqual(self.run_on(text(line) + margin),
                                 (1, text(line) + margin.replace(line, b"")))
                for bad in (margin.replace(b"10 160", b"170 160"), margin.replace(b")Tj", b" study)Tj"),
                            margin.replace(b"8 Tf", b"8 Tf 7 Tr")):
                    self.assertEqual(self.run_on(bad), (0, bad))

    def composite(self, line, matrix=b"0 -1 1 0 418 504"):
        """A page whose stamp uses a font with 2-byte codes, as Duke does."""
        lines = [line]
        chars = sorted(set(b"".join(lines)))
        cmap = b"%d beginbfchar\n%s\nendbfchar" % (len(chars), b"\n".join(b"<%04x> <%04x>" % (c+3, c) for c in chars))
        with tempfile.TemporaryDirectory() as d, pikepdf.new() as pdf:
            path = Path(d) / "a.pdf"
            page = pdf.add_blank_page()
            font = pikepdf.Dictionary(Type=pikepdf.Name.Font, Subtype=pikepdf.Name.Type0, ToUnicode=pdf.make_stream(cmap))
            page.obj.Resources = pikepdf.Dictionary(Font=pikepdf.Dictionary(G1=font))
            stamps = b"".join(b"BT /G1 6 Tf %s Tm <%s> Tj ET\n" % (matrix, b"".join(b"%04x" % (c+3) for c in l)) for l in lines)
            page.obj.Contents = pdf.make_stream(text(b"Body") + stamps)
            pdf.save(path)
            n = stamp.strip(path)
            with pikepdf.open(path) as out:
                got = out.pages[0].Contents.read_bytes()
            self.assertIn(b"(Body)", got)
            return n, got

    def test_two_byte_fonts(self):
        duke = b"Downloaded from https://read.dukeupress.edu/demography/article-pdf/1/2/3/4/5example.pdf by guest on 27 December 2026"
        n, got = self.composite(duke)
        self.assertEqual(n, 1)
        self.assertIn(b"() Tj", got)
        self.assertEqual(self.composite(duke, b"1 0 0 1 50 400")[0], 0)
        self.assertEqual(self.composite(duke + b". More text")[0], 0)

    def test_two_strings_in_one_block(self):
        # Ghostscript can split the line & hide the URL scheme behind invisible characters.
        a, b = b"Downloaded from read.dukeupress.edu/demography/article-pdf/1/2/5example.pdf", b"by guest on 27 December 2026"
        for second, count in [(b, 1), (b + b". More", 0)]:
            body = b"BT /F1 6 Tf 0 -1 1 0 418 504 Tm (" + a + b") Tj (" + second + b") Tj ET\n"
            n, got = self.run_on(text(b"Body") + body)
            self.assertEqual((n, b"dukeupress" in got), (count, not count))

    def test_silverchair(self):
        for line, count in [(b"http://direct.mit.edu/rest/article-pdf/doi/10.1162/a/1/a.pdf by EXAMPLE user on 17 January 2022", 1),
                            (b"http://direct.mit.edu/rest/article-pdf/doi/10.1162/a/1/a.pdf in 2022", 0)]:
            body = b"BT /F1 6 Tf 0 -1 1 0 589 603 Tm (Downloaded from " + line + b")Tj ET\n"
            self.assertEqual(self.run_on(text(b"Body") + body)[0], count)

    def test_jstor(self):
        prefix = b"This content downloaded from"
        stamp_text = b"192.0.2.1 on Thu, 11 Feb 2016 16:03:05 UTC"
        notice = b"All use subject to https://about.jstor.org/terms"
        bt = b"BT /F1 8 Tf 1 0 0 1 120 16 Tm "
        line = prefix + b" " + stamp_text
        merged = bt + b"(" + line + b")Tj 55 -8 Td (" + notice + b")Tj ET"
        self.assertEqual(self.run_on(merged), (1, merged.replace(line, b"")))
        split = (b"BT /F1 8 Tf 200 -10 Td (" + prefix + b")Tj ET\n"
                 b"BT /F1 8 Tf 130 -18 Td (\0\0" + stamp_text + b"\0)Tj ET\n" + text(notice))
        self.assertEqual(self.run_on(split), (1, split.replace(prefix, b"").replace(b"\0\0" + stamp_text + b"\0", b"")))
        for bad in [merged.replace(b"120 16", b"120 160"), merged.replace(b"192.0.2.1", b"my library"),
                    bt + b"(" + line + b")Tj (was quoted)Tj ET", text(notice)]:
            self.assertEqual(self.run_on(bad), (0, bad))

    def test_highwire(self):
        a = b" at Example Library on June 2, 2014"
        b = b"epm.sagepub.com"
        c = b"Downloaded from "
        one = (b"BT /F1 1 Tf 5 0 0 5 200 11 Tm (" + a + b")Tj -8 0 Td (" + b + b")Tj -7 0 Td (" + c + b")Tj ET")
        three = b"\n".join(b"BT /F1 5 Tf 1 0 0 1 %d 27 Tm (%s)Tj ET" % (x, s)
                           for x, s in [(280, a), (240, b), (200, c)])
        for data in [one, three]:
            self.assertEqual(self.run_on(data), (1, data.replace(a, b"").replace(b, b"").replace(c, b"")))
            for bad in [data.replace(b, b"epm.sagepub.com.example"), data.replace(a, b"Example")]:
                self.assertEqual(self.run_on(bad), (0, bad))
        self.assertEqual(self.run_on(three.replace(b"240 27", b"240 120"))[0], 0)

    def test_footer_sharing_body_text(self):
        ieee = (b"Authorized licensed use limited to: EXAMPLE. Downloaded on November 03,2020 at 19:34:35 UTC "
                b"from IEEE Xplore.  Restrictions apply.")
        data = b"BT /F1 10 Tf 1 0 0 1 45 70 Tm (Some long text)Tj 12 TL T* (rest)Tj /F2 7 Tf 30 -50 Td (" + ieee + b")Tj ET"
        self.assertEqual(self.run_on(data), (1, data.replace(ieee, b"")))
        self.assertEqual(self.run_on(data.replace(b"-50", b"150"))[0], 0)
        self.assertEqual(self.run_on(data.replace(b"7 Tf", b"9 Tf"))[0], 0)
        self.assertEqual(self.run_on(data.replace(b"IEEE Xplore", b"other database"))[0], 0)

    def test_kerned_and_multiline(self):
        jama = b"BT /F1 8 Tf 1 0 0 1 3 10 Tm [(Downloaded )1(f)1(rom jamanet)1(work.com by Example user on 02/01/2024)]TJ ET"
        self.assertEqual(self.run_on(jama), (1, b"BT /F1 8 Tf 1 0 0 1 3 10 Tm [()1()1()1()]TJ ET"))
        oxford = (b"BT /F1 6 Tf 1 0 0 1 3 18 Tm (Downloaded from https://academic.oup.com/qje/article/1)Tj "
                  b"6 TL (by guest)' (on 30 April 2018)' ET")
        karger = (b"BT /F1 4.5 Tf 0 1 -1 0 460 10 Tm (Downloaded by: )Tj 5.63 TL (Library)' "
                  b"(192.0.2.1 - 8/7/2013 4:40:53 AM)' ET")
        mit = b"BT /F1 6 Tf 1 0 0 1 3 6 Tm (Downloaded from http://www.mitpressjournals.org/doi/pdfplus/10.1/a by guest on 30 May 2021)Tj ET"
        for data in [oxford, karger, mit]:
            count, got = self.run_on(data)
            self.assertEqual(count, 1)
            self.assertNotIn(b"Downloaded", got)
            self.assertNotIn(b"guest", got)
            self.assertNotIn(b"192.0.", got)

    def test_keep_inline_notices(self):
        copyright_line = (b"This article is copyrighted as indicated in the abstract. Reuse of AIP content is subject to "
                          b"the terms at: http://scitation.aip.org/termsconditions.")
        start = b"BT /F1 8 Tf 1 0 0 1 3 22 Tm ("
        data = start + copyright_line + b" Downloaded to IP:)Tj 200 -12 Td (192.0.2.1 On: Wed, 03 Dec 2014 13:18:37)Tj ET"
        self.assertEqual(self.run_on(data), (1, start + copyright_line + b")Tj 200 -12 Td ()Tj ET"))
        vertical = b"BT /F1 8 Tf 0 1 -1 0 16 230 Tm ("
        for head, access, rights in [
            (start, b"Downloaded from nejm.org at University on February 4, 2024. ", b"For personal use only."),
            (start, b"Downloaded from www.journals.uchicago.edu by Library on 09/20/18. ", b"For personal use only."),
            (vertical, b"Downloaded from informs.org by [192.0.2.1] on 10 September 2022, at 08:18 . ",
             b"For personal use only, all rights reserved."),
            (text(b"www.annualreviews.org") + vertical, b"Access provided by University on 09/10/19. ",
             b"For personal use only.")
        ]:
            data = head + access + rights + b")Tj ET"
            self.assertEqual(self.run_on(data), (1, data.replace(access, b"")))
        missing_publisher = vertical + access + rights + b")Tj ET"
        self.assertEqual(self.run_on(missing_publisher), (0, missing_publisher))

    def test_preserve_neighbor_position(self):
        line = b"Downloaded from nejm.org on May 1, 2021."
        start = b"BT /F1 8 Tf 1 0 0 1 12 28 Tm (" + line + b")Tj "
        for next_run in [b"(Neighbor)Tj", b"/F2 6 Tf ( )Tj [(Next)10(word)]TJ"]:
            data = start + next_run + b" ET"
            self.assertEqual(self.run_on(data), (0, data))
        for next_run in [b"0 -12 Td (Neighbor)Tj", b"1 0 0 1 18 12 Tm (Neighbor)Tj",
                         b"12 TL (Neighbor)'", b"12 TL T* [(Neighbor)]TJ"]:
            data = start + next_run + b" ET"
            self.assertEqual(self.run_on(data), (1, data.replace(line, b"")))

    def test_preserve_original_xmp(self):
        xml = (b'<x:xmpmeta xmlns:x="adobe:ns:meta/"><rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#">'
               b'<rdf:Description xmlns:pdf="http://ns.adobe.com/pdf/1.3/" pdf:PDFVersion="1.3" />'
               b'</rdf:RDF></x:xmpmeta>  \n')
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "article.pdf"
            with pikepdf.new() as pdf:
                pdf.add_blank_page().obj.Contents = pdf.make_stream(text(WILEY))
                pdf.Root.Metadata = pdf.make_stream(xml, Type=pikepdf.Name.Metadata, Subtype=pikepdf.Name.XML)
                pdf.save(path, fix_metadata_version=False)
            self.assertEqual(stamp.strip(path), 1)
            with pikepdf.open(path) as pdf:
                self.assertEqual(pdf.Root.Metadata.read_bytes(), xml)

    def test_broken_page_entry(self):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "bad.pdf"
            with pikepdf.new() as pdf:
                pdf.add_blank_page().obj.Contents = pdf.make_stream(text(WILEY))
                pdf.add_blank_page()
                pdf.Root.Pages.Kids[1] = pdf.make_stream(b"<x/>", Type=pikepdf.Name.Metadata, Subtype=pikepdf.Name.XML)
                pdf.save(path)
            before = path.read_bytes()
            for check in (True, False):
                with self.assertRaisesRegex(stamp.IntegrityError, "invalid page tree"):
                    stamp.process(path, check=check)
                self.assertEqual(before, path.read_bytes())

    def test_metadata_disguised_as_page(self):
        with tempfile.TemporaryDirectory() as d:
            for xml in (False, True):
                path = Path(d) / "blank.pdf"
                with pikepdf.new() as pdf:
                    first = pdf.add_blank_page()
                    del first.obj.Contents
                    if xml:
                        first.obj.Subtype = pikepdf.Name.XML
                        first.obj.Length = 3758
                    pdf.add_blank_page().obj.Contents = pdf.make_stream(text(WILEY))
                    pdf.save(path)
                if xml:
                    before = path.read_bytes()
                    with self.assertRaisesRegex(stamp.IntegrityError, "page 1"):
                        stamp.strip(path)
                    self.assertEqual(before, path.read_bytes())
                else:
                    self.assertEqual(stamp.strip(path), 1)

    def test_signed_file_kept(self):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "signed.pdf"
            with pikepdf.new() as pdf:
                pg = pdf.add_blank_page()
                pg.obj.Contents = pdf.make_stream(text(WILEY))
                sig = pikepdf.Dictionary(FT=pikepdf.Name.Sig, V=pikepdf.Dictionary(Type=pikepdf.Name.Sig))
                pdf.Root.AcroForm = pikepdf.Dictionary(Fields=[pikepdf.Dictionary(Kids=[sig])])
                pdf.save(path)
            before = path.read_bytes()
            self.assertEqual(stamp.strip(path), 0)
            self.assertEqual(before, path.read_bytes())

    def test_check_shared_form_and_idempotence(self):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "article.pdf"
            with pikepdf.new() as pdf:
                form = pdf.make_stream(b"BT /F1 10 Tf 0 1 -1 0 10 200 Tm (Downloaded by [Library] at 14:53 09 October 2014 )Tj ET")
                form.Type, form.Subtype = pikepdf.Name.XObject, pikepdf.Name.Form
                form.BBox = [0, 0, 600, 800]
                for _ in range(2):
                    pg = pdf.add_blank_page()
                    pg.obj.Resources = pikepdf.Dictionary(XObject=pikepdf.Dictionary(Fm=form))
                    pg.obj.Contents = pdf.make_stream(text(b"Original text") + b"q /Fm Do Q")
                pdf.save(path)
            before = path.read_bytes()
            self.assertEqual(stamp.process(path, check=True), {"Taylor & Francis": 1})
            self.assertEqual(path.read_bytes(), before)
            self.assertEqual(stamp.strip(path), 1)
            after = path.read_bytes()
            self.assertNotEqual(after, before)
            self.assertEqual(stamp.strip(path), 0)
            self.assertEqual(path.read_bytes(), after)
            with pikepdf.open(path) as pdf:
                for pg in pdf.pages:
                    self.assertNotIn(b"Downloaded", pg.Resources.XObject.Fm.read_bytes())
                    self.assertEqual(pg.Contents.read_bytes(), text(b"Original text") + b"q /Fm Do Q")


if __name__ == "__main__":
    unittest.main()
