#!/usr/bin/env python3
"""Tests of `crossref-checker.py` (no network)."""
import contextlib
import importlib.util
import io
from pathlib import Path
import tempfile
import unittest
from unittest import mock

BUILD = Path(__file__).resolve().parent.parent
spec = importlib.util.spec_from_file_location('crossref_checker', BUILD / 'crossref-checker.py')
checker = importlib.util.module_from_spec(spec); spec.loader.exec_module(checker)

def people(*names): return [dict(zip(('given', 'family'), n.rsplit(' ', 1))) for n in names]


class CrossrefCheckerTest(unittest.TestCase):
    def test_preprint_doi(self):
        for url, doi in (('https://www.biorxiv.org/content/10.1101/2022.01.07.475305.full', '10.1101/2022.01.07.475305'), ('https://www.biorxiv.org/content/10.1101/234815v2.full', '10.1101/234815'),
                         ('https://www.biorxiv.org/content/early/2018/02/12/240614', '10.1101/240614'), ('https://www.medrxiv.org/content/10.64898/2026.11.18.767638.full#x', '10.64898/2026.11.18.767638'),
                         ('https://papers.ssrn.com/sol3/papers.cfm?abstract_id=3650704', '10.2139/ssrn.3650704'), ('https://osf.io/preprints/psyarxiv/nj8ga_v1', '10.31234/osf.io/nj8ga'),
                         ('https://osf.io/preprints/socarxiv/d5a9h', '10.31235/osf.io/d5a9h'), ('https://osf.io/9rfny/', ''), ('https://arxiv.org/abs/1510.04389', ''), ('/doc/iq/1996-bouchard-2.pdf', '')):
            with self.subTest(url): self.assertEqual(checker.preprint_doi(url), doi)

    def test_omitted(self):
        self.assertEqual(checker.omitted('James J. Lee, Carson C. Chow', people('James J. Lee', 'Matt McGue', 'William G. Iacono', 'Carson C. Chow')), ['Matt McGue', 'William G. Iacono'])
        self.assertEqual(checker.omitted('Y. E. Willems, M. Bartels', people('Y.E. Willems', 'M. Bartels', 'J. Li')), ['J. Li']) # 'Li' is inside 'Willems'
        for byline, authors in (('Jane Doe', people('Jane Doe')), ('Bert Chan', people('Bert Chan') + [{'name': 'Hong Kong'}]), ('Bert Chan', people('Bert Chan', 'Clemson University')),
                                ('José Hernández-Orallo, Anna Li', people('José Hernandez Orallo', 'Anna Li', 'Jose Hernández-Oralo')), ('The Brainstorm Consortium', people('Verneri Anttila', 'Jane Doe')),
                                ('Jane Doe', people('Jane Doe', *(f'A{i} Member{i}' for i in range(checker.ROLL + 1)))), ('', people('Jane Doe'))):
            with self.subTest(byline): self.assertEqual(checker.omitted(byline, authors), [])

    def test_same_paper(self):
        item = {'DOI': '10.1086/1', 'type': 'journal-article', 'title': ['The effects of <i>X</i> on Y'], 'subtitle': ['Evidence from Z'], 'author': people('J. Doe', 'R. Roe')}
        self.assertTrue(checker.same_paper('The Effects of <em>X</em> on Y: Evidence from Z', 'Jane Doe, Richard Roe', item))
        self.assertFalse(checker.same_paper('The Effects of X on Y', 'Ann Other', item))
        self.assertFalse(checker.same_paper('Something Else Entirely About W', 'Jane Doe', item))
        self.assertFalse(checker.same_paper('The Effects of X on Y', 'Jane Doe', {**item, 'DOI': '10.2139/ssrn.1'}))

    def test_findings_are_printed_once(self):
        todo = '<!-- TODO (2026-12-27): replace this preprint with the published version when a fulltext is available (paywalled): "T", Doe 2021, J; https://doi.org/10.1016/j.x -->'
        gtx = ('---\nhttps://www.biorxiv.org/content/10.1101/1.full\nT\nJane Doe\n2020\n2020-01-01\n[("doi","10.1101/1")]\n\n<p>x</p>\n'
               f'---\nhttps://osf.io/preprints/psyarxiv/abcde\nU\nJane Doe\n2020\n2020-01-01\n\n\n{todo}\n')
        crossref = {'10.1101/1': {'DOI': '10.1101/1', 'author': people('Jane Doe', 'Richard Roe'), 'relation': {'is-preprint-of': [{'id-type': 'doi', 'id': '10.1038/x'}]}}}
        openalex = {'results': [{'doi': 'https://doi.org/10.1016/j.x', 'locations': [{'is_oa': True, 'version': 'publishedVersion', 'pdf_url': 'https://example.org/x.pdf'}]}]}
        def run(*args):
            with contextlib.redirect_stdout(io.StringIO()) as out: checker.main(list(args))
            return out.getvalue()
        with tempfile.TemporaryDirectory() as d:
            Path(d, 'metadata').mkdir(); Path(d, 'metadata/half.gtx').write_text(gtx, encoding='utf-8')
            with mock.patch.multiple(checker, WIKI=d + '/', CHECKED=d + '/checked.txt', crossref=lambda dois: {k: crossref[k] for k in dois if k in crossref}, get=lambda url: openalex):
                self.assertEqual(run('bylines'), '') # an old annotation
                self.assertIn('omits 1: Richard Roe', run('--all', 'bylines'))
                out = run('published')
                self.assertIn('published as https://doi.org/10.1038/x', out); self.assertIn('now free: https://example.org/x.pdf', out)
                self.assertEqual(run('--all', 'bylines', 'published'), '')
                with mock.patch.multiple(checker, crossref=lambda dois: {}, get=lambda url: None): self.assertEqual(run('--all', 'bylines', 'published'), '') # offline


if __name__ == '__main__': unittest.main()
