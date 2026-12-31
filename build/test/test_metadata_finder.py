#!/usr/bin/env python3
"""Offline tests of `metadata-finder.py`: the checks which keep invented references out."""
import importlib.util, unittest
from pathlib import Path
from unittest import mock

SPEC = importlib.util.spec_from_file_location('metadata_finder', Path(__file__).resolve().parents[1] / 'metadata-finder.py')
mf = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(mf)

ABSTRACT = 'Lithium ranged from <0.5 to 130 μg/L in surface water, and was higher (p > 0.6) in ground-\nwater samples from 21 utilities.'
ANSWER = {'title': 'Lithium in drinking water sources', 'authors': ['A. Smith'], 'date': '2022-10', 'doi': '', 'abstract': '', 'abstract_kind': 'none',
          'abstract_source': '', 'highlights': [], 'sources': []}


class Text(unittest.TestCase):
    def test_words(self):
        self.assertEqual(mf.words('<em>Café</em> ground-\nwater <0.5 but >3'), ['cafe', 'groundwater', '0', '5', 'but', '3'])

    def test_quoted(self):
        self.assertEqual(mf.quoted('Lithium ranged from &lt;0.5 to 130 μg/L in surface water, and was higher (p > 0.6) in groundwater', ABSTRACT), 1)
        self.assertEqual(mf.quoted('Attempts to demonstrate trade-offs', 'Attemptsto demonstratetrade-offs\nbetweenalternative'), 1)
        self.assertLess(mf.quoted('Surface water had less lithium than ground water did, across all of the utilities which were sampled', ABSTRACT), 0.2)

    def test_same_title(self):
        self.assertTrue(mf.same_title('The Conditions of <em>Retention</em>', 'The conditions of retention'))
        self.assertTrue(mf.same_title('Lithium in drinking water sources', 'Lithium in drinking water sources: A review'))
        self.assertFalse(mf.same_title('Lithium', 'Lithium in drinking water sources'))
        self.assertFalse(mf.same_title('', 'Lithium'))

    def test_plain(self):
        self.assertEqual(mf.plain('<jats:title>Abstract</jats:title><jats:p>From <0.5 to <jats:italic>n</jats:italic> > 3</jats:p>'), 'From <0.5 to <em>n</em> > 3')

    def test_initials(self):
        self.assertEqual([mf.initials(n) for n in ('E. T. Jaynes', 'C. Ghez', 'J.-P. Changeux', 'Till Roenneberg', 'Robert A. J. Matthews')], [True, True, True, False, False])

    def test_valid_date(self):
        self.assertEqual([mf.valid_date(d) for d in ('1978', '1978-10', '1978-10-13', '1978-13', '9999', 'October 1978')], [True, True, True, False, False, False])


class Find(unittest.TestCase):
    def find(self, databases=({}, {}), registered='', better='', **answer):
        text = ANSWER['title'] + ' ' + ABSTRACT
        with mock.patch.multiple(mf, local_file=lambda _: Path('/x/2022-smith.pdf'), read_pdf=lambda *_: (text + ' doi:10.1000/xyz', text, b'', False), warn=mock.DEFAULT,
                                 from_databases=lambda _: tuple(map(dict, databases)), registered_title=lambda _: registered, better_doi=lambda *_: better,
                                 research=lambda *_: {**ANSWER, **answer}) as mocks:
            return mf.find('x')[1], str(mocks['warn'].call_args_list)

    def test_abstract(self):
        self.assertEqual(self.find(abstract=ABSTRACT, abstract_kind='abstract', abstract_source='document')[0]['abstract'], mf.clean(ABSTRACT))
        record, warnings = self.find(abstract='We found that lithium is common in the water which Americans drink every day.', abstract_source='document')
        self.assertNotIn('abstract', record)
        self.assertIn('omitted the abstract', warnings)

    def test_doi(self):
        self.assertEqual(self.find(doi='10.1000/right', registered=ANSWER['title'])[0]['doi'], '10.1000/right')
        self.assertNotIn('doi', self.find(doi='10.1000/wrong', registered='Another paper entirely')[0])
        self.assertNotIn('doi', self.find(doi='10.1000/fake')[0])
        self.assertEqual(self.find(doi='10.2307/1', registered=ANSWER['title'], better='10.1093/sf')[0]['doi'], '10.1093/sf')
        record, warnings = self.find(better='10.65215/repost')
        self.assertNotIn('doi', record)
        self.assertIn('possible DOI', warnings)

    def test_cited_doi(self):
        """The first DOI in a PDF may be that of a paper which it cites."""
        record, warnings = self.find(databases=({'title': 'Unrelated zebra genomics handbook'}, {'title': 'crossref'}))
        self.assertEqual(record['title'], ANSWER['title'])
        self.assertIn('another paper', warnings)

    def test_databases_win(self):
        record = self.find(databases=({'title': ANSWER['title'], 'authors': ['B. Jones'], 'date': '2021'}, {'title': 'crossref'}), title='Changed title', authors=['Ann Smith'])[0]
        self.assertEqual((record['title'], record['authors'], record['date']), (ANSWER['title'], ['B. Jones'], '2021'))


class GTX(unittest.TestCase):
    def test_gtx(self):
        lines = mf.gtx('/doc/a.pdf', {'title': 'A <em>B</em> & C', 'authors': ['X Y', 'Z W'], 'date': '2022-10', 'doi': '10.1/a', 'abstract': 'p <0.5\n\nEnd.', 'highlights': ['One', 'Two']}).splitlines()
        self.assertEqual(lines[:5] + lines[6:], ['---', '/doc/a.pdf', 'A <em>B</em> &amp; C', 'X Y, Z W', '2022-10', '[("doi","10.1/a")]', '',
                                                '<p>One • Two</p>', '<hr> <!-- bullet-point summary end -->', '<p>p &lt;0.5</p>', '<p>End.</p>'])


if __name__ == '__main__': unittest.main()
