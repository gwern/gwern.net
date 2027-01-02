#!/usr/bin/env python3
"""Offline tests of `metadata-finder.py`: the checks which keep invented references out."""
import importlib.util, json, unittest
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

    def test_real_abstract(self):
        self.assertEqual(mf.real_abstract('(1962). The Meanings of Color. The Journal of General Psychology: Vol. 67, No. 1, pp. 89-99.'), '')
        self.assertEqual(mf.real_abstract('Effects are minimal. (PsycINFO Database Record (c) 2017 APA)'), 'Effects are minimal.')

    def test_initials(self):
        self.assertEqual([mf.initials(n) for n in ('E. T. Jaynes', 'C. Ghez', 'J.-P. Changeux', 'Till Roenneberg', 'Robert A. J. Matthews')], [True, True, True, False, False])

    def test_valid_date(self):
        self.assertEqual([mf.valid_date(d) for d in ('1978', '1978-10', '1978-10-13', '1978-13', '9999', 'October 1978')], [True, True, True, False, False, False])


class Find(unittest.TestCase):
    def find(self, databases=({}, {}), registered='', better='', entry=None, strict=False, references='', **answer):
        text = ANSWER['title'] + ' ' + ABSTRACT + references
        with mock.patch.multiple(mf, local_file=lambda _: Path('/x/2022-smith.pdf'), read_pdf=lambda *_: ('doi:10.1000/xyz\nAttached: pages 1--2 of 2. ' + text, text, b'', False), warn=mock.DEFAULT,
                                 from_databases=lambda _: tuple(map(dict, databases)), registered_title=lambda _: registered, better_doi=lambda *_: better,
                                 research=lambda *_: {**ANSWER, **answer}, existing=lambda _: entry) as mocks:
            return mf.find('x', strict=strict)[1], str(mocks['warn'].call_args_list)

    def test_abstract(self):
        self.assertEqual(self.find(abstract=ABSTRACT, abstract_kind='abstract', abstract_source='document')[0]['abstract'], mf.clean(ABSTRACT))
        record, warnings = self.find(abstract='We found that lithium is common in the water which Americans drink every day.', abstract_source='document')
        self.assertNotIn('abstract', record)
        self.assertIn('omitted the abstract', warnings)

    def test_strict(self):
        quote = {'abstract': ABSTRACT, 'abstract_source': 'document', 'strict': True}
        self.assertEqual(self.find(abstract_kind='abstract', **quote)[0]['abstract'], mf.clean(ABSTRACT))
        record, warnings = self.find(abstract_kind='excerpt', **quote)
        self.assertNotIn('abstract', record)
        self.assertIn('only an excerpt', warnings)
        with mock.patch.object(mf, 'warn'): # a scan, whose text cannot confirm it
            self.assertIsNone(mf.check_abstract(ABSTRACT, 'document', 'garbage', True))
            self.assertIsNotNone(mf.check_abstract(ABSTRACT, 'document', 'garbage', True, strict=True))

    def test_json(self):
        record = {'title': 'A < B', 'authors': ['A. Smith', 'B. Jones'], 'abstract': 'One.\n\nTwo <em>n</em> < 3.'}
        self.assertEqual(json.loads(mf.as_json('/doc/x.pdf', record)), {'url': '/doc/x.pdf', 'title': 'A &lt; B', 'authors': 'A. Smith, B. Jones', 'date': '', 'doi': '',
                                                                        'abstract': '<p>One.</p>\n<p>Two <em>n</em> &lt; 3.</p>'})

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
        title = 'Unrelated zebra genomics handbook'  # its title is in the PDF, but only in the references
        record, warnings = self.find(references=' filler' * 1000 + title, databases=({'title': title}, {'title': 'crossref'}))
        self.assertIn('another paper', warnings)

    def test_databases_win(self):
        record = self.find(databases=({'title': ANSWER['title'], 'authors': ['B. Jones'], 'date': '2021'}, {'title': 'crossref'}), title='Changed title', authors=['Ann Smith'])[0]
        self.assertEqual((record['title'], record['authors'], record['date']), (ANSWER['title'], ['B. Jones'], '2021'))


    def test_existing_entry(self):
        """An existing entry is kept as it is, except for its missing abstract & a vague date."""
        entry = ['/doc/a.pdf', ANSWER['title'], 'B. Jones', '2022-01-01', '2020-02-02', '[("doi","10.1000/xyz"),("id","jones-lithium")]', 'biology']
        wrong = {'title': ANSWER['title'] + ': A review', 'authors': ['Bob Jones'], 'date': '2022-10-05', 'abstract': ABSTRACT}
        record, _ = self.find(databases=(wrong, dict.fromkeys(wrong, 'crossref')), entry=entry)
        self.assertEqual(mf.gtx('x', record).splitlines()[1:8], [*entry[:3], '2022-10-05', *entry[4:]])
        record, warnings = self.find(databases=({**wrong, 'date': '2019'}, dict.fromkeys(wrong, 'crossref')), entry=entry)
        self.assertEqual(record['date'], '2022-01-01')
        self.assertIn('2019', warnings)
        record, _ = self.find(entry=entry, title='Changed', authors=['Ann'], doi='10.1/z', date='2022-10', abstract=ABSTRACT, abstract_source='document')
        self.assertEqual((record['title'], record['authors'], record['date'], record['doi'], record['abstract']), (ANSWER['title'], ['B. Jones'], '2022-10', '10.1000/xyz', mf.clean(ABSTRACT)))


class GTX(unittest.TestCase):
    def test_gtx(self):
        lines = mf.gtx('/doc/a.pdf', {'title': 'A <em>B</em> & C', 'authors': ['X Y', 'Z W'], 'date': '2022-10', 'doi': '10.1/a', 'abstract': 'p <0.5\n\nEnd.', 'highlights': ['One', 'Two']}).splitlines()
        self.assertEqual(lines[:5] + lines[6:], ['---', '/doc/a.pdf', 'A <em>B</em> &amp; C', 'X Y, Z W', '2022-10', '[("doi","10.1/a")]', '',
                                                '<p>One • Two</p>', '<hr> <!-- bullet-point summary end -->', '<p>p &lt;0.5</p>', '<p>End.</p>'])


if __name__ == '__main__': unittest.main()
