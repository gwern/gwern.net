"""Read the Hakyll source, cached dates and local page/section HTML together."""
import json
from pathlib import Path
import subprocess
import sys
import tempfile

exe = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory() as tmp:
    root = Path(tmp)
    meta = root / 'metadata'
    meta.mkdir()
    for name in ['me', 'full', 'auto']:
        (meta / (name + '.gtx')).touch()
    def record(p, created="2020"):
        return f'---\n/{p}\nTitle\nAuthor\n{created}\n2021\n[("note","Keep")]\nfoo\nAbstract.\n'
    (meta / 'half.gtx').write_text(record('My-Page') + record('My-Page#part', '1990')
                                   + record('Missing') + record('Bad') + record('Dup') * 2)
    for path, date in [('My Page','2024-02-29'),('Missing',''),('Bad','2023-02-29'),('Dup','2021')]:
        modified = f'modified: {date}\n' if date else ''
        (root / (path + '.md')).write_text(f'---\ncreated: 2020\n{modified}...\nText\n')
    html = root / '_site'
    html.mkdir()
    (html / 'My-Page').write_text("""
      <head><meta name="title" content="Title"><meta name="dc.date.issued" content="2020">
      <meta name="dcterms.modified" content="2024-02-29"></head>
      <body><div class="abstract">Body</div><section id="part"><h2>Part</h2>
      <div class="abstract scrape-abstract-not">Private</div></section></body>""")
    (html / 'Bad').write_text('<meta name="title" content="Bad"><body>')
    def snapshot():
        return {p: p.read_bytes() for p in root.rglob('*') if p.is_file()}
    before = snapshot()
    output = subprocess.check_output([exe, '--html', '_site', 'My Page.md', 'My Page.md#part',
                                      'Bad.md','Missing.md','Dup.md'], cwd=root)
    page, section, bad, missing, duplicate = map(json.loads,output.splitlines())
    assert page['url'] == '/My-Page' and page['status'] == 'different-modification', page
    assert page['html']['status'] == 'match' and page['html']['abstract_present']
    assert section['status'] == 'review-publication' and section['html']['status'] == 'suppressed'
    assert bad['markdown']['modified'] == {'invalid':'2023-02-29'} and bad['html']['status']=='invalid'
    assert missing['status']=='incomplete' and missing['markdown']['modified']=={'missing':True}
    assert duplicate['status']=='multiple-records' and len(duplicate['locations'])==2
    assert snapshot() == before
