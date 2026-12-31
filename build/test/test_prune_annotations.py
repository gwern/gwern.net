#!/usr/bin/env python3
"""Run prune-annotations.py on a scratch wiki. CC0."""
from pathlib import Path
import subprocess
import tempfile
import unittest

SCRIPT = Path(__file__).resolve().parents[1] / "prune-annotations.py"


class PruneTest(unittest.TestCase):
    def test_prune(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            for name in ["doc/a.pdf", "doc/tag/index.md", "doc/page.md", "doc/odd#1.txt"]:
                (root / name).parent.mkdir(parents=True, exist_ok=True)
                (root / name).touch()
            keep = ["%2Fdoc%2Fa.pdf.html", "%2Fdoc%2Fa.pdf%23page%3D2.json", "%2Fdoc%2Ftag%2Findex.html", "%2Fdoc%2Fpage.html",
                    "%2Fdoc%2Fpage-gone.html", "%2Fdoc%2Fodd%231.txt.html", "https%3A%2F%2Fexample.com%2Fdoc%2Fb.pdf.html", "%2Fnicotine.html"]
            gone = ["%2Fdoc%2Fb.pdf.html", "%2Fdoc%2Fb.pdf%23page%3D2.json", "%2Fdoc%2Fold%2Findex.html"]
            folders = [root / "metadata/annotation" / f for f in ("", "backlink", "similar", "link-bibliography")]
            for folder in folders:
                folder.mkdir(parents=True, exist_ok=True)
                for name in keep + gone:
                    (folder / name).touch()
            (folders[0] / "%2Fdoc%2Fa.pdf%23page%3D2.html").touch()  # else pruned as unpaired
            keep_top = keep + ["%2Fdoc%2Fa.pdf%23page%3D2.html"]
            (folders[0] / "https%3A%2F%2Fexample.com%2Fexpired.json").touch()
            for args in (["--dry-run"], []):
                for folder in folders:
                    self.assertTrue((folder / gone[0]).exists())
                subprocess.run(["python3", "-B", SCRIPT, *args], cwd=root, check=True, stdout=subprocess.DEVNULL)
            for folder in folders:
                self.assertEqual({p.name for p in folder.iterdir() if p.is_file()}, set(keep_top if folder == folders[0] else keep))

    def test_stale(self):
        """A fragment whose PDF link has a missing file or page is deleted, in both formats; but not in backlink/."""
        import pikepdf
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            (root / "doc").mkdir()
            with pikepdf.new() as pdf:
                for _ in range(2):
                    pdf.add_blank_page()
                pdf.save(root / "doc/two.pdf")
            links = {"good": "/doc/two.pdf#page=2", "bare": "/doc/two.pdf#google", "remote": "https://example.com/x.pdf#page=9",
                     "page": "/doc/two.pdf#page=3", "moved": "/doc/gone.pdf#page=1"}
            for folder in ("", "backlink", "link-bibliography"):
                directory = root / "metadata/annotation" / folder
                directory.mkdir(parents=True, exist_ok=True)
                for name, url in links.items():
                    (directory / f"{name}.html").write_text(f'<p><a href="{url}">x</a></p>')
                    (directory / f"{name}.json").touch()
            subprocess.run(["python3", "-B", SCRIPT], cwd=root, check=True, stdout=subprocess.DEVNULL)
            for folder in ("", "backlink", "link-bibliography"):
                left = {p.name for p in (root / "metadata/annotation" / folder).iterdir() if p.is_file()}
                names = links if folder == "backlink" else ("good", "bare", "remote")
                self.assertEqual(left, {f"{n}{s}" for n in names for s in (".html", ".json")})


if __name__ == "__main__":
    unittest.main()
