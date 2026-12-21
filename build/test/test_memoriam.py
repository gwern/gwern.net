#!/usr/bin/env python3
"""Run nginx/memoriam.py (the daily `X-Clacks-Overhead` nginx line) on fixed dates & tables, and check nginx/memoriam.tsv.

Nothing is installed or reloaded: the script only prints. `nginx -t` (if installed) parses the printed line in a
temporary prefix. CC0."""
import importlib.util
import os
from pathlib import Path
import random
import shutil
import subprocess
import tempfile
import unittest

NGINX = Path(__file__).resolve().parents[2] / "nginx"
SCRIPT, TABLE = NGINX / "memoriam.py", NGINX / "memoriam.tsv"
spec = importlib.util.spec_from_file_location("memoriam", SCRIPT)
memoriam = importlib.util.module_from_spec(spec)
spec.loader.exec_module(memoriam)
ENV = {k: v for k, v in os.environ.items() if not k.startswith("BASH_FUNC_")}


class MemoriamTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.tmp = Path(temp.name).resolve()

    def run_script(self, *args, table=None, env=None):
        if table is not None:
            (self.tmp / "t.tsv").write_bytes(table if isinstance(table, bytes) else table.encode())
            args = ("--table", str(self.tmp / "t.tsv")) + args
        return subprocess.run([str(SCRIPT), *args], stdout=subprocess.PIPE, stderr=subprocess.PIPE, cwd=self.tmp,
                              env={**ENV, **(env or {})})

    def refused(self, table, *messages, run=False):
        self.assertEqual(memoriam.parse(table, "t.tsv")[1], list(messages))
        if run:  # the same through the command: stderr, no output, status 1
            result = self.run_script("--date", "01-01", table=table)
            self.assertEqual((result.returncode, result.stdout), (1, b""), result.stderr)
            self.assertEqual(result.stderr.decode().splitlines(), list(messages))

    def test_real_table(self):
        self.assertTrue(os.access(SCRIPT, os.X_OK))
        table, problems = memoriam.parse(TABLE.read_text(encoding="utf-8"))
        self.assertEqual(problems, [])
        self.assertGreaterEqual(len(table), 138)
        self.assertEqual(table["03-12"], ["Terry Pratchett"])
        self.assertEqual(table["06-14"], ["Jorge Luis Borges", "G. K. Chesterton", "Edward FitzGerald", "Roger Zelazny"])
        self.assertEqual(table["02-29"], ["Robert H. Brower"])
        for day, names in table.items():  # no name needs escaping, so that the 404 page shows the header as it is
            self.assertFalse([n for n in names if '"' in n or "\\" in n], day)

    def test_one_name_and_cron_locale(self):
        for env in ({}, {"LC_ALL": "C", "LANG": "C"}, {"LC_ALL": "POSIX", "TZ": "Pacific/Kiritimati"}):
            result = self.run_script("--date", "01-14", table="01-14\tKurt Gödel\n06-09\tShōtetsu\n", env=env)
            self.assertEqual((result.returncode, result.stderr), (0, b""))
            self.assertEqual(result.stdout, 'add_header X-Clacks-Overhead "Kurt Gödel";\n'.encode("utf-8"))

    def test_real_run_today(self):
        result = self.run_script()
        self.assertEqual((result.returncode, result.stderr), (0, b""))
        self.assertRegex(result.stdout.decode("utf-8"), r'\A(add_header X-Clacks-Overhead "[^"\\$]+";\n)?\Z')

    def test_no_name_today(self):
        result = self.run_script("--date", "12-25", table="12-26\tCharles Babbage\n")
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, b"", b""))

    def test_several_names(self):
        table = "# comment\n\n06-14\tA B, C D, E F\n06-15\tG H\n"
        outputs = {self.run_script("--date", "06-14", table=table).stdout for _ in range(40)}  # P(a name unseen) < 1e-6
        self.assertEqual(outputs, {b'add_header X-Clacks-Overhead "%s";\n' % n for n in (b"A B", b"C D", b"E F")})

    def test_fixed_seed(self):
        for seed in range(5):
            expected = random.Random(seed).choice(["A B", "C D", "E F"])
            self.assertEqual(self.capture(["--date", "06-14"], "06-14\tA B, C D, E F\n", seed),
                             'add_header X-Clacks-Overhead "%s";\n' % expected)

    def capture(self, argv, table, seed):
        """main() in a child process whose stdout is a file (it writes bytes to the real stdout)."""
        (self.tmp / "t.tsv").write_text(table)
        code = ("import importlib.util, random, sys\n"
                f"spec = importlib.util.spec_from_file_location('memoriam', {str(SCRIPT)!r})\n"
                "m = importlib.util.module_from_spec(spec); spec.loader.exec_module(m)\n"
                f"sys.exit(m.main({['--table', str(self.tmp / 't.tsv')] + argv!r}, random.Random({seed})))\n")
        return subprocess.run(["python3", "-B", "-c", code], stdout=subprocess.PIPE, check=True, env=ENV).stdout.decode()

    def test_escaping(self):
        self.assertEqual(memoriam.header('A "B" \\C'), 'add_header X-Clacks-Overhead "A \\"B\\" \\\\C";\n')
        result = self.run_script("--date", "01-01", table='01-01\tDwayne "The Rock" Johnson\\\n')
        self.assertEqual(result.stdout, b'add_header X-Clacks-Overhead "Dwayne \\"The Rock\\" Johnson\\\\";\n')

    @unittest.skipUnless(shutil.which("nginx"), "nginx not installed")
    def test_nginx_accepts_lines(self):
        names = 'A "B" \\C\\, Kurt Gödel; {x} #y \'z\', 長禄'
        lines = [memoriam.header(n) for n in names.split(", ")]
        lines += [memoriam.header(n) for ns in memoriam.parse(TABLE.read_text(encoding="utf-8"))[0].values() for n in ns]
        servers = "".join(f"server {{ listen 127.0.0.1:{18500 + i % 1000}; server_name s{i}; {line} }}\n" for i, line in enumerate(lines))
        (self.tmp / "nginx.conf").write_text(f"pid {self.tmp}/pid;\nevents {{}}\nhttp {{ access_log off;\n{servers}}}\n", encoding="utf-8")
        result = subprocess.run(["nginx", "-t", "-e", "stderr", "-p", f"{self.tmp}/", "-c", "nginx.conf"],
                                stdout=subprocess.PIPE, stderr=subprocess.PIPE, env=ENV)
        self.assertEqual(result.returncode, 0, result.stderr.decode(errors="replace"))

    def test_invalid_tables(self):
        self.refused("01-01\tA B\n01-02\tC D, A B\n", "t.tsv:2: Duplicate value found: A B", run=True)
        self.refused("01-01\tA B, A B\n", "t.tsv:1: Duplicate value found: A B")
        self.refused("01-01\tA B\n01-01\tC D\n", "t.tsv:2: Duplicate date found: 01-01", run=True)
        self.refused("01-01\tA B\n02-30\tC D\n13-01\tE F\n02-29\tG H\n", "t.tsv:2: impossible date: 02-30", "t.tsv:3: impossible date: 13-01", run=True)
        for line in ("01-01 A B", "1-1\tA B", "01-01\t", "01-01\t  ", "01-01", "01-01\tA B\tC D", " 01-01\tA B", '["01-01"]="A B"'):
            self.refused("01-02\tX Y\n" + line + "\n", f"t.tsv:2: malformed line (expected 'MM-DD<tab>Name, Name'): {line!r}")
        for names in ("A B, ", "A B, , C D", ", A B", "A B,  C D", "A B "):
            self.refused(f"01-01\t{names}\n", f"t.tsv:1: empty or whitespace-padded name in {names!r}")
        for name in ("A $host B", "A\x07B", "A\x9fB"):
            self.refused(f"01-01\t{name}\n", f"t.tsv:1: name cannot be an nginx header value (control character or '$'): {name!r}")
        # every problem is reported, & a bad table refuses every day, not only its own
        result = self.run_script("--date", "05-05", table="05-05\tA B\n02-30\tC D\nnonsense\n")
        self.assertEqual((result.returncode, result.stdout), (1, b""))
        self.assertEqual(len(result.stderr.splitlines()), 2)

    def test_unreadable_table_and_usage(self):
        result = self.run_script("--table", str(self.tmp / "missing.tsv"))
        self.assertEqual((result.returncode, result.stdout), (1, b""))
        self.assertIn(b"missing.tsv", result.stderr)
        result = self.run_script("--date", "01-01", table=b"01-01\tKurt G\xf6del\n")  # Latin-1, not UTF-8
        self.assertEqual((result.returncode, result.stdout), (1, b""))
        for args in (("--date", "02-30"), ("--date", "2026-01-01"), ("--date", "1-1"), ("extra",)):
            result = self.run_script(*args, table="01-01\tA B\n")
            self.assertEqual((result.returncode, result.stdout), (2, b""), args)
        self.assertEqual(self.run_script("--date", "02-29", table="02-29\tA B\n").stdout, b'add_header X-Clacks-Overhead "A B";\n')

    def test_today_is_new_york(self):
        def date():
            return subprocess.run(["date", "+%m-%d"], stdout=subprocess.PIPE, env={**ENV, "TZ": "America/New_York"}).stdout.decode().strip()
        code = f"import sys; sys.path.insert(0, {str(NGINX)!r}); import memoriam; print(memoriam.today())"
        for zone in ("Pacific/Kiritimati", "Pacific/Pago_Pago"):  # UTC+14 & UTC-11: one of them is always on another date
            before = date()
            got = subprocess.run(["python3", "-B", "-c", code], stdout=subprocess.PIPE, env={**ENV, "TZ": zone}).stdout.decode().strip()
            self.assertIn(got, {before, date()})


if __name__ == "__main__":
    unittest.main()
