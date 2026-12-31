#!/usr/bin/env python3
"""Run doc-preview.py (LibreOffice HTML previews for sync.sh) in a temporary tree with a stand-in `libreoffice`.

The stand-in reads its instructions from the 'document' it is given (JSON: the HTML & sidecars to write, the exit
status, whether to hang), so every file in a run can behave differently. Nothing touches ~/wiki. CC0."""
import importlib.util
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import tempfile
import time
import unittest
from urllib.parse import unquote, urlsplit

BUILD = Path(__file__).resolve().parents[1]
SCRIPT = BUILD / "doc-preview.py"
OFFICE = r'''#!/usr/bin/python3 -I
import json, os, signal, subprocess, sys, time
from pathlib import Path
args = sys.argv[1:]
out = Path(args[args.index('--outdir') + 1]); source = Path(args[-1]); plan = json.loads(source.read_text())
with open(os.environ['CALLS'], 'a') as calls:
    calls.write(json.dumps({'args': args, 'input': args[-1], 'out': str(out), 'pid': os.getpid(), 'sid': os.getsid(0),
                            'profile': next(a.split('=', 1)[1] for a in args if a.startswith('-env:UserInstallation='))}) + '\n')
if 'barrier' in plan:  # both conversions must be running at once
    marker = Path(plan['barrier']) / source.name; marker.touch(); end = time.monotonic() + 10
    while len(list(marker.parent.iterdir())) < 2:
        assert time.monotonic() < end, 'concurrency barrier timed out'
        time.sleep(.01)
print(plan.get('say', ''), end='')
if 'html' in plan:
    (out / (source.stem + '.html')).write_text(plan['html'])
for name, text in plan.get('sidecars', {}).items():
    (out / name).write_text(text)
if plan.get('orphan'):  # the launcher exits, something of its group lives on
    child = subprocess.Popen([sys.executable, '-I', '-c', 'import time; print("ready", flush=True); time.sleep(60)'], stdout=subprocess.PIPE)
    child.stdout.readline()
    Path(os.environ['CALLS'] + '.pids').open('a').write(f'{os.getpid()} {child.pid}\n')
if plan.get('hang'):  # like soffice.bin: a child in the same process group, which may ignore SIGTERM
    code = 'import signal, sys, time; %s; print("ready", flush=True); time.sleep(60)' % (
        'signal.signal(signal.SIGTERM, signal.SIG_IGN)' if plan['hang'] == 'stubborn' else 'pass')
    child = subprocess.Popen([sys.executable, '-I', '-c', code], stdout=subprocess.PIPE)
    child.stdout.readline()
    Path(os.environ['CALLS'] + '.pids').open('a').write(f'{os.getpid()} {child.pid}\n')
    if plan['hang'] == 'stubborn':
        signal.signal(signal.SIGTERM, signal.SIG_IGN)
    time.sleep(60)
sys.exit(plan.get('exit', 0))
'''


def alive(pid):
    try:
        return Path(f"/proc/{pid}/stat").read_text().rsplit(")", 1)[1].split()[0] != "Z"
    except OSError:
        return False


class DocPreviewTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory(prefix="doc preview ")
        self.addCleanup(temp.cleanup)
        self.home = Path(temp.name).resolve()
        self.root, self.bin = self.home / "wi ki", self.home / "bin"
        for folder in (self.root / "doc", self.bin, self.home / "tmp"):
            folder.mkdir(parents=True)
        tool = self.bin / "libreoffice"
        tool.write_text(OFFICE)
        tool.chmod(0o700)
        # Only the stand-in is on PATH, and no inherited variables (`BASH_FUNC_*` etc.).
        self.env = dict(HOME=str(self.home), PATH=str(self.bin), TMPDIR=str(self.home / "tmp"),
                        CALLS=str(self.home / "calls"))
        self.old = os.umask(0o022)
        self.addCleanup(os.umask, self.old)

    def doc(self, name, html="<p>x</p>", **plan):
        path = self.root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        if html is not None:
            plan["html"] = html
        path.write_text(json.dumps(plan))
        return name

    def site(self, name):
        return self.root / "_site" / name

    def start(self, *args, cwd=None, **env):
        process = subprocess.Popen(["/usr/bin/python3", "-I", "-B", SCRIPT, *args], cwd=cwd or self.root,
                                   env=dict(self.env, **env), stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
        self.addCleanup(self.reap, process)
        return process

    def reap(self, process):
        """A failed test must not leave the script or its stand-ins running."""
        if process.poll() is None:
            process.kill()
            process.communicate()
        pids = self.home / "calls.pids"
        for pid in (pids.read_text().split() if pids.exists() else []):
            try:
                ours = "time.sleep(60)" in Path(f"/proc/{pid}/cmdline").read_text() or str(self.bin) in Path(f"/proc/{pid}/cmdline").read_text()
            except OSError:
                continue
            if ours:
                os.kill(int(pid), signal.SIGKILL)

    def run_preview(self, *args, status=0, **kwargs):
        process = self.start(*args, **kwargs)
        out, err = process.communicate(timeout=60)
        self.assertEqual(process.returncode, status, (out, err))
        self.assertNotIn("Traceback", err)
        self.assertEqual(out, "")
        return err

    def calls(self):
        log = self.home / "calls"
        return [json.loads(line) for line in log.read_text().splitlines()] if log.exists() else []

    def clean(self):
        self.assertEqual([p for p in self.root.rglob(".libreoffice.*")], [])

    def test_extensions(self):
        # `find ./doc/ -type f -name "*.EXT"`: below ./doc/ only, case-sensitive, regular files only, odd names intact.
        names = ["doc/nested/a [1].docx", "doc/b *.odt", "doc/it's \"q\".docx", "doc/-dash.docx", "doc/.hidden/h.docx"]
        for name in names:
            self.doc(name, html=name)
        for name in ["unrelated.docx", "doc/no.csv", "doc/UPPER.DOCX", "doc/docx", "doc/x.docx.bak"]:
            self.doc(name)
        (self.root / "doc/link.docx").symlink_to("no.csv")
        (self.root / "doc/folder.docx").mkdir()
        self.assertEqual(self.run_preview("--embed-images", "--jobs", "3", "docx", "odt"), "")
        self.assertCountEqual([call["input"] for call in self.calls()], ["./" + name for name in names])
        for name in names:
            self.assertEqual(self.site(name + ".html").read_text(), name)
        call = self.calls()[0]
        self.assertEqual(call["args"][:6], ["--headless", "--norestore", "--nologo", "--nofirststartwizard",
                                            "--convert-to", "html:HTML:EmbedImages"])
        profile = urlsplit(call["profile"])  # a file: URI without spaces, private to the conversion, as is the outdir
        self.assertEqual((profile.scheme, profile.netloc), ("file", ""))
        self.assertNotIn(" ", call["profile"])
        self.assertEqual(Path(unquote(profile.path)).parent, Path(call["out"]).parent)
        self.assertRegex(Path(call["out"]).parent.name, r"^\.libreoffice\.")
        self.assertNotEqual(call["sid"], os.getsid(0))  # its own session, so the whole group can be killed
        self.assertEqual(len({c["out"] for c in self.calls()}), len(names))
        self.clean()
        # no match, & a second run (everything cached): nothing is run
        before = len(self.calls())
        self.assertEqual(self.run_preview("missing"), "")
        self.assertEqual(self.run_preview("docx", "odt"), "")
        self.assertEqual(len(self.calls()), before)
        self.assertEqual(self.run_preview("csv"), "")
        self.assertEqual(self.calls()[-1]["args"][5], "html")

    def test_files(self):
        one, two = self.doc("doc/a b.xls", html="one"), self.doc("-lead 'q\".csv", html="two")
        self.assertEqual(self.run_preview("--", one, two), "")
        self.assertEqual(self.site(one + ".html").read_text(), "one")
        self.assertEqual(self.site(two + ".html").read_text(), "two")
        self.assertCountEqual([call["input"] for call in self.calls()], [one, "./" + two])  # never an option
        self.assertEqual({call["args"][5] for call in self.calls()}, {"html"})
        # a preview outside _site/ is refused before anything runs
        for bad in (str(self.root / one), "doc/../doc/a b.xls"):
            self.assertIn("Not a file below the working directory", self.run_preview(bad, status=1))
        self.assertIn("Not a file below", self.run_preview(one, "doc/absent.xls", status=1))
        self.assertEqual(len(self.calls()), 2)
        self.run_preview(status=2)
        self.assertIn("Cannot list ./doc/", self.run_preview("docx", status=1, cwd=self.home))
        self.assertIn("not found: libreoffice", self.run_preview("docx", status=1, PATH=str(self.home / "tmp")))

    def test_same_stem_concurrently(self):
        barrier = self.home / "barrier"
        barrier.mkdir()
        self.doc("doc/a.doc", html="from doc", barrier=str(barrier))
        self.doc("doc/a.docx", html="from docx", barrier=str(barrier))
        self.assertEqual(self.run_preview("--jobs", "2", "doc", "docx"), "")
        self.assertEqual(self.site("doc/a.doc.html").read_text(), "from doc")
        self.assertEqual(self.site("doc/a.docx.html").read_text(), "from docx")
        outs = {call["out"] for call in self.calls()}
        self.assertEqual(len(outs), 2)
        self.assertEqual(len({call["profile"] for call in self.calls()}), 2)
        self.clean()

    def test_modes(self):
        # The work directory is 0700 (mkdtemp); what is published has the mode LibreOffice wrote under the umask.
        name = self.doc("doc/m.xls", sidecars={"m_html_1.png": "image"})
        self.run_preview("xls")
        self.assertEqual(self.site(name + ".html").stat().st_mode & 0o777, 0o644)
        self.assertEqual(self.site("doc/m_html_1.png").stat().st_mode & 0o777, 0o644)
        self.assertEqual(self.site("doc").stat().st_mode & 0o777, 0o755)

    def test_sidecars(self):
        for case in ("absent", "identical", "different", "symlink"):
            name = self.doc(f"doc/{case}/report.xls", html='<img src="report_html_1.png">',
                            sidecars={"report_html_1.png": "new sidecar", ".dot": "hidden"})
            sidecar = self.site(f"doc/{case}/report_html_1.png")
            sidecar.parent.mkdir(parents=True)
            if case in ("identical", "different"):
                sidecar.write_text("new sidecar" if case == "identical" else "existing sidecar")
            elif case == "symlink":
                sidecar.symlink_to("nowhere")
        err = self.run_preview("xls", status=1)
        for case in ("absent", "identical"):
            self.assertEqual(self.site(f"doc/{case}/report_html_1.png").read_text(), "new sidecar")
            self.assertEqual(self.site(f"doc/{case}/.dot").read_text(), "hidden")
            self.assertEqual(self.site(f"doc/{case}/report.xls.html").read_text(), '<img src="report_html_1.png">')
        self.assertEqual(self.site("doc/different/report_html_1.png").read_text(), "existing sidecar")
        self.assertTrue(self.site("doc/symlink/report_html_1.png").is_symlink())
        for case in ("different", "symlink"):  # the HTML is not published, nor the sidecar which did not collide
            self.assertEqual(os.listdir(self.site(f"doc/{case}")), ["report_html_1.png"])
            self.assertIn(f"LibreOffice sidecar collision: {self.site(f'doc/{case}/report_html_1.png')} "
                          f"(./doc/{case}/report.xls)\n", err)
        self.assertEqual(len(err.splitlines()), 2)
        self.clean()

    def test_same_sidecar_name_concurrently(self):
        # 2 spreadsheets with 1 stem, converted at once, want the same sidecar name: with different contents 1 wins
        # whole and the other is refused whole; with the same contents both are published.
        barrier = self.home / "barrier"
        for case, texts in (("differ", ("one", "two")), ("agree", ("same", "same"))):
            (barrier / case).mkdir(parents=True)
            for extension, text in zip(("xls", "xlsx"), texts):
                self.doc(f"doc/{case}/a.{extension}", html=text, barrier=str(barrier / case),
                         sidecars={"a_html_1.png": text, f"own-{extension}.png": text})
        err = self.run_preview("--jobs", "4", "xls", "xlsx", status=1)
        self.assertEqual(err.count("LibreOffice sidecar collision"), 1)
        self.assertEqual(len(err.splitlines()), 1)
        made = sorted(os.listdir(self.site("doc/differ")))
        winner = "xls" if "a.xls.html" in made else "xlsx"
        self.assertEqual(made, sorted([f"a.{winner}.html", "a_html_1.png", f"own-{winner}.png"]))
        self.assertEqual(self.site("doc/differ/a_html_1.png").read_text(), self.site(f"doc/differ/a.{winner}.html").read_text())
        self.assertEqual(sorted(os.listdir(self.site("doc/agree"))),
                         ["a.xls.html", "a.xlsx.html", "a_html_1.png", "own-xls.png", "own-xlsx.png"])
        self.clean()

    def test_failures_do_not_stop_the_rest(self):
        plans = {"empty-failure": dict(html=None, exit=7, say="converter produced no output\n"),
                 "partial-failure": dict(html="<html>partial", exit=7, say="converter failed after writing\n"),
                 "empty-success": dict(html=None, say="nothing to say\n"),
                 "zero-length": dict(html=""),
                 "sidecar-only": dict(html=None, sidecars={"s.png": "x"}),
                 "good": dict(html="complete")}
        for case, plan in plans.items():
            self.doc(f"doc/{case} dir/report.docx", **plan)
        other = self.site("doc/other/report.html")  # an unrelated same-stem HTML is not taken for the output
        other.parent.mkdir(parents=True)
        other.write_text("unrelated")
        err = self.run_preview("--jobs", "2", "docx", status=1)
        self.assertEqual(self.site("doc/good dir/report.docx.html").read_text(), "complete")
        for case in plans:
            if case != "good":
                self.assertEqual(os.listdir(self.site(f"doc/{case} dir")), [], case)
                self.assertIn(f"LibreOffice conversion failed or produced no HTML: ./doc/{case} dir/report.docx\n", err)
        # the log follows its file's message
        self.assertIn("no HTML: ./doc/empty-failure dir/report.docx\nconverter produced no output\n", err)
        self.assertIn("no HTML: ./doc/empty-success dir/report.docx\nnothing to say\n", err)
        self.assertNotIn("good", err)
        self.assertEqual(other.read_text(), "unrelated")
        self.clean()
        # and a single file reports the same way
        self.assertIn("conversion failed", self.run_preview("doc/zero-length dir/report.docx", status=1))

    def test_cached(self):
        name = self.doc("doc/cached/report.docx", html=None, exit=7)
        target = self.site(name + ".html")
        target.parent.mkdir(parents=True)
        target.write_text("cached complete HTML")
        self.assertEqual(self.run_preview("docx"), "")
        self.assertEqual(self.run_preview(name), "")
        self.assertEqual((target.read_text(), self.calls()), ("cached complete HTML", []))

    def test_html_never_replaces(self):
        # Something which is not a preview sits at the target (so it is no cache hit): it is left alone. (The sidecar
        # stays: a stray image, which a concurrent conversion may be relying on.)
        name = self.doc("doc/r/report.xls", sidecars={"report_html_1.png": "image"})
        target = self.site(name + ".html")
        target.parent.mkdir(parents=True)
        target.symlink_to("nowhere")
        err = self.run_preview("xls", status=1)
        self.assertIn("LibreOffice HTML publication failed: ./doc/r/report.xls\n", err)
        self.assertEqual(sorted(os.listdir(target.parent)), ["report.xls.html", "report_html_1.png"])
        self.assertTrue(target.is_symlink())

    def test_timeout_kills_the_group(self):
        self.doc("doc/slow.docx", hang="stubborn")
        self.doc("doc/fine.docx", html="fine")
        start = time.monotonic()
        # (5s was too little in a loaded full test run: the stub was killed before it had started & logged its PID)
        err = self.run_preview("--timeout", "15", "--grace", "0.5", "docx", status=1)
        self.assertLess(time.monotonic() - start, 45)
        self.assertIn("LibreOffice conversion failed or produced no HTML: ./doc/slow.docx\n", err)
        self.assertIn("\n(stopped after the time limit of 15s)\n", err)
        self.assertEqual(self.site("doc/fine.docx.html").read_text(), "fine")
        self.assertFalse(self.site("doc/slow.docx.html").exists())  # written, but by a conversion which did not finish
        self.dead()
        self.clean()

    def test_nothing_outlives_a_conversion(self):
        name = self.doc("doc/o.docx", html="done", orphan=True)
        self.assertEqual(self.run_preview("docx"), "")
        self.assertEqual(self.site(name + ".html").read_text(), "done")
        self.dead()

    def test_sidecar_published_meanwhile(self):
        # Another conversion publishes the sidecar's name between the check of all sidecars and the link.
        sys.dont_write_bytecode = True
        spec = importlib.util.spec_from_file_location("doc_preview", SCRIPT)
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        real = module.publish

        def office(command, log, limit, grace):
            Path(log).write_text("")
            out = Path(command[command.index("--outdir") + 1])
            (out / "report.html").write_text("html")
            for name in ("a.png", "report_html_1.png"):
                (out / name).write_text("new sidecar")
            return 0

        def publish(source, destination):
            if destination.endswith("report_html_1.png"):
                Path(destination).write_text(self.rival)
            real(source, destination)
        module.office, module.publish = office, publish
        self.addCleanup(os.chdir, os.getcwd())
        os.chdir(self.root)
        for self.rival in ("new sidecar", "other writer"):
            name = self.doc(f"doc/{self.rival}/report.xls")
            folder = self.site(name).parent
            if self.rival == "new sidecar":
                module.convert(name, False)
                self.assertEqual(sorted(os.listdir(folder)), ["a.png", "report.xls.html", "report_html_1.png"])
            else:  # refused: no HTML
                with self.assertRaisesRegex(module.Failure, "LibreOffice sidecar collision: .*/report_html_1.png"):
                    module.convert(name, False)
                self.assertEqual(sorted(os.listdir(folder)), ["a.png", "report_html_1.png"])
            self.assertEqual((folder / "report_html_1.png").read_text(), self.rival)
        self.clean()

    def dead(self):
        pids = (self.home / "calls.pids").read_text().split()
        self.assertTrue(pids)
        end = time.monotonic() + 5
        while any(alive(pid) for pid in pids) and time.monotonic() < end:
            time.sleep(0.05)
        self.assertEqual([pid for pid in pids if alive(pid)], [])

    def test_signal_cleans_up(self):
        for number, hang in ((signal.SIGTERM, True), (signal.SIGINT, True), (signal.SIGHUP, "stubborn")):
            with self.subTest(signal=number):
                pids = self.home / "calls.pids"
                pids.unlink(missing_ok=True)
                for n in range(4):
                    self.doc(f"doc/{number}/slow{n}.docx", hang=hang)
                process = self.start("--jobs", "2", "--grace", "0.5" if hang == "stubborn" else "10", "docx")
                end = time.monotonic() + 40
                while not (pids.exists() and len(pids.read_text().splitlines()) == 2):
                    self.assertLess(time.monotonic(), end)
                    self.assertIsNone(process.poll())
                    time.sleep(0.02)
                self.assertEqual(len(list(self.root.rglob(".libreoffice.*"))), 2)
                process.send_signal(number)
                out, err = process.communicate(timeout=30)
                self.assertEqual((process.returncode, out, err), (128 + number, "", ""))
                self.dead()
                self.assertEqual(len(pids.read_text().splitlines()), 2)  # the queued conversions were not started
                self.assertEqual(list(self.site("doc").rglob("*.html")), [])
                self.clean()

    def test_rendered_ahead(self):
        # `--render-to` publishes nothing & is silent; `--rendered` runs LibreOffice only for what changed or failed.
        ahead = self.home / "ahead"
        ahead.mkdir()
        self.doc("doc/same.xlsx", html="same", sidecars={"same_html_1.png": "image"})
        self.doc("doc/edited.xlsx", html="old")
        self.doc("doc/bad.xlsx", html=None, exit=3)
        self.assertEqual(self.run_preview("--render-to", str(ahead), "xlsx", status=1), "")
        self.assertFalse((self.root / "_site").exists())
        self.assertEqual(len(list(ahead.iterdir())), 2)
        self.doc("doc/edited.xlsx", html="new")
        before = len(self.calls())
        self.assertIn("no HTML: ./doc/bad.xlsx", self.run_preview("--rendered", str(ahead), "xlsx", status=1))
        self.assertEqual(sorted(Path(c["input"]).name for c in self.calls()[before:]), ["bad.xlsx", "edited.xlsx"])
        self.assertEqual(self.site("doc/same.xlsx.html").read_text(), "same")
        self.assertEqual(self.site("doc/same_html_1.png").read_text(), "image")
        self.assertEqual(self.site("doc/edited.xlsx.html").read_text(), "new")
        # The other output format is another conversion.
        self.site("doc/same.xlsx.html").unlink()
        before = len(self.calls())
        self.run_preview("--rendered", str(ahead), "--embed-images", "doc/same.xlsx")
        self.assertEqual(len(self.calls()), before + 1)
        self.clean()

    def test_sync_sh_calls(self):
        # The lines proposed for sync.sh, with its `el` & `set -e`: a failed document run stops the build; a failed
        # spreadsheet run (background, reaped by a bare `wait`) only prints.
        (self.root / "static").mkdir()
        (self.root / "static/build").symlink_to(BUILD)
        self.doc("doc/good.docx", html="doc")
        self.doc("doc/good.csv", html="csv")
        self.doc("doc/bad.xlsx", html=None, exit=3)
        script = r"""set -e
            el() { local -i s=0; "$@" || s=$?; return "$s"; }
            ELAPSED_MIN=300 el python3 ./static/build/doc-preview.py --embed-images "doc" "docx"
            ELAPSED_MIN=300 el python3 ./static/build/doc-preview.py "csv" "ods" "xls" "xlsx" &
            wait
            set -e
            echo reached
        """
        def sync():
            return subprocess.run(["/bin/bash", "-c", script], cwd=self.root, capture_output=True, text=True, timeout=60,
                                  env=dict(self.env, PATH=f"{self.bin}:/usr/bin:/bin"))
        p = sync()
        self.assertEqual((p.returncode, p.stdout), (0, "reached\n"), p)
        self.assertIn("conversion failed or produced no HTML: ./doc/bad.xlsx", p.stderr)
        self.assertEqual(self.site("doc/good.docx.html").read_text(), "doc")
        self.assertEqual(self.site("doc/good.csv.html").read_text(), "csv")
        self.doc("doc/bad.doc", html=None, exit=3)
        p = sync()
        self.assertEqual((p.returncode, p.stdout), (1, ""), p)
        self.assertIn("no HTML: ./doc/bad.doc", p.stderr)


if __name__ == "__main__":
    unittest.main()
