#!/usr/bin/env python3
"""test-isolated.py tests HEAD + the chosen changes & nothing else, & leaves the working tree & index as they were. CC0."""
from pathlib import Path
import os
import shutil
import subprocess
import tempfile
import unittest

BUILD = Path(__file__).resolve().parents[1]
RUNNER = """#!/bin/bash
echo "options: $*"; echo "builddir: $GWERNNET_DEV_BUILDDIR"; echo "prefix: $GWERNNET_TEST_PREFIX"
cat ../page.md; (cd ..; echo "wiki: $(find doc metadata | sort | tr '\\n' ' ')"; cat doc/a/moved.pdf); cd build; for f in mine.txt shared.txt theirs.txt new.txt gone.txt junk.txt; do echo "$f: $(tr '\\n' ' ' 2>/dev/null < $f)"; done
touch junk.txt; exit 7
"""


class TestIsolated(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="test isolated ")
        self.addCleanup(tmp.cleanup)
        self.home = Path(tmp.name)
        self.build = self.home / "wiki/static/build"
        (self.build / "test").mkdir(parents=True)
        (self.home / "wiki/page.md").write_text("live page\n")
        for name in ("test-isolated.py", "messages.py"):
            shutil.copy(BUILD / name, self.build)
        (self.build / "test/run-tests.sh").write_text(RUNNER)
        (self.build / "test/run-tests.sh").chmod(0o755)
        for name in ("mine", "shared", "theirs", "gone"):
            self.write(name, "1\n2\n3\n4\n5\n6\n7\n8\n9\n")
        self.env = {k: v for k, v in os.environ.items() if not k.startswith(("GIT_", "GWERNNET_"))}
        self.env.update(HOME=tmp.name, XDG_CACHE_HOME=str(self.home / "cache"), GIT_CONFIG_GLOBAL="/dev/null")
        wiki = self.home / "wiki"
        for name in ("doc/a/moved.pdf", "doc/a/same.pdf", "doc/a/index.md", "doc/a/old/index.md", "doc/www/x/1.html", "metadata/me.gtx", "metadata/auto.gtx", "metadata/annotation/1.html"):
            (wiki / name).parent.mkdir(parents=True, exist_ok=True)
            (wiki / name).write_text(name + "\n")
        (wiki / "metadata/me.gtx").write_text("a/old\n")
        (wiki / ".gitignore").write_text("doc/**/index.md\ndoc/www/*\nmetadata/auto.gtx\nmetadata/annotation/*\nstatic\n")
        for args in (["init", "--quiet"], ["add", "."], ["-c", "user.name=x", "-c", "user.email=x@example.com", "commit", "--quiet", "-m", "x"]):
            subprocess.run(["git", *args], cwd=wiki, env=self.env, check=True)
        # another session is in the middle of splitting a tag:
        (wiki / "page.md").write_text("edited page\n")
        (wiki / "doc/a/new").mkdir()
        (wiki / "doc/a/new/index.md").write_text("")
        (wiki / "doc/a/moved.pdf").rename(wiki / "doc/a/new/moved.pdf")
        (self.build / "Config").mkdir()
        (self.build / "Config/Tags.hs").write_text("")
        self.git("init", "--quiet")
        self.git("add", ".")
        self.git("-c", "user.name=x", "-c", "user.email=x@example.com", "commit", "--quiet", "-m", "x")

    def write(self, name, text):
        (self.build / (name + ".txt")).write_text(text)

    def git(self, *args):
        return subprocess.run(["git", *args], cwd=self.build.parent, env=self.env, check=True, capture_output=True, text=True).stdout

    def run_tool(self, *args, status=7, stdin=""):
        p = subprocess.run([self.build / "test-isolated.py", *args], cwd=self.build, env=self.env, input=stdin, capture_output=True, text=True)
        self.assertEqual(p.returncode, status, p)
        return p.stdout, p.stderr

    def test_only_chosen_changes(self):
        original = "1 2 3 4 5 6 7 8 9 "
        self.write("mine", "mine\n")
        self.write("new", "new\n")
        self.write("theirs", "theirs\n")
        self.write("shared", "MINE\n2\n3\n4\n5\n6\n7\n8\n9\n")
        mine = self.git("diff", "--", "build/shared.txt")
        self.write("shared", "MINE\n2\n3\n4\n5\n6\n7\n8\nTHEIRS\n")
        (self.build / "gone.txt").unlink()
        self.git("add", "build/theirs.txt")  # staged, which must be neither tested nor lost
        before = self.git("status", "--porcelain"), self.git("diff"), self.git("diff", "--cached")
        for _ in range(2):  # the 2nd time in an existing clone, which the 1st left dirty
            out, err = self.run_tool("--patch", "-", "mine.txt", "new.txt", "gone.txt", "--", "--no-testall", stdin=mine)
            for line in ("options: --dev --no-testall", f"builddir: {self.home}/cache/gwernnet/isolated/dist", "prefix: ", "live page", "mine.txt: mine ",
                         "new.txt: new ", "shared.txt: MINE 2 3 4 5 6 7 8 9 ", f"theirs.txt: {original}", "gone.txt: ", "junk.txt: "):
                self.assertIn(line, out.splitlines())
            self.assertIn("4 files changed", err)
            self.assertNotIn("theirs", err)
        self.assertEqual((self.git("status", "--porcelain"), self.git("diff"), self.git("diff", "--cached")), before)
        out, err = self.run_tool()  # plain HEAD
        self.assertIn("(none)", err)
        self.assertEqual(out.count(original), 4)

    def test_bad_arguments(self):
        for args in (["absent.txt"], ["--patch", "absent.patch"], ["--patch", "-"]):
            with self.subTest(args=args):
                out, err = self.run_tool(*args, status=2, stdin="--- a/build/mine.txt\n+++ b/build/mine.txt\n@@ -1 +1 @@\n-other\n+x\n")
                self.assertEqual(out, "")
                self.assertIn("could not prepare the isolated copy", err)

    def test_quiet(self):
        """Cron mails any output, so there may be none on success; a failure must say what was tested."""
        self.assertIn("tests failed on HEAD", self.run_tool("--", "--quiet")[1])
        (self.build / "test/run-tests.sh").write_text("#!/bin/bash\n")
        self.assertEqual(self.run_tool("test/run-tests.sh", "--", "--quiet", status=0), ("", ""))

    def test_date(self):
        fake = self.home / "faketime"
        fake.write_text("")
        fake.chmod(0o755)
        self.env["PATH"] = f"{self.home}:{self.env['PATH']}"
        out = self.run_tool("--date", "+1 year")[0]
        self.assertIn("prefix: faketime '+1 year'", out)
        self.assertIn("options: --dev", out.splitlines())

    def test_wiki(self):
        files = "wiki: doc doc/a doc/a/index.md doc/a/moved.pdf doc/a/old doc/a/same.pdf doc/www metadata metadata/annotation metadata/auto.gtx metadata/me.gtx "
        for _ in range(2):
            out = self.run_tool()[0].splitlines()
            for line in ("live page", files, "doc/a/moved.pdf"):
                self.assertIn(line, out)
        out = self.run_tool("--live-wiki")[0].splitlines()
        self.assertIn("edited page", out)
        self.assertIn("wiki: doc metadata ", out)  # 2 links
        self.assertIn(files, self.run_tool()[0].splitlines())
        self.assertTrue((self.home / "wiki/doc/a/new/moved.pdf").is_file())


if __name__ == "__main__":
    unittest.main()
