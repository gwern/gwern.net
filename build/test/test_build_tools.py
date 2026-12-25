#!/usr/bin/env python3
"""Check that build-tools installs one complete Cabal build into a private home."""
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

SCRIPT = Path(__file__).resolve().parents[1] / "build-tools.sh"

# Cabal decides which executables to build before compilation starts.
# Simulate editing the package file after it has made that decision.
CABAL = r"""#!/usr/bin/env python3
import json
import os
from pathlib import Path
import sys

assert sys.argv[1] == "build" and sys.argv[-1] == "all:exes"
assert {"--disable-shared", "--disable-library-profiling"} <= set(sys.argv)
dist = Path(sys.argv[2].split("=", 1)[1])
manifest = Path("gwernnet.cabal")
with open("calls", "a") as log:
    log.write("build\n")
change = os.environ["CHANGE"]
plan = []
for line in manifest.read_text().splitlines():
    if not line.startswith("executable "):
        continue
    name = line.split()[1]
    path = dist / "build" / "bin" / name
    path.parent.mkdir(parents=True, exist_ok=True)
    if change != "missing" or name != "gtx-inspect":
        # A 'gw-*' program lists its commands, 1 per letter after the dash: 'gw-ab' has 'a' & 'b'.
        path.write_text("new " + name if not name.startswith("gw-") else
                        "#!/bin/sh\necho " + (" ; echo ".join(name[3:]) if change != "badlist" else "../x") + " # " + os.environ.get("VERSION", "1"))
        path.chmod(0o755)
    plan.append({"component-name": "exe:" + name, "bin-file": str(path),
                 "pkg-name": "gwernnet", "style": "local"})
plan.append({"component-name": "lib", "pkg-name": "gwernnet", "style": "local"})
plan.append({"component-name": "exe:other", "pkg-name": "other", "style": "local"})
(dist / "cache").mkdir(exist_ok=True)
(dist / "cache/plan.json").write_text(json.dumps({"install-plan": plan}))
if change == "always" or (change == "once" and len(plan) == 3):
    with manifest.open("a") as file:
        file.write("executable " + ("gtx-inspect" if len(plan) == 3 else "gtx-diff") + "\n")
"""

# The fake executables are text files, which the real 'strip' would reject.
STRIP = """#!/bin/sh
[ "$1" = -- ] && [ ! -e "$HOME/strip-fails" ] && printf ' stripped' >> "$2"
"""


class BuildToolsTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="build tools ")
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.bin = self.root / ".cabal/bin"
        self.bin.mkdir(parents=True)
        self.previous = self.bin / "linkSuggester"
        self.previous.write_text("installed")
        self.manifest = self.root / "gwernnet.cabal"
        self.manifest.write_text("executable linkSuggester\n")
        shutil.copy(SCRIPT, self.root)
        for name, text in (("cabal", CABAL), ("strip", STRIP)):
            command = self.root / name
            command.write_text(text)
            command.chmod(0o755)

    def install(self, change, count=1, success=True, version="1"):
        env = dict(os.environ, VERSION=version, HOME=str(self.root), XDG_CACHE_HOME=str(self.root / "cache"),
                   PATH=str(self.root) + os.pathsep + os.environ["PATH"], CHANGE=change)
        result = subprocess.run(["bash", "build-tools.sh"], cwd=self.root, env=env,
                                capture_output=True, text=True, timeout=30)
        self.assertEqual(result.returncode == 0, success, result.stderr)
        self.assertEqual((self.root / "calls").read_text().splitlines(), ["build"] * count)
        self.assertEqual(self.previous.read_text(), "new linkSuggester stripped" if success else "installed")
        if not success:
            self.assertEqual(list(self.bin.iterdir()), [self.previous])

    def test_stable(self):
        self.install("none")
        self.assertEqual(list(self.bin.iterdir()), [self.previous])

    def test_only_installed_copy_is_stripped(self):
        self.install("none")
        built = self.root / "cache/gwernnet/dist-production/build/bin/linkSuggester"
        self.assertEqual(built.read_text(), "new linkSuggester")

    def test_unchanged_command_is_not_replaced(self):
        self.install("none")
        before = self.previous.stat()
        self.install("none", 2)
        after = self.previous.stat()
        self.assertEqual((before.st_ino, before.st_ctime_ns), (after.st_ino, after.st_ctime_ns))

    def test_strip_failure_preserves_installed_commands(self):
        (self.root / "strip-fails").touch()
        self.install("none", success=False)

    def grouped(self):
        self.manifest.write_text("executable linkSuggester\nexecutable gw-ab\nexecutable gw-c\n")

    def inodes(self):
        return {path.name: (path.stat().st_ino, path.stat().st_ctime_ns) for path in self.bin.iterdir()}

    def test_grouped_commands_are_hard_links(self):
        self.grouped()
        (self.bin / "a").write_text("old separate executable")
        (self.bin / "b").symlink_to("gw-ab")
        self.install("none")
        self.assertEqual({path.name for path in self.bin.iterdir()}, {"linkSuggester", "gw-ab", "gw-c", "a", "b", "c"})
        for name, program in (("a", "gw-ab"), ("b", "gw-ab"), ("c", "gw-c")):
            self.assertFalse((self.bin / name).is_symlink())
            self.assertTrue((self.bin / name).samefile(self.bin / program))
        before = self.inodes()
        self.install("none", 2)
        self.assertEqual(self.inodes(), before)

    def test_missing_name_is_restored(self):
        self.grouped()
        self.install("none")
        (self.bin / "b").unlink()
        self.install("none", 2)
        self.assertTrue((self.bin / "b").samefile(self.bin / "gw-ab"))

    def test_interrupted_install_is_completed(self):
        self.grouped()
        self.install("none")
        # As if killed between the renames: the new program is in place, but 'b' is still the old one.
        (self.bin / "b").unlink()
        (self.bin / "b").write_text("old")
        self.install("none", 2)
        self.assertTrue((self.bin / "b").samefile(self.bin / "gw-ab"))

    def test_replaced_program_is_kept_and_names_follow(self):
        self.grouped()
        self.install("none")
        self.install("none", 2, version="2")
        self.assertIn("# 2", (self.bin / "a").read_text())
        self.assertTrue((self.bin / "a").samefile(self.bin / "gw-ab"))
        self.assertIn("# 1", (self.root / "cache/gwernnet/previous-tools/gw-ab").read_text())

    def test_bad_lists_install_nothing(self):
        for programs in ("gw-ab", "gw-ab\nexecutable gw-bc"):
            with self.subTest(programs):
                self.manifest.write_text("executable linkSuggester\nexecutable " + programs + "\n")
                (self.root / "calls").unlink(missing_ok=True)
                self.install("badlist" if programs == "gw-ab" else "none", success=False)

    def test_added_during_build(self):
        self.install("once", 2)
        self.assertEqual((self.bin / "gtx-inspect").read_text(), "new gtx-inspect stripped")

    def test_stale_target_is_rebuilt(self):
        stale = self.root / "cache/gwernnet/dist-production/build/bin/gtx-inspect"
        stale.parent.mkdir(parents=True)
        stale.write_text("stale")
        stale.chmod(0o755)
        self.install("once", 2)
        self.assertEqual((self.bin / "gtx-inspect").read_text(), "new gtx-inspect stripped")

    def test_repeated_changes_abort(self):
        self.install("always", 2, success=False)

    def test_missing_output_preserves_all_installed_commands(self):
        self.manifest.write_text("executable linkSuggester\nexecutable gtx-inspect\n")
        self.install("missing", success=False)


if __name__ == "__main__":
    unittest.main()
