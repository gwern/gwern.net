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

assert sys.argv[1] == "build" and sys.argv[3] == "all:exes"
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
        path.write_text("new " + name)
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
        cabal = self.root / "cabal"
        cabal.write_text(CABAL)
        cabal.chmod(0o755)

    def install(self, change, count=1, success=True):
        env = dict(os.environ, HOME=str(self.root), XDG_CACHE_HOME=str(self.root / "cache"),
                   PATH=str(self.root) + os.pathsep + os.environ["PATH"], CHANGE=change)
        result = subprocess.run(["bash", "build-tools.sh"], cwd=self.root, env=env,
                                capture_output=True, text=True, timeout=30)
        self.assertEqual(result.returncode == 0, success, result.stderr)
        self.assertEqual((self.root / "calls").read_text().splitlines(), ["build"] * count)
        self.assertEqual(self.previous.read_text(), "new linkSuggester" if success else "installed")
        if not success:
            self.assertEqual(list(self.bin.iterdir()), [self.previous])

    def test_stable(self):
        self.install("none")
        self.assertEqual(list(self.bin.iterdir()), [self.previous])

    def test_added_during_build(self):
        self.install("once", 2)
        self.assertEqual((self.bin / "gtx-inspect").read_text(), "new gtx-inspect")

    def test_stale_target_is_rebuilt(self):
        stale = self.root / "cache/gwernnet/dist-production/build/bin/gtx-inspect"
        stale.parent.mkdir(parents=True)
        stale.write_text("stale")
        stale.chmod(0o755)
        self.install("once", 2)
        self.assertEqual((self.bin / "gtx-inspect").read_text(), "new gtx-inspect")

    def test_repeated_changes_abort(self):
        self.install("always", 2, success=False)

    def test_missing_output_preserves_all_installed_commands(self):
        self.manifest.write_text("executable linkSuggester\nexecutable gtx-inspect\n")
        self.install("missing", success=False)


if __name__ == "__main__":
    unittest.main()
