#!/usr/bin/env python3
"""What the path types (#26) are for: these mistakes must not compile. CC0.

Usage: python3 test/test_path_types.py
Requires ghc and the backend's dependencies."""
from pathlib import Path
import re
import subprocess
import tempfile
import unittest

BUILD = Path(__file__).resolve().parent.parent
PRELUDE = '''{-# LANGUAGE OverloadedStrings #-}
module Fixture where
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import LinkArchive.Ref
import LinkBacklink
import LinkMetadataTypes
import Metadata.LinkKey
import Path
import RepoFile
'''
VALID = {
    "a site path's file": "f :: T.Text -> IO (Maybe RepoFile)\nf = existingFile . sitePathToFile",
    "a lookup by key": "f :: Metadata -> T.Text -> Maybe MetadataItem\nf md url = M.lookup (toKey url) md",
    "a URL from outside": "f :: T.Text -> Maybe Path\nf = parsePath",
    "an archive's file": "f :: ArchiveRef -> IO (Maybe RepoFile)\nf = existingFile . Just . archiveFile",
}
INVALID = {
    "a URL opened as a file": "f :: T.Text -> IO (Maybe RepoFile)\nf = existingFile . Just",
    "a literal as a file": 'f :: IO (Maybe RepoFile)\nf = existingFile (Just "/doc/a.png")',
    "a file name made without a check": 'f :: RepoFile\nf = RepoFile "/doc/a.png"',
    "an archive link opened as a file": "f :: ArchiveRef -> IO (Maybe RepoFile)\nf = existingFile . Just . archiveHref",
    "an archive made without a check": 'f :: ArchiveRef\nf = "doc/www/example.org/a.html"',
    "a lookup by the text of a link": "f :: Metadata -> T.Text -> Maybe MetadataItem\nf md url = M.lookup url md",
    "a lookup of an archive by text": "f :: ArchiveMetadata -> T.Text -> Maybe ArchiveMetadataItem\nf am url = M.lookup url am",
    "a lookup of backlinks by text": "f :: Backlinks -> T.Text -> Maybe [(LinkKey, [LinkKey])]\nf db url = M.lookup url db",
    "a URL made without a check": "f :: T.Text -> Path\nf = Path",
    "a literal as a URL (a pattern `\"\"` would crash)": 'f :: Path -> Bool\nf "" = True\nf _ = False',
    "a title for a URL": "f :: (Path, MetadataItem) -> Path\nf (_,(title,_,_,_,_,_,_)) = title",
    "a key made without respelling": "f :: T.Text -> LinkKey\nf = LinkKey",
}


class PathTypes(unittest.TestCase):
    def test_all(self):
        with tempfile.TemporaryDirectory() as directory:
            fixture = Path(directory) / "Fixture.hs"

            def errors(body):
                fixture.write_text(PRELUDE + body + "\n")
                result = subprocess.run(["ghc", "-ignore-dot-ghci", "-v0", "-fno-code", "-package", "random", f"-i{BUILD}", str(fixture)],
                                        capture_output=True, text=True)
                return "" if result.returncode == 0 else result.stderr or "(no message)"

            # Everything at once, so that a failure below can only be the mistake itself.
            self.assertEqual(errors("\n".join(re.sub(r"^f\b", f"f{n}", body, flags=re.M) for n, body in enumerate(VALID.values()))), "")
            for label, body in INVALID.items():
                with self.subTest(label):
                    self.assertRegex(errors(body), r"Couldn't match type|Couldn't match expected type|No instance for \(Data.String.IsString|constructor not in scope|Illegal term-level use")


if __name__ == "__main__":
    unittest.main()
