#!/usr/bin/env python3
"""Exercise shell helpers in temporary trees without deploying or using live files."""
import os
from pathlib import Path
import re
import subprocess
import tempfile
import unittest

BUILD = Path(__file__).resolve().parents[1]
SYNC = (BUILD / "sync.sh").read_text()
BASH = (BUILD / "bash.sh").read_text()


def function(source, name):
    return re.search(r"^( *)" + re.escape(name) + r" *\(\) \{.*?^\1\}", source, re.M | re.S)[0]


class ShellArgumentsTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.home = Path(temp.name)
        self.root = self.home / "wiki"
        self.root.mkdir()

    def run_bash(self, *parts):
        return subprocess.run(["bash", "-ec", "\n".join(parts)], cwd=self.root,
                              env=dict(os.environ, HOME=str(self.home)), check=True,
                              stdout=subprocess.PIPE, text=True, timeout=15).stdout

    def test_preview_globs(self):
        (self.root / "doc/nested").mkdir(parents=True)
        for path in ["unrelated.docx", "doc/nested/a [1].docx", "doc/no.csv", "doc/b *.odt"]:
            (self.root / path).touch()
        output = self.run_bash(function(SYNC, "convert_to_html"), r"""
            convert_file() { printf '%s:%s:%s\n' "$#" "$1" "$2"; }
            export -f convert_file
            convert_to_html true docx odt
            convert_to_html false missing
            convert_to_html false
            convert_to_html false "doc/no.csv"
        """)
        self.assertCountEqual(output.splitlines(), ["2:true:./doc/nested/a [1].docx",
                                                   "2:true:./doc/b *.odt", "2:false:doc/no.csv"])

    def test_page_arguments(self):
        # Feed the actual count command a name which would expand as a glob.
        (self.root / "axb.md").touch()
        lines = SYNC.splitlines()
        read = next(line for line in lines if "mapfile -t PAGE_FILES" in line)
        check = next(line.split("λ(){ ")[1] for line in lines if "λ(){ count '^title:'" in line)
        output = self.run_bash(r"""
            count() { printf '%s\n' "$@"; }
            moreThanOne() { cat; }
            PAGES=$'test page.md\na*b.md'
        """, read, check, 'PAGES=""', read, check)
        self.assertEqual(output.splitlines(), ["^title:", "test page.md", "a*b.md", "^title:"])

    def test_transfer_options(self):
        start = SYNC.index("    SPEED=(")
        end = SYNC.index("\n", SYNC.index("    sync_logged rsync-other", start))
        options = SYNC[start:end]
        output = self.run_bash(r"""
            everyNDays() { return 0; }
            sync_logged() { printf '%s\n' "$@"; }
            SLOW=true
        """, options, 'SLOW=""', options)
        self.assertEqual([line for line in output.splitlines()
                          if line.startswith(("--size-only", "--checksum", "--delete"))],
                         ["--delete", "--checksum", "--size-only"])

    def test_directory_move(self):
        old = self.root / "doc/old"
        old.mkdir(parents=True)
        for name in ["index.md", "index.md.bak", "it's [1].pdf"]:
            (old / name).touch()
        self.run_bash(function(BASH, "_gwmv_path"), function(BASH, "gwmvdir"), r"""
            gwmv() { return 1; }
            if gwmvdir /doc/old "/doc/new folder"; then exit 2; fi
            [[ -f doc/old/index.md ]]
            gwmv() { mv -- "$1" "$2"; }
            gwmvdir /doc/old "/doc/new folder"
            [[ $(_gwmv_path "https://gwern.net/doc/new folder/it's [1].pdf") == "/doc/new folder/it's [1].pdf" ]]
            ! _gwmv_path ../outside
        """)
        self.assertFalse(old.exists())
        self.assertEqual(sorted(p.name for p in (self.root / "doc/new folder").iterdir()),
                         ["index.md.bak", "it's [1].pdf"])

    def test_poster_failures(self):
        # Exercise both failing substitutions without invoking any video tools.
        (self.root / "movie").touch()
        self.run_bash(function(SYNC, "generate_large_poster"), r"""
            ffprobe() { :; }
            jq() { echo '30 800 600 h264 10000 48/1'; }
            mktemp() { touch reached; return 1; }
            awk() { return 1; }
            bc() { echo 1; }
            if generate_large_poster movie; then exit 1; fi
            [[ ! -e reached ]]
            awk() { echo 48; }
            bc() { read -r expr; [[ $expr != *"26 /"* ]] || return 1; echo 1; }
            if generate_large_poster movie; then exit 1; fi
            [[ ! -e reached ]]
        """)

    def test_spreadsheet_outputs(self):
        self.run_bash(BASH[BASH.index("pdf-append () ("):BASH.index("doc2pdf ()")], r"""
            path2File() { printf '%s\n' "$PWD/$1"; }
            bold() { :; }
            red() { echo "$*" >&2; }
            mktemp() { command mktemp --tmpdir="$PWD" "${@##*/}"; }
            libreoffice() {
                local file=${!#}
                file=${file##*/}
                printf '%s\n' "$file" > "$TEMP_DIR/${file%.*}.pdf"
            }
            pdftk() { cat "$1" "$2" "$3" > "$6"; }
            exiftool() { :; }
            crossref() { :; }
            touch target.pdf "one sheet.xlsx" two.ods
            pdf-append target.pdf "one sheet.xlsx" two.ods
        """)
        self.assertEqual((self.root / "target.pdf").read_text(), "one sheet.xlsx\ntwo.ods\n")

    def test_typography_rewrite(self):
        command = next(line for line in SYNC.splitlines() if "’ ”" in line)
        self.assertEqual(self.run_bash(r"""s() { printf '%s\n' "$@"; }""", command), "’ ”\n’ ”\n")


if __name__ == "__main__":
    unittest.main()
