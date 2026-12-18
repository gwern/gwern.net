#!/usr/bin/env python3
"""Read linkSuggestions.el as data and compare every string with batch Emacs.

The current writer uses JSON string literals. For old Haskell Show files
the checker falls back to runghc. An optional independent JSON array of
[anchor, URL] pairs also detects loss, additions and reordering before
serialization. Exit 0 for agreement, 1 for differences, 2 on invalid input
or a failed check. Rule numbers start at 1.
"""
import argparse
import json
from pathlib import Path
import subprocess
import sys
import tempfile

HASKELL = r"""
import Data.Char (ord)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import System.IO

pair :: String -> [String]
pair ('(':line) =
  case reads line of
    [(a, rest)] -> case reads rest of
      [(b, ")")] -> [a,b]
      _ -> error "bad URL field"
    _ -> error "bad anchor field"
pair _ = error "bad rule"

main :: IO ()
main = do
  input <- T.readFile "snapshot"
  let rows = filter (not . null) $ map (T.unpack . T.strip) $ T.lines input
  case rows of
    "(setq markdown-rewrites '(":rest | length rest >= 2 && drop (length rest - 2) rest == [")",")"] ->
      withFile "reference" WriteMode $ \h ->
        mapM_ (hPrint h . map (map ord) . pair) (take (length rest - 2) rest)
    _ -> error "not the expected one-pair-per-line format"
"""

EMACS = r"""
;;; -*- lexical-binding: t; -*-
(let* ((read-circle nil)
       (coding-system-for-read 'utf-8-unix)
       (coding-system-for-write 'utf-8-unix)
       (rows
        (with-temp-buffer
          (insert-file-contents "snapshot")
          (let ((form (read (current-buffer))))
            (skip-chars-forward " \t\n\r")
            (unless (and (eobp) (proper-list-p form) (= (length form) 3)
                         (eq (car form) 'setq) (eq (cadr form) 'markdown-rewrites)
                         (proper-list-p (nth 2 form)) (= (length (nth 2 form)) 2)
                         (eq (car (nth 2 form)) 'quote)
                         (proper-list-p (cadr (nth 2 form))))
              (error "Unexpected data form"))
            (cadr (nth 2 form))))))
  (with-temp-buffer
    (dolist (row rows)
      (unless (and (proper-list-p row) (= (length row) 2)
                   (stringp (car row)) (stringp (cadr row)))
        (error "Invalid suggestion"))
      (insert (json-serialize (vector (vconcat (car row)) (vconcat (cadr row)))) "\n"))
    (write-region nil nil "actual" nil 'silent)))
"""


def run(cmd, root):
    try:
        subprocess.run(cmd, cwd=root, stdout=subprocess.DEVNULL,
                       stderr=subprocess.DEVNULL, check=True, timeout=180)
    except subprocess.CalledProcessError as exc:
        raise ValueError(f"{cmd[0]} could not read this format (exit {exc.returncode})") from exc


def literals(data):
    # Split on LF only. Unicode line/paragraph separators can occur in strings.
    rows = [s.strip(" \t\r") for s in data.split("\n") if s.strip(" \t\r")]
    if not rows or rows[0] != "(setq markdown-rewrites '(" or rows[-2:] != [")", ")"]:
        raise ValueError("unexpected assignment")
    decoder = json.JSONDecoder()
    for n, row in enumerate(rows[1:-2], 1):
        if not row.startswith('("'):
            raise ValueError(f"invalid rule {n}")
        anchor, pos = decoder.raw_decode(row, 1)
        if row[pos:pos + 2] != ' "':
            raise ValueError(f"invalid target in rule {n}")
        url, pos = decoder.raw_decode(row, pos + 1)
        if row[pos:] != ")":
            raise ValueError(f"extra input in rule {n}")
        yield [list(map(ord, anchor)), list(map(ord, url))]


def check(path, reference):
    with tempfile.TemporaryDirectory(prefix="check-link-suggestions-") as tmp:
        root = Path(tmp)
        data = path.read_bytes()
        (root / "snapshot").write_bytes(data)
        try:
            expected = list(literals(data.decode("utf-8")))
        except json.JSONDecodeError:
            # Decimal escapes such as \8217 are legal in Show, invalid in JSON.
            (root / "reader.hs").write_text(HASKELL, encoding="utf-8")
            run(["runghc", "reader.hs"], root)
            with (root / "reference").open() as rows:
                expected = [json.loads(line) for line in rows]
        if not expected:
            raise ValueError("no rules found")
        if reference:
            pairs = json.loads(reference.read_text(encoding="utf-8"))
            if not isinstance(pairs, list) or not all(
                    isinstance(pair, list) and len(pair) == 2 and all(isinstance(s, str) for s in pair)
                    for pair in pairs):
                raise ValueError("expected JSON array of string pairs")
            if len(pairs) != len(expected):
                raise ValueError("reference has a different number of rules")
            expected = [[list(map(ord, s)) for s in pair] for pair in pairs]

        (root / "reader.el").write_text(EMACS, encoding="utf-8")
        run(["emacs", "-Q", "--batch", "-l", "reader.el"], root)
        anchors = urls = bad = 0
        samples = []
        with (root / "actual").open() as actual:
            for n, x in enumerate(expected, 1):
                y = json.loads(next(actual, ""))
                anchors += x[0] != y[0]
                urls += x[1] != y[1]
                if x != y:
                    bad += 1
                    if len(samples) < 5:
                        samples.append(n)
            if next(actual, None) is not None:
                raise ValueError("Emacs read extra rules")
        return dict(rules=len(expected), mismatched_rules=bad, mismatched_anchors=anchors,
                    mismatched_urls=urls, first_mismatched_rules=samples)


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("path", type=Path, nargs="?", default=Path("metadata/linkSuggestions.el"))
    parser.add_argument("--reference", type=Path, help="ordered JSON pairs before serialization")
    args = parser.parse_args()
    try:
        result = check(args.path, args.reference)
    except (OSError, ValueError, subprocess.TimeoutExpired) as exc:
        print(json.dumps({"error": str(exc)}), file=sys.stderr)
        return 2
    print(json.dumps(result))
    return int(bool(result["mismatched_rules"]))


if __name__ == "__main__":
    sys.exit(main())
