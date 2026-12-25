# Reviewing GTX edits

From the wiki root, use `gtx-inspect` for exact lookups and `gtx-diff`
to check the scope of an edit. Both commands read local files only.
They take the shared directory lock while reading each snapshot, then
release it before parsing. They never fetch a URL, save a database or
fall back to the configured wiki if a file is missing.

## Check one URL

```bash
gtx-inspect '/doc/example.pdf#page=2'
gtx-inspect --full --metadata metadata '/example' '/example#section'
```

Pass the literal GTX keys, including fragments. Quote them in the shell.
Each line of stdout is one JSON object in argument order. Batch related
queries to read the four databases once. The `winner` is the last matching
record in the first matching file, following `readLinkMetadata` precedence
(`me.gtx`, `full.gtx`, `half.gtx`, `auto.gtx`). Other matches appear in
`shadowed` in descending priority. Review those before moving or deleting
an entry, since a shadowed record could become the winner.

Each match includes its source path, one-based record number, occurrence
of this URL within the file, inclusive line range starting at the separator,
and the URL line. It includes title, author as written, publication date,
creation or modification date, key-value pairs (an ordered array of pairs),
tags and parsed abstract length. Use `--full` for the parsed abstract.
The GTX parser expands shorthand and deduplicates tags. Its abstract may
include a trailing LF. Use the source lines for an exact quotation.

A missing key gives `winner: null` and exit 1 after all results. Invalid
arguments, missing databases or parsing failures give exit 2. The tools
expect UTF-8 with LF or CRLF, just like `GTX.parseGTX`. Use `lintGTX` for additional
checks of the actual site databases.

## Check an edit

For example, to verify a change confined to the miscellaneous field of
one record, save a private snapshot first. Replace the sample URL with
the actual key. Run the last command after making the intended edit.

```bash
before=$(mktemp -d)
flock -s metadata cp metadata/{me,full,half,auto}.gtx "$before/"
gtx-diff --url '/doc/example.pdf' --field kv "$before" metadata
```

For a single file, pass two filenames instead. Remove the temporary
snapshot after review. Use [changeMetadata](changeMetadata.md) with
`--dry-run` when planning miscellaneous field changes. A legitimate
edit may fill a previously empty date, so inspect unexpected fields
before broadening the check.

The JSON report compares every file independently, including shadowed
entries. Changes give the URL, old and new locations, and names of the
fields whose **source text** changed. Extra spaces, repeated tags,
different KV spelling and blank abstract lines count. URLs identify
records within a file, with ties paired by occurrence from the top.
Inserting a duplicate can therefore change the pairing. A renamed key
or a move across files appears as a deletion and an addition. The
`reordered` flag compares the relative order of surviving keys. Merely
inserting a new key above them does not set it.

* With no restrictions, differences are informational and exit 0.
* Repeat `--url` or `--field` to allow multiple keys or fields. The field
  names are `title`, `author`, `date`, `created`, `kv`, `tags` and `abstract`.
  A field restriction also rejects additions and deletions. Either
  restriction rejects reordering, LF/CRLF conversion (reported as
  `line_ending_changed`) and changes to the final newline between
  nonempty files. Unexpected changes set `unexpected` and exit 1.
* No changes pass a scope check. Verify the intended change actually
  happened by checking `changes` or inspecting the key. Treat exit 2
  as a failed check. Keep diagnostics private if a parse error quotes
  the offending record.

## Build and test

The normal `build-tools.sh` installation includes both commands. For
an isolated test, run from the static repository with a local Cabal build.

```bash
cd build
cabal build exe:gw-tools
for command in gtx-inspect gtx-diff; do ln -f "$(cabal list-bin exe:gw-tools)" /tmp/$command; done
python3 -B test/test_gtx_review.py /tmp/gtx-inspect /tmp/gtx-diff
```

The backend test runner also runs these fixtures. They use temporary
databases and need no live site or network access.
