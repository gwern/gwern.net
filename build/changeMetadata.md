# Editing miscellaneous GTX metadata

`changeMetadata` sets or deletes keys in the miscellaneous field (GTX line 6).
Build/install it alongside `changeTag` with `cabal build exe:changeMetadata` in
`static/build`, then run it from the wiki root or pass `--root /home/gwern/wiki`.

```bash
set -e
changeMetadata invert=true /doc/example-plot.png
changeMetadata invert=false /doc/example-photo.jpg
changeMetadata --delete invert /doc/example-photo.jpg
changeMetadata --dry-run --batch inversion.tsv
changeMetadata --batch inversion.tsv
```

`--batch` accepts UTF-8, headerless TSV, with one `URL<TAB>KEY<TAB>VALUE` edit per
line. Blank lines and `#` comments are ignored. `--batch -` reads standard input.
Use one batch for a site-wide audit so all edits share a single scan and each
changed file is rewritten just once.
Duplicate identical edits are harmless; conflicting edits fail before writing.
The `invert` key accepts `true` or `false` in any case and stores canonical
Haskell Boolean spelling inside strings: `[("invert","True")]` or
`[("invert","False")]`, as required by GTX's `[(String,String)]` field.
Mixed-case duplicate Boolean edits coalesce. Empty values are invalid;
use `--delete` to remove a key. Other keys retain their values' case and follow
the existing GTX metadata conventions; the normal metadata checker remains
responsible for key-specific rules such as ID uniqueness.

Setting `invert` for a local path requires the image to exist under `--root`,
with exactly the requested filename and case. This check also runs during
`--dry-run` and rejects the entire batch before GTX writes if any local image
is missing. It checks the exact filename first (including literal percent signs
or hashes), then a safely rooted URL-decoded alternative, without changing the
stored key. It never guesses a replacement filename or lowercases it.
External image URLs are not fetched or checked. `--delete invert` remains
available for stale entries, and other metadata keys do not require a file.

Existing entries use the same precedence as `readLinkMetadata`:
`me.gtx`, `full.gtx`, `half.gtx`, then `auto.gtx`. A targeted URL duplicated within
its winning file causes an error rather than a lossy merge. Lower-precedence
copies are left alone. An edited automatic entry is promoted intact to
`half.gtx`; a previously unknown URL gets a metadata-only `half.gtx` entry with
the current addition date. No annotation scraper runs. Deleting from an absent
URL does not create an entry. Existing records keep their dates, tags, titles,
authors, abstracts, record order, and unrelated KVs. Replacing a key retains its
first position and removes other occurrences of that same key. The writer edits
only that KV line, preserving other bytes and LF/CRLF line endings; naked DOI/ID
fields become equivalent KV lists when a key is added.

Local Gwern.net URLs, `doc/...`, `./doc/...`, and paths under `--root` are
normalized to `/doc/...`. Image URLs drop fragments; local images also drop query
strings. External image query strings remain part of their keys. Non-image URL
fragments and query strings are preserved.

A single URL (even with multiple keys) uses a direct comparison against each
record’s URL line. Batches look up only the requested URLs. The scan checks
UTF-8, record structure and URL whitespace in all four files, then parses the
miscellaneous field only for the winning records. It keeps runs of untouched
records as slices of the original bytes. Dry runs and no-ops skip rendering
and backups. No persistent index or cache is needed.

Every changed file gets a backup under `metadata/changeMetadata-backup-*`.
All edits are validated and staged before replacement, and originals are checked
again before installation. Replacements are atomic per file, with `half.gtx`
installed before removing promoted records from `auto.gtx`. The four-file update
is not a filesystem transaction. Do not run another metadata-writing tool at
the same time. A lock directory prevents concurrent `changeMetadata` processes;
if interrupted, inspect the backup and staged files before removing a leftover
`metadata/.changeMetadata.lock`.

Run the focused tests with:

```bash
runghc -ibuild build/test/MetadataEditTest.hs
python3 build/test/test_change_metadata_cli.py /path/to/changeMetadata
```

With the dependencies of `Metadata.Edit` and its imports available to GHC,
you can compile the command directly for testing from `static/`.

```bash
ghc -O2 -Wall -ibuild -outputdir /tmp/changeMetadata-build \
  build/app/changeMetadata.hs -o /tmp/changeMetadata
```
