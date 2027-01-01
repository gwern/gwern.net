# Editing GTX metadata

Use [gtx-inspect and gtx-diff](gtx-review.md) to locate the winning record,
review shadowed entries and verify which fields an edit touched.

`changeMetadata` sets or deletes keys in the miscellaneous field (GTX line 6), or the abstract; or it copies whole drafts over the existing entries.
Install it with the other commands by running `static/build/build-tools.sh`, then run it from the wiki root or pass `--root /home/gwern/wiki`.

```bash
set -e
changeMetadata invert=true /doc/example-plot.png
changeMetadata invert=false /doc/example-photo.jpg
changeMetadata --delete invert /doc/example-photo.jpg
changeMetadata --dry-run --batch inversion.tsv
changeMetadata --batch inversion.tsv
changeMetadata abstract="$(cat abstract.html)" /doc/paper.pdf
changeMetadata --delete abstract /doc/paper.pdf
metadata-finder.py --output drafts.gtx /doc/a.pdf /doc/b.pdf # then review drafts.gtx
changeMetadata --gtx drafts.gtx
```

`--batch` accepts UTF-8, headerless TSV, with one `URL<TAB>KEY<TAB>VALUE` edit per
line. Blank lines and `#` comments are ignored. `--batch -` reads standard input.
Use one batch for a site-wide audit so all edits share a single scan and each
changed file is rewritten just once.
Duplicate identical edits coalesce. Conflicting edits fail before writing.
The editor and normalizing writer share the checks in `Metadata.Misc`.
An edit can delete or replace a malformed entry. The final field must pass
validation as a whole, including any keys that the edit leaves in place.

- Use `doi=10.1234/paper` for a DOI name. Keep the suffix's case. Omit resolver
  URLs, leading slashes and the `doi:` prefix. The site rejects known placeholders.
- Use `id` for a site ID. The reference index checks uniqueness across URLs.
- `invert`, `index`, `backlink` and `placeholder` take case-insensitive booleans
  and store `True` or `False` as strings.
- `created` and `modified` take ISO dates with year, month or day precision.
  `modified` also accepts `N/A`. `importance` takes 0–10 or `N/A`.
- `status`, `confidence` and `css-extension` share the page metadata vocabulary.
- `thumbnail` needs a site-relative image path beginning with `/`. Set it
  before or together with `thumbnail-text` and `thumbnail-css`.
- `title`, `description` and `thumbnail-text` accept balanced HTML. The reader
  checks URL attributes and preserves Markdown autolinks. `note` is plain text.

- `abstract` is not such a key, but replaces the whole abstract. It must be balanced HTML
  without control characters or a `---` line; line breaks are kept. In a TSV it has to be 1 line, so use `--gtx` for several.
  It is stored as given: house style is applied by the next tool which rewrites the file.

`--gtx FILE` reads GTX records (`-` for standard input). Each field which is not empty replaces
that of the existing entry, & each key of the miscellaneous field that key. Everything else is kept, including the
addition date. This is the way to change a title, author, or date, as `title` is a miscellaneous key.
Tags are replaced as well, not added to: use `changeTag` for those.

Unknown keys and empty values fail. Use `--delete` to remove a key.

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
copies are left alone. An automatic entry whose values change is promoted intact to
`half.gtx`; a previously unknown URL gets a metadata-only `half.gtx` entry with
the current addition date. No annotation scraper runs. Deleting from an absent
URL does not create an entry. Existing records keep every field which was not
edited, and their order. Replacing a key retains its
first position and removes other occurrences of that same key. The writer edits
only the KV line or the fields given, preserving other bytes and LF/CRLF line endings; naked DOI/ID
fields expand to equivalent KV lists on change. The updated line uses canonical
values and retains the first occurrence of each identical pair.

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

## Concurrent edits and recovery

The site tools use an exclusive OS lock (`flock`) on the `metadata/` directory.
File replacements leave that lock intact. `changeMetadata` reports contention
immediately, before reading or changing any database. Retry when the other
writer finishes. Process exit releases the lock, even after a kill.

`changeTag`, `gwsed` source rewrites, direct GTX cleanup in `sync.sh` and
build-time GTX writes use the same lock. An annotation worker which only
updates generated snippets does not hold it. Slow checks and title updates
verify their inputs under the lock before writing. A tag edit flushes pending
changes before releasing the lock for a scrape and reloads after reacquiring it.

Editors and unrelated scripts can ignore an advisory lock. Avoid overlapping
those writes with site tools. The final byte comparison catches changes up to
the last read of each file. For another standalone writer, acquire the lock
across its entire read and write, for example `flock -x metadata ./my-writer`
from the wiki root. Do not wrap a tool that already takes this lock.

`changeMetadata` rejects read-only destinations before starting a write.
It saves the original bytes under `metadata/changeMetadata-backup-*`.
`gwsed` and the citation cleanup pass skip these backups. The command uses
`fsync` on backup files, the backup directory, its parent and all staged
replacements before installing any edit. It syncs the parent after **each**
atomic rename so that a promotion reaches `half.gtx` before removal from
`auto.gtx`. Dry runs and no-ops do no such writes.

The group of renames is not a transaction. An error or interruption during
installation can leave a partial batch or a promoted record in both files.
After an error, compare the affected files against the backup before retrying.
A failed final sync can mean a rename is visible but its persistence is unknown.
A hard kill during preparation may leave temporary files or an incomplete
backup directory. Check for running writers before cleaning up leftover files.

Run the focused tests with:

```bash
runghc -ibuild build/test/MetadataEditTest.hs
python3 build/test/test_change_metadata_cli.py /path/to/changeMetadata
```

With the dependencies of `Metadata.Edit` and its imports available to GHC,
you can compile the command directly for testing from `static/`.

```bash
ghc -O2 -Wall -ibuild -outputdir /tmp/changeMetadata-build \
  -main-is Command.ChangeMetadata build/app/Command/ChangeMetadata.hs -o /tmp/changeMetadata
```
