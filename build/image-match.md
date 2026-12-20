# Finding an image source and checking for duplicates

`image-match.py` can trace one saved image to a likely source or look for duplicates within a collection. It compares decoded images, including crops and resized copies.

The intended result is a short list of files or posts a human can verify. The tool never uploads the query, edits an asset, writes GTX, chooses an author, or renames a file. By default it runs offline and writes only to stdout and stderr.

## Quick start

Run the examples from `static/build/` with Python 3.11 or newer, Pillow, NumPy and SciPy. Use `--root PATH` to specify the wiki checkout containing `doc/` and `metadata/`. It defaults to `~/wiki`.

```bash
# Check a few files or a directory of downloads.
python3 image-match.py saved.jpg candidate.jpg downloads/

# Look up an old copy and print the five best local matches and credits.
python3 image-match.py saved.jpg --wiki --details --json

# Search for a cropped copy. Reuse a private cache across runs.
python3 image-match.py detail.jpg --wiki --crop --shortlist 32 \
    --cache ~/.cache/image-match.sqlite

# Compare a low-detail preview with the full drawing.
python3 image-match.py preview.jpg drawing.jpg --blur

# Given a creator and a date range, search public Patreon previews.
python3 image-match.py saved.jpg --patreon hausofdecline --month 2023-09
```

## Checking a collection

`--duplicates` compares the files in a set against each other. There is no query image. It accepts files and recursive directories, skips symlinks, and considers each absolute path once even if the inputs overlap. `--wiki` in batch mode visits the originals in `doc/` under `--root`, skipping `doc/www/`. Pass the directory explicitly to include those mirrors.

```bash
# Check a directory and a second tree together, including cross-tree matches.
python3 image-match.py --duplicates drawings/ other-copies/ > pairs.tsv

# Scan the wiki and keep an incremental index outside the checkout.
python3 image-match.py --duplicates --wiki --cache ~/.cache/image-match.sqlite

# Look for near matches that the default findimagedupes comparison misses.
python3 image-match.py --duplicates ~/Pictures/ --exclude-findimagedupes \
    --cache ~/.cache/pictures.sqlite --json > missed.json

# Faster whole-frame comparisons in the original orientation.
python3 image-match.py --duplicates --no-crop --no-flip scans/
```

The first scan decodes the originals and hashes both the files and their oriented RGBA8 pixels. For a large collection, use `--cache` in a private directory. It stores local paths, file identities, dimensions, hashes and 16 × 16 brightness samples. The program reuses an entry only when the device, inode, size, modification time and change time match. It enumerates the tree afresh on each run. A single dedicated cache can also hold the wiki thumbnails used in single-image mode.

The batch search reports an exact copy against the first file with matching bytes or, failing that, matching pixels. It compares one representative of each decoded image against the others. With up to 12 distinct images it tries every pair. On larger sets it uses 12 sets of 16 brightness comparisons between sample points. It probes the index with whole frames, horizontal reflections and selected rectangular windows. It skips crowded buckets of more than 64 images. This avoids a full pairwise matrix. It can miss unusual crops, heavily edited copies and images with very common layouts.

The program reopens visual candidates, fits the crop more precisely and checks color and detail at up to 512 pixels on the long side. It reports the better qualifying alignment for each pair. `--limit` defaults to all results in batch mode. `--min-score` changes the review threshold for brightness only. The index still limits which pairs reach verification.

| Confidence | Criteria |
|---|---|
| `exact` | Matching file SHA-256 (`same-bytes`) or identical oriented dimensions and RGBA8 hash (`same-pixels`). |
| `strong` | Brightness correlation ≥0.995, gradient correlation ≥0.96, mean absolute RGB difference ≤5, at most 2% of pixels with a channel difference over 24. |
| `review` | Brightness correlation ≥0.98 by default, gradient correlation ≥0.85, mean absolute RGB difference ≤12, at most 15% of pixels with a channel difference over 24. |

`file_a` and `file_b` identify the originals. Apply `flip_a` first. `crop_in` says which side contains the matched rectangle, with `box` giving fractional left, top, right and bottom coordinates on that side. `retained_pct` is the area of the rectangle as a percentage of that image. `raw_score` is the whole-frame correlation after any flip. `score`, `edges`, `mean_abs_rgb` and `pct_pixels_over_24` describe the aligned region.

### Excluding findimagedupes matches

`--exclude-findimagedupes` invokes the optional `findimagedupes` executable on the local finalists with NUL-delimited input and `--no-compare --verbosity=fp`. It asks for fresh 256-bit fingerprints of the unmodified files and leaves `~/.fp` alone. It drops pairs differing by at most 25 bits, the program's default 90% threshold. The remaining rows include `findimagedupes_bits`. This tests the two files directly. Two files linked only through an intermediate image may appear together in a native group and still be reported here. Missing or malformed fingerprint output is an error.

Inspect both files before deciding what to keep. A larger image can be an upscale, a crop can preserve more detail, and an almost identical graph can plot different data. Even exact copies can have independent public URLs or metadata. Batch mode never selects a file for deletion.

## Where candidates come from

- **Files and directories.** Named files are always tried. Directory scans visit immediate children only, skipping symlinks and the query itself. Use these for a handpicked set of possible sources, including downloads from other sites.
- **Gwern.net.** `--wiki` reads existing, URL-encoded thumbnails in `metadata/thumbnail/256px/` for live paths under `/doc/`, excluding `/doc/www/`. It compares 32 × 32 brightness patterns, then opens the best 16 originals. `--shortlist N` changes that number. Final scores always use originals. A missing or outdated thumbnail can hide a match. For a difficult crop, increase the shortlist or pass a likely directory explicitly.
- **Optional cache.** `--cache FILE` stores thumbnail paths and 32 × 32 samples in a dedicated SQLite file outside the checkout. Use an existing private parent directory. The cache checks device, inode, size, modification and change times. Removed paths disappear from results immediately. Old cache rows remain until you discard the file. No cache is needed for correctness.
- **Patreon.** Requires Python Requests. Pass a creator handle or numeric campaign ID with `--month YYYY-MM` or an inclusive range such as `2023-09:2024-01`, up to 36 months. The tool requests public listings and public previews with original aspect ratios within 2% of the query. Adjust this with `--aspect 0.05` for 5%. One preview per post can miss a drawing inside a gallery. The site sees the account, dates, and requested previews. The web interface may change or rate-limit requests.

## Reading a result

Both modes write TSV to stdout by default. They preserve spaces in filenames and use CSV quoting for tabs, quotes and line breaks. In Python, open the file with `newline=""` and read it with `csv.DictReader(f, delimiter="\t")`. The `box`, `embedded` and `gtx` columns contain JSON when populated. Use `--json` to get the entire result as an array instead.

Diagnostics go to stderr. `--limit 0` shows every compared candidate, subject to the wiki shortlist. `--min-score R` filters out lower and undefined scores. Exit codes are 0 for results, 1 for no qualifying rows, and 2 for errors. An error can accompany partial results.

| Comparison | What it establishes |
|---|---|
| `same-bytes` | The local files have equal SHA-256 digests. |
| `same-pixels` | Identical dimensions and decoded RGBA8 samples after EXIF orientation. Metadata and color profiles can differ. |
| `scaled` | Correlation after resizing the candidate to the query grid, which has a 192-pixel long side. |
| `crop` | With `--crop`, a rectangular region scored better. `crop_in` identifies the larger view and `box` gives left, top, right and bottom as fractions of its oriented dimensions. |
| `blurred` | With `--blur` or on Patreon, one side matched better after Gaussian smoothing. `sigma` is measured in pixels on the comparison grid. |
| `no-contrast` | At least one sample has no brightness variation, so correlation is undefined. |

Exact matches rank first. Otherwise `score` is the best brightness correlation from −1 to 1. `raw_score` shows the whole-image result before crop or blur fitting. A high score can come from a common comic template, identical composition, or an edited caption. Inspect the lettering and other details before crediting a source. Even a byte match cannot tell which post came first.

Crop search tries both directions on a coarse grid at up to 24 scales, covering approximately 20–98% of the larger view. It runs on local candidates with raw scores below 0.995. Strong blur is opt-in locally because it can favor unrelated compositions. Only still images up to 60 megapixels are supported. Arbitrary rotations, perspective correction, tiny panels and web-wide reverse search are outside scope.

## Inspecting credits

`--details` runs ExifTool on local finalists and [`gtx-inspect`](gtx-review.md) on exact repository keys. The `embedded` and `gtx` objects preserve independent values. The winning GTX record includes its source location. An absent GTX record is null. Read `XMP-dc:Source` as text because older files sometimes put an original filename there. Patreon’s `published_at` dates the post. Filesystem and color-profile times do not establish publication.

Use these fields to investigate missing or conflicting credits. The matcher leaves both the files and GTX unchanged.

## Regression checks

Run `python3 -B test/test_image_match.py` from `static/build/`. The tests use temporary files and simulated responses, so they work offline without a populated archive. The [backend test runner](test/run-tests.sh) discovers them automatically.

On a local sample of 583 images containing 295 previously identified pairs, the batch index shortlisted 292 of the pairs in the expected orientation. It missed three crops. This measures candidate retrieval on the sample used to choose the index settings, before verification and fingerprint exclusion. It does not estimate accuracy on a new collection.

These separate checks used real images and public previews.

| Real query | Search | First result | Runner-up score |
|---|---|---|---|
| Resized copy of *Want* | 4,358 live archive thumbnails, 16 finalists, default local search | Hood’s *Want*, 0.9999 | 0.1833 |
| Blurred public preview of *Want* | Same archive with `--blur` | Hood’s *Want*, 0.9934 | 0.8444 |
| Old 249 × 435 Newton statue picture | Same archive with `--crop` | Vysotsky’s photo, 0.8756 | 0.8069 |
| Resized copy of *Want* | 29 eligible previews from 37 September 2023 posts | [*Want*, Daily Comic 477](https://www.patreon.com/hausofdecline/posts/want-daily-comic-89041624), 0.9934 | 0.7921 |

The local checks used one checkout and the Patreon check covered one creator. Review close scores manually. No general acceptance threshold has been established.
