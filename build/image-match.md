# Finding the source of a saved image

`image-match.py` answers two questions. Is a version of this picture already in the Gwern.net archive? Given a likely artist or a set of candidate files, which copies deserve a closer look?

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

## Where candidates come from

- **Files and directories.** Named files are always tried. Directory scans visit immediate children only, skipping symlinks and the query itself. Use these for a handpicked set of possible sources, including downloads from other sites.
- **Gwern.net.** `--wiki` reads existing, URL-encoded thumbnails in `metadata/thumbnail/256px/` for live paths under `/doc/`, excluding `/doc/www/`. It compares 32 × 32 brightness patterns, then opens the best 16 originals. `--shortlist N` changes that number. Final scores always use originals. A missing or outdated thumbnail can hide a match. For a difficult crop, increase the shortlist or pass a likely directory explicitly.
- **Optional cache.** `--cache FILE` stores thumbnail paths and 32 × 32 samples in a dedicated SQLite file outside the checkout. Use an existing private parent directory. The cache checks device, inode, size, modification and change times. Removed paths disappear from results immediately. Old cache rows remain until you discard the file. No cache is needed for correctness.
- **Patreon.** Requires Python Requests. Pass a creator handle or numeric campaign ID with `--month YYYY-MM` or an inclusive range such as `2023-09:2024-01`, up to 36 months. The tool requests public listings and public previews with original aspect ratios within 2% of the query. Adjust this with `--aspect 0.05` for 5%. One preview per post can miss a drawing inside a gallery. The site sees the account, dates, and requested previews. The web interface may change or rate-limit requests.

## Reading a result

By default stdout is TSV. `--json` emits an array with the same fields. Diagnostics go to stderr. `--limit 0` shows every compared candidate, subject to the wiki shortlist. `--min-score R` filters out lower and undefined scores. Exit codes are 0 for results, 1 for no qualifying rows, and 2 for errors. An error can accompany partial results.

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

These separate checks used real images and public previews.

| Real query | Search | First result | Runner-up score |
|---|---|---|---|
| Resized copy of *Want* | 4,358 live archive thumbnails, 16 finalists, default local search | Hood’s *Want*, 0.9999 | 0.1833 |
| Blurred public preview of *Want* | Same archive with `--blur` | Hood’s *Want*, 0.9934 | 0.8444 |
| Old 249 × 435 Newton statue picture | Same archive with `--crop` | Vysotsky’s photo, 0.8756 | 0.8069 |
| Resized copy of *Want* | 29 eligible previews from 37 September 2023 posts | [*Want*, Daily Comic 477](https://www.patreon.com/hausofdecline/posts/want-daily-comic-89041624), 0.9934 | 0.7921 |

The local checks used one checkout and the Patreon check covered one creator. Review close scores manually. No general acceptance threshold has been established.
