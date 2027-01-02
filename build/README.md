# Gwern.net build tools

The scripts which build, check, & edit Gwern.net. Look here before writing a new one.

- `sync.sh` runs the whole build; `app/hakyll.hs` is the site compiler, & `app/Command/` has the other compiled Haskell programs (see `gwernnet.cabal`).
- `bash.sh` defines interactive shell functions on top of these scripts (`gwmv`, `gwtag`, `e`, `pdf-append`…).
- Tests are in `test/`: see [its README](test/README.md). Coding rules are in [CONTRIBUTING](../CONTRIBUTING.md) & the [Manual of Style](https://gwern.net/style-guide-code).
- Each script documents its options in its header or `--help`.

The table is generated from those headers by `script-index.py`; `test/test_script_index.py` fails when it is out of date.

<!-- script-index -->
| Script | What it does |
|---|---|
| `anchor-checker.php` | Check anchors in HTML files |
| `annotation_json.py` | Finish the JSON annotations in _site as sync.sh finishes their HTML versions |
| `bash.sh` | Bash helper functions for Gwern.net wiki use |
| `build-tools.sh` | Build Gwern.net's local commands outside the published tree |
| `build_asset_versions.php` | Asset pipeline: write the table of asset versions. |
| `build_body_includes.php` | Asset pipeline: write the versioned includes of `<body>`. |
| `build_font_css.php` | Asset pipeline: write the font CSS. |
| `build_functions.php` | Asset pipeline: shared functions. |
| `build_head_includes.php` | Asset pipeline: write the versioned includes of `<head>`. |
| `build_icon_sprite_file.php` | Asset pipeline: combine the SVG icons into the sprite file. |
| `build_inlined_images.php` | Asset pipeline: write the CSS variables which hold inlined images. |
| `build_mode_css.php` | Asset pipeline: write the light & dark mode CSS. |
| `build_paths.php` | Asset pipeline: shared paths. |
| `build_standalone_includes.php` | Asset pipeline: write the includes of standalone pages. |
| `build_unified_assets.php` | Asset pipeline: concatenate the CSS & JS into unified files. |
| `build_variables.php` | Asset pipeline: shared variables. |
| `build_versioned_font_css.php` | Asset pipeline: write the versioned font CSS. |
| `canonical-checker.py` | Find rehosted HTML in `/doc/` whose `rel=canonical` points at a domain which has lapsed or been squatted |
| `check-link-suggestions.py` | Read linkSuggestions.el as data and compare every string with batch Emacs |
| `clean-pdf.py` | Fix formatting & spelling errors in malformatted text (especially PDFs) |
| `collapse-checker.py` | Check a HTML file for too-small/unnecessarily 'collapsed' HTML blocks |
| `color-scheme-convert.php` | Convert the colors of a CSS file to another color scheme (eg. for dark mode). |
| `combine.py` | Tile images into grids with ImageMagick |
| `compiled-html-checker.py` | Find Markdown/HTML syntax errors which leaked into the prose of compiled pages |
| `compress.py` | Compress JPG/PNG/GIF/PDF files in place, if the savings are worthwhile |
| `compressGIF` | Compress a GIF with gifsicle if the savings are worthwhile |
| `compression_cache.py` | Per-file completion records for compress{JPG,PNG,GIF,Video,PDF}. |
| `compressJPG` | Compress a JPG with jpegtran + ImageMagick (`mogrify -quality 60`) if the savings are worthwhile |
| `compressPDF` | Run PDFs through `ocrmypdf` |
| `compressPNG` | Compress a PNG with pngnq & optipng if the savings are worthwhile |
| `compressVideo` | Recompress poorly-compressed MP4 videos for web hosting on Gwern.net |
| `convertToJPG` | Convert PNG/GIF/WebP images to JPG in place, in parallel, deleting each original once its JPG is verified |
| `crossref` | Query a PDF for its metadata, reformat it, strip encryption, check if Crossref can provide a useful abstract, and print out available metadata in the format of a Gwern.net annotation GTX entry, suitable for appending to… |
| `crossref-checker.py` | Compare the GTX databases with Crossref, for truncated bylines & preprints which have since been published |
| `dash-checker.py` | Find & fix misused hyphens/en-dashes/em-dashes/minus signs in Markdown & GTX files using LLMs |
| `date-guesser.py` | Conservatively extract visible dates from natural language inputs or structured text like URLs |
| `daterange-checker.py` | Check dates in context for whether they are actually numbers |
| `deconstruct_singlefile.php` | Extracts embedded base64 assets from SingleFile HTML archives into separate files, and optionally repackages everything into a self-extracting Gwtar (`.gwtar.html`) archive |
| `deskew-pdf.py` | Straighten the tilted pages of scanned PDFs, losslessly |
| `doc-preview.py` | Generate HTML previews of document types (like MS Word) with LibreOffice |
| `download-title.sh` | Download a URL, and if it is a parseable HTML page, print out the contents of the title tag, `<title>TITLE</title>` |
| `download_title.py` | Decode downloaded HTML bytes and print its first complete title as UTF-8 |
| `duplicate-id-checker.py` | Lint Markdown pages for an explicit ID written more than once on a page |
| `edit_metadata.py` | Edit the metadata of a PDF/JPG/PNG with `exiftool`, cleaning it up first |
| `embed.py` | Get a neural net summary (embedding) of a text string (usually an annotation) |
| `git-when` | Find the commit which added TEXT to FILE (& the one which removed it, if it is gone), by bisecting the file's history |
| `gtx-duplicate-check.py` | Before a PDF is uploaded, check whether the same document is already annotated |
| `gtx-link-title-checker.py` | Audit a page's quoted link text against the canonical title the GTX databases hold for that URL (an audit, not a gate: a finding shows the 2 disagree, not which is wrong) |
| `gtx-metadata-checker.py` | Check the metadata fields of GTX annotation databases for impossible or needlessly missing dates, & for a record whose `---` prefix went missing |
| `gtx-precommit.py` | Block a wiki commit which would break the metadata databases |
| `gtx-quote-checker.py` | Lint GTX annotation titles & abstracts for quotation-mark problems in *text* (not attributes, code, or math) |
| `gtx-tag-checker.py` | Lint GTX annotation titles & abstracts for malformed HTML, of any kind rather than a list of previously-seen typos |
| `gw` | Search the Gwern.net sources (Markdown, metadata, code) & `~/*.md` for a fixed string, ignoring case |
| `gwa` | Convenience wrapper around `annotation-dump` - case-insensitive strings do not need to be quoted on the CLI so one can run '$ gwa foo bar' for the equivalent of 'gwa \| egrep --ignore-case "foo bar"` |
| `gwf` | Search filenames in ~/wiki/, & of the top-level files in ~/ (possible duplicates or pending uploads) |
| `gwl` | Search the #lesswrong IRC logs, ignoring case |
| `gwmv.py` | Move a Gwern.net file & update everything which refers to it |
| `gwsed.py` | Fixed-string rewrites across the Gwern.net source corpus (code, generated snippets, GTX & Markdown) |
| `gwtar.js` | The JavaScript loader of the Gwtar single-file HTML archive format. |
| `html_text_typography.py` | Apply rendered typography and spacing to visible text |
| `htmlAttributesExtract.py` | Extract all CSS classes, data-attribute keys, and IDs from HTML files |
| `image-match.py` | Find and verify candidates for a still image |
| `interview-checker.py` | Find `div.interview`s which `rewrite.js` cannot format |
| `invertornot.py` | Experimental GPT-4-V script for zero-shot classification of images for website dark-mode |
| `italicizer.py` | Reformat a string to add italics as semantically appropriate (eg. book titles) using LLMs |
| `latex2unicode.py` | Convert a simple inline TeX/LaTeX (aimed at ArXiv abstracts) into Unicode+HTML+CSS, using the OA API |
| `linkArchive-killsticky.js` | SingleFile user-script for `linkArchive.py` |
| `linkArchive.py` | Archive a URL through SingleFile and link locally |
| `linkArchiveCheck.py` | Decide whether a local-archive snapshot (SingleFile HTML, or PDF) is a usable archive, and repair it if possible |
| `media-metadata.py` | Embed title/author/date metadata in an audio or video file, losslessly |
| `media_safe.py` | Content validation and guarded media transformations |
| `messages.py` | Print messages in the format shared with `logError` & co |
| `metadata-finder.py` | Draft the GTX annotation (title, authors, date, DOI, abstract) of a PDF, DOI, or URL |
| `mp4_check_faststart.py` | Report which MP4s lack the faststart optimization |
| `mvuri.py` | Move the web page which the browser has just saved into ~/ into the local archive |
| `nested-class-checker.py` | Find an element nested in another of the same class, for classes where that is meaningless |
| `newsletter-lint` | Check latest edition of Gwern.net newsletter for Markdown errors, local URLs which will break when used in the email, any dead links, and view in browser for any issues: use: $ newsletter-lint 2016/10 |
| `nginx-check.sh` | Local syntax/regex and redirect-behavior checks |
| `openReviewAbstract.sh` | Scrape paper metadata from OpenReview |
| `paragraphizer.py` | Reformat a single paragraph into multiple paragraphs using LLM API |
| `pdf-metadata-checker.py` | Find, & optionally repair, misencoded text in PDF metadata: UTF-8 which was misread as Windows-1252/Latin-1 by whatever made the PDF (Title "childrenâ€™s" for "children’s", Creator "EinÃ¶ther" for "Einöther") |
| `pdf-proquest.py` | Find, & optionally remove, the junk which ProQuest/UMI adds to theses |
| `pdf_append.py` | Pdf-append: concatenate files onto a PDF, keeping that PDF's metadata |
| `pdf_fragments.py` | Structural PDF deep-link checks shared by sync, linkArchiveCheck and compressPDF |
| `pre-commit.hook.php` | The Git pre-commit hook: rebuild the generated assets whose sources are staged. |
| `preprocess-annotation.sh` | Read from stdin and process the input suitable for feeding into an Emacs buffer for editing & storing in full/half.gtx |
| `proofread.py` | Find word-level errors which spellcheckers cannot see, in Markdown pages & GTX annotations, using LLMs & the OpenAI Batch API |
| `prune-annotations.py` | Delete generated annotation fragments whose local file no longer exists, which link to a nonexistent PDF or PDF page, or which are JSON without HTML |
| `redirect-checker.py` | Find external links whose page is gone, but which look alive because they redirect to a generic page |
| `rewrite_sitewide.py` | Apply the ordered Config.Metadata.Sitewide rules to gwsed's NUL-delimited hits |
| `script-index.py` | List the scripts of a directory, with their 1-line descriptions, in a table in its README |
| `seriate.py` | Semantically sort, or 'seriate', a list in a logical fashion |
| `should_image_have_outline.php` | Image analysis script for deciding whether a JPG/PNG image should have an outline in web pages |
| `site_access.py` | Access and homepage checks for sync.sh |
| `site_live.py` | Check that the live site serves what it should (run by `sync.sh` after the upload) |
| `source-code-markdown.py` | Standalone syntax-highlighted source-code previews for popups (`FILE` → `FILE.html`) |
| `spellcheck-staged.py` | Warn-only spellcheck of *newly added* prose in staged Markdown & GTX changes, and in `auto.gtx` |
| `strip-pdf-stamp.py` | Remove recognized download stamps from journal PDFs |
| `strip_login.py` | Blank the login details of whoever saved a web page out of the saved HTML |
| `svg_squeeze.php` | Reduce the numeric precision of SVG files, to shrink them. |
| `svg_strip_background.php` | Remove the background of SVG files. |
| `sync-status.sh` | Sourced by sync.sh from the wiki root |
| `sync.sh` | Sync-gwern.net.sh: shell script which automates a full build and sync of Gwern.net |
| `tag-split.py` | Split an overloaded tag: retag & retitle its items, add the new tags, & move the files, from a directory of decisions |
| `tagguesser.py` | Suggest a tag for links/annotations based on a list of titles fed into the OA API |
| `test-isolated.py` | Run the test suite on HEAD plus only your own changes, whatever else is being edited in the working tree |
| `title-cleaner.py` | Remove cruft from titles of web pages like website name/domain or error messages |
| `tweetArchive.py` | Render a tweet (& its thread) to a static HTML snapshot, for `linkArchive.py` |
| `upload.py` | Convenience script for uploading PDFs, images, and other files to Gwern.net |
| `version_asset_links.php` | Asset pipeline: add versions to the asset links in generated files. |
| `video-poster.py` | Make sure every video has its 2 filmstrip 'poster' preview images |
| `wikipedia_redirects.py` | Prepare a batch of new Wikipedia redirects, each as a prefilled edit page, to be reviewed & saved by hand |
<!-- /script-index -->
