#!/usr/bin/env bash

# upload: convenience script for uploading PDFs, images, and other files to gwern.net. Handles naming & reformatting.
# Author: Gwern Branwen
# Date: 2021-01-01
# When:  Time-stamp: "2026-12-04 16:33:20 gwern"
# License: CC-0
#
# Upload files to Gwern.net conveniently, either temporary working files or permanent additions.
# Usage:
# $ upload file # temporary documents are uploaded to /doc/www/misc/$file, and deleted after 90 days.
# $ upload file directory-name # uploaded to /doc/$directory-name/$file if that is unique, otherwise the tag rewrite system guesses
# $ upload 1994-benter.pdf statistics/decision # uploads to `/doc/statistics/decision/1994-benter.pdf`
# $ upload benter1994.pdf decision # renames to `1994-benter.pdf` and uploads to `/doc/statistics/decision/1994-benter.pdf`
#
# Files receive standard optimization, reformatting, compression, metadata-scrubbing etc.
# This will rename to be globally-unique (and verify pre-existing extension usage), reformat, run PDFs through `ocrmypdf`
# (via the `compressPDF` wrapper, to JBIG2-compress, OCR, and convert to PDF/A), and `git add` new files (or if too large to be safe to version-control, added to `.gitignore` instead).
# They are then opened in a web browser to verify they uploaded, have permissions, and render.

# shellcheck source=bash.sh
. ~/wiki/static/build/bash.sh

set -e

if [ ! -f "$1" ] || [ ! -s "$1" ]; then red "l25: '$1' is not a file or is empty‽" && exit 1; fi

# Check for required dependencies upfront
for cmd in firefox chromium exiftool fold rsync curl git compressPDF cloudflare-expire png2JPGQualityCheck convert locate pdfinfo sha256sum ssh xz rg; do
    command -v "$cmd" >/dev/null 2>&1 || { missing="${missing:+$missing, }$cmd"; }
done
[ -n "$missing" ] && { red "Missing required tools: $missing"; exit 2; }

# Refuse to upload corrupt XZ archives: `xz --test` verifies the archive's internal integrity checks
# (CRC64/SHA-256), catching both corrupt source files and any corruption introduced by earlier
# processing steps in this script. No-op for non-.xz files.
check_xz() {
    if [[ "$1" =~ \.xz$ ]] && ! xz --test -- "$1"; then
        red "Error: '$1' failed \`xz --test\` integrity check; refusing to upload corrupt archive!"
        return 13
    fi
    return 0
}

# Refuse to upload PDFs which are so corrupt they cannot be opened (`compressPDF` failures do not tell us this, as `ocrmypdf` rejects many valid PDFs).
check_pdf() {
    if [[ "$1" =~ \.pdf$ ]] && ! pdfinfo -- "$1" > /dev/null; then
        red "Error: '$1' cannot be opened by \`pdfinfo\` (corrupt, not a PDF, or password-protected?); refusing to upload!"
        return 16
    fi
    return 0
}

# Transfers run in the background, in parallel; on any exit, wait for them all, report failures, and exit nonzero if any failed.
# (We wait only on these PIDs, because a freshly-launched browser would block until closed.)
TRANSFER_PIDS=(); TRANSFER_NAMES=(); STATUS=0
# Invoked by the EXIT trap, including early exits from the upload loop.
# shellcheck disable=SC2317
finish() {
    local exit_status=$? i
    set +e
    if (( exit_status == 0 )); then exit_status=$STATUS; fi
    for i in "${!TRANSFER_PIDS[@]}"; do
        wait "${TRANSFER_PIDS[$i]}" || { exit_status=$?; red "Error: upload of '/${TRANSFER_NAMES[$i]}' FAILED (exit $exit_status)!"; }
    done
    exit "$exit_status"
}
trap finish EXIT

# Verify upload integrity: compare local SHA-256 hash against the on-server hash (computed remotely via SSH),
# to rule out corruption during transfer. Prints both hashes on mismatch for debugging.
verify_upload() {
    local local_file="$1" remote_file="$2"
    local local_hash remote_hash
    # Send the path as one NUL-terminated argument on stdin. The remote
    # shell only sees a fixed command, even for apostrophes and newlines.
    if ! local_hash=$(sha256sum < "$local_file") ||
       ! remote_hash=$(printf '%s\0' "$remote_file" | ssh gwern@176.9.41.242 'xargs -0 -r sha256sum --'); then
        red "SHA-256 verification FAILED for '$local_file' and '$remote_file'!"
        return 12
    fi
    local_hash=${local_hash%% *}
    # GNU sha256sum prefixes escaped filenames with a backslash.
    remote_hash=${remote_hash#\\}
    remote_hash=${remote_hash%% *}
    if [[ -z "$remote_hash" ]]; then
        red "SHA-256 verification FAILED: could not hash remote file '$remote_file'!"
        return 12
    elif [[ "$local_hash" != "$remote_hash" ]]; then
        red "SHA-256 MISMATCH after upload of '$local_file'‽ Possible corruption in transit!"
        red "  local:  $local_hash"
        red "  remote: $remote_hash"
        return 12
    else
        bold "SHA-256 verified ($local_hash)"
    fi
}

# Rename a file as part of normalizing its name, never overwriting a *different* existing file: a blind `mv` would silently
# destroy eg. an existing 'foo.pdf' when uploading 'Foo.PDF'. (A no-op when the name is already normal.)
_upload_rename() {
    [[ "$1" == "$2" ]] && return 0
    if [[ -e "$2" && ! "$1" -ef "$2" ]]; then red "Error: refusing to overwrite existing '$2' while renaming '$1'."; return 7; fi
    mv -- "$1" "$2"
}

# the fundamental function which does all the real work. Jump to the bottom for the actual argument-handling loop of `upload`.
_upload() {
  local FILENAME MP3_FILENAME EXT NEW_FILENAME PNG_FILENAME pattern path i new_filename SANITIZED BROWSER DIRNAME BASENAME TIMESTAMPED TARGET TEMPFILE TARGET2 URL TARGET_DIR GUESS FILE SWAP DUPLICATE_STATUS DUPLICATES ORIGINAL METADATA GWTAR_TARGET FILESIZE SIZE_THRESHOLD IS_SMALL_FILE
  # immediately lowercase it to get that requirement out of the way (never overwriting another file):
  FILENAME="$(echo "$1" | tr '[:upper:]' '[:lower:]' | sed -e 's/\.jpeg$/.jpg/' -e 's/\.yml$/.yaml/')"
  if [[ -e "$1" ]]; then _upload_rename "$1" "$FILENAME" || return 7; fi
  (locate "$FILENAME" &)

  # Apple still does not consistently support Ogg/Vorbis, which is why OGG is banned from Gwern.net.
  # So we need to  convert `.ogg` uploads to MP3 before the extension-whitelist check below (which it'd fail).
  # This ensures a first-ever `.ogg` upload does not get rejected simply because the source extension is intentionally transient.
  if [[ $FILENAME == *.ogg ]]; then
    command -v ffmpeg > /dev/null 2>&1 || { red "ffmpeg is required to convert OGG uploads to MP3."; return 7; }
    MP3_FILENAME="${FILENAME%.ogg}.mp3"
    if [[ -e "$MP3_FILENAME" ]]; then
      red "Error: Refusing to overwrite existing '$MP3_FILENAME' while converting '$FILENAME' to MP3."
      return 7
    fi
    if ffmpeg -nostdin -hide_banner -loglevel error -i "$FILENAME" -map_metadata -1 -vn -codec:a libmp3lame -q:a 2 -id3v2_version 3 "$MP3_FILENAME"; then
      rm -- "$FILENAME"
      FILENAME="$MP3_FILENAME"
      bold "Converted OGG to MP3 for Apple compatibility: $MP3_FILENAME"
    else
      red "Failed to convert OGG to MP3: $FILENAME"
      rm -f -- "$MP3_FILENAME"
      return 7
    fi
  fi

  ## Check whether there are any files with the same extension as the upload candidate; if not, it is likely erroneous in some way and we bail out to the user:
  ## TODO: allow an override `--force` option: in the case of large-files, we have no easy way to 'manually' add files, we're supposed to always go through `upload.sh`.
  EXT="${FILENAME##*.}"
  # A single example is enough. Prune entire trees instead of filtering their
  # contents, and treat glob characters in the extension literally.
  local ext_pattern
  ext_pattern=$(printf '%s' "$EXT" | sed -E 's/[][?*\\]/\\&/g')
  if [[ -z $EXT || -z $(find "$HOME/wiki/" -type d \( -name .git -o -path '*/metadata/annotation' \) -prune \
                           -o -type f -iname "*.$ext_pattern" -printf 1 -quit) ]]; then
    red "Error: Unsupported file extension '.$EXT' in file '$FILENAME'?"
    bold "This extension has never been used before. Please manually add it, to verify that this is a new but valid extension."
    exit 3
  fi

  # we don't want to try to compile random Markdown snippets, so rename to `.md.txt` which will be treated as a static asset:
  if [[ $FILENAME == *.md ]]; then
    NEW_FILENAME="${FILENAME%.md}.md.txt"
    _upload_rename "$FILENAME" "$NEW_FILENAME" || return 7
    echo "Renamed: $FILENAME to $NEW_FILENAME"
    FILENAME="$NEW_FILENAME"
  fi
  if [[ $FILENAME == *.jpeg ]]; then # '.jpeg' is common (eg. Twitter, Signal), but forbidden for consistency in favor of '.jpg'
    NEW_FILENAME="${FILENAME%.jpeg}.jpg"
    _upload_rename "$FILENAME" "$NEW_FILENAME" || return 7
    FILENAME="$NEW_FILENAME"
    # we avoid WebP as still too exotic; a WebP could be converted to PNG or JPG, depending on what it encoded, but since we check elsewhere for PNGs that should be JPG, we can just default to converting it to PNG to be safe:
  elif [[ $FILENAME == *.webp ]]; then
    PNG_FILENAME="${FILENAME%.webp}.png"
    if convert "$FILENAME" "$PNG_FILENAME"; then
      rm "$FILENAME"  # remove the original WebP file
      FILENAME="$PNG_FILENAME"
      bold "Converted WebP to PNG: $PNG_FILENAME"
    else
      red "Failed to convert WebP to PNG. Proceeding with original WebP file."
    fi
  fi

  # Attempt to make filename globally unique, due to repetition of surnames.
  #
  # eg. I go to do `upload 2023-liu.pdf economics`, and it turns out `/doc/psychology/2023-liu.pdf` already exists...
  # as do `/doc/biology/2023-liu-2.pdf`, `/doc/biology/2023-liu-3.pdf` and `/doc/technology/2023-liu-4.pdf`. (Liu is an *extremely* common Asian surname.)
  # So this function will try to loop over numeric suffixes 2–99 to rename it to the first workable filename, in this case, `2023-liu-5.pdf`.
  function rename_file() {
    local filename="$1" leaf="${1##*/}" pattern path new_filename i
    local -a matches
    local -A taken=()

    # One fresh walk for the original and all numbered alternatives, even for
    # common surnames. Quote the filename before adding our own glob syntax.
    pattern=$(printf '%s' "$leaf" | sed -E 's/[][?*!,{}\\]/\\&/g')
    mapfile -d '' -t matches < <(
      _gwern_files --null -g "$pattern" -g "${pattern%.*}-[0-9]*.${pattern##*.}" -- "$HOME/wiki/" || [[ $? == 1 ]]
    )
    wait "$!" || { red "Could not check for duplicate filenames."; return 5; }

    for path in "${matches[@]}"; do
      # Only numbered alternatives may ignore infrastructure and temporary files.
      if [[ ${path##*/} != "$leaf" && ( $path == "$HOME/wiki/static/"* || $path == "$HOME/wiki/doc/www/"* ) ]]; then
        continue
      fi
      taken["${path##*/}"]=1
    done
    if [[ ${taken[$leaf]+yes} ]]; then
      for ((i=2; i<100; i++)); do
        new_filename="${filename%.*}-$i.${filename##*.}"
        if [[ ! ${taken[${new_filename##*/}]+yes} && ! -e $new_filename && ! -L $new_filename ]]; then
          mv -- "$filename" "$new_filename"
          bold "File '$filename' has been renamed to '$new_filename'"
          filename="$new_filename"
          break
        fi
      done
      if (( i == 100 )); then
        red "Failed to find unique filename after 100 attempts."
        return 5
      fi
    fi

    # if filename after possible renaming does not exist, that means we're using a new filename
    if [[ ! -e "$filename" ]]; then
      red "Error: File '$filename' could not be renamed. Please check for possible issues." >&2
      return 6
    fi

    FILENAME="$filename"
    return 0
  }

  # Temporary uploads keep whatever name the browser/OS/app gave them (eg. 'ChatGPT Image Sep 25, 2026, 03_27_09 PM (2).png'),
  # so replace whitespace & punctuation with hyphens to get a filename/URL that needs no escaping; non-Latin letters are preserved:
  if (( $# == 1 )) || [[ "$2" == "" ]]; then
      SANITIZED="$(basename -- "$FILENAME" | perl -CSD -pe 'chomp; s/[^\p{L}\p{M}\p{N}_.~-]+/-/g; s/--+/-/g; s/-+(?=\.)//g; s/^-+|-+$//g')"
      if [[ "$SANITIZED" != "$(basename -- "$FILENAME")" ]]; then
          SANITIZED="$(dirname -- "$FILENAME")/$SANITIZED"
          if [[ -e "$SANITIZED" ]]; then red "Error: refusing to overwrite existing '$SANITIZED' while sanitizing '$FILENAME'."; return 7; fi
          mv -- "$FILENAME" "$SANITIZED"
          FILENAME="$SANITIZED"
      fi
  fi
  rename_file "$FILENAME"

  BROWSER=""
  # Firefox is the default browser, but we only want to use FF if it is already running. We don't want to boot up a fresh FF session just to look at an upload. (FF was presumably killed or shut down for a reason, like OOMing!) If FF is unavailable, we use an alternative 'temporary' browser, like Chromium.
  if [ -n "$(pgrep firefox)" ]; then BROWSER="firefox"; else BROWSER=${BROWSER:-$(command -v chromium google-chrome brave-browser | head --lines=1)}; fi

  if (( $# == 1 )) || [[ "$2" == "" ]]; then
      # convenience function: timestamps are useful for files, but it's annoying to manually add the date. We can't assume that a regular file was created 'today' because it is usually a historical paper or something, but temporary files are almost always just-created, and even if not, it's useful to know *when* it was uploaded.
      if ! [[ "${FILENAME##*/}" =~ ^20[1-9][0-9]-[0-9][0-9]-[0-9][0-9] ]]; then
          DIRNAME=$(dirname "$FILENAME")  # Extract the directory path
          BASENAME=$(basename "$FILENAME")  # Extract the filename
          TIMESTAMPED="$(date '+%F')-$BASENAME"  # Prefix the filename with the timestamp
          if [ "$DIRNAME" = "." ]; then
              # If the file is in the current directory, DIRNAME will be '.'
              _upload_rename "$FILENAME" "$TIMESTAMPED" || return 7
              FILENAME="$TIMESTAMPED"
          else
              # Reconstruct the full path with the timestamped filename
              _upload_rename "$FILENAME" "$DIRNAME/$TIMESTAMPED" || return 7
              FILENAME="$DIRNAME/$TIMESTAMPED"
          fi
      fi
      TARGET=$(basename "$FILENAME")
      if [[ "$TARGET" =~ \.jpg$ || "$TARGET" =~ \.png$ ]]; then exiftool -overwrite_original -All="" "$FILENAME"; fi # strip potentially dangerous metadata from scrap images
      # format Markdown/text files for more readability
      TEMPFILE=$(mktemp /tmp/text.XXXXX)
      # 'prettier' is not installed and I don't like Pandoc's default formatting choices for text or Markdown, so we'll just do a simple 'fold' to avoid unreadably-long newlines:
      if [[ "$FILENAME" =~ \.md$ || "$FILENAME" =~ \.txt$ ]]; then fold --spaces --width=80 "$FILENAME" >> "$TEMPFILE" && mv "$TEMPFILE" "$FILENAME"; fi

      check_pdf "$FILENAME" || return 16
      mv "$FILENAME" ~/wiki/doc/www/misc/
      cd ~/wiki/ || exit 4
      TARGET2="./doc/www/misc/$TARGET"
      check_xz "$TARGET2" || return 13
      bold "Uploading: $TARGET ($(numfmt --to=iec-i --suffix=B "$(stat --format=%s -- "$TARGET2")"))"
      rsync --chmod='a+r' --quiet "$TARGET2" gwern@176.9.41.242:"/home/gwern/gwern.net/doc/www/misc/" || \
          rsync --chmod='a+r' --verbose "$TARGET2" gwern@176.9.41.242:"/home/gwern/gwern.net/doc/www/misc/"
      verify_upload "$TARGET2" "/home/gwern/gwern.net/doc/www/misc/$TARGET"
      URL="https://gwern.net/doc/www/misc/$TARGET"
      echo "$URL" && "$BROWSER" "$URL" 2> /dev/null &
  else
      TARGET_DIR=""
      TARGET_DIR=doc/"$2"

      if [ ! -d ~/wiki/"$TARGET_DIR"  ]; then
          # try to guess a target:
          GUESS=$(cd ~/wiki/ && guessTag "$2")
          if [ ! -d ~/wiki/doc/"$GUESS"/ ]; then
              # the guess failed too, so bail out entirely:
              ls ~/wiki/"$TARGET_DIR" ~/wiki/doc/"$GUESS"/
              red "$FILENAME; Directory $TARGET_DIR $2 (and fallback guess $GUESS) does not exist?"
              return 8
          else
              # restart with fixed directory
              bold "Retrying as \"upload $FILENAME $GUESS\"…"
              upload "$FILENAME" "$GUESS"
          fi
      else
          if [ -a "$FILENAME" ]; then
              ## automatically rename a file like 'benter1994.pdf' (Libgen) or 'Deutsch-1991.pdf' to '1994-benter.pdf' (gwern.net):
              FILE="$FILENAME"
              if [[ "$FILE" =~ ([a-zA-Z-]+)([0-9][0-9][0-9][0-9])\.pdf$ ]];
              then
                  SWAP="${BASH_REMATCH[2]}-${BASH_REMATCH[1]}.pdf"
                  SWAP=${SWAP,,} ## eg '1979-Svorny.pdf' → '1979-svorny.pdf'

                  _upload_rename "$FILE" "$SWAP" || return 7
                  FILE="$SWAP"
              fi
              check_pdf "$FILE" || return 16
              TARGET=$TARGET_DIR/$(basename "$FILE")
              # NOTE: Unlike the initial `rename_file()` function which auto-renames files with
              # numeric suffixes when there's a collision, for convenience in uploading files with
              # colliding surnames but unlikely to be the same because different topics,
              # here we deliberately do NOT auto-rename if the exact target path already exists.
              # This is because a collision at this specific path is likely a true duplicate upload attempt
              # rather than just a filename coincidence, so we require manual intervention
              # to prevent accidental duplicates.
              if [ ! -e ~/wiki/"$TARGET" ]; then
                  # A different filename does not mean a different document: refuse a PDF whose DOI or title is already
                  # annotated under another name (a hosted copy, or an external link the hosted copy should replace).
                  # This must block rather than warn, because warnings are lost in batch uploads. Override with `UPLOAD_ALLOW_DUPLICATE=1 upload …`.
                  if [[ "$FILE" =~ \.pdf$ && -z "${UPLOAD_ALLOW_DUPLICATE:-}" ]]; then
                      DUPLICATE_STATUS=0
                      DUPLICATES="$(~/wiki/static/build/gtx-duplicate-check.py "$FILE" "/$TARGET")" || DUPLICATE_STATUS=$? # (not a bare assignment: the script runs under `set -e`)
                      if [[ $DUPLICATE_STATUS == 3 ]]; then
                          red "Error: '$FILE' looks like a document which is already annotated; not uploading:"
                          echo "$DUPLICATES"
                          red "If it is already hosted, delete this copy; if it is an external link, upload with 'UPLOAD_ALLOW_DUPLICATE=1' & then 'gwsed' the URL to the new path."
                          return 17
                      fi
                  fi
                  ORIGINAL="$(realpath -- "$FILE")"
                  mv "$FILE" ~/wiki/"$TARGET"
                  cd ~/wiki/ || return 9
                  # Do the image pass normally scheduled by sync.sh before the first
                  # git add, so even an unsuccessful trial needs only one Git blob.
                  # Keep its quality cutoff and exclusions. No new work on temporary uploads.
                  if [[ $TARGET != doc/www/misc/* ]]; then
                      if [[ $TARGET == *.png && $TARGET != *2025-05-03-gwern-gpto3-demotivationalposter-heraclitus-youcanneverreproducethesamebugtwice.png
                            && -n $(find "$TARGET" -mtime -3 -print) ]]; then
                          COMPRESS_NEW=1 compressPNG "$TARGET" || red "Warning: compressPNG failed on '$TARGET'."
                      elif [[ $TARGET == *.jpg && -n $(find "$TARGET" -mtime -31 -print)
                              && $(identify -ping -format '%Q' "$TARGET" 2>/dev/null) =~ ^(6[6-9]|[7-9][0-9]|100)$ ]]; then
                          COMPRESS_NEW=1 compressJPG "$TARGET" || red "Warning: compressJPG failed on '$TARGET'."
                      fi
                  fi
                  chmod a+r "$TARGET"
                  if [[ "$TARGET" =~ \.pdf$ ]]; then
                      ~/wiki/static/build/pdf-metadata-checker.py --fix "$TARGET" || red "Warning: '$TARGET' has misencoded metadata, which must be fixed by hand (eg. \`e -Title='…' '$TARGET'\`)." # before anything reads the metadata
                      METADATA=$(crossref "$TARGET") && echo "$METADATA" & # background for speed, but print it out mostly-atomically to avoid being mangled & impeding copy-paste of the annotation metadata
                      # run ocrmypdf to try to shrink the PDF w/JBIG2, convert it to PDF/A format for archival longevity, and otherwise generally ensure its validity; we modify the PDF only if it saves X% size to avoid excessive churn from trivial improvements like 1% file size savings (or even getting *larger*!).
                      compressPDF "$TARGET" || red "Warning: \`compressPDF\` failed on '$TARGET' (exit $?); uploading it uncompressed." # sometimes valid PDFs error out in `ocrmypdf` and yield a size of 0, so this is non-fatal; corrupt PDFs were already rejected by `check_pdf`
                      chmod a+r "$TARGET";
                  fi
                  if [[ "$TARGET" =~ \.mp4$ ]]; then
                      # recompress poorly-bitrated MP4s (publisher supplementary materials, iPhone footage, etc.)
                      # to H.265+AAC; `compressVideo` preserves the original if savings fall below the
                      # size-reduction threshold (default 20%), so this is safe to run unconditionally.
                      # Keeping the original is a success (exit 0); nonzero means a corrupt video or a crash, so do not
                      # upload it, and move it back so it is not left in the wiki & a retry does not hit 'already exists'.
                      bold "Possibly recompressing video file…"
                      COMPRESS_NEW=1 compressVideo "$TARGET" || {
                          red "Error: \`compressVideo\` failed on '$TARGET' (exit $?); not uploading. Moving it back to '$ORIGINAL'."
                          mv --no-clobber -- "$TARGET" "$ORIGINAL"
                          return 14
                      }
                      chmod a+r "$TARGET";
                  fi

                # if a ≥7MB HTML page, let's convert it to Gwtar for lazy-loading efficiency (see </gwtar>); this renames "foo.html" → "foo.gwtar.html".
                if [[ "$TARGET" =~ \.html$ ]] && [[ $(stat --format=%s "$TARGET") -ge 7000000 ]]; then
                    GWTAR_TARGET="${TARGET%.html}.gwtar.html"
                    bold "Large HTML ($(numfmt --to=iec-i --suffix=B "$(stat --format=%s -- "$TARGET")")), converting to gwtar..."
                    if php ~/wiki/static/build/deconstruct_singlefile.php --create-gwtar "$TARGET"; then
                        rm -f -- "$TARGET"
                        TARGET="$GWTAR_TARGET"
                        bold "Created: /$TARGET"
                    else
                        red "Gwtar creation failed, keeping original HTML"
                    fi
                fi
                  # Large file strategy: naively checking in large files like multi-gigabyte `.pkl` files is a recipe for degrading the git repo. However, we do not *really* need to track their histories (as they are usually WORM/archival files), we have plenty of disk space & bandwidth on the dedicated server, and we want to otherwise treat large files identically to smaller ones in terms of hosting on Gwern.net, including in tag-directories, file icons, and so on. So, using git-annex or git-lfs is overkill and doesn't offer any functionality we need. Instead, we simply make heavier use of `.gitignore`: large files are added to the appropriate directory in `/docs/`, and then simply ignored by git. This is toil if we do it by hand, but we add files using `upload`, so we can simply automate the addition of a file-specific ignore line (if that is necessary).
                  # Check file size and add to '.gitignore' if large.
                  FILESIZE=$(stat --format=%s "$TARGET")
                  SIZE_THRESHOLD=200000000  # 200MB; TODO: maybe lower this to 100MB to mirror Github's longstanding (and much copied) blob-filesize limit?
                  IS_SMALL_FILE=$([[ "$FILESIZE" -le "$SIZE_THRESHOLD" ]] && echo true || echo false)
                  if $IS_SMALL_FILE; then
                      if git check-ignore --quiet "$TARGET"; then
                          bold "Not adding to git, as it is covered by '.gitignore': /$TARGET"
                      else
                          git add "$TARGET" || { red "Error: \`git add\` failed (exit $?); uploading anyway, but must be added by hand: $TARGET"; STATUS=15; }
                      fi
                  else
                      # Only add to '.gitignore' if not already ignored
                      git check-ignore --quiet "$TARGET" || {
                          # We will document every file ignored this way, to look at usage later & make it easy to rollback or switch to an alternative:
                          echo "# $(date --iso-8601) Large-file ignored: $(numfmt --to=iec-i --suffix=B "$FILESIZE") $(sha1sum -- "$TARGET") ($(git rev-parse HEAD)):" >> ./.gitignore
                          echo "$TARGET" >> ./.gitignore
                      }
                      bold "Added large file /$TARGET to '.gitignore' (size: $(numfmt --to=iec-i --suffix=B "$FILESIZE"))"
                  fi

                  bold "Uploading: /$TARGET ($(numfmt --to=iec-i --suffix=B "$FILESIZE"))"
                  (check_xz "$TARGET" || return 13
                  rsync --chmod='a+r' --mkpath --quiet "$TARGET" gwern@176.9.41.242:"/home/gwern/gwern.net/$TARGET_DIR/" || \
                      rsync --chmod='a+r' --mkpath --verbose "$TARGET" gwern@176.9.41.242:"/home/gwern/gwern.net/$TARGET_DIR/"
                  verify_upload "$TARGET" "/home/gwern/gwern.net/$TARGET_DIR/$(basename "$TARGET")"
                  URL="https://gwern.net/$TARGET_DIR/$(basename "$TARGET")"
                  # expire any possible 404s from previous failure or similar cache staleness, before checking the URL:
                  if $IS_SMALL_FILE; then cloudflare-expire "$TARGET" > /dev/null || red "Warning: Cloudflare cache expiration failed for '$TARGET'."; fi
                  # verify it's downloadable (retrying, as cache expiration is not instant):
                  curl --head --fail --silent --show-error --retry 3 --retry-delay 5 --retry-all-errors "$URL" > /dev/null || { red "Error: uploaded, but not downloadable: $URL"; exit 17; }
                  echo ""
                  echo "/$TARGET $URL"

                  # Check PNG and preview in browser only for small files
                  if $IS_SMALL_FILE; then
                      if [[ "$TARGET" =~ \.png$ ]]; then png2JPGQualityCheck ~/wiki/"$TARGET" || true; fi
                      ("$BROWSER" "$URL" 2> /dev/null) &
                  else
                      bold "File is too large to preview in browser ($(numfmt --to=iec-i --suffix=B "$FILESIZE")). Access directly at $URL"
                  fi
                  ) &
                  TRANSFER_PIDS+=($!); TRANSFER_NAMES+=("$TARGET")

              else red "Error: ~/wiki/$TARGET already exists at this exact path & filename! Will not try to automatically rename & upload, as this may be a duplicate: the user must check & rename manually to override."
                   echo
                   crossref "$TARGET" # print out the metadata for the user to sanity-check & modify
                   return 10
              fi
          else red "First argument $FILENAME is not a file?"
               return 11
          fi
      fi
  fi
}

# `upload` main loop, calling `upload` as appropriate:
## If last argument is not a file, it's a directory, and we call `_upload` repeatedly with `_upload $file_n $directory`.
## This keeps the logic simpler than trying to handle many variable-length arguments in `_upload`.
if [[ ! -f "${!#}" ]]; then
    dir="${!#}"
    files=("${@:1:$(($#-1))}")
else
    files=("$@")
fi

# NOTE: `_upload` must not be run in a subshell, or `finish` could not wait on its background transfers; so undo its `cd` instead.
START_DIR="$PWD"
for file in "${files[@]}"; do
    cd "$START_DIR"
    if [[ -n "$dir" ]]; then
        _upload "$file" "$dir"
    else
        _upload "$file"
    fi
done; exit  # runs `finish`; on one line so Bash never resumes reading this file after a long run (it may have been edited meanwhile)
