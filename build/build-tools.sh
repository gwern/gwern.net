#!/usr/bin/env bash
# Build Gwern.net's local commands outside the published tree. Keep the shared
# Cabal store for dependencies and never remove its registered libraries.
set -euo pipefail
cd -- "$(dirname -- "$0")"

cache="${XDG_CACHE_HOME:-$HOME/.cache}/gwernnet"
dist="$cache/dist-production"
bin="$HOME/.cabal/bin"
mkdir -p -- "$cache" "$bin"
exec 9>"$cache/build-tools.lock"
flock -n 9 || { echo 'Another production build is running.' >&2; exit 1; }

# Cabal reuses the same paths across edits. Eventually compiler or package
# version changes can leave several generations in this one build directory.
if [[ -d $dist ]]; then
    size=$(du -s -B1 -- "$dist")
    if (( ${size%%[[:space:]]*} > 12 * 1024 * 1024 * 1024 )); then
        cabal clean --builddir="$dist"
    fi
fi

# Build only what the installed commands use: static code, 8 modules at a time.
# By default Cabal also compiles every library module as shared, profiled &
# GHCi objects. To profile, see 'Profiling' in test/README.md.
build() {
    cabal build --builddir="$dist" --disable-shared --disable-executable-dynamic \
        --disable-library-for-ghci --disable-library-profiling --ghc-options=-j8 all:exes
}
build

# A new executable can be declared during a long build. Asking list-bin
# afterwards can resolve a newer plan and point to a missing or stale file.
# Use the paths from the completed build. If its targets changed, retry once.
stage=$(mktemp -d "$bin/.gwernnet.XXXXXXXX")
trap 'rm -rf -- "$stage"' EXIT
for attempt in 1 2; do
    cp -- gwernnet.cabal "$stage/.manifest"
    awk '$1 == "executable" {print $2}' "$stage/.manifest" | LC_ALL=C sort > "$stage/.declared"
    jq -er '.["install-plan"][] |
        select(.style == "local" and .["pkg-name"] == "gwernnet") |
        select(.["component-name"] | startswith("exe:")) |
        [(.["component-name"] | ltrimstr("exe:")), .["bin-file"]] | @tsv' \
        "$dist/cache/plan.json" > "$stage/.outputs"
    cut -f1 "$stage/.outputs" | LC_ALL=C sort > "$stage/.planned"
    if cmp -s -- "$stage/.declared" "$stage/.planned"; then break; fi
    if (( attempt == 2 )); then
        echo 'Cabal targets still differ from gwernnet.cabal. No commands installed.' >&2
        exit 1
    fi
    echo 'Cabal targets changed during the build. Rebuilding the current targets.' >&2
    build
done

# Stage everything before replacing any installed command.
# Strip only these copies: Cabal's outputs keep their symbols.
valid='^[a-zA-Z0-9][a-zA-Z0-9_-]*$'
while IFS=$'\t' read -r program built; do
    [[ $program =~ $valid && $built == "$dist"/build/*/"$program" && -x $built && -f $built ]] ||
        { echo "Invalid or missing executable for $program: $built" >&2; exit 1; }
    install -m 755 -- "$built" "$stage/$program"
done < "$stage/.outputs"
xargs -d '\n' -P 8 -I{} strip -- "$stage/{}" < "$stage/.planned"
if ! cmp -s -- "$stage/.manifest" gwernnet.cabal; then
    echo 'gwernnet.cabal changed while staging. No commands installed.' >&2
    exit 1
fi

# Each 'gw-*' program contains several commands, & acts as the one it is called by: hard-link their names to it. (A symlink
# would not do: a program which looks up its own path would find 'gw-*'.)
while read -r program; do
    if [[ $program == gw-* ]]; then
        "$stage/$program" --list > "$stage/.$program"
        if [[ ! -s $stage/.$program ]] || grep -Evq -- "$valid" "$stage/.$program"; then
            echo "Invalid list of commands from $program" >&2
            exit 1
        fi
    else : > "$stage/.$program"
    fi
done < "$stage/.planned"
duplicate=$(while read -r program; do echo "$program"; cat -- "$stage/.$program"; done < "$stage/.planned" | sort | uniq -d)
[[ -z $duplicate ]] || { echo "Commands declared twice: $duplicate" >&2; exit 1; }

# Leave whatever has not changed alone, links included: 'gwa' & 'changeTag' key their caches by the executable's inode & ctime,
# which linking changes. Keep the programs which are replaced, in case the new ones are broken.
previous="$cache/previous-tools"
mkdir -p -- "$previous"
while read -r program; do
    source="$stage/$program"
    if [[ -f $bin/$program && ! -L $bin/$program && -x $bin/$program ]]; then
        if cmp -s -- "$source" "$bin/$program"; then rm -- "$source"; source="$bin/$program"
        else cp --link --force -- "$bin/$program" "$previous/$program"; fi
    fi
    while read -r command; do
        if [[ -L $bin/$command || ! $bin/$command -ef $source ]]; then ln -- "$source" "$stage/$command"; fi
    done < "$stage/.$program"
done < "$stage/.planned"

# Renaming on the same filesystem lets already running processes finish.
while read -r program; do
    while read -r command; do
        if [[ -e $stage/$command ]]; then mv -fT -- "$stage/$command" "$bin/$command"; fi
    done < <(echo "$program"; cat -- "$stage/.$program")
done < "$stage/.planned"
