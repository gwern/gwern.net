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

# Stage all executables before replacing any installed command.
# Strip only these copies: Cabal's outputs keep their symbols.
while IFS=$'\t' read -r command built; do
    [[ $command =~ ^[a-zA-Z0-9][a-zA-Z0-9_-]*$ ]]
    [[ $built == "$dist"/build/*/"$command" && -x $built && -f $built ]] ||
        { echo "Invalid or missing executable for $command: $built" >&2; exit 1; }
    install -m 755 -- "$built" "$stage/$command"
done < "$stage/.outputs"
xargs -d '\n' -P 8 -I{} strip -- "$stage/{}" < "$stage/.planned"
if ! cmp -s -- "$stage/.manifest" gwernnet.cabal; then
    echo 'gwernnet.cabal changed while staging. No commands installed.' >&2
    exit 1
fi
# Renaming on the same filesystem lets already running processes finish. Leave
# identical commands alone, as 'gwa' caches by its executable's inode & times.
while read -r command; do
    if [[ ! -L $bin/$command && -x $bin/$command ]] && cmp -s -- "$stage/$command" "$bin/$command"; then continue; fi
    mv -fT -- "$stage/$command" "$bin/$command"
done < "$stage/.planned"
