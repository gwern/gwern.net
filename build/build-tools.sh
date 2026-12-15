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
cabal build --builddir="$dist" all:exes

# Stage every declared executable before replacing any installed command.
# Renaming on the same filesystem lets already running processes finish.
stage=$(mktemp -d "$bin/.gwernnet.XXXXXXXX")
trap 'rm -rf -- "$stage"' EXIT
mapfile -t commands < <(awk '$1 == "executable" {print $2}' gwernnet.cabal)
(( ${#commands[@]} )) || { echo 'No executable stanzas found.' >&2; exit 1; }
for command in "${commands[@]}"; do
    [[ $command =~ ^[a-zA-Z0-9][a-zA-Z0-9_-]*$ ]]
    built=$(cabal list-bin --builddir="$dist" "exe:$command")
    [[ -x $built && -f $built ]]
    install -m 755 -- "$built" "$stage/$command"
done
for command in "${commands[@]}"; do
    mv -fT -- "$stage/$command" "$bin/$command"
done
