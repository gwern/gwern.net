#!/usr/bin/env bash
set -euo pipefail

# Use the project's existing Cabal dependency environment. Both source files are
# explicit because the executable's Main module is named generateDirectory.hs.
cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.."
cabal exec -- ghc -Wall -i. app/generateDirectory.hs test/GenerateDirectoryTest.hs \
    -e 'GenerateDirectoryTest.main'
