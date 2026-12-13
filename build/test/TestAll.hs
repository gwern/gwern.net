-- | `testAll`, compiled: the configuration & rewrite-rule test suite as a Cabal test-suite, linked against the library.
-- Interpreted (`ghc Test.hs -e testAll`), the same checks take minutes; compiled, they take seconds.
-- Exits with status 1 if any check reported a problem (`Test.exitIfRed`).
-- Run from the wiki root (the tests read metadata/ & the page sources): `cd ~/wiki && $(cd static/build && cabal list-bin test:test-all)`
module Main (main) where

import Test (testAll, exitIfRed)

main :: IO ()
main = exitIfRed testAll
