-- | `testAll`, compiled: the configuration & rewrite-rule test suite as a Cabal test-suite, linked against the optimized library.
-- Interpreted (`ghc Test.hs -e testAll`), the same checks take ~7.5 minutes; compiled, they take seconds.
-- Run from the wiki root (the tests read metadata/ & the page sources): `cd ~/wiki && $(cd static/build && cabal list-bin test:test-all)`
module Main (main) where

import Test (testAll)

main :: IO ()
main = testAll
