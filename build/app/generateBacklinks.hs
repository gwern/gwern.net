#!/usr/bin/env runghc
-- | Generate the backlinks database & fragments. The implementation is the library module `GenerateBacklinks` (build/GenerateBacklinks.hs),
-- so that the tests can call its functions from compiled code; this is only the executable's entry point.
module Main (main) where

import qualified GenerateBacklinks (main)

main :: IO ()
main = GenerateBacklinks.main
