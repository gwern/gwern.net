#!/usr/bin/env runghc
-- | Generate the tag-directory index pages. The implementation is the library module `GenerateDirectory` (build/GenerateDirectory.hs),
-- so that the tests can call its functions from compiled code; this is only the executable's entry point.
module Main (main) where

import qualified GenerateDirectory (main)

main :: IO ()
main = GenerateDirectory.main
