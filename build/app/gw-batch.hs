{-# LANGUAGE OverloadedStrings #-}
-- | The commands which default to 8 threads & a large allocation area, in 1 executable: see `Dispatch`.
module Main (main) where

import qualified Command.AnnotationDump (main)
import qualified Command.CheckMetadata (main)
import Dispatch (dispatch)

main :: IO ()
main = dispatch
  [ ("annotation-dump", Command.AnnotationDump.main)
  , ("checkMetadata",   Command.CheckMetadata.main)
  ]
