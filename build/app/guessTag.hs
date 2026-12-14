#!/usr/bin/env runghc

import System.Environment (getArgs)
import qualified Data.Text as T (pack)
import qualified Data.Text.IO as TIO (putStr)

import Tags (listTagsAll, guessTagFromShort)

main :: IO ()
main = do tags    <- listTagsAll
          (arg:_) <- getArgs
          TIO.putStr (guessTagFromShort [] tags (T.pack arg)) -- OK: CLI argument
