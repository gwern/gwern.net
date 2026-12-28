
module Command.GuessTag (main) where

import qualified Data.Text as T (pack, unpack)
import qualified Data.Text.IO as TIO (putStr)
import System.Environment (getArgs)
import System.Exit (die)

import Tags (listTagsAll, resolvedTag, resolveTag)

main :: IO ()
main = do tags    <- listTagsAll
          (arg:_) <- getArgs
          let name = T.pack arg -- OK: CLI argument
          either (die . T.unpack) TIO.putStr $ resolvedTag name (resolveTag tags name) -- OK: CLI diagnostic
