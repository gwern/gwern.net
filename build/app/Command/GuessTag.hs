
module Command.GuessTag (main) where

import System.Exit (die)
import System.Environment (getArgs)
import qualified Data.Text as T (pack, unpack)
import qualified Data.Text.IO as TIO (putStr)

import Tags (listTagsAll, resolveTag, resolvedTag)

main :: IO ()
main = do tags    <- listTagsAll
          (arg:_) <- getArgs
          let name = T.pack arg -- OK: CLI argument
          either (die . T.unpack) TIO.putStr $ resolvedTag name (resolveTag tags name) -- OK: CLI diagnostic
