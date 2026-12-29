{-# LANGUAGE OverloadedStrings #-}
-- | The commands which are not threaded, in 1 executable: see `Dispatch`.
module Main (main) where

import qualified Command.EssayDates (main)
import qualified Command.GTXDiff (main)
import qualified Command.GTXInspect (main)
import qualified Command.GuessTag (main)
import qualified Command.LintGTX (main)
import qualified Command.LintMarkdown (main)
import qualified Command.PreprocessMarkdown (main)
import qualified Command.Transclude (main)
import Dispatch (dispatch)

main :: IO ()
main = dispatch
  [ ("essay-dates",        Command.EssayDates.main)
  , ("gtx-diff",           Command.GTXDiff.main)
  , ("gtx-inspect",        Command.GTXInspect.main)
  , ("guessTag",           Command.GuessTag.main)
  , ("lintGTX",            Command.LintGTX.main)
  , ("lintMarkdown",       Command.LintMarkdown.main)
  , ("preprocessMarkdown", Command.PreprocessMarkdown.main)
  , ("transclude",         Command.Transclude.main)
  ]
