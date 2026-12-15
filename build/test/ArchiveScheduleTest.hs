module Main (main) where

import Control.Monad (forM_, unless)
import Config.LinkArchive (archiveDelay)
import LinkArchive (archiveItemDue)

main :: IO ()
main = forM_ cases $ \(label, item, expected) ->
  unless (archiveItemDue today item == expected) $ fail ("archiveItemDue: " ++ label)
 where
  today = 61000
  delay = toInteger archiveDelay
  pending age = Left (today - age)
  cases = [ ("future first-seen date", pending (-1), False)
          , ("first seen today", pending 0, False)
          , ("one day before due", pending (delay - 1), False)
          , ("exactly due", pending delay, True)
          , ("past due", pending (delay + 1), True)
          , ("prioritized by resetting first-seen date", Left 0, True)
          , ("failed attempt", Right Nothing, False)
          , ("completed attempt", Right (Just "doc/www/test.pdf"), False) ]
