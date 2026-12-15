module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (mapConcurrently)
import Control.Exception (ErrorCall(ErrorCall), throwIO, try)
import Control.Monad (unless)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)

import Utils (newOncePerRun, oncePerRun)

main :: IO ()
main = do
  runs  <- newIORef (0 :: Int)
  table <- newOncePerRun
  let slow key = do n <- atomicModifyIORef' runs (\c -> (c + 1, c + 1))
                    threadDelay 50000
                    return (key ++ "-" ++ show n)
  -- 40 simultaneous callers over 2 keys: the action runs twice in total, & callers of a key agree
  results <- mapConcurrently (\i -> let key = if even (i :: Int) then "a" else "b" in (\r -> (key, r)) <$> oncePerRun table key (slow key)) [1 .. 40]
  total <- readIORef runs
  check "each key's action ran once despite concurrent callers" $ total == 2
  check "all callers of a key got the same result" $
    all (\k -> case [r | (k', r) <- results, k' == k] of { [] -> False; (r : rs) -> all (== r) rs }) ["a", "b"]
  again <- oncePerRun table "a" (slow "a")
  total' <- readIORef runs
  check "a later caller reuses the result without rerunning" $ total' == 2 && again `elem` map snd results
  -- a failed action is not cached: the exception propagates, & the next caller runs afresh
  failed <- try (oncePerRun table "c" (throwIO (ErrorCall "boom") :: IO String))
  check "a failing action rethrows" $ either (\(ErrorCall m) -> m == "boom") (const False) failed
  retried <- oncePerRun table "c" (slow "c")
  total'' <- readIORef runs
  check "a key whose action failed is retried" $ total'' == 3 && retried == "c-3"

check :: String -> Bool -> IO ()
check label result = unless result $ error $ "oncePerRun regression: " ++ label
