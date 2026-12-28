module OncePerRunTest (main) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay, yield)
import Control.Exception (getMaskingState, throwIO, try, ErrorCall(ErrorCall), MaskingState(Unmasked))
import Control.Monad (unless)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import GHC.Conc (threadStatus, ThreadStatus(ThreadBlocked, ThreadRunning))
import System.Timeout (timeout)

import Control.Concurrent.Async (asyncThreadId, cancel, mapConcurrently, wait, withAsync, Async)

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

  completed <- timeout 5000000 cancellation
  check "caller stranded after cancellation" (completed == Just ())

-- Wait for actual contention rather than guessing when the waiter started.
awaitBlocked :: Async a -> IO ()
awaitBlocked worker = do
  status <- threadStatus (asyncThreadId worker)
  case status of
    ThreadBlocked _ -> pure ()
    ThreadRunning   -> yield >> awaitBlocked worker
    _               -> fail ("waiter exited early: " ++ show status)

cancellation :: IO ()
cancellation = do
  table <- newOncePerRun
  started <- newEmptyMVar
  gate <- newEmptyMVar
  retries <- newIORef (0 :: Int)
  let request = oncePerRun table "cancel"
      lead = do
        state <- getMaskingState
        putMVar started state
        takeMVar gate
      recover = do
        state <- getMaskingState
        check "retry action was masked" (state == Unmasked)
        atomicModifyIORef' retries (\n -> (n + 1, n + 1))
  withAsync (request lead) $ \leader -> do
    state <- takeMVar started
    check "leader action was masked" (state == Unmasked)
    -- Cancelling a waiter must leave the original claim in place.
    withAsync (request (fail "waiter ran alongside leader")) $ \waiter -> do
      awaitBlocked waiter
      cancel waiter
    -- Both waiters see the failed slot. Late cleanup must not remove
    -- the first waiter's replacement claim.
    withAsync (request recover) $ \first -> do
      awaitBlocked first
      withAsync (request recover) $ \second -> do
        awaitBlocked second
        cancel leader
        results <- mapM wait [first, second]
        check "waiters did not share one retry" (results == [1,1])
    cached <- request (fail "successful retry lost its slot")
    check "recovered value not cached" (cached == 1)

check :: String -> Bool -> IO ()
check label result = unless result $ error $ "oncePerRun regression: " ++ label
