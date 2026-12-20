-- Share one successful action per key. Link annotation uses this to avoid
-- scraping and appending the same missing link once for every referring page.
module OncePerRun (OncePerRun, newOncePerRun, oncePerRun) where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar)
import Control.Exception (mask, onException)
import qualified Data.Map.Strict as Map (Map, empty, insert, lookup, update)

newtype OncePerRun k v = OncePerRun (MVar (Map.Map k (MVar (Maybe v))))

newOncePerRun :: IO (OncePerRun k v)
newOncePerRun = OncePerRun <$> newMVar Map.empty

oncePerRun :: Ord k => OncePerRun k v -> k -> IO v -> IO v
oncePerRun (OncePerRun table) key action = mask $ \restore ->
  let run = do
        claim <- modifyMVar table $ \entries -> case Map.lookup key entries of
          Just slot -> pure (entries, Left slot)
          Nothing -> do
            slot <- newEmptyMVar
            pure (Map.insert key slot entries, Right slot)
        case claim of
          Left slot -> do
            result <- restore (readMVar slot)
            maybe (forget slot >> run) pure result
          Right slot -> do
            -- Only the owner writes this empty slot, so publication cannot
            -- block. Signal failure before touching the contended table.
            value <- restore action `onException` (putMVar slot Nothing >> forget slot)
            putMVar slot (Just value)
            pure value
  in run
  where
    -- A second cancellation can interrupt cleanup while waiting for the
    -- table. Any waiter can finish it, even if a retry has already started.
    forget slot = modifyMVar_ table $ pure . Map.update
      (\current -> if current == slot then Nothing else Just current) key
