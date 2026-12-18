{-# LANGUAGE CApiFFI #-}
-- All GTX writers lock the directory, not a file that a rename replaces.
-- This is the same advisory lock as the shell's 'flock -x' on metadata/.
module Metadata.GTXLock (withGTXLock, withGTXReadLock, tryGTXLock, withGTXLockPausing, syncDirectory) where

import Control.Exception (bracket)
import Control.Monad (void)
import Data.Bits ((.|.))
import Foreign.C.Error (throwErrnoIfMinus1Retry)
import Foreign.C.Types (CInt(..))
import System.Posix.IO (FdOption(CloseOnExec), OpenMode(ReadOnly), closeFd, defaultFileFlags, openFd, setFdOption)
import System.Posix.Types (Fd(..))
import System.Posix.Unistd (fileSynchronise)

foreign import capi safe "sys/file.h flock" flock :: Fd -> CInt -> IO CInt
foreign import capi "sys/file.h value LOCK_SH" shared :: CInt
foreign import capi "sys/file.h value LOCK_EX" exclusive :: CInt
foreign import capi "sys/file.h value LOCK_NB" nonblocking :: CInt
foreign import capi "sys/file.h value LOCK_UN" unlock :: CInt

withDirectoryFd :: FilePath -> (Fd -> IO a) -> IO a
withDirectoryFd directory action =
  bracket (openFd directory ReadOnly Nothing defaultFileFlags) closeFd $ \fd -> do
    setFdOption fd CloseOnExec True
    action fd

syncDirectory :: FilePath -> IO ()
syncDirectory directory = withDirectoryFd directory fileSynchronise

lock :: FilePath -> Fd -> CInt -> IO ()
lock directory fd flags =
  void $ throwErrnoIfMinus1Retry ("GTX lock on " ++ directory) (flock fd flags)

-- Keep changeMetadata's immediate failure on contention. Build writers
-- wait their turn. Closing the descriptor also releases the lock on exit.
tryGTXLock :: FilePath -> IO a -> IO a
tryGTXLock directory action = withDirectoryFd directory $ \fd ->
  lock directory fd (exclusive .|. nonblocking) >> action

-- Hold a shared lock only while reading strict snapshots. Parse after release.
withGTXReadLock :: FilePath -> IO a -> IO a
withGTXReadLock directory action = withDirectoryFd directory $ \fd ->
  lock directory fd shared >> action

withGTXLock :: FilePath -> IO a -> IO a
withGTXLock directory action = withGTXLockPausing directory (const action)

-- changeTag flushes pending edits before scraping a missing link. Release
-- the lock while the annotator takes its own append lock and reacquire
-- before the caller reads fresh databases. Never resume on a failed lock.
withGTXLockPausing :: FilePath -> ((IO b -> IO b) -> IO a) -> IO a
withGTXLockPausing directory action = withDirectoryFd directory $ \fd -> do
  let acquire = lock directory fd exclusive
      outside io = do
        lock directory fd unlock
        result <- io
        acquire
        pure result
  acquire
  action outside
