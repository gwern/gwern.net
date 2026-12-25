{-# LANGUAGE CApiFFI, CPP #-}
-- All GTX writers lock the directory, not a file that a rename replaces.
-- This is the same advisory lock as the shell's 'flock -x' on metadata/.
module Metadata.GTXLock (withGTXLock, withGTXReadLock, tryGTXLock, syncDirectory) where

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

withDirectoryFd :: FilePath -> (Fd -> IO a) -> IO a
withDirectoryFd directory action =
  bracket open closeFd $ \fd -> do
    setFdOption fd CloseOnExec True
    action fd
  where
    -- 2026-12-25: unix 2.8 (GHC >=9.6) dropped the file-mode argument. Delete the old branch once GHC 9.4 is gone.
#if MIN_VERSION_unix(2,8,0)
    open = openFd directory ReadOnly defaultFileFlags
#else
    open = openFd directory ReadOnly Nothing defaultFileFlags
#endif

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
withGTXLock directory action = withDirectoryFd directory $ \fd ->
  lock directory fd exclusive >> action
