{-# LANGUAGE OverloadedStrings #-}
module AtomicWriteTest (main) where

import Control.Exception (try, ErrorCall)
import Control.Monad (unless)
import Data.Bits ((.&.))
import Data.Either (isLeft)
import System.Directory (doesFileExist, listDirectory, withCurrentDirectory)
import System.Environment (setEnv)
import System.FilePath (takeDirectory)
import System.IO (hPutStr)
import System.IO.Error (tryIOError)
import System.Posix.Files (fileID, fileMode, getFileStatus, setFileMode)

import System.IO.Temp (withSystemTempDirectory)

import Utils (publishFile, writeUpdatedFile, writeUpdatedFileOrEmpty)

main :: IO ()
main = withSystemTempDirectory "atomic" $ \root -> withCurrentDirectory root $ do
  setEnv "TMPDIR" "/not-a-directory-for-these-tests"
  let path = "output/db"
      write = writeUpdatedFile "test" path
      check ok = unless ok (fail "atomic publication invariant")
      failing = publishFile "test" path (\h -> hPutStr h "partial" >> fail "write") (const $ pure ())
  check . isLeft =<< tryIOError failing
  check . not =<< doesFileExist path
  write "original"
  setFileMode path 0o640
  old <- fileID <$> getFileStatus path
  write "original"
  check . (== old) . fileID =<< getFileStatus path
  check . isLeft =<< tryIOError failing
  result <- tryIOError $ publishFile "test" path (`hPutStr` "bad") $ \tmp -> do
    unless (takeDirectory tmp == "output") (error "wrong filesystem")
    check . (== "bad") =<< readFile tmp
    fail "verification"
  check (isLeft result)
  check . (== ["db"]) =<< listDirectory "output"
  check . (== "original") =<< readFile path
  write "replacement"
  new <- getFileStatus path
  check (fileID new /= old && fileMode new .&. 0o777 == 0o640)
  empty <- try (write "") :: IO (Either ErrorCall ())
  check (isLeft empty)
  writeUpdatedFileOrEmpty "gtx" path ""
  check . null =<< readFile path
