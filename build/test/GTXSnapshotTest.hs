{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (async, poll, wait)
import Control.Monad (forM_, unless)
import Data.Maybe (isNothing)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import GTX (runGTXTransaction, snapshotIn, snapshotRows)
import LinkMetadata (readLinkMetadata, readLinkMetadataSlow)
import Metadata.GTXLock (withGTXLock)
import Metadata.Stores (Stores(..))
import System.Directory (createDirectory, withCurrentDirectory)
import System.Environment (setEnv)
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)

main :: IO ()
main = withSystemTempDirectory "snapshot" $ \home -> withCurrentDirectory home $ do
  setEnv "HOME" home
  createDirectory "wiki"
  withCurrentDirectory "wiki" $ do
    createDirectory "metadata"
    createDirectory "doc"
    let row key title = T.unlines ["---",key,title,"","2020","2021-01-01","","",""]
        write name = TIO.writeFile ("metadata/" ++ name ++ ".gtx")
        moving = row "/moving" "Moving"
        check md = do
          let title (v,_,_,_,_,_,_) = v
          unless (fmap title (M.lookup "/p" md) == Just "Last" && M.member "/moving" md)
            (fail "snapshot precedence or promotion")
    write "me" (row "/p" "First" <> row "/p" "Last")
    write "full" (row "/p" "Shadow")
    forM_ [readLinkMetadata,readLinkMetadataSlow] $ \readAll -> do
      write "half" ""
      write "auto" moving
      readAll >>= check
      captured <- timeout 2000000 $ runGTXTransaction "metadata" snapshotIn
      ready <- newEmptyMVar
      reader <- withGTXLock "metadata" $ do
        r <- async (putMVar ready () >> readAll)
        takeMVar ready
        threadDelay 100000
        blocked <- isNothing <$> poll r
        unless blocked (fail "read bypassed the writer lock")
        write "half" moving
        write "auto" ""
        pure r
      wait reader >>= check
      case snapshotRows <$> captured of
        Just (Stores _ _ [] [("/moving",_)]) -> pure ()
        _ -> fail "transaction relocked or delayed its byte reads"
