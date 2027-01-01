{-# LANGUAGE OverloadedStrings #-}
module GTXSnapshotTest (main) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (evaluate, try, ErrorCall)
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M (lookup, member)
import Data.Maybe (isNothing)
import qualified Data.Text as T (unlines)
import qualified Data.Text.IO as TIO (readFile, writeFile)
import System.Directory (createDirectory, withCurrentDirectory)
import System.Environment (setEnv)
import System.Timeout (timeout)

import Control.Concurrent.Async (async, poll, wait)

import System.IO.Temp (withSystemTempDirectory)

import GTX (appendLinkMetadata, appendNegative, parseGTX, readGTXFast, readGTXSlow, readSnapshot, runGTXTransaction, snapshotIn, snapshotRows, upgradeNegative,
            writeGTX)
import LinkMetadata (readLinkMetadata, readLinkMetadataSlow)
import LinkMetadataTypes (metadataRows)
import Metadata.GTXLock (withGTXLock)
import Metadata.LinkKey (toKey)
import Metadata.Stores (Stores(full, Stores))
import PathLiteral ()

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
          unless (fmap title (M.lookup (toKey "/p") md) == Just "Last" && M.member (toKey "/moving") md)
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

    unnamed <- try (evaluate (length (show (parseGTX (row "" "No URL"))))) :: IO (Either ErrorCall Int)
    unless (either (("without a URL" `isInfixOf`) . show) (const False) unnamed) (fail "a record without a URL")

    -- A short form by itself is evidence for neither a second author nor a new
    -- alias. Add a competing byline to each store, without rebuilding the program.
    let credit key name = T.unlines ["---",key,"",name,"2020","2021-01-01","","",""]
        short = "A. H. Young, A. S. Young"
        expanded = "Allan H. Young, Alexander Strudwick Young"
        ambiguous = "A. H. Young, Alexander Strudwick Young"
        input = credit "/initials" short
        rival = credit "/rival" "Another Author, Alice H. Young"
        stores = ["me","full","half","auto"]
        checkRows expected rows = case lookup "/initials" rows of
          Just (_,a,_,_,_,_,_) | a == expected -> pure ()
          actual -> fail ("expected " ++ show expected ++ ", got " ++ show actual)
        checkAll expected = do
          readLinkMetadata >>= checkRows expected . metadataRows
          readLinkMetadataSlow >>= checkRows expected . metadataRows
          readGTXFast "metadata/full.gtx" >>= checkRows expected
          readGTXSlow "metadata/full.gtx" >>= checkRows expected
    forM_ stores $ \store -> write store ""
    write "full" input
    checkAll expanded
    forM_ stores $ \store -> do
      write store (if store == "full" then input <> rival else rival)
      checkAll ambiguous
      captured <- readSnapshot "metadata"
      write store (if store == "full" then input else "")
      checkRows ambiguous (full (snapshotRows captured))
    checkAll expanded

    -- A generated alias must not be persisted during a rewrite or append if
    -- there is a competing byline, including one in the current batch.
    write "me" rival
    writeGTX "metadata/full.gtx" (parseGTX input)
    TIO.readFile "metadata/full.gtx" >>= checkRows ambiguous . parseGTX
    write "me" ""
    writeGTX "metadata/full.gtx" (parseGTX (rival <> input))
    TIO.readFile "metadata/full.gtx" >>= checkRows ambiguous . parseGTX
    write "full" ""
    write "auto" rival
    appendLinkMetadata "/initials" ("",short,"2020","2021-01-01",[],[],"")
    TIO.readFile "metadata/auto.gtx" >>= checkRows ambiguous . parseGTX
    writeGTX "metadata/auto.gtx" (parseGTX input)
    TIO.readFile "metadata/auto.gtx" >>= checkRows expanded . parseGTX

    write "auto" ""
    receipt <- appendNegative "/initials"
    write "half" rival
    upgraded <- upgradeNegative receipt ("",short,"2020","2021-01-01",[],[],"")
    unless upgraded (fail "failed to upgrade negative")
    TIO.readFile "metadata/auto.gtx" >>= checkRows ambiguous . parseGTX

    -- A DOI evident from the URL is stored with every new entry, even that of a failed scrape, whose receipt must still match it.
    write "half" ""
    write "auto" ""
    let paper = "https://dl.acm.org/doi/pdf/10.1145/1822258.1822279"
        doi   = ("doi","10.1145/1822258.1822279")
        dois  = map (\(_,(t,_,_,_,kvs,_,_)) -> (t,kvs)) . parseGTX
        expectAuto label expected = TIO.readFile "metadata/auto.gtx" >>= \text -> unless (dois text == expected) (fail (label ++ ": " ++ show (dois text)))
    failed <- appendNegative paper
    expectAuto "DOI of a failed scrape" [("",[doi])]
    retried <- upgradeNegative failed ("Measuring","Adler","2008","2026-12-28",[],[],"")
    unless retried (fail "failed to upgrade a negative with a DOI")
    expectAuto "DOI of an upgraded entry" [("Measuring",[doi])]
    write "auto" ""
    appendLinkMetadata paper ("Measuring","Adler","2008","2026-12-28",[("doi","10.1000/journal")],[],"")
    expectAuto "a scraped DOI wins" [("Measuring",[("doi","10.1000/journal")])]
