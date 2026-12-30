{-# LANGUAGE OverloadedStrings #-}
module TestHost (testHost) where

-- Exercise the real parser and its diagnostics, not just the empty result shared
-- by valid relative URLs and malformed URLs. Run from build/:
--   ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -i. -e TestHost.testHost TestHost.hs
-- Also run by Test.testAll. This named module compiles independently in sync.sh.

import Control.DeepSeq (force)
import Control.Exception (bracket, evaluate, finally)
import Control.Monad (forM_, unless)
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Text as T (isInfixOf, null, Text)
import qualified Data.Text.IO as TIO (readFile)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.IO (hClose, hFlush, stderr)

import System.IO.Temp (withSystemTempFile)

import Utils (host, redMessages, showT)

testHost :: IO ()
testHost = forM_ cases $ \(input, expected, warning) -> do
    -- host's warning is a pure-looking side effect. Read the argument through IO
    -- so repeating this suite cannot reuse an already-evaluated host thunk.
    freshInput <- newIORef input >>= readIORef
    (actual, diagnostic) <- captureStderr $ evaluate $ force $ host freshInput
    let correctDiagnostic = case warning of
          Nothing -> T.null diagnostic
          Just description -> "Warning (Utils.host:" `T.isInfixOf` diagnostic && (description <> ":\x1b[0m " <> showT input) `T.isInfixOf` diagnostic
    unless (actual == expected && correctDiagnostic) $
        ioError $ userError $ "Utils.host regression for " ++ show input ++
          ": expected " ++ show (expected, warning) ++
          "; got " ++ show (actual, diagnostic)
  where
    cases =
      [(base <> fragment, "", Just "invalid URL")
       | base <- ["/lorem-link", "https://example.com/page"],
         fragment <- ["#start#end", "#start#", "##end", "##"]] ++
      [(base <> fragment, expected, Nothing)
       | (base, expected) <- [("/lorem-link", ""), ("https://example.com/page", "example.com")],
         fragment <- ["#start:end", "#start:", "#:end", "#:", "#section", "#literal%23hash"]] ++
      [("https://example.com/", "example.com", Nothing)
      ,("https://example.com/path", "example.com", Nothing)
      ,("https://example.com/café", "example.com", Nothing)
      ,("#section", "", Nothing)
      ,("!W", "", Nothing)
      ,("mailto:gwern@example.com", "", Nothing)
      ,("irc://example.com/channel", "", Nothing)
      ,("https://rauno.me", "rauno.me", Just "root domain lacks trailing slash")]

-- Both `traceWarning` & `logWarning` write to stderr. Force host inside the
-- capture, flush before redirecting/restoring, and restore even on exceptions.
captureStderr :: IO a -> IO (a, T.Text)
captureStderr action = withSystemTempFile "utils-host-stderr" $ \path temporary -> do
    provoked <- readIORef redMessages -- the warnings provoked here are the expected result, not test failures: do not count them (`Test.exitIfRed`)
    result <- bracket (hFlush stderr >> hDuplicate stderr)
                      (\saved -> hDuplicateTo saved stderr `finally` hClose saved)
                      (\_ -> do hDuplicateTo temporary stderr
                                action `finally` hFlush stderr)
    writeIORef redMessages provoked
    hClose temporary
    diagnostic <- TIO.readFile path
    return (result, diagnostic)
