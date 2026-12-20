{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless)
import qualified Data.Map.Strict as M (empty, singleton)
import qualified Data.Text as T (Text, null, unpack)
import qualified Data.Text.IO as TIO (readFile)
import System.Directory (createDirectoryIfMissing, withCurrentDirectory)
import System.Environment (getArgs, getExecutablePath, setEnv)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import System.Process (callProcess)
import Text.Pandoc (Inline(Link), nullAttr)

import Annotation.Probe (AnnotationOutcome(..))
import qualified Config.Misc as C (root)
import LinkMetadata (annotateLink, readGTXFast)

script :: FilePath -> String -> IO ()
script name body = do
  writeFile name ("#!/bin/sh\n" ++ body ++ "\n")
  setFileMode name 0o700

probe :: T.Text -> T.Text -> IO AnnotationOutcome
probe path title = annotateLink M.empty (Link nullAttr [] (path,title))

assert :: String -> Bool -> IO ()
assert label ok = unless ok (fail label)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["retry",wiki] -> do
      assert "wrong subprocess wiki" (C.root == wiki)
      result <- probe "/stub.mp4" ""
      case result of
        Available _ ("Recovered title",_,_,_,_,_,_) -> pure ()
        _ -> fail ("failed retry " ++ show result)
    [] -> withSystemTempDirectory "metadata-probes" $ \home -> do
      let wiki = home ++ "/wiki/"
          db = "metadata/auto.gtx"
          exif = home ++ "/exiftool"
          ff = home ++ "/ffprobe"
      setEnv "HOME" home
      setEnv "PATH" home
      assert "expected an isolated wiki" (C.root == wiki)
      createDirectoryIfMissing True (wiki ++ "metadata")
      createDirectoryIfMissing True (wiki ++ "static/build")
      withCurrentDirectory wiki $ do
        writeFile db ""
        mapM_ (`writeFile` "") ["manual.pdf","stub.pdf","stub.mp4","empty.mp4","bad.mp4","tip.mp4"]
        script "static/build/date-guesser.py" "exit 0"
        script (home ++ "/python3") "exit 0"
        script exif "exit 1"
        script ff "exit 1"
        mapM_ (\p -> probe p "" >>= assert ("failed probe " ++ T.unpack p) . (== RetryLater)) ["/stub.pdf","/stub.mp4"]
        script exif "echo broken"
        script ff "echo '{\"format\":{}}'"
        probe "/bad.mp4" "" >>= assert "malformed JSON" . (== RetryLater)
        TIO.readFile db >>= assert "failed probes wrote negative rows" . T.null
        let blank = ("","","","2026-01-01",[],[],"")
        existing <- annotateLink (M.singleton "/manual.pdf" blank) (Link nullAttr [] ("/manual.pdf",""))
        assert "curated blank record" (existing == Available "/manual.pdf" blank)
        probe "#skip" "" >>= assert "skipped link" . (== Skipped)
        -- exiftool is still broken. The next process needs only ffprobe.
        script ff "echo '{\"format\":{\"tags\":{\"title\":\"Recovered title\"}}}'"
        getExecutablePath >>= \program -> callProcess program ["retry",wiki]
        script exif "echo '[{}]'"
        script ff "echo '{\"format\":{}}'"
        probe "/empty.mp4" "" >>= assert "clean empty result" . (== NegativeRecorded "/empty.mp4")
        script exif "exit 1"
        script ff "exit 1"
        rescued <- probe "/tip.mp4" "An informative tooltip"
        case rescued of
          Available _ (title,_,_,_,_,_,_) | not (T.null title) -> pure ()
          _ -> fail ("tooltip failed to rescue annotation " ++ show rescued)
        rows <- readGTXFast db
        assert "only expected rows persisted" (map fst rows == ["/stub.mp4","/empty.mp4","/tip.mp4"])
    _ -> fail "unexpected arguments"
