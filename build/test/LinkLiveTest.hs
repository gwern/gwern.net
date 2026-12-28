{-# LANGUAGE OverloadedStrings #-}
module LinkLiveTest (main) where

import Control.Monad (forM_, unless)
import qualified Data.Text as T (unpack)
import qualified Data.Text.IO as TIO (readFile, writeFile)
import System.Directory (createDirectoryIfMissing, withCurrentDirectory)
import System.Environment (setEnv)

import System.IO.Temp (withSystemTempDirectory)

import LinkBacklink (backlinksText, mergeBacklinkRows)
import LinkLive (linkLiveHeadersTest, linkLivePrioritize)

import qualified Config.Misc as CM (root)

main :: IO ()
main = withSystemTempDirectory "link-live" $ \home -> do
  unless (null linkLiveHeadersTest) $ fail (show linkLiveHeadersTest)
  setEnv "HOME" home
  let wiki = home ++ "/wiki/"
  unless (CM.root == wiki) $ fail "expected a temporary wiki"
  createDirectoryIfMissing True (wiki ++ "metadata")
  withCurrentDirectory wiki $ do
    let row site path = let u = "https://" <> site <> "/" <> path in (u,[(u,["/caller"])])
        write rows = TIO.writeFile "metadata/backlinks.hs" (backlinksText (mergeBacklinkRows rows))
        domain = "candidate.invalid"
        page = "lorem-link.md"
        expected = "\n- <https://candidate.invalid/b>{.archive-not .link-annotated-not .link-live}"
    forM_ ["a.pdf","a.ps","a.PdF?download=1","a.zip"] $ \download -> do
      TIO.writeFile page ""
      write (map (row domain) [download,"b","d"] ++ [row "sub.candidate.invalid" "a"])
      hits <- linkLivePrioritize
      unless (null hits) $ fail "excluded file or subdomain inflated the score"
      write (map (row domain) [download,"b","c","d"])
      first <- linkLivePrioritize
      again <- linkLivePrioritize
      text <- TIO.readFile page
      unless (first == [(3,domain)] && again == first && text == expected) $
        fail ("unexpected proposal for " ++ T.unpack download)
