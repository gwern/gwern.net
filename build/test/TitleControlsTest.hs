{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Monad (unless)
import Data.IORef (newIORef, modifyIORef', readIORef)
import qualified Data.Text as T (elem, isInfixOf, null, Text)
import Metadata.Title (checkTitleForCacheWith, cleanerInput, cleanerOutputToTitle, invalidTitleControls)

main :: IO ()
main = do
  let good :: T.Text
      good = "夏への扉; まごころを、君に; Editor’s note — 日本語\t\n\r\f"
  check "meaningful Unicode and HTML whitespace remain valid" $ null $ invalidTitleControls good
  check "C0, DEL and C1 controls are detected once" $
    invalidTitleControls "\0\127\128\146\146" == ("\0\127\128\146" :: String)
  diagnostics <- newIORef []
  let report message = modifyIORef' diagnostics (++ [message])
  valid <- checkTitleForCacheWith report "https://example.org/japanese" good
  check "valid title returned unchanged" $ valid == good
  messagesBefore <- readIORef diagnostics
  check "valid title emits no diagnostic" $ null messagesBefore
  rejected <- checkTitleForCacheWith report "https://example.org/cleaner-output" "Editor\146s note"
  check "bad cleaner title is discarded without throwing" $ T.null rejected
  messages <- readIORef diagnostics
  check "rejection names source and code point without raw control" $
    length messages == 1 && "https://example.org/cleaner-output" `T.isInfixOf` head messages &&
    "U+0092" `T.isInfixOf` head messages && not (T.elem '\146' (head messages))
  check "a cleaner answer with no letter or digit means no title" $
    all (T.null . cleanerOutputToTitle) ["\"\"", " \"\"\n", "''", "“”", "``", "", "\" \"", "\"", "\\\"\\\"", "\\\"", "\\”", "\"\")", "\"\"]", "“”)", "…", "—"]
  check "the cleaner is given the URL as context, in the prompt's 'URL title' form" $
    cleanerInput "https://example.org/a" "Foo - Example" == "https://example.org/a Foo - Example"
  check "a real title from the cleaner is kept, quotes included" $
    map cleanerOutputToTitle ["“Foo” and Bar\n", "\"Quoted\"", "日本語", "42"] == ["“Foo” and Bar", "\"Quoted\"", "日本語", "42"]

check :: String -> Bool -> IO ()
check label result = unless result $ error $ "Title controls regression: " ++ label
