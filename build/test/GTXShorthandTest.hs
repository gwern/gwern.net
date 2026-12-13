{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Data.Text as T
import System.Directory (createDirectory, doesFileExist, withCurrentDirectory)
import System.IO.Temp (withSystemTempDirectory)
import GTX (appendLinkMetadata, parseGTX, validateGTXPaths, writeGTX)

-- Demand the dictionary from an actual record. Forcing only the outer tuple would
-- miss the original unevaluated validation bindings.
readField :: String -> [(String, String)]
readField field = case parseGTX $ T.unlines ["---", "/test-record", "", "", "", "", T.pack field, "tag"] of
  [(_, (_, _, _, _, kvs, _, _))] -> map (\(k,v) -> (T.unpack k, T.unpack v)) kvs
  _ -> error "Expected one GTX record"

main :: IO ()
main = do
  let checkKey key = validateGTXPaths "sample.gtx" $
        parseGTX $ T.unlines ["---", key, "", "", "", "", "", "tag"]
  forM_ ["/a b", "/tab\there", "/space\xA0", "/control\x7f", "/quote\"", "/a<b", "/a>b",
         "/<em>p</em>", "/%3Cem%3Ep%3C/em%3E", "/%3cem%3ep%3c%2fem%3e", "/trailing "] $ \key -> do
    result <- try (checkKey key) :: IO (Either ErrorCall ())
    case result of
      Left e | "sample.gtx" `isInfixOf` displayException e -> pure ()
      _ -> error $ "Expected invalid URL key: " ++ show key
  mapM_ checkKey ["/a%20b#page=15", "/a%22b", "/x_n_y", "/O'Brien", "/%3C3", "/?q=%3C%3D%3E"]

  -- Neither writer may trim away the evidence or touch the destination first.
  withSystemTempDirectory "gtx-keys" $ \dir -> withCurrentDirectory dir $ do
    createDirectory "metadata"
    let url = "/trailing "
        item = ("", "", "", "", [], [], "")
        checkWrite path action = do
          result <- try action :: IO (Either ErrorCall ())
          exists <- doesFileExist path
          case result of
            Left e | path `isInfixOf` displayException e && not exists -> pure ()
            _ -> error $ "Expected URL validation before writing " ++ path
    checkWrite "test.gtx" $ writeGTX "test.gtx" [(url, item)]
    checkWrite "metadata/auto.gtx" $ appendLinkMetadata url item

  let doi = "10.1234/foo"
      ident = "author-2024"
      both = [("doi", doi), ("id", ident)]
  forM_ [("", []), ("  ", []), ("[]", []), (doi, [("doi", doi)]), (ident, [("id", ident)]),
         (doi ++ " " ++ ident, both), (ident ++ "\t" ++ doi, both),
         ("[(\"note\",\"keep me\"),(\"id\",\"author-2024\")]", [("note", "keep me"), ("id", ident)])] $
    \(field, expected) -> unless (readField field == expected) $ error $ "Misparsed field: " ++ show field
  forM_ ["bad!", "2024", "first second", "10.1/a 10.2/b", "first 10.1/a second",
         "first bad!", "10.1/a bad!", "bad! 10.1/a", "bad! worse!"] $ \field -> do
    result <- try (evaluate $ length $ show $ readField field) :: IO (Either ErrorCall Int)
    case result of
      Left e | field `isInfixOf` displayException e && "/test-record" `isInfixOf` displayException e -> pure ()
      _ -> error $ "Expected a contextual GTX error for " ++ show field ++ ", got " ++ show result
