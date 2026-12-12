{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Data.Text as T
import GTX (parseGTX)

-- Demand the dictionary from an actual record. Forcing only the outer tuple would
-- miss the original unevaluated validation bindings.
readField :: String -> [(String, String)]
readField field = case parseGTX $ T.unlines ["---", "/test-record", "", "", "", "", T.pack field, "tag"] of
  [(_, (_, _, _, _, kvs, _, _))] -> map (\(k,v) -> (T.unpack k, T.unpack v)) kvs
  _ -> error "Expected one GTX record"

main :: IO ()
main = do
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
