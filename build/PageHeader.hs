{-# LANGUAGE OverloadedStrings #-}
module PageHeader (checkFields, checkSourceHeader) where

import Control.Monad (unless, when)
import qualified Data.ByteString.Lazy.Char8 as L (all, hGetContents, length, lines, null, takeWhile, toStrict, unlines)
import qualified Data.Text as T (length, null, strip)
import System.IO (withBinaryFile, IOMode(ReadMode))

import Text.EditDistance (defaultEditCosts, levenshteinDistance)

import Data.Aeson (Object, Value(..))
import qualified Data.Aeson.Key as Key (toString, toText, Key)
import qualified Data.Aeson.KeyMap as KM (toList)
import Data.Yaml.Internal (decodeHelper)
import Text.Libyaml (decode)

-- Inspect the original header while duplicate keys are still observable.
-- Match Hakyll's dash count, both closing delimiters and CRLF. Never decode
-- a second block in the body (code examples frequently contain YAML).
checkSourceHeader :: FilePath -> IO ()
checkSourceHeader file = withBinaryFile file ReadMode $ \handle -> do
    bytes <- L.hGetContents handle
    let strip = L.takeWhile (/= '\r')
    case L.lines bytes of
      start:rest | let marker = strip start, L.length marker >= 3, L.all (== '-') marker -> do
        let closes line = let prefix = L.takeWhile (\c -> c == '-' || c == '.') line
                          in L.length prefix == L.length marker
            (header,end) = break closes rest
        unless (null end || all (L.null . strip) header) $ do
          parsed <- decodeHelper (decode $ L.toStrict $ L.unlines header)
          case parsed of
            Left err -> fail (file ++ ": " ++ show err)
            Right (warnings,value) -> do
              unless (null warnings) $ fail (file ++ ": duplicate metadata key " ++ show warnings)
              either (fail . ((file ++ ": ") ++)) (const $ pure ()) (value :: Either String Value)
      _ -> pure ()

-- Validate native types before lookupString can turn malformed optional
-- fields into missing values. Only dates and importance accept YAML numbers.
data Shape = Prose | Switch | Date | Importance

schema :: [(Key.Key, Shape)]
schema = [(k,Prose) | k <- ["title","author","description","thumbnail","thumbnail-text","thumbnail-css",
                           "status","confidence","css-extension","previous","next"]] ++
         [(k,Switch) | k <- ["index","error404","backlink","placeholder"]] ++
         [("created",Date),("modified",Date),("importance",Importance)]

checkFields :: Object -> Either String ()
checkFields = mapM_ check . KM.toList
  where
    check (key,value) = case lookup key schema of
      Nothing -> Left ("unknown page field " ++ show key ++ suggestion key)
      Just shape -> case (shape,value) of
        (Switch,_) -> Right () -- checked by parsePageFlags, including quoted legacy values
        (Importance,Null) -> Right () -- historically treated as absent
        (_,String t) -> when (key `elem` ["title","created","status"] && T.null (T.strip t)) $
          Left ("empty page field " ++ show key)
        (Date,Number n) | n >= 1000 && n <= 9999 && whole n -> Right ()
        (Importance,Number n) | n >= 0 && n <= 10 && whole n -> Right ()
        _ -> Left ("invalid value for page field " ++ show key ++ ": " ++ show value)
    whole n = fromInteger (round n) == n
    suggestion key
      | T.length (Key.toText key) > 32 = ""
      | otherwise = case minimum [(levenshteinDistance defaultEditCosts (Key.toString key) (Key.toString k),k)
                                 | (k,_) <- schema] of
          (n,k) | n <= 2 -> ", did you mean " ++ show k ++ "?"
          _ -> ""
