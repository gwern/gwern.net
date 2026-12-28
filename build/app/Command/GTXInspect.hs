{-# LANGUAGE OverloadedStrings #-}
module Command.GTXInspect (main) where

import Control.Monad (unless)
import qualified Data.ByteString.Lazy.Char8 as BL (putStrLn)
import qualified Data.Map.Strict as M (findWithDefault, fromListWith, member)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as S (fromList, member)
import qualified Data.Text as T (length)
import System.Console.GetOpt (getOpt, usageInfo, ArgDescr(NoArg, ReqArg), ArgOrder(Permute), OptDescr(..))
import System.Environment (getArgs)
import System.Exit (exitFailure)

import Data.Aeson (encode, object, Value, (.=))

import Boundary (fileT)
import GTXRecords (location, readDirectory, review, usageError, Record(item, key), Snapshot(records))

data Option = Help | Full | Directory FilePath deriving Eq

options :: [OptDescr Option]
options = [Option "h" ["help"] (NoArg Help) "show usage",
           Option "" ["full"] (NoArg Full) "include complete abstracts",
           Option "" ["metadata"] (ReqArg Directory "DIR") "GTX directory (default metadata)"]

describe :: Bool -> Record -> Value
describe full r =
    let (title, author, date, created, kv, tags, abstract) = item r
    in object $ ["location" .= location r, "title" .= title, "author" .= author,
                 "date" .= date, "created" .= created, "kv" .= kv, "tags" .= tags,
                 "abstract_chars" .= T.length abstract] ++ ["abstract" .= abstract | full]

main :: IO ()
main = review $ do
    (flags, args, errors) <- getOpt Permute options <$> getArgs
    let usage = usageInfo "Usage: gtx-inspect [OPTIONS] URL ...  (one JSON object per exact key)" options
        dirs = [dir | Directory dir <- flags]
        urls = map fileT args
        wanted = S.fromList urls
    if Help `elem` flags then putStr usage else do
      unless (null errors && length dirs <= 1 && not (null urls)) $ usageError (concat errors ++ usage)
      snapshots <- readDirectory (fromMaybe "metadata" (listToMaybe dirs))
      -- Reverse database priority, then prepend each match. Preserve all
      -- occurrences including duplicates within the same source file.
      let hits = M.fromListWith (++) [(u, [r]) | s <- reverse snapshots, r <- records s,
                                      let u = fst (key r), S.member u wanted]
          result u = let matches = map (describe (Full `elem` flags)) (M.findWithDefault [] u hits)
                     in object ["url" .= u, "winner" .= listToMaybe matches, "shadowed" .= drop 1 matches]
      mapM_ (BL.putStrLn . encode . result) urls
      unless (all (`M.member` hits) urls) exitFailure
