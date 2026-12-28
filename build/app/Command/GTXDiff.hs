{-# LANGUAGE OverloadedStrings #-}
module Command.GTXDiff (main) where

import Control.Monad (unless, when)
import qualified Data.ByteString.Lazy.Char8 as BL (putStrLn)
import qualified Data.Map.Strict as M (fromList, lookup, member, notMember, null)
import qualified Data.Set as S (fromList, notMember, null)
import qualified Data.Text as T (splitOn, Text)
import System.Console.GetOpt (getOpt, usageInfo, ArgDescr(NoArg, ReqArg), ArgOrder(Permute), OptDescr(..))
import System.Directory (doesDirectoryExist)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, takeFileName)

import Data.Aeson (encode, object, Value, (.=))

import Boundary (fileT)
import GTXRecords (location, readDirectory, readFiles, review, usageError, Record(key, raw), Snapshot(ending, filename, finalLF, records))

data Option = Help | URL T.Text | Field T.Text deriving Eq

options :: [OptDescr Option]
options = [Option "h" ["help"] (NoArg Help) "show usage",
           Option "" ["url"] (ReqArg (URL . fileT) "URL") "allow changes only to these keys (repeatable)",
           Option "" ["field"] (ReqArg (Field . fileT) "NAME") "allow edits only to these fields (repeatable)"]

fields :: [T.Text]
fields = ["title", "author", "date", "created", "kv", "tags", "abstract"]

-- Preserve literal spelling, repeated tags, and even an empty abstract line.
changedFields :: Record -> Record -> [T.Text]
changedFields a b =
    let split = drop 1 . T.splitOn "\n" . raw
        x = split a
        y = split b
    in [name | (name, u, v) <- zip3 (take 6 fields) x y, u /= v] ++
       ["abstract" | drop 6 x /= drop 6 y]

compareFile :: [Option] -> Snapshot -> Snapshot -> (Value, Bool)
compareFile flags before after =
    let byKey s = M.fromList [(key r, r) | r <- records s]
        old = byKey before
        new = byKey after
        allowed = S.fromList [u | URL u <- flags]
        permitted = S.fromList [f | Field f <- flags]
        -- Compare the order of common keys only. An insertion at the top
        -- should not count as moving every following record.
        common s other = [key r | r <- records s, M.member (key r) other]
        reordered = common before new /= common after old
        both = not (M.null old || M.null new)
        eof = both && finalLF before /= finalLF after
        converted = both && ending before /= ending after
        entry kind r a b names =
            let url = fst (key r)
                outside = (not (S.null allowed) && S.notMember url allowed) ||
                          (not (S.null permitted) && (null names || any (`S.notMember` permitted) names))
            in (object ["change" .= (kind :: T.Text), "url" .= url, "fields" .= names,
                        "before" .= fmap location a, "after" .= fmap location b, "unexpected" .= outside], outside)
        removed = [entry "deleted" r (Just r) Nothing [] | r <- records before, M.notMember (key r) new]
        added = [entry "added" r Nothing (Just r) [] | r <- records after, M.notMember (key r) old]
        edited = [entry "modified" r (Just prev) (Just r) (changedFields prev r)
                 | r <- records after, Just prev <- [M.lookup (key r) old], raw prev /= raw r]
        changes = removed ++ added ++ edited
        unexpected = any snd changes || (not (null flags) && (reordered || eof || converted))
    in (object ["before" .= filename before, "after" .= filename after, "reordered" .= reordered,
                "final_lf_changed" .= eof, "line_ending_changed" .= converted,
                "changes" .= map fst changes, "unexpected" .= unexpected], unexpected)

main :: IO ()
main = review $ do
    (flags, args, errors) <- getOpt Permute options <$> getArgs
    let usage = usageInfo "Usage: gtx-diff [OPTIONS] BEFORE AFTER  (two GTX files or two metadata directories)" options
        single path = readFiles (takeDirectory path) [takeFileName path]
    if Help `elem` flags then putStr usage else case args of
      [a,b] | null errors -> do
        unless (all (`elem` fields) [f | Field f <- flags]) $ usageError ("Unknown field. Choose from " ++ show fields)
        da <- doesDirectoryExist a
        db <- doesDirectoryExist b
        unless (da == db) $ usageError usage
        let snapshots = if da then readDirectory else single
        before <- snapshots a
        after <- snapshots b
        let results = zipWith (compareFile flags) before after
            unexpected = any snd results
        BL.putStrLn $ encode $ object ["files" .= map fst results, "unexpected" .= unexpected]
        when unexpected exitFailure
      _ -> usageError (concat errors ++ usage)
