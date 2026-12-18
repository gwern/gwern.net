{-# LANGUAGE OverloadedStrings #-}
-- Read-only views. Parse with GTX and also retain the exact source lines:
-- tupleize deduplicates tags and normalizes abstract line endings.
module GTXRecords (Record(..), Snapshot(..), readFiles, readDirectory, location, review, usageError) where

import Control.DeepSeq (force)
import Control.Exception (ErrorCall, IOException, Handler(..), catches, displayException, evaluate)
import Control.Monad (unless, zipWithM)
import Data.Aeson (Value, object, (.=))
import qualified Data.ByteString as B
import Data.List (mapAccumL)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Exit (ExitCode(..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

import GTX (parseGTX, validateGTXPaths)
import LinkMetadataTypes (MetadataItem)
import Metadata.GTXLock (withGTXReadLock)

data Record = Record { source :: FilePath, number, firstLine, lastLine :: !Int
                     , key :: (T.Text, Int), item :: MetadataItem, raw :: T.Text }
data Snapshot = Snapshot { filename :: FilePath, records :: [Record], finalLF :: Bool }

location :: Record -> Value
location r = object ["source" .= source r, "record" .= number r, "occurrence" .= snd (key r),
                     "start_line" .= firstLine r, "url_line" .= (firstLine r + 1), "end_line" .= lastLine r]

-- Match readLinkMetadata's left-biased map union. Within a file M.fromList
-- selects the last occurrence. Never fall back to the configured wiki root.
readDirectory :: FilePath -> IO [Snapshot]
readDirectory dir = readFiles dir ["me.gtx", "full.gtx", "half.gtx", "auto.gtx"]

readFiles :: FilePath -> [FilePath] -> IO [Snapshot]
readFiles dir names = do
    let paths = map (dir </>) names
    inputs <- withGTXReadLock dir $ mapM B.readFile paths
    zipWithM parse paths inputs

parse :: FilePath -> B.ByteString -> IO Snapshot
parse path bytes = do
    text <- either (usageError . ((path ++ ": ") ++) . show) pure (TE.decodeUtf8' bytes)
    parsed <- evaluate (force (parseGTX text))
    validateGTXPaths path parsed
    -- Split at precisely the same boundaries as parseGTX. One LF belongs to
    -- the separator or EOF. Extra blank lines belong to the abstract.
    let chunks = if T.null text then [] else T.splitOn "\n---\n" (T.drop 4 text)
        total = length parsed
        lf = "\n" `T.isSuffixOf` text
        locate (line, counts) (n, (url, fields), chunk) =
            let body = if n == total && lf then T.dropEnd 1 chunk else chunk
                end = line + 1 + T.count "\n" body
                occurrence = 1 + M.findWithDefault 0 url counts
                r = Record path n line end (url, occurrence) fields body
            in ((end + 1, M.insert url occurrence counts), r)
    unless (length chunks == total) $ usageError (path ++ ": record boundary mismatch")
    pure $ Snapshot path (snd $ mapAccumL locate (1, M.empty) (zip3 [1..] parsed chunks)) lf

usageError :: String -> IO a
usageError msg = hPutStrLn stderr msg >> exitWith (ExitFailure 2)

review :: IO () -> IO ()
review action = action `catches` [Handler io, Handler parseError]
  where
    io :: IOException -> IO ()
    io = usageError . displayException
    parseError :: ErrorCall -> IO ()
    parseError = usageError . displayException
