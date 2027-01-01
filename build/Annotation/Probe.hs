-- A clean, empty result can be cached. A broken tool cannot establish
-- that the file lacks metadata. Keep the distinction through fallbacks.
module Annotation.Probe (asScraper, combine, fromScraper, runProbe, AnnotationOutcome(..), ProbeError(Malformed, ServiceUnavailable), ProbeResult(..)) where

import Control.Exception (try, IOException)
import qualified Data.ByteString.Lazy as BL (ByteString)
import qualified Data.Text as T (Text)
import System.Exit (ExitCode(ExitSuccess))

import Boundary (runShell)
import LinkMetadataTypes (Failure(..), MetadataItem)
import Path (Path)

data ProbeError = CommandFailed FilePath ExitCode | CouldNotRun FilePath
                | Malformed FilePath | ServiceUnavailable deriving (Eq, Show)
data ProbeResult a = Found a | NoMetadata | ProbeFailed ProbeError deriving (Eq, Show)

-- A skipped link never creates a GTX row. A recorded negative has an owner
-- and may be promoted by changeTag just like a successful annotation.
data AnnotationOutcome = Skipped | RetryLater | NegativeRecorded Path | Available Path MetadataItem
  deriving (Eq, Show)

runProbe :: FilePath -> [T.Text] -> IO (ProbeResult BL.ByteString)
runProbe tool args = do
  result <- try (runShell tool args) :: IO (Either IOException (ExitCode, BL.ByteString, BL.ByteString))
  pure $ case result of
    Left _ -> ProbeFailed (CouldNotRun tool)
    Right (ExitSuccess,_,out) -> Found out
    Right (status,_,_) -> ProbeFailed (CommandFailed tool status)

-- Usable fields win even if another source failed. If nothing survived
-- filtering, one failed source is enough to leave the result retryable.
combine :: [ProbeResult a] -> Maybe b -> ProbeResult b
combine _ (Just value) = Found value
combine results Nothing = case [e | ProbeFailed e <- results] of
  e:_ -> ProbeFailed e
  [] -> NoMetadata

fromScraper :: Either Failure a -> ProbeResult a
fromScraper (Right value) = Found value
fromScraper (Left Temporary) = ProbeFailed ServiceUnavailable
fromScraper (Left Permanent) = NoMetadata

asScraper :: ProbeResult a -> Either Failure a
asScraper (Found value) = Right value
asScraper (ProbeFailed _) = Left Temporary
asScraper NoMetadata = Left Permanent
