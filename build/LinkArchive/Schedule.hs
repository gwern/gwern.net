-- The wire format has no retry fields. Keep the original first-seen day
-- intact for old readers. A cache entry applies only to that pending row.
module LinkArchive.Schedule
  ( Attempt(..), FailureReason(..), ArchiveState, Retry, Addition(..)
  , classifyFailure, restore, persist, due, finish, additionItem ) where

import Data.Time.Calendar (Day(..), addDays)
import LinkMetadataTypes (ArchiveMetadataItem)
import Config.LinkArchive (archiveDelay)

data Addition = Discovered Day | Imported FilePath
data FailureReason = Network | RateOrServer | NoOutput | RejectedSnapshot | BadPDF | Dead | ToolError Int
  deriving (Eq, Show)
data Attempt = Captured FilePath | Retryable FailureReason | Rejected FailureReason deriving (Eq, Show)
data Round = FirstRetry | LastRetry deriving (Eq, Read, Show)
data Retry = Retry Day Day Round deriving (Eq, Read, Show)
data ArchiveState = Pending Day | RecheckNow | RetryAfter Retry | Archived FilePath | GaveUp
  deriving (Eq, Show)

additionItem :: Addition -> ArchiveMetadataItem
additionItem (Discovered day) = Left (toModifiedJulianDay day)
additionItem (Imported path) = Right (Just path)

-- linkArchive.sh has already tried its live and Wayback fallbacks.
classifyFailure :: Int -> Attempt
classifyFailure 1 = Retryable Network
classifyFailure 2 = Rejected Dead
classifyFailure 3 = Retryable Network
classifyFailure 4 = Rejected BadPDF
classifyFailure 5 = Retryable RejectedSnapshot
classifyFailure 6 = Retryable NoOutput
classifyFailure 7 = Retryable RateOrServer
classifyFailure n = Retryable (ToolError n)

restore :: ArchiveMetadataItem -> Maybe Retry -> ArchiveState
restore (Right Nothing) _ = GaveUp
restore (Right (Just file)) _ = Archived file
restore (Left n) saved
  | Just r@(Retry original _ _) <- saved, original == day = RetryAfter r
  | n == 0 = RecheckNow
  | otherwise = Pending day
  where day = ModifiedJulianDay n

persist :: ArchiveState -> (ArchiveMetadataItem, Maybe Retry)
persist (Pending day) = (additionItem (Discovered day), Nothing)
persist RecheckNow = (Left 0, Nothing)
persist (RetryAfter r@(Retry day _ _)) = (additionItem (Discovered day), Just r)
persist (Archived file) = (additionItem (Imported file), Nothing)
persist GaveUp = (Right Nothing, Nothing)

-- The returned day is the queue priority. A retry competes from its due
-- date, so a broken ancient URL cannot keep taking the oldest slot.
due :: Day -> ArchiveState -> Maybe Day
due today (Pending day) | addDays (toInteger archiveDelay) day <= today = Just day
due _ RecheckNow = Just (ModifiedJulianDay 0)
due today (RetryAfter (Retry _ next _)) | next <= today = Just next
due _ _ = Nothing

finish :: Day -> ArchiveState -> Attempt -> ArchiveState
finish _ old@(Archived _) _ = old
finish _ GaveUp _ = GaveUp
finish _ _ (Captured file) = Archived file
finish _ _ (Rejected _) = GaveUp
finish today (Pending day) (Retryable _) = RetryAfter (Retry day (addDays 1 today) FirstRetry)
finish today RecheckNow result = finish today (Pending (ModifiedJulianDay 0)) result
finish today (RetryAfter (Retry day _ FirstRetry)) (Retryable _) = RetryAfter (Retry day (addDays 7 today) LastRetry)
finish _ (RetryAfter (Retry _ _ LastRetry)) (Retryable _) = GaveUp
