-- The wire format has no retry fields. Keep the original first-seen day
-- intact for old readers. A cache entry applies only to that pending row.
module LinkArchive.Schedule (additionItem, classifyFailure, finish, persist, restore, schedule, Addition(..), Attempt(Captured, Postponed, Retryable), Retry,
                             RetryReason(NoOutput)) where

import Data.Time.Calendar (addDays, Day(..))
import Numeric.Natural (Natural)

import LinkArchive.Ref (ArchiveRef)
import LinkMetadataTypes (ArchiveMetadataItem)

data Addition = Discovered Day | Imported ArchiveRef
data RetryReason = Network | RateOrServer | NoOutput | RejectedSnapshot | ToolError Int
  deriving (Eq, Show)
data TerminalReason = BadPDF | Dead deriving (Eq, Show)
data Attempt = Captured ArchiveRef | Retryable RetryReason | Rejected TerminalReason | Postponed deriving (Eq, Show)
data Round = FirstRetry | LastRetry deriving (Eq, Read, Show)
data Retry = Retry Day Day Round deriving (Eq, Read, Show)
data ArchiveState = Pending Day | RecheckNow | RetryAfter Retry | Archived ArchiveRef | GaveUp
  deriving (Eq, Show)

additionItem :: Addition -> ArchiveMetadataItem
additionItem (Discovered day) = Left (toModifiedJulianDay day)
additionItem (Imported path) = Right (Just path)

-- linkArchive.py has already tried its live and Wayback fallbacks.
classifyFailure :: Int -> Attempt
classifyFailure 1 = Retryable Network
classifyFailure 2 = Rejected Dead
classifyFailure 3 = Retryable Network
classifyFailure 4 = Rejected BadPDF
classifyFailure 5 = Retryable RejectedSnapshot
classifyFailure 6 = Retryable NoOutput
classifyFailure 7 = Retryable RateOrServer
classifyFailure 8 = Postponed -- never attempted, so it must not use up a retry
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

-- Only a due entry can start a job. Keep the attempt date separate from
-- the original discovery date and from the scheduling priority.
data Job = Job Day Day (Maybe Round)

schedule :: Natural -> Day -> ArchiveState -> Maybe (Day, Job)
schedule delay today (Pending day)
  | addDays (toInteger delay) day <= today = Just (day, Job today day Nothing)
schedule _ today RecheckNow = Just (zero, Job today zero Nothing)
  where zero = ModifiedJulianDay 0
schedule _ today (RetryAfter (Retry day next roundNo))
  | next <= today = Just (next, Job today day (Just roundNo))
schedule _ _ _ = Nothing

finish :: Job -> Attempt -> ArchiveState
finish _ (Captured file) = Archived file
finish _ (Rejected _) = GaveUp
finish (Job today day (Just roundNo)) Postponed = RetryAfter (Retry day today roundNo)
finish (Job _ (ModifiedJulianDay 0) Nothing) Postponed = RecheckNow
finish (Job _ day Nothing) Postponed = Pending day
finish (Job today day Nothing) (Retryable _) = RetryAfter (Retry day (addDays 1 today) FirstRetry)
finish (Job today day (Just FirstRetry)) (Retryable _) = RetryAfter (Retry day (addDays 7 today) LastRetry)
finish (Job _ _ (Just LastRetry)) (Retryable _) = GaveUp
