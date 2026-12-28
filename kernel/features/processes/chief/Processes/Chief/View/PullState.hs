-- | Where a PR stands, in the words chief reads.
module Processes.Chief.View.PullState (pullStateText, whyText) where

import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Chief.Logic.Pull (
    Approval (..),
    Block (..),
    Hold (..),
    PullState (..),
    WhyNoApprover (..),
    lastTouched,
 )
import Shared.Stored.StepArtifact (shortSha)
import Shared.Stored.Words (timeText)

-- | The state's name, and what it leaves out.
pullStateText :: PullState -> Text
pullStateText state = stateName state <> foldMap (": " <>) (stateDetail state)

stateName :: PullState -> Text
stateName = \case
    Merged _ -> "merged"
    Closed -> "closed"
    OtherBase _ -> "other_base"
    Draft -> "draft"
    Conflicting -> "conflicting"
    Red _ -> "red"
    ChangesRequested _ -> "changes_requested"
    Commented _ -> "commented"
    ChecksRunning -> "checks_running"
    CheckMissing _ -> "check_missing"
    Ready -> "ready"
    Blocked _ -> "blocked"
    Held _ -> "held"
    Approved {} -> "approved"

stateDetail :: PullState -> Maybe Text
stateDetail = \case
    Red checks -> Just (listed checks)
    CheckMissing checks -> Just (listed checks)
    ChangesRequested wrote -> Just (timeText wrote)
    Commented wrote -> Just (timeText wrote)
    Blocked block -> Just (blockText block)
    Held hold -> Just (holdText hold)
    Approved approval words' ->
        Just (shortSha approval.commit <> foldMap wordsNote (NonEmpty.nonEmpty words'))
    Merged _ -> Nothing
    Closed -> Nothing
    OtherBase _ -> Nothing
    Draft -> Nothing
    Conflicting -> Nothing
    ChecksRunning -> Nothing
    Ready -> Nothing
  where
    -- Sorted: GitHub promises no order.
    listed :: NonEmpty Text -> Text
    listed = Text.intercalate ", " . sort . NonEmpty.toList
    wordsNote words' = ", with words, last at " <> timeText (maximum (fmap lastTouched words'))

blockText :: Block -> Text
blockText = \case
    BehindMain -> "behind main"
    ByRule -> "a rule of the repository"

holdText :: Hold -> Text
holdText = \case
    SomeoneAtWork -> "someone is at work"
    RunUnreadable -> "a run cannot be read"
    SessionUnreadable -> "a session cannot be read"

whyText :: WhyNoApprover -> Text
whyText = \case
    NotNamed -> "not named"
    NotOneLogin -> "not one login"
    IsTheAgent -> "is the agents' own account"
