-- | Where a PR stands, in the words chief reads.
module State.Cli.Render.Snapshot (stateName, stateDetail, whyText) where

import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import State.Protocol.Pull (
    Approval (..),
    Block (..),
    Hold (..),
    PullState (..),
    WhyNoApprover (..),
    lastTouched,
 )
import State.Show (timeText)
import State.Step.Artifact (shortSha)

-- | The state's name.
stateName :: PullState -> Text
stateName = \case
    Merged _ -> "merged"
    Closed -> "closed"
    OtherBase -> "other_base"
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

-- | What the state's name leaves out.
stateDetail :: PullState -> Maybe Text
stateDetail = \case
    Red checks -> Just (listed checks)
    CheckMissing checks -> Just (listed checks)
    ChangesRequested wrote -> Just (timeText wrote)
    Commented wrote -> Just (timeText wrote)
    Blocked block -> Just (blockText block)
    Held hold -> Just (holdText hold)
    -- A new approval may let a changed head merge, and new words may object: each must change the line.
    Approved approval words' ->
        Just (shortSha approval.commit <> foldMap wordsNote (NonEmpty.nonEmpty words'))
    Merged _ -> Nothing
    Closed -> Nothing
    OtherBase -> Nothing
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
