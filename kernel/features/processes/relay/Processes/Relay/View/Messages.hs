-- | The relay's words. No value from outside is in any of them.
module Processes.Relay.View.Messages (doubtText, reportText) where

import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Relay.Data.Derived.Answer (
    Cause (..),
    ErrorCode (..),
    Kind (..),
    Oddity (..),
    Reason (..),
    Report (..),
    Silence (..),
 )
import Processes.Relay.Logic.Inside (Doubt (..))
import Shared.Stored.Words (tshow)

-- | Why the relay cannot tell if it is in a host's pane, for the log.
doubtText :: Doubt -> Text
doubtText = \case
    NoClearAnswer report -> reportText report
    RefusedWith code -> "refused code=" <> codeText code
    NoProcessFacts -> "no facts about the relay's own process"

-- | An unclear answer as one line of the log, always with the same five keys.
reportText :: Report -> Text
reportText report =
    Text.unwords
        [ "unclear answer"
        , "method=" <> report.method
        , "code=" <> code
        , "kind=" <> kind
        , "size=" <> tshow size
        , "reason=" <> reason
        ]
  where
    (code, kind, size, reason) = case report.cause of
        Silent silence -> ("none", "none", 0, silenceText silence)
        Odd oddity ->
            ( maybe "none" codeText oddity.code
            , kindText oddity.kind
            , oddity.size
            , reasonText oddity.reason
            )

codeText :: ErrorCode -> Text
codeText = \case
    PaneNotFound -> "pane_not_found"
    WorkspaceNotFound -> "workspace_not_found"
    LayoutApplyFailed -> "layout_apply_failed"
    InvalidLayout -> "invalid_layout"
    InvalidRequest -> "invalid_request"
    OtherCode -> "other"

silenceText :: Silence -> Text
silenceText = \case
    NotReached -> "not_reached"
    Broken -> "broken"
    TimedOut -> "timed_out"
    TooLong -> "too_long"

kindText :: Kind -> Text
kindText = \case
    NotJson -> "not_json"
    NotAnObject -> "not_an_object"
    ResultOnly -> "result"
    ErrorOnly -> "error"
    ResultAndError -> "result_and_error"
    NoResultNoError -> "no_result_no_error"

reasonText :: Reason -> Text
reasonText = \case
    WrongShape -> "wrong_shape"
    OtherId -> "other_id"
    UnreadableResult -> "unreadable_result"
    UnreadableError -> "unreadable_error"
