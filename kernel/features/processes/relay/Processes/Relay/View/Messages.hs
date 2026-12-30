{- | The relay's words. What a log gets holds no value from outside. What the
user reads holds the prompt it was given, the new tab's label, or @state@'s own
refusal.
-}
module Processes.Relay.View.Messages (
    endingText,
    endingLogText,
    resumeText,
    crashText,
    notTakenText,
    unreadableTicketText,
    outcomeText,
    doubtText,
    reportText,
) where

import Data.Foldable (toList)
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Relay.Data.Derived.Answer (
    Cause (..),
    ErrorCode (..),
    Oddity (..),
    Report (..),
    Silence (..),
 )
import Processes.Relay.Logic.Inside (Doubt (..))
import Processes.Relay.Logic.Launch (Ending (..), WhyNot (..))
import Processes.Relay.Logic.Tab (NotTaken (..), Outcome (..))
import Shared.Stored.StepArtifact (nonBlankText)
import Shared.Stored.Words (tshow)

-- | What the old agent reads, given the prompt that resumes the run.
endingText :: Text -> Ending -> Text
endingText prompt = \case
    Started label ->
        "the next agent started in the new tab \""
            <> nonBlankText label
            <> "\": it ends this session once it has the run"
    AlreadyStarted -> "this handover already has its tab, or is starting: look for the new tab"
    NoAgent why ->
        "no agent was started: " <> whyNotText why <> "\n" <> resumeText prompt
    StateRefused why -> Text.unlines (map nonBlankText (toList why))
    MayHaveStarted ->
        "it is not known whether the next agent started: look for its new tab.\n"
            <> "Only if there is none, end this session and resume by hand with `"
            <> prompt
            <> "`"

-- | The same for the log: without the prompt, the tab's label and the words of @state@.
endingLogText :: Ending -> Text
endingLogText = \case
    Started _ -> "the new tab took the ticket"
    AlreadyStarted -> "an earlier relay has its tab, or is starting"
    NoAgent why -> "no agent was started: " <> whyNotText why
    StateRefused _ -> "state refused the launch"
    MayHaveStarted -> "it is not known whether the new tab took the ticket"

{- | The words @state@ has for a run no relay takes on
(@Processes.Handover.View.Relay@).
-}
resumeText :: Text -> Text
resumeText prompt =
    "end this session and tell the user to resume the run in a fresh one with `"
        <> prompt
        <> "`"

-- | For any exception: its own text could hold a value.
crashText :: Text
crashText = "the relay crashed: look for a new tab before you resume the run by hand"

whyNotText :: WhyNot -> Text
whyNotText = \case
    RunUnfit -> "the run's id fits no file name"
    FolderNotUtf8 -> "this folder's path is not UTF-8"
    NoOldAgent -> "the relay does not run under the agent it should end"
    NotInside -> "this is no tab of a terminal app the relay can open one in"
    InsideUnclear doubt -> "the terminal app gave no clear answer (" <> doubtText doubt <> ")"
    NoWorkspace -> "the terminal app did not say where this tab is"
    LoggedOut -> "the next agent would not be logged in"
    LoginSilent -> "the login check of the next agent did not end in time"
    StateSilent -> "`state relay successor` gave no answer the relay can read"
    NotTrusted -> "the next agent's folder is not trusted"
    TrustSilent -> "the trust check of the next agent's folder did not end in time"
    NoTicket -> "the relay could not write its ticket"
    TabRefused -> "the terminal app opened no tab"
    TabTookNothing -> "the new tab did not start it in time, or could not enter its folder"

-- | Why a tab started no agent, for the log.
notTakenText :: NotTaken -> Text
notTakenText = \case
    NoFolder -> "no agent started: the folder cannot be entered"
    TicketLost -> "no agent started: the ticket was withdrawn"

-- | A tab that found no whole ticket, so it claimed none.
unreadableTicketText :: Text
unreadableTicketText = "no agent started: there is no ticket to read"

-- | How the wait for the old agent's end came out, for the log.
outcomeText :: Outcome -> Text
outcomeText = \case
    OldEnded -> "the old agent ended"
    OldStillRuns -> "the old agent still runs after both signals"
    OldUnreadable -> "the old agent's process cannot be read: it may still run"
    NeverBound -> "the next agent cannot take the run: the old one lives"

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
        , "code=" <> maybe "none" codeText code
        , "kind=" <> kind
        , "size=" <> tshow size
        , "reason=" <> reason
        ]
  where
    (size, (kind, code, reason)) = case report.cause of
        Silent silence -> (0, ("none", Nothing, silenceText silence))
        Odd bytes oddity -> (bytes, oddityWords oddity)

-- | What the answer held, its error's code, and why that is not clear.
oddityWords :: Oddity -> (Text, Maybe ErrorCode, Text)
oddityWords = \case
    NotJson -> ("not_json", Nothing, "wrong_shape")
    NotAnObject -> ("not_an_object", Nothing, "wrong_shape")
    NoResultNoError -> ("no_result_no_error", Nothing, "wrong_shape")
    ResultAndError code -> ("result_and_error", code, "wrong_shape")
    ResultWithOtherId -> ("result", Nothing, "other_id")
    UnreadableResult -> ("result", Nothing, "unreadable_result")
    ErrorWithOtherId code -> ("error", code, "other_id")
    ErrorWithoutCode -> ("error", Nothing, "unreadable_error")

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
