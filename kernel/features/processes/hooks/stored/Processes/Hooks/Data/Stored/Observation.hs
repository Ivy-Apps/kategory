{- | What a run's log records only to tell what happened and where the time
went: the VISION law "a run is observable". An observation changes nothing
the run knows ("Run.Fold" takes each as a no-op, in any run state, a
stopped run too) and nothing the next action is.

The pattern, for a new observation:

* a case here, its data in nominal types and closed SUMs, never a bare
  string for a kind;
* its own wire type in 'observationType', version 1, and its payload in
  "Processes.Hooks.Data.Stored.Codec"
  ('Processes.Hooks.Data.Stored.Codec.observationData', and its decoder in
  'Processes.Hooks.Data.Stored.Codec.observationReaders');
* a generator in @run/testlib/Run/Testlib/ObservationGen.hs@ and a payload golden
  @golden/payload/<type>.json@ with one line per case of its unions;
* its frozen fixture @golden/events/<type>/v1.json@, one payload, and its
  lines in @golden/event-cases.tsv@, one per shape, which
  "Run.SnapshotSpec" asks for.

Old logs hold none, so replay is unchanged; an old binary reads one as
@Unknown@. @state sql@ queries them in @events@; @state show@ lists them.
-}
module Processes.Hooks.Data.Stored.Observation (
    Observation (..),
    observationType,
    observationLine,
    ErrorKind (..),
    errorKindText,
    SessionEndReason (..),
    sessionEndReasonText,
    WatchdogWait (start, end, attempts, status),
    watchdogWait,
    Attempts (attemptCount),
    parseAttempts,
    WakeDecision (..),
    WakeReason (..),
    wakeReasonText,
    SleepReason (..),
    sleepReasonText,
    decisionText,
    decisionReasonText,
    Quiet (..),
    quietText,
    InputRepair (..),
    FlagName (..),
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Decision (Decision, decisionLine)
import Facts.Review.Data.Stored.Finding (FindingId, findingIdText)
import Facts.Review.Data.Stored.Repair (Repair, repairCase, repairCaseText)
import Numeric.Natural (Natural)
import Processes.Handbacks.Data.Stored.Refusal (
    Refusal,
    refusalCase,
    refusalCaseText,
 )
import Processes.Handover.Data.Stored.SelfResume (Tokens (..))
import Processes.Hooks.Data.Stored.Denial (Denial (..), denierText)
import Shared.Stored.HttpStatus (HttpStatus (statusCode))
import Shared.Stored.Id (AgentId (..), Key (..), SpanId (..))
import Shared.Stored.Text (oneLineText, plainLine)
import Shared.Stored.Words (timeText, tshow)

data Observation
    = {- | An agent's request failed for good, of this kind, with the
      harness's error text: no hand-back follows.
      -}
      AgentErrored Key ErrorKind Text
    | {- | A harness session bound to the run ended, and why, with the most
      context one of its main agent's requests sent ('Nothing' when the
      harness did not report it).
      -}
      SessionEnded SessionEndReason (Maybe Natural)
    | -- | The harness's watchdog retried a failing request until it went through.
      WatchdogWaited WatchdogWait
    | {- | A sleeper armed to check the run once its lead's turn ended: the
      check wakes the lead when the run stayed quiet past this long.
      -}
      WakeArmed Quiet
    | -- | A sleeper checked the run, and decided this, the run quiet this long.
      WakeChecked WakeDecision Quiet
    | {- | The lead's context when it ran @state handover@: the input tokens of
      the model call that issued it (OpenTelemetry's
      @gen_ai.usage.input_tokens@).
      -}
      HandoverContext Tokens
    | {- | A successor lead's context at session start: the input tokens of the
      model call that issued @state init --resume@ or @state resume@, before
      the packet landed (OpenTelemetry's @gen_ai.usage.input_tokens@).
      -}
      ResumeContext Tokens
    | {- | The lead loaded the item the resume packet indexed at this seq of
      the run, at this many tokens: the item's index cost, ceil(bytes / 4),
      the same estimate the packet printed. Stored, not derived: @state sql@
      cannot rebuild the index the cost came from. The item's name is not
      stored; it joins on the seq.
      -}
      ItemLoaded Natural Tokens
    | {- | This agent, a worker of this role, handed back what the run refused,
      so it recorded nothing: its span when the hand-back was linked to one,
      why, and the hand-back as sent. The refusal's text is derived
      ('Processes.Handbacks.Logic.Refusal.refusalText'), never stored.
      -}
      HandbackRefused Key AgentRole (Maybe SpanId) Refusal Text
    | {- | A worker of this role handed back this finding, which the run took
      only after this repair: its id names the raise, and so its span.
      -}
      HandbackRepaired AgentRole FindingId Repair
    | -- | A design decision, logged as it was made.
      DecisionMade Decision
    | -- | A tool call was blocked before it ran.
      CallDenied Denial
    | -- | A command read a flag's or a named argument's value in another form than it was typed.
      InputRepaired InputRepair
    deriving stock (Eq, Show)

-- | An observation's event type, as the log and @state sql@'s @events.type@ spell it.
observationType :: Observation -> Text
observationType = \case
    AgentErrored {} -> "agent_error"
    SessionEnded {} -> "session_ended"
    WatchdogWaited _ -> "watchdog_wait"
    WakeArmed _ -> "wake_armed"
    WakeChecked _ _ -> "wake_checked"
    HandoverContext _ -> "handover_context"
    ResumeContext _ -> "resume_context"
    ItemLoaded _ _ -> "item_loaded"
    HandbackRefused {} -> "handback_refused"
    HandbackRepaired {} -> "handback_repaired"
    DecisionMade _ -> "decision"
    CallDenied _ -> "tool_denied"
    InputRepaired _ -> "input_repaired"

-- | An observation as @state show@ lists it: one line.
observationLine :: Observation -> Text
observationLine = \case
    AgentErrored agent kind detail ->
        "agent error "
            <> errorKindText kind
            <> " ("
            <> agentKeyText agent
            <> ")"
            <> case Text.words detail of
                [] -> ""
                said -> ": " <> Text.unwords said
    SessionEnded reason _ -> "session ended: " <> sessionEndReasonText reason
    WatchdogWaited wait ->
        "watchdog wait "
            <> timeText wait.start
            <> " to "
            <> timeText wait.end
            <> ", "
            <> tshow wait.attempts.attemptCount
            <> " attempts, HTTP "
            <> tshow wait.status.statusCode
    WakeArmed after -> "wake armed: wakes the lead past " <> quietText after <> " quiet"
    WakeChecked decision quiet ->
        "wake checked: "
            <> decisionText decision
            <> " ("
            <> decisionReasonText decision
            <> "), quiet "
            <> quietText quiet
    HandoverContext tokens -> "context at handover: " <> tshow tokens.tokenCount <> " tokens"
    ResumeContext tokens -> "context at resume: " <> tshow tokens.tokenCount <> " tokens"
    ItemLoaded item tokens ->
        "loaded the item at seq "
            <> tshow item
            <> ", ~"
            <> tshow tokens.tokenCount
            <> " tokens"
    HandbackRefused agent (AgentRole role) refusedSpan refusal _ ->
        "hand-back refused ("
            <> role
            <> ", "
            <> agentKeyText agent
            <> foldMap ((", span " <>) . tshow . (.spanSeq)) refusedSpan
            <> "): "
            <> refusalCaseText (refusalCase refusal)
    HandbackRepaired (AgentRole role) finding repair ->
        "hand-back repaired ("
            <> role
            <> ", "
            <> findingIdText finding
            <> "): "
            <> repairCaseText (repairCase repair)
    DecisionMade decision -> "decision " <> decisionLine decision
    CallDenied denial ->
        "call denied ("
            <> callerText denial.caller
            <> ") by "
            <> denierText denial.denier
    InputRepaired repair ->
        "input repaired: "
            <> repair.flag.flagNameText
            <> " "
            <> tshow repair.given
            <> " read as "
            <> tshow repair.readAs
  where
    callerText = oneLineText . plainLine . agentKeyText
    agentKeyText = \case
        Main -> "main agent"
        AgentKey agent -> "subagent " <> agent.agentIdText

{- | Why a request failed, in no harness's words: the adapter maps its
harness's error to one, and an error it does not know to 'UnknownError'.
-}
data ErrorKind
    = RateLimited
    | AuthFailed
    | AccountBlocked
    | InvalidRequest
    | ServerError
    | OutputLimit
    | UnknownError
    deriving stock (Eq, Show, Enum, Bounded)

-- | As the log spells it, OpenTelemetry's @error.type@.
errorKindText :: ErrorKind -> Text
errorKindText = \case
    RateLimited -> "rate_limited"
    AuthFailed -> "auth_failed"
    AccountBlocked -> "account_blocked"
    InvalidRequest -> "invalid_request"
    ServerError -> "server_error"
    OutputLimit -> "output_limit"
    UnknownError -> "unknown"

{- | Why a session ended: the user cleared it, resumed another, logged out or
exited, or else. The last no harness gives: chief's close of a run whose session
was gone.
-}
data SessionEndReason
    = EndedByClear
    | EndedByResume
    | EndedByLogout
    | EndedByExit
    | EndedOtherwise
    | EndedByChiefsClose
    deriving stock (Eq, Show, Enum, Bounded)

-- | As the log spells it.
sessionEndReasonText :: SessionEndReason -> Text
sessionEndReasonText = \case
    EndedByClear -> "cleared"
    EndedByResume -> "resumed"
    EndedByLogout -> "logged_out"
    EndedByExit -> "exited"
    EndedOtherwise -> "other"
    EndedByChiefsClose -> "closed_by_chief"

{- | One wait of the watchdog: from its first failed attempt to the reply
that ended it, how many attempts failed, and the HTTP status the last one
got. Its end is never before its start ('watchdogWait').
-}
data WatchdogWait = WatchdogWait
    { start :: UTCTime
    , end :: UTCTime
    , attempts :: Attempts
    , status :: HttpStatus
    }
    deriving stock (Eq, Show)

-- | A wait, unless it ends before it starts.
watchdogWait ::
    UTCTime -> UTCTime -> Attempts -> HttpStatus -> Maybe WatchdogWait
watchdogWait from to tries got
    | to < from = Nothing
    | otherwise = Just (WatchdogWait from to tries got)

-- | How many attempts failed: at least one.
newtype Attempts = Attempts {attemptCount :: Natural}
    deriving stock (Eq, Show)

parseAttempts :: Natural -> Maybe Attempts
parseAttempts n = if n == 0 then Nothing else Just (Attempts n)

{- | What a wake check decided: wake the lead, or let it sleep, and why
("Run.Wake").
-}
data WakeDecision = Woke WakeReason | Slept SleepReason
    deriving stock (Eq, Show)

-- | Why the lead wakes.
data WakeReason
    = -- | The run logged no event past the threshold.
      Silent
    | -- | A usage limit stopped the lead's last turn, and the run logged nothing since.
      UsageLimit
    deriving stock (Eq, Show, Enum, Bounded)

-- | As the log spells it.
wakeReasonText :: WakeReason -> Text
wakeReasonText = \case
    Silent -> "silent"
    UsageLimit -> "usage_limit"

-- | Why the lead sleeps on.
data SleepReason
    = -- | The run stopped or finished: nothing is left to wake for.
      RunEnded
    | -- | A question waits on its answer from above: the user's, or the parent run's.
      AwaitingUser
    | -- | The run logged an event, or the lead woke, within the threshold.
      Recent
    deriving stock (Eq, Show, Enum, Bounded)

-- | As the log spells it.
sleepReasonText :: SleepReason -> Text
sleepReasonText = \case
    RunEnded -> "run_ended"
    AwaitingUser -> "awaiting_user"
    Recent -> "recent"

-- | As the log spells a decision.
decisionText :: WakeDecision -> Text
decisionText = \case
    Woke _ -> "woke"
    Slept _ -> "slept"

-- | As the log spells a decision's reason.
decisionReasonText :: WakeDecision -> Text
decisionReasonText = \case
    Woke reason -> wakeReasonText reason
    Slept reason -> sleepReasonText reason

-- | How long a run logs no event, in whole seconds.
newtype Quiet = Quiet {quietSeconds :: Natural}
    deriving stock (Eq, Show)

-- | A quiet in whole minutes, as a line shows it: @31m@.
quietText :: Quiet -> Text
quietText quiet = tshow (quiet.quietSeconds `div` 60) <> "m"

{- | The value of a flag or a named argument in the two forms: as it was typed,
and as the command read it.
-}
data InputRepair = InputRepair
    { flag :: FlagName
    , given :: Text
    , readAs :: Text
    }
    deriving stock (Eq, Show)

{- | A flag as it is typed, its dashes too: @--tasks@. A named argument counts
too, in its brackets: @\<brief\>@.
-}
newtype FlagName = FlagName {flagNameText :: Text}
    deriving stock (Eq, Show)
