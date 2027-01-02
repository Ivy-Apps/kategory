{- | A run's lifecycle as one total table: what each event does to where
the run stands ('effectOf'), and which standing it leaves ('transition').
A new standing is a few rows here, and a new event one row.

A stop freezes the run and a @reopened@ thaws it: neither changes anything
else the run knows, but a reopen leaves an await whose spans all ended
while the run was stopped.
Nothing leaves 'RunFinished'.
-}
module Run.Lifecycle (
    Standing (..),
    StatusCase (..),
    statusName,
    Effect (..),
    Barred (..),
    effectOf,
    transition,
) where

import Data.Text (Text)
import Engine.Run.Stored.Child (Stop, StopCause)
import Engine.Run.Stored.Event (EngineEvent (..))
import Facts.Feedback.Api (FeedbackEvent (..))
import Facts.Gaps.Api (GapEvent (..))
import Facts.Notes.Api (NoteEvent (..))
import Facts.Planning.Api (PlanningEvent (..))
import Facts.Questions.Api (QuestionEvent (..))
import Facts.Requirements.Api (RequirementEvent (..))
import Facts.Review.Api (ReviewEvent (..))
import Facts.Workgraph.Api (WorkgraphEvent (..))
import Run.Event (Event (..))

-- | Where a run stands: it goes on, it stopped, or it left its flow.
data Standing = RunActive | RunStopped (Stop StopCause) | RunFinished
    deriving stock (Eq, Show)

-- | A 'Standing''s case alone, with the stop dropped.
data StatusCase = ActiveCase | StoppedCase | FinishedCase
    deriving stock (Eq, Show, Enum, Bounded)

-- | As the store's @run_states.status@ and the review report spell it.
statusName :: StatusCase -> Text
statusName = \case
    ActiveCase -> "active"
    StoppedCase -> "stopped"
    FinishedCase -> "finished"

-- | What an event does to the run's standing.
data Effect
    = -- | Logged in any standing: the run's own rules decide the rest.
      Logs
    | -- | Work: only a live run takes it.
      Works
    | Stops (Stop StopCause)
    | -- | Takes a stopped run back to live.
      Reopens
    deriving stock (Eq, Show)

-- | An event the run's standing takes no more.
data Barred
    = -- | Nothing but a logged fact or a @reopened@ after a stop.
      AfterStop (Stop StopCause)
    | -- | A @reopened@ of a run that did not stop.
      NotStopped
    | -- | Nothing but a logged fact after the run left its flow.
      AfterFinish
    deriving stock (Eq, Show)

{- | One row per event, no @_@: a new event gets its row before it builds.
'Logs' holds what may land after a stop or the end: a refusal, feedback,
what the harness saw, a self-resume's step, a gap and its moves, a need's
status, a void, an answer coming down, a note, an artifact, a fact and a
message of the user's. What the
harness hooks record on their own is 'Logs' too, as they fire in any
standing: a session's start and its restart, a span's start and end, an
agent ended with no hand-back.
-}
effectOf :: Event -> Effect
effectOf = \case
    OfEngine (Refused _) -> Logs
    OfFeedback (FedBack _ _) -> Logs
    Observed _ -> Logs
    SelfResumed _ -> Logs
    HandedOut _ -> Logs
    OfEngine (Titled _) -> Logs
    OfGap (Gapped _) -> Logs
    OfGap (GapMoved _ _) -> Logs
    OfGap (GapSourced _ _) -> Logs
    OfGap (GapSame _ _) -> Logs
    OfQuestion (UserNeededDone _ _) -> Logs
    OfEngine (Voided _ _) -> Logs
    OfQuestion Answered {} -> Logs
    OfNote Noted {} -> Logs
    OfNote ArtifactLogged {} -> Logs
    OfNote (Retiered _ _) -> Logs
    OfNote (UserMessage _) -> Logs
    OfNote (FactLogged _) -> Logs
    OfEngine (SessionStarted _) -> Logs
    OfEngine Restarted -> Logs
    OfEngine (SpanStarted _) -> Logs
    OfEngine SpanEnded {} -> Logs
    OfEngine SpanBound {} -> Logs
    OfEngine (AgentEnded _) -> Logs
    OfEngine (Stopped stop) -> Stops stop
    OfEngine (Reopened _) -> Reopens
    OfEngine (Started _) -> Works
    OfEngine (Extended _) -> Works
    Took _ _ -> Works
    OfEngine (Overridden _ _) -> Works
    OfQuestion (Asked _ _) -> Works
    OfQuestion (RetaggedSecurity _) -> Works
    OfQuestion (RuledOn _ _) -> Works
    OfQuestion (Forwarded _ _) -> Works
    OfQuestion (QuestionParked _ _) -> Works
    OfWorkgraph (Spawning _) -> Works
    OfWorkgraph (Spawned _) -> Works
    OfWorkgraph (Resumed _ _) -> Works
    OfWorkgraph (Gone _ _) -> Works
    OfWorkgraph HandedBack {} -> Works
    OfWorkgraph (TaskMoved _ _) -> Works
    OfWorkgraph (Held _ _) -> Works
    OfWorkgraph (ActedOn _ _) -> Works
    OfWorkgraph (TaskAdded _ _) -> Works
    OfWorkgraph (TaskChanged _ _) -> Works
    OfWorkgraph (TaskDropped _) -> Works
    OfEngine (WorkerHandedBack _ _) -> Works
    OfEngine (WorktreeMoved _ _) -> Works
    HandedOver _ -> Works
    OfWorkgraph (EpicMoved _ _) -> Works
    OfWorkgraph (TaskHead _ _) -> Works
    OfWorkgraph TaskBaseChanged {} -> Works
    OfNote (Instructed _ _) -> Works
    OfEngine (Launched _) -> Works
    OfQuestion (UserNeeded _) -> Works
    OfNote StopgapSet {} -> Works
    OfNote (StopgapUnset _ _) -> Works
    OfPlanning (PlanChanged _) -> Works
    OfWorkgraph (SliceAdded _) -> Works
    OfWorkgraph (SliceChanged _) -> Works
    OfWorkgraph (SliceDropped _) -> Works
    OfWorkgraph (SliceMoved _ _) -> Works
    OfRequirement (RequirementAdded _ _) -> Works
    OfRequirement (RequirementChanged _ _) -> Works
    OfRequirement (RequirementDropped _) -> Works
    OfReview (ReviewerPlanted _) -> Works
    OfReview (ReviewerDropped _) -> Works
    OfReview (ReviewerMoved _ _) -> Works
    OfReview (ReviewGathered _ _) -> Works
    OfReview (CausesListed _) -> Works
    OfReview (CauseOwned _ _) -> Works
    OfReview (ShardPlanned _) -> Works
    OfReview (ShardDropped _) -> Works
    OfReview (FileDeferred _ _) -> Works
    OfReview FileReviewed {} -> Works
    OfReview FindingRaised {} -> Works
    OfReview (FindingTriaged _ _) -> Works
    OfReview (FindingVerified _ _) -> Works
    OfReview (VerifierPlanted _ _) -> Works
    OfReview (VerifiersPastCap _) -> Works
    OfReview (ConcernDropped _ _) -> Works
    OfReview RequirementJudged {} -> Works
    -- Only a live run is chief's.
    Chief _ -> Works
    Roadmap _ -> Works

-- | The standing an effect leaves, or why the run takes it no more.
transition :: Effect -> Standing -> Either Barred Standing
transition effect standing = case (effect, standing) of
    (Logs, RunActive) -> Right standing
    (Logs, RunStopped _) -> Right standing
    (Logs, RunFinished) -> Right standing
    (Works, RunActive) -> Right RunActive
    (Works, RunStopped stop) -> Left (AfterStop stop)
    (Works, RunFinished) -> Left AfterFinish
    (Stops stop, RunActive) -> Right (RunStopped stop)
    (Stops _, RunStopped stop) -> Left (AfterStop stop)
    (Stops _, RunFinished) -> Left AfterFinish
    (Reopens, RunActive) -> Left NotStopped
    (Reopens, RunStopped _) -> Right RunActive
    (Reopens, RunFinished) -> Left AfterFinish
