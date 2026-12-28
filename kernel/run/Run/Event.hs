{- | One line of a run's log: what happened, and the envelope that names and
places it. A step's outcome is an 'AnyOutcome' of its layer, named by the
step it ends ("Run.Catalog"), so a log is read off the flow's graph. A question is an
'Asking' and the events on its id that close it. The 10x's fan-out logs its
children ('Spawned', 'HandedBack'), the agents it sends ('Spawning',
'Resumed', 'Gone', 'Restarted') and its tasks ('TaskAdded', 'TaskMoved', 'Held',
'ActedOn') as stay events. A lead logs each subagent it spawns as a span
('SpanStarted', 'SpanEnded'), and hands back after those at work; a child
run, the agent leading it that ended with no hand-back ('AgentEnded'). A line
logged in error is 'Voided', never edited out: replay drops both lines.
-}
module Run.Event (
    Envelope (..),
    Source (..),
    EventId (..),
    eventId,
    RunId,
    AgentId (..),
    parseRunId,
    runIdText,
    SessionId (..),
    parseSessionId,
    newSessionId,
    sessionText,
    Digest (..),
    Event (..),
    eventType,
    HandoverReason (..),
    AgentGone (..),
    Harness (..),
    parseHarness,
    Model (..),
    namedModel,
    Provider (..),
    SpanId (..),
    SpanStart (..),
    SpanOrigin (..),
    Checkout (..),
    SpanEnding (..),
    Told (..),
    toldWord,
    TokenWord (..),
    Usage (..),
    Response (..),
    ModelId (..),
    parseModelId,
    noTokens,
    unreported,
    FlowName (..),
    LedFlow (..),
    Principal (..),
    Parent (..),
    Link (..),
    Op (..),
    AgentRole (..),
    roleText,
    Stop (..),
    StopCause (..),
    StopReason (..),
    AnyOutcome,
    stepTook,
    tookIn,
    tookEvent,
    DraftPr (..),
    Commit (..),
    Picks (..),
    Judgement (..),
    Sha (..),
    Url (..),
    Branch (..),
    Label (..),
    VerdictKey (..),
    Check (..),
    StateName (..),
    TaskId (..),
    TaskRef (..),
    Task (..),
    Base (..),
    EpicName,
    EpicMove (..),
    NonBlank,
    Shape (..),
    ReviewTarget (..),
    RunFlow (..),
    runFlowName,
    PlanCall (..),
    Repo (..),
    Topic (..),
    Tasks,
    BreakdownTasks (..),
    BreakdownError (..),
    breakdown,
    taskList,
    tasksInOrder,
    builtOn,
    Child (..),
    launches,
    ChildTask (..),
    Said (..),
    Waiting (..),
    SliceId,
    Verbatim,
    parseVerbatim,
    verbatimText,
    labelsOf,
    isObservation,
    artifactsOf,
    instructionsOf,
    goalsOf,
    answerTexts,
    spansOf,
    lastEnd,
    endsOf,
    isSpawn,
    placeOf,
) where

import Data.Foldable (toList)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time (UTCTime)
import Engine.Graph.Effect (Waiting (..))
import Engine.Graph.Flow (AgentRole (..), ScopePath, qualifyEvent, roleText)
import Engine.Graph.Step (EventName, Outcome, StateName (..), eventText)
import Engine.Run.Stored.Child (
    Child (..),
    Said (..),
    Stop (..),
    StopCause (..),
    StopReason (..),
 )
import Engine.Run.Stored.Event (
    AgentLaunch (..),
    EngineEvent (..),
    Start (..),
    engineEventType,
 )
import Engine.Run.Stored.Principal (
    ChildTask (..),
    Link (..),
    Op (..),
    Parent (..),
    Principal (..),
 )
import Engine.Run.Stored.Span (
    AgentGone (..),
    Checkout (..),
    HandoverReason (..),
    Harness (..),
    Model (..),
    ModelId (..),
    Provider (..),
    Response (..),
    SpanEnding (..),
    SpanOrigin (..),
    SpanStart (..),
    TokenWord (..),
    Told (..),
    Usage (..),
    isSpawn,
    namedModel,
    noTokens,
    parseHarness,
    parseModelId,
    toldWord,
    unreported,
 )
import Facts.Feedback.Api (FeedbackEvent (..), feedbackEventType)
import Facts.Gaps.Api (GapEvent (..), gapEventType)
import Facts.Notes.Api (
    Instruction (..),
    InstructionKind (..),
    NoteEvent (..),
    noteEventType,
 )
import Facts.Questions.Api (
    Decider (..),
    QuestionEvent (..),
    questionEventType,
    replyWords,
 )
import Facts.Requirements.Api (RequirementEvent (..), requirementEventType)
import Facts.Review.Api (ReviewEvent (..), reviewEventType)
import Facts.Workgraph.Api (WorkgraphEvent (..), workgraphEventType)
import Facts.Workgraph.Data.Stored.EpicMove (EpicMove (..))
import Numeric.Natural (Natural)
import Processes.Chief.Data.Stored.Event (ChiefEvent, chiefEventType)
import Processes.Handover.Data.Stored.Handout (Handout, handoutType)
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (SelfResume, selfResumeType)
import Processes.Hooks.Data.Stored.Observation (Observation, observationType)
import Run.Catalog (AnyOutcome, KnownLayer, outcome, outcomeEvent)
import Shared.List (lastMaybe)
import Shared.Stored.Artifact (AbsPath, Artifact)
import Shared.Stored.FlowName (FlowName (..), LedFlow (..))
import Shared.Stored.Id (
    AgentId (..),
    Digest (..),
    EventId (..),
    RunId,
    SessionId (..),
    SliceId,
    SpanId (..),
    TaskRef (..),
    newSessionId,
    parseRunId,
    parseSessionId,
    runIdText,
    sessionText,
 )
import Shared.Stored.RunLabel (RunLabel)
import Shared.Stored.StepArtifact (
    Base (..),
    Branch (..),
    BreakdownError (..),
    BreakdownTasks (..),
    Check (..),
    Commit (..),
    DraftPr (..),
    EpicName,
    Judgement (..),
    Label (..),
    NonBlank,
    Picks (..),
    PlanCall (..),
    Repo (..),
    ReviewTarget (..),
    RunFlow (..),
    Sha (..),
    Shape (..),
    Task (..),
    TaskId (..),
    Tasks,
    Topic (..),
    Url (..),
    VerdictKey (..),
    breakdown,
    builtOn,
    runFlowName,
    taskList,
    tasksInOrder,
 )
import Shared.Stored.Text (Verbatim, parseVerbatim, verbatimText)

{- | The id is not stored: a CLI record's is its run and seq, so only a hook
record carries one of its own.
-}
data Envelope = Envelope
    { source :: Source
    , seq :: Natural
    , ts :: UTCTime
    , run :: RunId
    , head :: Maybe Sha
    , session :: Maybe SessionId
    , event :: Event
    }
    deriving stock (Eq, Show)

{- | Who wrote the line. A hook can fire twice for one message, so its record
is keyed on a hash of the run, agent and message, and the second is a no-op.
-}
data Source = Cli | Hook Digest
    deriving stock (Eq, Show)

eventId :: Envelope -> EventId
eventId envelope = case envelope.source of
    Cli -> Numbered envelope.run envelope.seq
    Hook digest -> Hashed digest

data Event
    = OfEngine EngineEvent
    | OfFeedback FeedbackEvent
    | OfGap GapEvent
    | OfNote NoteEvent
    | OfQuestion QuestionEvent
    | OfRequirement RequirementEvent
    | OfReview ReviewEvent
    | OfWorkgraph WorkgraphEvent
    | {- | A step's outcome, or a mode's skip, inside the scopes its step sits
      in: the one event that moves the run. 'tookEvent' is its name on the wire.
      -}
      Took ScopePath AnyOutcome
    | -- | The agent hands the run over to a fresh one, and why.
      HandedOver Handover
    | -- | What the harness saw, logged only: the fold takes it as a no-op ("Processes.Hooks.Data.Stored.Observation").
      Observed Observation
    | -- | A step of a self-resume, logged only: the fold takes it as a no-op ("Processes.Handover.Data.Stored.SelfResume").
      SelfResumed SelfResume
    | -- | A step of handing the run's pages to a new session, logged only: the fold takes it as a no-op ("Processes.Handover.Data.Stored.Handout").
      HandedOut Handout
    | -- | What chief's run logs of its inbox: the fold takes it as a no-op ("Processes.Chief.Data.Stored.Event").
      Chief ChiefEvent
    deriving stock (Eq, Show)

-- | An event's type, as the log names it.
eventType :: Event -> Text
eventType = \case
    OfEngine event -> engineEventType event
    OfFeedback event -> feedbackEventType event
    OfGap event -> gapEventType event
    OfNote event -> noteEventType event
    OfQuestion event -> questionEventType event
    OfRequirement event -> requirementEventType event
    OfReview event -> reviewEventType event
    OfWorkgraph event -> workgraphEventType event
    Took scope taken -> eventText (tookEvent scope taken)
    HandedOver _ -> "handover"
    Observed observation -> observationType observation
    SelfResumed step -> selfResumeType step
    HandedOut handout -> handoutType handout
    Chief event -> chiefEventType event

-- | The event a step's outcome appends, at a step in no scope.
stepTook :: (KnownLayer k) => Outcome (s :: k) l -> Event
stepTook = tookIn mempty

-- | The event a step's outcome appends, at a step inside these scopes.
tookIn :: (KnownLayer k) => ScopePath -> Outcome (s :: k) l -> Event
tookIn scope = Took scope . outcome

-- | @security/review.rows@: the graph's edge an outcome takes, and its name in the log.
tookEvent :: ScopePath -> AnyOutcome -> EventName
tookEvent scope = qualifyEvent scope . outcomeEvent

-- | The labels an event carries: a note's, a question's or an artifact's; none on any other.
labelsOf :: Event -> Set RunLabel
labelsOf = \case
    OfQuestion (Asked _ labels) -> labels
    OfNote (ArtifactLogged _ _ _ labels _) -> labels
    OfNote (Noted _ _ labels _) -> labels
    OfNote Retiered {} -> mempty
    OfEngine Started {} -> mempty
    OfEngine Extended {} -> mempty
    OfGap Gapped {} -> mempty
    Took {} -> mempty
    OfEngine Stopped {} -> mempty
    OfEngine Reopened {} -> mempty
    OfQuestion RetaggedSecurity {} -> mempty
    OfQuestion RuledOn {} -> mempty
    OfQuestion Forwarded {} -> mempty
    OfQuestion Answered {} -> mempty
    OfQuestion QuestionParked {} -> mempty
    OfEngine Overridden {} -> mempty
    OfEngine Refused {} -> mempty
    OfWorkgraph Spawning {} -> mempty
    OfWorkgraph Spawned {} -> mempty
    OfWorkgraph Resumed {} -> mempty
    OfWorkgraph HandedBack {} -> mempty
    OfWorkgraph TaskMoved {} -> mempty
    OfWorkgraph Held {} -> mempty
    OfWorkgraph ActedOn {} -> mempty
    OfWorkgraph TaskAdded {} -> mempty
    OfWorkgraph TaskChanged {} -> mempty
    OfWorkgraph TaskDropped {} -> mempty
    OfEngine Restarted -> mempty
    OfEngine WorkerHandedBack {} -> mempty
    OfEngine AgentEnded {} -> mempty
    OfWorkgraph Gone {} -> mempty
    OfEngine Voided {} -> mempty
    OfEngine WorktreeMoved {} -> mempty
    HandedOver {} -> mempty
    OfEngine SessionStarted {} -> mempty
    OfGap GapMoved {} -> mempty
    OfGap GapSourced {} -> mempty
    OfGap GapSame {} -> mempty
    OfEngine SpanStarted {} -> mempty
    OfEngine SpanEnded {} -> mempty
    OfEngine SpanBound {} -> mempty
    OfWorkgraph EpicMoved {} -> mempty
    OfWorkgraph TaskHead {} -> mempty
    OfWorkgraph TaskBaseChanged {} -> mempty
    OfNote Instructed {} -> mempty
    OfEngine Launched {} -> mempty
    OfEngine Titled {} -> mempty
    OfQuestion UserNeeded {} -> mempty
    OfQuestion UserNeededDone {} -> mempty
    OfNote StopgapSet {} -> mempty
    OfNote StopgapUnset {} -> mempty
    OfWorkgraph SliceAdded {} -> mempty
    OfWorkgraph SliceChanged {} -> mempty
    OfWorkgraph SliceDropped {} -> mempty
    OfWorkgraph SliceMoved {} -> mempty
    OfRequirement RequirementAdded {} -> mempty
    OfRequirement RequirementChanged {} -> mempty
    OfRequirement RequirementDropped {} -> mempty
    OfFeedback FedBack {} -> mempty
    OfReview ReviewerPlanted {} -> mempty
    OfReview ReviewerDropped {} -> mempty
    OfReview ReviewerMoved {} -> mempty
    OfReview ReviewGathered {} -> mempty
    OfReview CausesListed {} -> mempty
    OfReview CauseOwned {} -> mempty
    OfReview ShardPlanned {} -> mempty
    OfReview ShardDropped {} -> mempty
    OfReview FileDeferred {} -> mempty
    OfReview FileReviewed {} -> mempty
    OfReview FindingRaised {} -> mempty
    OfReview FindingTriaged {} -> mempty
    OfReview FindingVerified {} -> mempty
    OfReview VerifierPlanted {} -> mempty
    OfReview VerifiersPastCap {} -> mempty
    OfReview ConcernDropped {} -> mempty
    OfReview RequirementJudged {} -> mempty
    Observed _ -> mempty
    SelfResumed _ -> mempty
    HandedOut _ -> mempty
    Chief _ -> mempty

-- | Whether the event is what the harness saw ('Observed'): it changes nothing the run knows.
isObservation :: Event -> Bool
isObservation = \case
    Observed _ -> True
    OfQuestion Asked {} -> False
    OfNote ArtifactLogged {} -> False
    OfNote Noted {} -> False
    OfNote Retiered {} -> False
    OfEngine Started {} -> False
    OfEngine Extended {} -> False
    OfGap Gapped {} -> False
    Took {} -> False
    OfEngine Stopped {} -> False
    OfEngine Reopened {} -> False
    OfQuestion RetaggedSecurity {} -> False
    OfQuestion RuledOn {} -> False
    OfQuestion Forwarded {} -> False
    OfQuestion Answered {} -> False
    OfQuestion QuestionParked {} -> False
    OfEngine Overridden {} -> False
    OfEngine Refused {} -> False
    OfWorkgraph Spawning {} -> False
    OfWorkgraph Spawned {} -> False
    OfWorkgraph Resumed {} -> False
    OfWorkgraph HandedBack {} -> False
    OfWorkgraph TaskMoved {} -> False
    OfWorkgraph Held {} -> False
    OfWorkgraph ActedOn {} -> False
    OfWorkgraph TaskAdded {} -> False
    OfWorkgraph TaskChanged {} -> False
    OfWorkgraph TaskDropped {} -> False
    OfEngine Restarted -> False
    OfEngine WorkerHandedBack {} -> False
    OfEngine AgentEnded {} -> False
    OfWorkgraph Gone {} -> False
    OfEngine Voided {} -> False
    OfEngine WorktreeMoved {} -> False
    HandedOver {} -> False
    OfEngine SessionStarted {} -> False
    OfGap GapMoved {} -> False
    OfGap GapSourced {} -> False
    OfGap GapSame {} -> False
    OfEngine SpanStarted {} -> False
    OfEngine SpanEnded {} -> False
    OfEngine SpanBound {} -> False
    OfWorkgraph EpicMoved {} -> False
    OfWorkgraph TaskHead {} -> False
    OfWorkgraph TaskBaseChanged {} -> False
    OfNote Instructed {} -> False
    OfEngine Launched {} -> False
    OfEngine Titled {} -> False
    OfQuestion UserNeeded {} -> False
    OfQuestion UserNeededDone {} -> False
    OfNote StopgapSet {} -> False
    OfNote StopgapUnset {} -> False
    OfWorkgraph SliceAdded {} -> False
    OfWorkgraph SliceChanged {} -> False
    OfWorkgraph SliceDropped {} -> False
    OfWorkgraph SliceMoved {} -> False
    OfRequirement RequirementAdded {} -> False
    OfRequirement RequirementChanged {} -> False
    OfRequirement RequirementDropped {} -> False
    OfFeedback FedBack {} -> False
    OfReview ReviewerPlanted {} -> False
    OfReview ReviewerDropped {} -> False
    OfReview ReviewerMoved {} -> False
    OfReview ReviewGathered {} -> False
    OfReview CausesListed {} -> False
    OfReview CauseOwned {} -> False
    OfReview ShardPlanned {} -> False
    OfReview ShardDropped {} -> False
    OfReview FileDeferred {} -> False
    OfReview FileReviewed {} -> False
    OfReview FindingRaised {} -> False
    OfReview FindingTriaged {} -> False
    OfReview FindingVerified {} -> False
    OfReview VerifierPlanted {} -> False
    OfReview VerifiersPastCap {} -> False
    OfReview ConcernDropped {} -> False
    OfReview RequirementJudged {} -> False
    SelfResumed {} -> False
    HandedOut {} -> False
    Chief {} -> False

-- | The artifacts these lines log, each with its seq.
artifactsOf :: (Foldable t) => t Envelope -> [(Natural, Artifact)]
artifactsOf logged =
    [ (e.seq, artifact)
    | e <- toList logged
    , OfNote (ArtifactLogged artifact _ _ _ _) <- [e.event]
    ]

-- | The user's words these lines instruct, a goal's too, each with its seq.
instructionsOf :: (Foldable t) => t Envelope -> [(Natural, Verbatim)]
instructionsOf logged =
    [ (e.seq, instruction.text)
    | e <- toList logged
    , OfNote (Instructed instruction _) <- [e.event]
    ]

-- | The goals these lines set, each with its seq: the newest is last.
goalsOf :: (Foldable t) => t Envelope -> [(Natural, Verbatim)]
goalsOf logged =
    [ (e.seq, instruction.text)
    | e <- toList logged
    , OfNote (Instructed instruction _) <- [e.event]
    , instruction.kind == GoalInstruction
    ]

-- | The words of each answer, then the user's own when chief relayed it.
answerTexts :: [Event] -> [Text]
answerTexts events =
    concat
        [ replyWords reply : saidBy decider
        | OfQuestion (Answered _ reply _ decider) <- events
        ]
  where
    saidBy = \case
        InAgentSession -> []
        UserSaid words' -> [verbatimText words']
        ByProof _ -> []

-- | Where these lines leave the run: the worktree and repo it last moved to, else its start's.
placeOf :: (Foldable t) => Start -> t Envelope -> (AbsPath, Maybe Repo)
placeOf start logged =
    fromMaybe
        (start.worktree, start.repo)
        ( listToMaybe
            ( reverse
                [ (top, repo)
                | line <- toList logged
                , OfEngine (WorktreeMoved top repo) <- [line.event]
                ]
            )
        )

-- | The agents a run launched, in log order: of the events a replay keeps, so a voided launch is none.
launches :: [Event] -> [AgentLaunch]
launches kept = [launch | OfEngine (Launched launch) <- kept]

-- | The spans these lines start, each with its id.
spansOf :: (Foldable t) => t Envelope -> [(SpanId, SpanStart)]
spansOf logged =
    [ (SpanId e.seq, start)
    | e <- toList logged
    , OfEngine (SpanStarted start) <- [e.event]
    ]

{- | How this span ended, and the seq of the line that says so, if it ended.
The last end counts: a real hand-back replaces an end with none.
-}
lastEnd :: (Foldable t) => t Envelope -> SpanId -> Maybe (Natural, SpanEnding)
lastEnd logged = lastMaybe . endsOf logged

-- | Every end these lines log for this span, each with its seq.
endsOf :: (Foldable t) => t Envelope -> SpanId -> [(Natural, SpanEnding)]
endsOf logged spanId =
    [ (line.seq, ending)
    | line <- toList logged
    , OfEngine (SpanEnded ended ending _ _) <- [line.event]
    , ended == spanId
    ]
