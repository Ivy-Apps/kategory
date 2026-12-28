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
import Data.List.NonEmpty (NonEmpty)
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
    Note (..),
    Session (..),
    Start (..),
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
import Facts.Feedback.Data.Stored.Feedback (Sentiment)
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    Gap,
    GapMove (..),
    GapSource,
    linkingType,
 )
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (..),
 )
import Facts.Notes.Data.Stored.Stopgap (StopgapAt)
import Facts.Questions.Data.Stored.Asking (Asking (..))
import Facts.Questions.Data.Stored.Decider (Decider (..))
import Facts.Questions.Data.Stored.Need (Need (..))
import Facts.Questions.Data.Stored.Question (Above, Proposal, replyWords)
import Facts.Requirements.Data.Stored.Requirement qualified as Requirement
import Facts.Review.Data.Stored.Cause qualified as Cause (
    CauseId,
    Listing (..),
    Owner (..),
 )
import Facts.Review.Data.Stored.Finding qualified as Review
import Facts.Review.Data.Stored.Raise qualified as Log (Raise (..))
import Facts.Review.Data.Stored.Reviewer (ReviewerId)
import Facts.Review.Data.Stored.ReviewerMove (ReviewerMove (..))
import Facts.Review.Data.Stored.Shard qualified as Log (Shard (..))
import Facts.Review.Data.Stored.Slot (Placed, Slot)
import Facts.Review.Data.Stored.Source qualified as Log (
    Source (..),
    SourceOrigin (..),
 )
import Facts.Review.Data.Stored.Verification (Verification, VerifierGroup)
import Facts.Review.Logic.Log qualified as Log
import Facts.Workgraph.Data.Stored.EpicMove (EpicMove (..))
import Facts.Workgraph.Data.Stored.Slice (Slice (..), SliceMove (..))
import Facts.Workgraph.Data.Stored.TaskState (DepsEdit (..), TaskState (..))
import Numeric.Natural (Natural)
import Processes.Chief.Data.Stored.Event (ChiefEvent, chiefEventType)
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (SelfResume, selfResumeType)
import Processes.Hooks.Data.Stored.Observation (Observation, observationType)
import Run.Catalog (AnyOutcome, KnownLayer, outcome, outcomeEvent)
import Shared.List (lastMaybe)
import Shared.Stored.Artifact (AbsPath, Artifact)
import Shared.Stored.FlowName (FlowName (..), LedFlow (..))
import Shared.Stored.IJson (IJson)
import Shared.Stored.Id (
    AgentId (..),
    Digest (..),
    EventId (..),
    EventRef,
    RunId,
    SessionId (..),
    ShardId,
    SliceId,
    SpanId (..),
    TaskRef (..),
    newSessionId,
    parseRunId,
    parseSessionId,
    runIdText,
    sessionText,
 )
import Shared.Stored.QId (QId)
import Shared.Stored.Reply (Reply (..))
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
import Shared.Stored.Text (OneLine, Verbatim, parseVerbatim, verbatimText)
import Shared.Stored.Tier (Tier)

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
    = Started Start
    | {- | The user let the gather loop go on, and why: its researchers and
      questions start afresh.
      -}
      Extended Text
    | {- | A gap the lead saw in the flow or its tools, logged in place of a
      loose notes file: it moves nothing.
      -}
      Gapped Gap
    | {- | A step's outcome, or a mode's skip, inside the scopes its step sits
      in: the one event that moves the run. 'tookEvent' is its name on the wire.
      -}
      Took ScopePath AnyOutcome
    | -- | The run stops: frozen, it keeps every question and task as they stand.
      Stopped (Stop StopCause)
    | -- | A stopped run goes on where it stopped, and why (@state init --resume --reopen@).
      Reopened Text
    | {- | A question for this run to rule on or forward: its own, or one handed
      up to it, under the id it was first asked by, and the labels it was
      asked with. The fold reads the 'Asking' alone.
      -}
      Asked Asking (Set RunLabel)
    | {- | The question is 'Facts.Questions.Data.Stored.Question.Security' from here on. The event names no
      kind, so none re-tags a question away from it (law Ceiling).
      -}
      RetaggedSecurity QId
    | -- | This run ruled on the question (law Audit).
      RuledOn QId Proposal
    | -- | This run passed the question up, to whoever started it.
      Forwarded QId Above
    | -- | The answer that came down, who gave it, and who decided it.
      Answered QId Reply Above Decider
    | {- | The question waits for a later answer, and why: it stays open, and
      only 'Answered' closes it. Not @Parked@: a task's 'TaskState' is.
      -}
      QuestionParked QId OneLine
    | -- | The escape edge, outside the graph: to the named state, and why.
      Overridden StateName Text
    | -- | An event the run refused, logged so the next read can warn of it.
      Refused Note
    | -- | The 10x spawns an engineer for the task, before the child's @init@ logs 'Spawned'.
      Spawning TaskRef
    | -- | A child run started for a task, at the fan-out (written by the child's @init@).
      Spawned Child
    | {- | The 10x resumes the child run, which works again until it hands back.
      Its task, if it took one, is copied from the child's 'Spawned'.
      -}
      Resumed RunId (Maybe TaskRef)
    | -- | What a child run's hand-back said, by its run id, and its task as 'Resumed' names it.
      HandedBack RunId (Maybe TaskRef) Said
    | -- | Where a task's PR stands, as the 10x saw it.
      TaskMoved TaskRef TaskState
    | -- | A finding held back from a task's PR, at this url.
      Held TaskRef Url
    | -- | The 10x acted on the task's held wake at this url: it is held no more.
      ActedOn TaskRef Url
    | {- | A task joins the fan-out's plan (@state task add@): at the breakdown
      step, before @breakdown.done@ closes the plan, or after it, as a base
      fix. It joins the breakdown logged at this seq; at
      its own seq, it starts one.
      -}
      TaskAdded Natural Task
    | {- | The task of the breakdown logged at this seq is this one from here
      on, by its id: its other fields replaced whole (@state task change@).
      -}
      TaskChanged Natural Task
    | {- | The task leaves its breakdown: a tombstone, its id never used again
      (@state task drop@).
      -}
      TaskDropped TaskRef
    | {- | The lead's session started afresh, so every agent it had at work
      is gone: no task has one until the 10x sends one again.
      -}
      Restarted
    | {- | A worker's hand-back line 1 the run triages as a question of its own
      (@state ask --from <role>@) before it goes on: a stop, or a question with no kind.
      -}
      WorkerHandedBack AgentRole OneLine
    | {- | The agent leading this child run stopped before it handed back: a
      user's stop, its spawner's, a crash (written by the stop hook).
      -}
      AgentEnded AgentId
    | {- | The agent of this tasked child run is gone, the run itself live
      (@prov:wasEndedBy@, W3C PROV-DM 5.1.7): no agent is at work on its
      task until the lead resumes it with a fresh one. No try is spent.
      -}
      Gone RunId AgentGone
    | {- | The line of this seq is void, and why: replay drops it and this
      line, as if neither was logged ("Run.Fold").
      -}
      Voided Natural Text
    | {- | The run moved to this worktree, of this GitHub repo when its
      @origin@ names one: the worktree its @init@ logged no longer holds it.
      -}
      WorktreeMoved AbsPath (Maybe Repo)
    | {- | A file or URL the run registered, derived from the artifact of
      this seq in the same run, if any (@prov:wasDerivedFrom@), made by
      the agent of this span, if any (@prov:wasGeneratedBy@), its labels and its tier.
      -}
      ArtifactLogged Artifact (Maybe Natural) (Maybe SpanId) (Set RunLabel) Tier
    | {- | A note under its topic, then its text, labels and tier: context a
      fresh agent reads.
      -}
      Noted Text Text (Set RunLabel) Tier
    | {- | The note, artifact or fleet run's goal logged at this seq of the run
      has this tier from here on. Taken whatever state the run is in, a finished one too.
      -}
      Retiered Natural Tier
    | -- | The agent hands the run over to a fresh one, and why.
      HandedOver Handover
    | -- | A harness session started on the run (written by the session-start hook).
      SessionStarted Session
    | {- | The gap logged at this seq of the run moves on: a fix proposed, or
      closed. Taken whatever state the run is in, a finished one too.
      -}
      GapMoved Natural GapMove
    | {- | Who owns the fix of the gap logged at this seq of the run, from here
      on: the newest wins. Taken whatever state the run is in, a finished one too.
      -}
      GapSourced Natural GapSource
    | {- | The gap logged at this seq of the run duplicates the gap named, maybe
      in another run: that gap's fix is its fix from here on. Taken whatever
      state the run is in, a finished one too.
      -}
      GapSame Natural EventRef
    | {- | The run's lead spawned a subagent: a span, named by this line's
      seq, open until a 'SpanEnded' names it (written by the spawn hook).
      -}
      SpanStarted SpanStart
    | {- | The subagent of this span ended, how, what its own requests got
      back, and the commit its checkout was at then (OpenTelemetry's
      @vcs.ref.head.revision@): none when its span ran in no repository, the
      kernel could not read it (a worker that died with no hand-back), or on a
      line from before heads were recorded.
      -}
      SpanEnded SpanId SpanEnding Response (Maybe Sha)
    | {- | The harness agent of this id runs the span: logged where its bind
      file is written, the record that file only caches. The newest one of a
      span is in force.
      -}
      SpanBound SpanId AgentId
    | -- | An epic of the run opened, made ready or merged ("Facts.Workgraph.Logic.Epic").
      EpicMoved EpicName EpicMove
    | -- | The commit a task's branch is at, as the 10x saw it: its status stays.
      TaskHead TaskRef Sha
    | {- | The task builds on another base from here on, and why: its
      dependency merged, or the stack was reordered. Its dependencies change
      too, when the edit names them.
      -}
      TaskBaseChanged TaskRef Base NonBlank DepsEdit
    | {- | The user's instruction, word for word: it retires the active one
      logged at this seq, if one is named (@dcterms:replaces@).
      -}
      Instructed Instruction (Maybe Natural)
    | -- | The run's lead launched an agent in a session of its own.
      Launched AgentLaunch
    | -- | The user must do something by hand, open until a 'UserNeededDone' names its seq.
      UserNeeded Need
    | -- | The need logged at this seq of the run is done, maybe with a note.
      UserNeededDone Natural (Maybe NonBlank)
    | {- | A stopgap's value from here on, and why: the newest one of its key
      and scope is in force. The kernel never reads it ("Facts.Notes.Data.Stored.Stopgap").
      -}
      StopgapSet StopgapAt IJson NonBlank
    | -- | A stopgap is in force no more, and why: unsetting one not set changes nothing.
      StopgapUnset StopgapAt NonBlank
    | -- | A slice joins the engineer's plan, last (@state slice add@).
      SliceAdded Slice
    | {- | The slice of its id is this one from here on (@state slice
      change@): changed once a worker was sent, its brief's next version.
      -}
      SliceChanged Slice
    | -- | The slice leaves the plan: a tombstone, its id never used again.
      SliceDropped SliceId
    | -- | A worker sent to the slice or stopped, or the slice merged.
      SliceMoved SliceId SliceMove
    | {- | A requirement joins the run under the id the kernel allocated it
      (@state requirement add@), at its first version.
      -}
      RequirementAdded Requirement.RequirementId Requirement.Requirement
    | -- | A live requirement's text from here on, its next version (@state requirement change@).
      RequirementChanged Requirement.RequirementId NonBlank
    | -- | The requirement leaves the run: a tombstone, its id never used again.
      RequirementDropped Requirement.RequirementId
    | -- | The user's feedback, its sentiment and words (@state feedback@): logged only, the fold ignores it.
      FedBack Sentiment NonBlank
    | {- | A reviewer joins the review's plan on a shard: a locked one the
      kernel's rule seeded, or a requirement group's.
      -}
      ReviewerPlanted Placed
    | -- | A group's reviewer's slot leaves the plan: a tombstone, its id never used again.
      ReviewerDropped Slot
    | {- | The lead recorded a slot's worker by hand (@state reviewer
      spawned@, @state handback reviewer --reviewer@): a hook missed it.
      -}
      ReviewerMoved Slot ReviewerMove
    | -- | A source the review's reviewers read: gathered by this run, or inherited.
      ReviewGathered Log.SourceOrigin Log.Source
    | {- | The causes the skeptics of the review's risk listed, logged with
      the risk: once a run, as the risk is gathered once.
      -}
      CausesListed Cause.Listing
    | -- | A listed cause's owner, the lead's: the latest per cause stands.
      CauseOwned Cause.CauseId Cause.Owner
    | -- | A shard joins the review's plan: the same shard again is a no-op.
      ShardPlanned Log.Shard
    | {- | A shard leaves the review's plan before its reviewers are planted
      (@state shard drop@): dropping one the plan lacks is a no-op.
      -}
      ShardDropped ShardId
    | {- | The lead leaves the diff's files under this path out of the plan,
      for this reason (@state shard defer@): they stay in the coverage count.
      -}
      FileDeferred Review.Path NonBlank
    | -- | A reviewer read a file of the diff, in its shard.
      FileReviewed ReviewerId Log.ShardRef Review.Path
    | {- | A finding raised by a reviewer in its shard, posted by an earlier
      round, or raised by the lead from a reviewer's concern (@state concern
      raise@), which settles the concern: the same again is a no-op, another
      under its id is refused.
      -}
      FindingRaised Log.Raise (Review.Finding Review.FindingId)
    | -- | The lead's call on a raised finding from here on: the latest wins.
      FindingTriaged Review.FindingId Review.Decision
    | {- | A verifier's verdict on a finding from here on: the latest wins. The
      check side refuses a verdict on a finding triage did not keep, before it
      is logged.
      -}
      FindingVerified Review.FindingId Verification
    | {- | A verifier group joins the run on these kept findings: the kernel
      plants it as triage is done, within the cap at the run's Fuel.
      -}
      VerifierPlanted VerifierGroup (NonEmpty Review.FindingId)
    | -- | Kept findings no verifier group took, as the cap was spent: they stay not checked.
      VerifiersPastCap (NonEmpty Review.FindingId)
    | -- | The lead discarded an open concern at the triage, for this reason, which settles it.
      ConcernDropped Review.ConcernId Review.Discard
    | {- | A reviewer's judgement of a requirement in its slot, and its
      reason: the latest per requirement wins.
      -}
      RequirementJudged Slot Requirement.RequirementId Judgement NonBlank
    | -- | What the harness saw, logged only: the fold takes it as a no-op ("Processes.Hooks.Data.Stored.Observation").
      Observed Observation
    | -- | A step of a self-resume, logged only: the fold takes it as a no-op ("Processes.Handover.Data.Stored.SelfResume").
      SelfResumed SelfResume
    | -- | What chief's run logs of its inbox: the fold takes it as a no-op ("Processes.Chief.Data.Stored.Event").
      Chief ChiefEvent
    deriving stock (Eq, Show)

-- | An event's type, as the log names it.
eventType :: Event -> Text
eventType = \case
    Started _ -> "started"
    Extended _ -> "extend"
    Gapped _ -> "gap"
    Took scope taken -> eventText (tookEvent scope taken)
    Stopped _ -> "stop"
    Reopened _ -> "reopened"
    Overridden _ _ -> "overridden"
    Refused _ -> "refused"
    Asked _ _ -> "asked"
    RetaggedSecurity _ -> "retagged"
    RuledOn _ _ -> "ruled"
    Forwarded _ _ -> "forwarded"
    Answered {} -> "answered"
    QuestionParked _ _ -> "parked"
    Spawning _ -> "spawning"
    Spawned _ -> "spawned"
    Resumed _ _ -> "resumed"
    Gone _ _ -> "gone"
    HandedBack {} -> "handed_back"
    TaskMoved _ _ -> "task"
    Held _ _ -> "held"
    ActedOn _ _ -> "acted"
    TaskAdded _ _ -> "task_added"
    TaskChanged _ _ -> "task_changed"
    TaskDropped _ -> "task_dropped"
    Restarted -> "restarted"
    WorkerHandedBack _ _ -> "worker_handed_back"
    AgentEnded _ -> "agent_ended"
    Voided _ _ -> "voided"
    WorktreeMoved _ _ -> "worktree_moved"
    ArtifactLogged {} -> "artifact"
    Noted {} -> "note"
    Retiered _ _ -> "retiered"
    HandedOver _ -> "handover"
    SessionStarted _ -> "session_started"
    GapMoved _ move -> case move of
        Propose _ -> "gap_fix_proposed"
        Close (Fixed _) -> "gap_fixed"
        Close (WontFix _) -> "gap_wont_fix"
    GapSourced _ _ -> "gap_sourced"
    GapSame _ _ -> linkingType
    SpanStarted _ -> "span_started"
    SpanEnded {} -> "span_ended"
    SpanBound {} -> "span_bound"
    EpicMoved _ move -> case move of
        Opens _ _ -> "epic_opened"
        Readies _ -> "epic_ready"
        Merges -> "epic_merged"
    TaskHead _ _ -> "task_head"
    TaskBaseChanged {} -> "task_base_changed"
    Instructed _ _ -> "instructed"
    Launched _ -> "launched"
    UserNeeded _ -> "user_needed"
    UserNeededDone _ _ -> "user_needed_done"
    StopgapSet {} -> "stopgap_set"
    StopgapUnset _ _ -> "stopgap_unset"
    SliceAdded _ -> "slice_added"
    SliceChanged _ -> "slice_changed"
    SliceDropped _ -> "slice_dropped"
    SliceMoved _ move -> case move of
        WorkerSent _ -> "slice_spawned"
        WorkerStopped -> "slice_stopped"
        WorkerEnded {} -> "slice_handed_back"
        SliceMerged _ _ -> "slice_merged"
        WorktreeCut _ -> "slice_worktree"
    RequirementAdded _ _ -> "requirement_added"
    RequirementChanged _ _ -> "requirement_changed"
    RequirementDropped _ -> "requirement_dropped"
    FedBack _ _ -> "feedback"
    ReviewerPlanted _ -> "reviewer_planted"
    ReviewerDropped _ -> "reviewer_dropped"
    ReviewerMoved _ move -> case move of
        ReviewerSent -> "reviewer_spawned"
        ReviewerHandedBack _ _ -> "reviewer_handed_back"
        ReviewerStopped -> "reviewer_stopped"
    ReviewGathered _ _ -> "gathered"
    CausesListed _ -> "causes_listed"
    CauseOwned _ _ -> "cause_owned"
    ShardPlanned _ -> "shard"
    ShardDropped _ -> "shard_dropped"
    FileDeferred _ _ -> "file_deferred"
    FileReviewed {} -> "file_reviewed"
    FindingRaised {} -> "finding"
    FindingTriaged _ _ -> "triaged"
    FindingVerified _ _ -> "verified"
    VerifierPlanted _ _ -> "verifier_planted"
    VerifiersPastCap _ -> "verifiers_past_cap"
    ConcernDropped _ _ -> "concern_dropped"
    RequirementJudged {} -> "requirement_judged"
    Observed observation -> observationType observation
    SelfResumed step -> selfResumeType step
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
    Asked _ labels -> labels
    ArtifactLogged _ _ _ labels _ -> labels
    Noted _ _ labels _ -> labels
    Retiered {} -> mempty
    Started {} -> mempty
    Extended {} -> mempty
    Gapped {} -> mempty
    Took {} -> mempty
    Stopped {} -> mempty
    Reopened {} -> mempty
    RetaggedSecurity {} -> mempty
    RuledOn {} -> mempty
    Forwarded {} -> mempty
    Answered {} -> mempty
    QuestionParked {} -> mempty
    Overridden {} -> mempty
    Refused {} -> mempty
    Spawning {} -> mempty
    Spawned {} -> mempty
    Resumed {} -> mempty
    HandedBack {} -> mempty
    TaskMoved {} -> mempty
    Held {} -> mempty
    ActedOn {} -> mempty
    TaskAdded {} -> mempty
    TaskChanged {} -> mempty
    TaskDropped {} -> mempty
    Restarted -> mempty
    WorkerHandedBack {} -> mempty
    AgentEnded {} -> mempty
    Gone {} -> mempty
    Voided {} -> mempty
    WorktreeMoved {} -> mempty
    HandedOver {} -> mempty
    SessionStarted {} -> mempty
    GapMoved {} -> mempty
    GapSourced {} -> mempty
    GapSame {} -> mempty
    SpanStarted {} -> mempty
    SpanEnded {} -> mempty
    SpanBound {} -> mempty
    EpicMoved {} -> mempty
    TaskHead {} -> mempty
    TaskBaseChanged {} -> mempty
    Instructed {} -> mempty
    Launched {} -> mempty
    UserNeeded {} -> mempty
    UserNeededDone {} -> mempty
    StopgapSet {} -> mempty
    StopgapUnset {} -> mempty
    SliceAdded {} -> mempty
    SliceChanged {} -> mempty
    SliceDropped {} -> mempty
    SliceMoved {} -> mempty
    RequirementAdded {} -> mempty
    RequirementChanged {} -> mempty
    RequirementDropped {} -> mempty
    FedBack {} -> mempty
    ReviewerPlanted {} -> mempty
    ReviewerDropped {} -> mempty
    ReviewerMoved {} -> mempty
    ReviewGathered {} -> mempty
    CausesListed {} -> mempty
    CauseOwned {} -> mempty
    ShardPlanned {} -> mempty
    ShardDropped {} -> mempty
    FileDeferred {} -> mempty
    FileReviewed {} -> mempty
    FindingRaised {} -> mempty
    FindingTriaged {} -> mempty
    FindingVerified {} -> mempty
    VerifierPlanted {} -> mempty
    VerifiersPastCap {} -> mempty
    ConcernDropped {} -> mempty
    RequirementJudged {} -> mempty
    Observed _ -> mempty
    SelfResumed _ -> mempty
    Chief _ -> mempty

-- | Whether the event is what the harness saw ('Observed'): it changes nothing the run knows.
isObservation :: Event -> Bool
isObservation = \case
    Observed _ -> True
    Asked {} -> False
    ArtifactLogged {} -> False
    Noted {} -> False
    Retiered {} -> False
    Started {} -> False
    Extended {} -> False
    Gapped {} -> False
    Took {} -> False
    Stopped {} -> False
    Reopened {} -> False
    RetaggedSecurity {} -> False
    RuledOn {} -> False
    Forwarded {} -> False
    Answered {} -> False
    QuestionParked {} -> False
    Overridden {} -> False
    Refused {} -> False
    Spawning {} -> False
    Spawned {} -> False
    Resumed {} -> False
    HandedBack {} -> False
    TaskMoved {} -> False
    Held {} -> False
    ActedOn {} -> False
    TaskAdded {} -> False
    TaskChanged {} -> False
    TaskDropped {} -> False
    Restarted -> False
    WorkerHandedBack {} -> False
    AgentEnded {} -> False
    Gone {} -> False
    Voided {} -> False
    WorktreeMoved {} -> False
    HandedOver {} -> False
    SessionStarted {} -> False
    GapMoved {} -> False
    GapSourced {} -> False
    GapSame {} -> False
    SpanStarted {} -> False
    SpanEnded {} -> False
    SpanBound {} -> False
    EpicMoved {} -> False
    TaskHead {} -> False
    TaskBaseChanged {} -> False
    Instructed {} -> False
    Launched {} -> False
    UserNeeded {} -> False
    UserNeededDone {} -> False
    StopgapSet {} -> False
    StopgapUnset {} -> False
    SliceAdded {} -> False
    SliceChanged {} -> False
    SliceDropped {} -> False
    SliceMoved {} -> False
    RequirementAdded {} -> False
    RequirementChanged {} -> False
    RequirementDropped {} -> False
    FedBack {} -> False
    ReviewerPlanted {} -> False
    ReviewerDropped {} -> False
    ReviewerMoved {} -> False
    ReviewGathered {} -> False
    CausesListed {} -> False
    CauseOwned {} -> False
    ShardPlanned {} -> False
    ShardDropped {} -> False
    FileDeferred {} -> False
    FileReviewed {} -> False
    FindingRaised {} -> False
    FindingTriaged {} -> False
    FindingVerified {} -> False
    VerifierPlanted {} -> False
    VerifiersPastCap {} -> False
    ConcernDropped {} -> False
    RequirementJudged {} -> False
    SelfResumed {} -> False
    Chief {} -> False

-- | The artifacts these lines log, each with its seq.
artifactsOf :: (Foldable t) => t Envelope -> [(Natural, Artifact)]
artifactsOf logged =
    [ (e.seq, artifact)
    | e <- toList logged
    , ArtifactLogged artifact _ _ _ _ <- [e.event]
    ]

-- | The user's words these lines instruct, a goal's too, each with its seq.
instructionsOf :: (Foldable t) => t Envelope -> [(Natural, Verbatim)]
instructionsOf logged =
    [ (e.seq, instruction.text)
    | e <- toList logged
    , Instructed instruction _ <- [e.event]
    ]

-- | The goals these lines set, each with its seq: the newest is last.
goalsOf :: (Foldable t) => t Envelope -> [(Natural, Verbatim)]
goalsOf logged =
    [ (e.seq, instruction.text)
    | e <- toList logged
    , Instructed instruction _ <- [e.event]
    , instruction.kind == GoalInstruction
    ]

-- | The words of each answer, then the user's own when chief relayed it.
answerTexts :: [Event] -> [Text]
answerTexts events =
    concat
        [replyWords reply : saidBy decider | Answered _ reply _ decider <- events]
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
                [(top, repo) | line <- toList logged, WorktreeMoved top repo <- [line.event]]
            )
        )

-- | The agents a run launched, in log order: of the events a replay keeps, so a voided launch is none.
launches :: [Event] -> [AgentLaunch]
launches kept = [launch | Launched launch <- kept]

-- | The spans these lines start, each with its id.
spansOf :: (Foldable t) => t Envelope -> [(SpanId, SpanStart)]
spansOf logged =
    [(SpanId e.seq, start) | e <- toList logged, SpanStarted start <- [e.event]]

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
    , SpanEnded ended ending _ _ <- [line.event]
    , ended == spanId
    ]
