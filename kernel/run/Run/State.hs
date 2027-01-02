{- | What a run knows, the pure readers of it, and why it refuses an event.
"Run.Fold" folds it from the log.
-}
module Run.State (
    RunState (..),
    Agreed (..),
    Untriaged (..),
    Worker (..),
    WorkerNode (..),
    nodeSlice,
    Answer (..),
    Round (..),
    Refusal (..),
    Break (..),
    openGaps,
    openNeeds,
    spanNode,
    spanOpen,
    isSpan,
    shape,
    planSettled,
    rungOf,
    correction,
    ScopedFan (..),
    fanAt,
    fanIn,
    currentFan,
    pendingId,
    heldAnswer,
    given,
    pendingAt,
    parkedFor,
    askingChildren,
    askedAt,
    nodeName,
    recordedPr,
    recordedPrUrl,
    standingOf,
    over,
    fuelOf,
    verifiedOf,
    goalOf,
    currentGoal,
    isCurrentGoal,
    movableAt,
    autonomousNow,
    besidesMode,
) where

import Control.Applicative ((<|>))
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time (UTCTime)
import Engine.Graph.Flow (Name (..), ScopePath)
import Engine.Graph.Graph (
    Cap (..),
    Metered (..),
    Node (..),
    Place (..),
    placeName,
 )
import Engine.Graph.Step (EventName (..))
import Engine.Graph.Stored.AgentRole (AgentRole)
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Plan.Work qualified as Work
import Engine.Run.Rung qualified as Role (Rung (..))
import Engine.Run.Stored.Child (Stop, StopCause)
import Engine.Run.Stored.Event (Note, Start (..))
import Engine.Run.Stored.Principal (principalPlan, principalShape)
import Facts.Gaps.Api (Closure, GapSource, Tracked (..))
import Facts.Gaps.Api qualified as Gap
import Facts.Notes.Api (
    Bound (..),
    Instruction (..),
    InstructionKind (..),
    Memory,
    Movable,
    NoMerge,
    Stopgap (..),
    StopgapAt,
 )
import Facts.Notes.Api qualified as Note
import Facts.Planning.Api (Correction)
import Facts.Questions.Api (
    Above,
    Asker (..),
    Asking (..),
    Decider,
    Kind,
    Need,
    Pending (..),
    Proposal (..),
    Question (..),
    Ruling,
    Waits (..),
 )
import Facts.Questions.Api qualified as Ask
import Facts.Requirements.Api (Requirements)
import Facts.Requirements.Api qualified as Requirement
import Facts.Review.Api (
    FindingId,
    Lane,
    ReviewerWork,
    Slot,
    Tiered (..),
    VerifierGroup,
    VerifierWork,
 )
import Facts.Review.Api qualified as Log
import Facts.Review.Api qualified as Reviewer
import Facts.Roadmap.Api (Roadmap)
import Facts.Roadmap.Api qualified as Roadmap (Refusal)
import Facts.Workgraph.Api (Epic, SliceWork, TaskWork, fanOf)
import Facts.Workgraph.Api qualified as Epic
import Facts.Workgraph.Api qualified as Task
import GHC.Records (HasField (..))
import Numeric.Natural (Natural)
import Run.Lifecycle (Barred (..), Standing (..))
import Run.Role qualified as Role
import Shared.Stored.Artifact (Uri)
import Shared.Stored.FlowName (LedFlow (Fleet))
import Shared.Stored.Fuel (Fuel (..), unrecorded)
import Shared.Stored.Id (
    AgentId (..),
    EventId (..),
    EventRef (..),
    RunId,
    SliceId,
    SpanId (..),
 )
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (
    DraftPr (..),
    EpicName,
    NonBlank,
    Picks (..),
    PlanCall (ParentDecided),
    RunFlow (Leads),
    Shape (..),
    TaskId,
    Url,
    parsePrUrl,
    runFlowName,
    urlText,
 )
import Shared.Stored.Text (OneLine, Verbatim, oneLineText)
import Shared.Stored.Tier (Tier (Archive))

data RunState = RunState
    { run :: RunId
    , start :: Start
    , at :: Node
    , fuel :: Maybe Fuel
    -- ^ 'Nothing' until recorded: 'fuelOf' reads the default meanwhile.
    , rounds :: Map Name (NonEmpty Round)
    -- ^ The rounds so far of each loop the run is inside, oldest first.
    , seen :: Set EventId
    , stopped :: Maybe (Stop StopCause)
    -- ^ The stop the run stands at, until a reopen: 'Run.Fold.applyEvent' alone writes it.
    , refused :: Maybe Note
    -- ^ The refusal logged last, until the next event.
    , pending :: [Pending]
    -- ^ Oldest first.
    , everAsked :: Set QId
    -- ^ Every question asked, open or closed: a retried ask is refused, so it is never ruled twice.
    , askedOn :: Map QId (Set EventId)
    {- ^ Every id of the line here that asked each question: a hook's line goes
    by its digest and by its seq. 'Run.Fold.append' alone writes it.
    -}
    , meters :: Map Metered Natural
    {- ^ What the run spent of each capped step's budget since it entered the
    innermost loop around the step's state, or extended it: none spent is absent.
    -}
    , askedHere :: [Question]
    {- ^ The questions asked since the run last moved, oldest first: advice asks a step's
    question once. A stuck loop's Stuck question stays to the end of its round
    ('Run.Fold.askedAfter'), so it too is asked once. Also emptied when a question uses up its step's budget, so the
    question whether to go on is asked after that, whatever was asked before.
    An extend drops only that go-on question, so it may be asked once more.
    -}
    , rulings :: [Ruling]
    -- ^ Every ruling the run made, oldest first: @show@ and the hand-back list them (law Audit).
    , answers :: [Answer]
    -- ^ Every forwarded question answered from above, oldest first: @show@ lists them.
    , gaps :: [(Natural, Tracked)]
    {- ^ Every gap the run logged with its line's seq, and where its fix
    stands, oldest first: @show@ lists them, @state void@ and @state gap@ take the seq.
    -}
    , drafted :: Maybe DraftPr
    -- ^ The draft PR the run recorded last: its url when GitHub is not read.
    , untriaged :: [Untriaged]
    -- ^ The workers' hand-backs the run has yet to ask as its own question, oldest first.
    , workers :: [Worker]
    {- ^ The agents spawned that have yet to return, oldest first: the run
    hands back after them. The agent children of the run's 'Run.Fold.ledger'. Each
    open span is one, whatever its role: a reader that waits counts those
    of the roles it waits on.
    -}
    , agentEnded :: Maybe AgentId
    {- ^ The agent leading this child run that stopped with no hand-back: a
    fresh one resumes the run from its notes. None once a step moves it again.
    -}
    , published :: Maybe Url
    {- ^ The PR @ready@ recorded last: the url of a run that skipped its draft
    by override, as a retry does, when GitHub is not read.
    -}
    , fans :: Map ScopedFan TaskWork
    -- ^ Each fan-out's tasks and child runs, by its name in its scopes: none before its breakdown.
    , slices :: SliceWork
    -- ^ The engineer's slices, their workers and merges: one plan per run, none before its first slice.
    , requirements :: Requirements
    -- ^ What the run's work must meet, by id, the dropped ones' tombstones among them.
    , reviewers :: ReviewerWork
    -- ^ A review run's reviewers and their workers: none before the first is planted.
    , verifiers :: VerifierWork
    -- ^ A pr-review run's verifier groups and their workers: none before triage is done.
    , grouping :: [Either Lane (NonEmpty RequirementId)]
    {- ^ What the reviewers the last @review_plan.done@ plants ('Run.Fold.planting') stand
    for ('Run.Fold.seatOf'): the reviewers' await holds until each is planted. This
    kernel writes them before the outcome, in its write; an older one wrote
    them after it.
    -}
    , tiered :: Maybe Tiered
    -- ^ A review run's tier and diff facts, recorded last at @review_plan@: none before.
    , judgement :: Maybe Picks
    {- ^ A review run's findings and verdicts, derived at @triage@ from its
    decisions and the outcome's ('Run.Fold.picksFrom'): none before.
    -}
    , assessment :: Maybe NonBlank
    {- ^ The review lead's assessment its @hand_back.done@ gave, which the
    posted review shows: none before the hand-back, or when it gave none.
    -}
    , review :: Log.ReviewLog
    -- ^ A review run's sources, shards, coverage and findings, as its review events logged them.
    , endedUnreported :: Map SliceId (Maybe Text)
    {- ^ The slices whose worker's span ended with no hand-back, and no
    worker or move of the slice recorded since, each with the worker's
    closing message, if it left one: @state next@ asks the lead to pipe the
    hand-back in.
    -}
    , agents :: Map SpanId AgentId
    -- ^ Each span's agent, as its @span_bound@ told: a resumed worker is sent to it.
    , stoppedSpans :: Set SpanId
    {- ^ The sent spans whose resume the kernel stopped waiting on
    (@reviewer_stopped@), each the reviewer's latest sent worker then: its
    agent is never resumed again, even when its continuation never started.
    -}
    , endedNoHandback :: [Worker]
    {- ^ The workers whose span ended with no hand-back, oldest first: a
    real hand-back may still replace that end ('Run.Fold.endSpan'), with a closing
    message or without one. None once the lead's session restarts.
    -}
    , ticket :: Maybe Url
    -- ^ The ticket @ticket@ recorded last: the url an architect run names at its end.
    , epics :: Map EpicName Epic
    -- ^ The epics the run opened, by name, each at its stage: none before its @epic_opened@.
    , instructions :: Map Natural Instruction
    -- ^ The user's instructions in force, by the seq that logged each: one replaced is gone.
    , needs :: Map Natural Need
    -- ^ What the user has yet to do by hand, by the seq that logged each: one done is gone.
    , stopgaps :: Map StopgapAt Stopgap
    {- ^ Each stopgap in force, its newest value: the store's @stopgaps@ table.
    Nothing the run decides reads it.
    -}
    , corrections :: Map Natural Correction
    -- ^ Every correction an @adjust@ or a @plan_changed@ recorded, by its line's seq: 'correction' reads the current one.
    , began :: UTCTime
    -- ^ When its first line was logged.
    , memory :: Memory
    -- ^ What the run may hand a fresh agent, and where each line of it stands.
    , agreed :: Agreed
    -- ^ What the user confirmed of the plan round: the 10x's next round plans anew.
    , planHolds :: Bool
    {- ^ A plan change (@plan_changed@) holds back every slice and task not
    begun, until the run is at the await that works the new plan's. Work
    begun before it goes on.
    -}
    , roadmap :: Roadmap
    -- ^ The items chief builds, in order, and how far each came: none before the first is added.
    }
    deriving stock (Eq, Show)

{- | What the user confirmed of a plan round: nothing yet, the architect's
prompt (@brief.written@) or a design it adopted back into its
talk (@adopt.done@), or the plan (@confirm.confirmed@). A plan change
(@plan_changed@) leaves 'BriefAgreed': the run talks with the user again,
and a child spawned before stays bound.
-}
data Agreed = NothingAgreed | BriefAgreed | PlanAgreed
    deriving stock (Eq, Show, Enum, Bounded)

-- | A worker's hand-back left to triage: its line's seq, which @state void@ takes, its worker's role and its line 1.
data Untriaged = Untriaged {seq :: Natural, role :: AgentRole, line :: OneLine}
    deriving stock (Eq, Show)

{- | A worker at work: its role and that role's family, the seq of the
@span_started@ that opened it, its span's id ('SpanId'), and the node its
brief names. A fan waits on its family; a hand-back names its role.
-}
data Worker = Worker
    { role :: AgentRole
    , family :: AgentRole
    , spawnedAt :: Natural
    , node :: WorkerNode
    }
    deriving stock (Eq, Show)

{- | The plan node a worker's brief names: a slice, its job's worker's
('Slice.sliceWorked'), a reviewer, a reviewer's ('Reviewer.briefSlot'),
a verifier group, a verifier's ('Verifier.briefGroup'), or none, any other
worker's or a brief naming no node of the plan.
-}
data WorkerNode
    = OnSlice SliceId
    | OnReviewer Slot
    | OnVerifier VerifierGroup
    | OnNoNode
    deriving stock (Eq, Show)

-- | The slice a worker on this node works, if it works one.
nodeSlice :: WorkerNode -> Maybe SliceId
nodeSlice = \case
    OnSlice slice -> Just slice
    OnReviewer _ -> Nothing
    OnVerifier _ -> Nothing
    OnNoNode -> Nothing

{- | A forwarded question, the answer that came down for it, the state the
question was asked at, and who decided the answer.
-}
data Answer = Answer
    { about :: Question
    , given :: Reply
    , step :: StateName
    , decider :: Decider
    }
    deriving stock (Eq, Show)

{- | One round of a loop: the seq of the line that opened it, and what went
wrong in it, which the stuck rule compares two of. The seq is kept for the
store's @loop_rounds@ (#552 s9, D9) and for the 'correction' an @adjust@'s
line opens a round with: no line names the round it opens,
and a loop restarted at its first round looks, from its rounds alone, like
one left as it was.
-}
data Round = Round {opened :: Natural, found :: Set Problem}
    deriving stock (Eq, Show)

data Refusal
    = -- | The log's first line is not @started@.
      NotStarted
    | StartedTwice
    | OtherRun RunId
    | -- | The run's standing takes the event no more ("Run.Lifecycle").
      Barred RunId Barred
    | -- | The flow has no edge on this event where the run is.
      NoEdge Node EventName
    | -- | The run's Fuel never skips this step.
      NotSkippable Name
    | -- | The event would spend past its step's cap, which allows this many at the run's Fuel.
      OutOfBudget Cap Natural
    | -- | A move off a group's 'Engine.Graph.Flow.Await' while this many of its children have yet to hand back.
      StillOpen Natural
    | -- | An @extend@ where no budget the user may extend holds the run.
      NothingToExtend
    | -- | An override names a state the flow does not have, or more than one.
      NoSingleState StateName
    | {- | A plan change in these words where there is none to change: the
      flow has no @adjust@ step, or the run logged no plan or design yet.
      -}
      NothingToReplan Verbatim
    | -- | A worker for a slice while a plan change holds it ('planHolds').
      SliceHeld SliceId
    | -- | An agent or child run for a task while a plan change holds it ('planHolds').
      TaskHeld TaskId
    | -- | The question was asked already, whether pending or closed.
      AskedTwice QId
    | NotPending QId
    | -- | Forwarded already: only its answer is left.
      AlreadyForwarded QId
    | -- | An answer to a question the run never forwarded.
      NotForwarded QId
    | -- | Parked: only its answer is left.
      IsParked QId
    | -- | Another answer to a question answered already with this one.
      AnsweredOtherwise QId Reply
    | -- | The run's row of 'Facts.Questions.Logic.Authority.authority' does not allow it.
      NotAllowed Ask.Refusal
    | -- | A forward or answer naming another than whoever started the run.
      NotAbove QId Above
    | -- | A ruling whose basis names a line this run never logged.
      UnknownBasis QId EventId
    | FanRefused Task.Refusal
    | SliceRefused (Work.SpanRefusal SliceId)
    | -- | The plan is drawn as no slice: @slice@ needs one at least.
      NoSlice
    | RequirementRefused Requirement.Refusal
    | ReviewerRefused Reviewer.ReviewerRefusal
    | {- | A verifier of this group spawned on a prompt that is not the brief
      @state brief@ prints ('Verifier.unbriefed'): refused as it starts, and
      logged as a refused spawn, never as a span.
      -}
      VerifierUnbriefed VerifierGroup
    | ReviewRefused Log.Refusal
    | -- | A pick or triage, the event named, no verdict of which judges these live requirements at their version now.
      Unjudged EventName (NonEmpty RequirementId)
    | {- | Requirement groups that are no partition of the live requirements,
      or past the cap: the live requirements, then why.
      -}
      Ungroupable [RequirementId] (Requirement.GroupingRefusal RequirementId)
    | -- | A child's event no fan-out holds, or a task added, where the run is at no fan-out's state and has none.
      NotAtFan
    | -- | A void naming no line the run replays: no such seq, a line voided already, or a void.
      NotVoidable Natural
    | -- | A void of the run's @started@ line, by its seq: the log without it has no run.
      StartVoided Natural
    | {- | A void of this seq leaves a log that does not replay: why the first
      line in its way refuses, then the lines to void before it, oldest first.
      -}
      VoidBreaks Natural Refusal (NonEmpty Natural)
    | {- | A gap's status or source event naming a seq whose line is no gap
      of the run: the seq, the change, and the run's open gaps.
      -}
      UnknownGap Natural Gap.GapChange [EventRef]
    | {- | A status event for the gap of this seq, which closed already so:
      its source, which a gap that came back keeps.
      -}
      GapClosed EventRef GapSource Closure
    | {- | A status change for the gap of this ref, which is linked to the
      root named so: the root moves for it, and it links nowhere else. The
      fold cannot see the root's run: @state gap@ refuses it across runs
      ('Facts.Gaps.Logic.Cluster.linkedTo').
      -}
      GapLinked EventRef EventRef Gap.StatusChange
    | {- | A link of the gap of this ref, which has a fix proposed in this PR
      so: only an open gap links.
      -}
      GapPending EventRef Uri
    | -- | The end of a span that is not open: never started, ended already, or lost to a restart.
      SpanNotOpen SpanId
    | EpicRefused Epic.EpicRefusal
    | {- | A @replaces@ naming a seq that logged no instruction in force: none,
      one replaced already, or the autonomous mode's, which only a rule or a
      newer mode line replaces. The seq, the new instruction's kind, and the
      seqs of those in force but the mode's: a mistyped seq must not end it.
      -}
      NoActiveInstruction Natural InstructionKind [Natural]
    | {- | A need's @done@ naming a seq that logged no open need: none, or one
      done already. The seq, and the run's open needs.
      -}
      NoOpenNeed Natural [EventRef]
    | {- | A @retiered@ naming a seq of this run that logged no live note or
      artifact and no instruction in force: none, or one voided or replaced.
      Then the seqs of the instructions in force, which no table of the store holds.
      -}
      UnknownItem RunId Natural [Natural]
    | -- | A @retiered@ of the line at this seq to a tier 'Facts.Notes.Logic.Tiers.tiersFor' does not let it take.
      TierRefused Natural (NonEmpty Bound) Tier
    | -- | A @retiered@ that puts the line at the first seq under the one at the second, where it may not stand.
      MergeRefused Natural Natural NoMerge
    | RoadmapRefused Roadmap.Refusal
    | -- | The autonomous mode's line, or chief's own fact about a roadmap item, in a run that is not chief's.
      NotChiefsRun
    | {- | A void of this seq puts the autonomous mode's line at the second seq
      back in force: only the user's own words turn the mode on.
      -}
      RevivesMode Natural Natural
    deriving stock (Eq, Show)

-- | Why a log less a voided line does not replay.
data Break
    = -- | No kept line starts the run: the voided line is its @started@ line.
      StartGone
    | -- | The kept line at this seq refuses so without the voided one.
      BreaksAt Natural Refusal
    deriving stock (Eq, Show)

-- | The run's open gaps, each as @run:seq@ names it.
openGaps :: RunState -> [EventRef]
openGaps state =
    [EventRef state.run n | (n, tracked) <- state.gaps, Gap.isOpen tracked.status]

-- | The run's open needs, each as @run:seq@ names it.
openNeeds :: RunState -> [EventRef]
openNeeds state = map (EventRef state.run) (Map.keys state.needs)

{- | The plan node the span's worker works, as its brief names it
('Worker'): while the span is open, or a hand-back may still replace its
end. Nothing for any other span.
-}
spanNode :: RunState -> SpanId -> Maybe WorkerNode
spanNode state span' = (.node) <$> find (isSpan span') (state.workers <> state.endedNoHandback)

-- | The span is open: its worker has yet to end it.
spanOpen :: RunState -> SpanId -> Bool
spanOpen state span' = any (isSpan span') state.workers

isSpan :: SpanId -> Worker -> Bool
isSpan ended worker = SpanId worker.spawnedAt == ended

-- | What the run does to its PR: its start's.
shape :: RunState -> Shape
shape state = principalShape state.start.principal

-- | The run's plan needs no confirm from the user: its parent decided it.
planSettled :: RunState -> Bool
planSettled state = principalPlan state.start.principal == ParentDecided

-- | The rung the run's questions climb from: the role that leads its flow stands on it.
rungOf :: RunState -> Role.Rung
rungOf state = (Role.role (runFlowName state.start.flow)).rung

{- | The correction the current plan round is for: the latest @adjust@'s or plan change's, while
the loop round it opened is still the run's. Its line opens a round of the
loop it goes back round, so leaving that loop, or entering it anew, leaves
none.
-}
correction :: RunState -> Maybe Correction
correction state =
    fmap snd . Map.lookupMax . Map.filterWithKey (\n _ -> openedRound n) $
        state.corrections
  where
    openedRound n = any (any ((== n) . (.opened))) state.rounds

{- | A fan-out inside the scopes it sits in: two scoped copies of one
fan-out are two, each with its own tasks and children.
-}
data ScopedFan = ScopedFan {scope :: ScopePath, fan :: Name}
    deriving stock (Eq, Ord, Show)

-- | The fan-out the run is at: at its breakdown, its own state or its merge.
fanAt :: Node -> Maybe ScopedFan
fanAt = \case
    At place -> ScopedFan place.scope <$> fanOf place.name
    Out -> Nothing
    Exit -> Nothing

-- | A fan-out's tasks and children: empty before its breakdown.
fanIn :: Map ScopedFan TaskWork -> ScopedFan -> TaskWork
fanIn fans fan = Map.findWithDefault Work.empty fan fans

-- | The fan-out the run is at, and an empty one at any other state.
currentFan :: RunState -> TaskWork
currentFan state = maybe Work.empty (fanIn state.fans) (fanAt state.at)

pendingId :: Pending -> QId
pendingId pending = pending.asking.question.qid

-- | The answer from above the run holds to this question, if it was answered.
heldAnswer :: RunState -> QId -> Maybe Reply
heldAnswer state qid = (.given) <$> find ((== qid) . (.about.qid)) state.answers

-- | Each question the run ruled on or had answered from above, with its kind and answer: a ruling's is an option chosen.
given :: RunState -> [(QId, Kind, Reply)]
given state =
    [ (ruling.qid, ruling.kind, Chose (oneLineText ruling.proposal.answer))
    | ruling <- state.rulings
    ]
        <> [(answer.about.qid, answer.about.kind, answer.given) | answer <- state.answers]

-- | The question pending under this id, if one is.
pendingAt :: RunState -> QId -> Maybe Pending
pendingAt state qid = find ((== qid) . pendingId) state.pending

-- | Why the question is parked, if it is.
parkedFor :: RunState -> QId -> Maybe OneLine
parkedFor state qid =
    pendingAt state qid >>= \pending -> case pending.waits of
        ForLater why -> Just why
        ForTriage -> Nothing
        ForAnswer -> Nothing

-- | The children whose question is still open, in triage or with the user: none of their tasks is retried.
askingChildren :: RunState -> [RunId]
askingChildren state = [run | pending <- state.pending, ChildRun run <- [pending.asking.from]]

-- | The state a question asked now is asked at, inside its scopes; past the end, the port's name.
askedAt :: RunState -> StateName
askedAt state = nodeName state.at

-- | A node's state, inside its scopes; past the end, the port's name.
nodeName :: Node -> StateName
nodeName = \case
    At place -> placeName place
    Out -> StateName "out"
    Exit -> StateName "exit"

-- | The PR the run recorded last: the one it published, else its draft.
recordedPr :: RunState -> Maybe Url
recordedPr state = state.published <|> (.url) <$> state.drafted

{- | 'recordedPr' when it is a GitHub PR URL. Nothing for a draft that only
names a word, as @draft.done local@ records.
-}
recordedPrUrl :: RunState -> Maybe Url
recordedPrUrl state = parsePrUrl . urlText =<< recordedPr state

standingOf :: RunState -> Standing
standingOf state = case (state.stopped, state.at) of
    (Just stop, _) -> RunStopped stop
    (Nothing, At _) -> RunActive
    (Nothing, Out) -> RunFinished
    (Nothing, Exit) -> RunFinished

-- | The run stopped, or left its flow.
over :: RunState -> Bool
over state = case standingOf state of
    RunActive -> False
    RunStopped _ -> True
    RunFinished -> True

fuelOf :: RunState -> Fuel
fuelOf state = fromMaybe unrecorded state.fuel

-- | The review's findings with a verdict: none is checked again.
verifiedOf :: RunState -> Set FindingId
verifiedOf state = Map.keysSet state.review.verifications

{- | The run's goal: the newest instructed goal in force, word for word, by
its seq, if any.
-}
goalOf :: RunState -> Maybe (Natural, Verbatim)
goalOf = listToMaybe . goalsOf

-- | The instructed goals in force, each word for word by its seq, newest first.
goalsOf :: RunState -> [(Natural, Verbatim)]
goalsOf state =
    [ (n, text)
    | (n, Instruction GoalInstruction text _) <- Map.toDescList state.instructions
    ]

-- | 'Note.autonomousNow' of the run.
autonomousNow :: RunState -> Maybe Natural
autonomousNow state = Note.autonomousNow state.instructions

-- | 'Note.besidesMode' of the run.
besidesMode :: RunState -> Map Natural Instruction
besidesMode state = Note.besidesMode state.instructions

{- | The goal the run works towards: its newest in force that is not
archived, word for word, by its seq, if any.
-}
currentGoal :: RunState -> Maybe (Natural, Verbatim)
currentGoal state = find ((/= Just Archive) . tierOf . fst) (goalsOf state)
  where
    tierOf = Note.tierAt state.memory

{- | The tier of each live line that has one, by its seq: a voided or replaced
one is absent, and so is an unsorted one.
-}
instance HasField "tiers" RunState (Map Natural Tier) where
    getField state = Note.tiers state.memory

isCurrentGoal :: RunState -> Natural -> Bool
isCurrentGoal state n = Just n == fmap fst (currentGoal state)

{- | What the line at this seq is to a retier, as the run stands before the
move: none where it logged no live item or instruction in force. What stands
under a line moves with it, so its bounds count too.
-}
movableAt :: RunState -> Natural -> Maybe Movable
movableAt state n
    | Map.member n state.instructions || Map.member n state.memory.items =
        Just (Note.movable (mapMaybe boundOf (n : Note.standingUnder state.memory n)))
    | otherwise = Nothing
  where
    boundOf seq' = case Map.lookup seq' state.instructions of
        Just instruction -> instructionAs seq' instruction.kind
        Nothing -> Note.itemBound state.began state.memory seq'
    instructionAs seq' = \case
        GoalInstruction -> aGoal seq'
        ScopeInstruction -> Just Rule
        RuleInstruction -> Just Rule
        PermissionInstruction -> Just Rule
        -- The mode stays on in either tier: 'autonomousNow' reads no tier.
        AutonomousInstruction -> Just Rule
    aGoal seq' = case (state.start.flow == Leads Fleet, isCurrentGoal state seq') of
        (True, True) -> Just CurrentFleetGoal
        (True, False) -> Nothing
        (False, True) -> Just CurrentGoal
        (False, False) -> Just Rule
