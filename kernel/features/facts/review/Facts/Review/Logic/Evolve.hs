{-# LANGUAGE PatternSynonyms #-}

{- | A review run's reviewers as a kind of work ("Engine.Plan.Work"): a
slot per node, a reviewer on a shard ("Facts.Review.Data.Stored.Slot"), each a span of
the lead's session. Every slot starts at once, waiting on none.

A reviewer moves Planned, Running, then Done or Failed, read off its
workers alone: no status is recorded. Its workers move by their spans, each
span a worker ('sent'), or by the lead's record when a hook missed one
('moved'); a move the lead records twice holds. Done once a worker
completed it, it is then settled. Failed once it took its cap of workers in
all, none running and none completed: it settles as dropped ('unsettled').

The kernel's rule plants the locked reviewers, one per lane on each shard,
or on each pair of shards for a paired lane ("Facts.Review.Logic.Seed.Reach"),
and the lead's requirement groups one reviewer each, on seams or the only
shard. A locked reviewer is never dropped. A regroup drops the live group
reviewers and plants one per new group, numbered past every group the plan
ever had, so no id comes back.
-}
module Facts.Review.Logic.Evolve (
    kind,
    roleOf,
    ReviewerRefusal (..),
    planted,
    PastCap (..),
    SlotEdit (..),
    pastCap,
    shardsFit,
    unplanned,
    dropped,
    planting,
    skippingTests,
    liveSlots,
    Duty (..),
    duties,
    briefPrefix,
    briefSlot,
    sent,
    spent,
    spanned,
    continued,
    continues,
    lastSent,
    resuming,
    ended,
    replaced,
    moved,
    recorded,
    holds,
    sendable,
    unsettled,
    failed,
    Lifecycle (..),
    lifecycle,
    reviewerLine,

    -- * For task owners: import these from their home, then drop them here
    ReviewerWork,
    Refusal,
    pattern Planned,
) where

import Control.Monad ((<=<))
import Data.Bifunctor (first)
import Data.Either (fromRight, rights)
import Data.Foldable (find, toList)
import Data.List (genericLength, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void, absurd)
import Engine.Graph.Flow (AgentRole)
import Engine.Plan.Work (
    AsSpan (..),
    Attempt (..),
    Closed (..),
    Edit (Add),
    Ending (Completed),
    InFlight (..),
    Kind (..),
    Origin (Continued, Sent),
    Releases (..),
    Respawns (..),
    Settling (..),
    SpanRefusal (SpanGraph),
    Work (breakdown),
 )
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Principal (ChildTask (..))
import Engine.Run.Stored.Span (SpanEnding, Told)
import Facts.Review.Data.Derived.ReviewLog (OrderedShard (..))
import Facts.Review.Data.Derived.Work (ReviewerWork)
import Facts.Review.Data.Stored.Reviewer (
    Lane (..),
    LockedReviewer,
    Reviewer (..),
    ReviewerId (..),
    laneOf,
    laneText,
    originText,
    spawnable,
 )
import Facts.Review.Data.Stored.ReviewerMove (ReviewerMove (..))
import Facts.Review.Data.Stored.Shard (ShardScope (..))
import Facts.Review.Data.Stored.Slot (
    Placed (..),
    Slot (..),
    parseSlot,
    placedSlot,
    slotText,
 )
import Facts.Review.Data.Stored.Slot qualified as Slot
import Facts.Review.Data.Stored.Source (SourceOrigin (..))
import Facts.Review.Data.Stored.Tier (Tier (..))
import Facts.Review.Logic.Roles qualified as Roles
import Facts.Review.Logic.Seed (Reach (..), readings, shardsPerReviewer)
import Numeric.Natural (Natural)
import Shared.Stored.Fuel (Fuel, PerFuel (..), atFuel)
import Shared.Stored.Id (SpanId, newShardId, seamsShard)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.Words (tshow)

{- | The role a reviewer runs as: a lane's own role, or the requirement
reviewer for a group. Each is in the kind's worker's family.
-}
roleOf :: ReviewerId -> AgentRole
roleOf = \case
    LaneId lane -> Roles.laneRole lane
    GroupId _ -> Roles.groupRole

{- | A slot per node, as a span. Its caps by Fuel: live slots per plan
('pastCap'). At every Fuel: 4 workers in all, the first included, and at
most 24 workers at once ('sendable').
-}
kind :: Kind AsSpan Slot Placed Void
kind =
    Kind
        { noun = "reviewer"
        , workers = Set.singleton Roles.reviewer
        , runsAs =
            AsSpan
                { respawns = MaxAttempts 4
                , perPlan = PerFuel {low = 8, balanced = 24, max = 80}
                , inFlight = AtMost 24
                }
        , key = placedSlot
        , -- A reviewer waits on none: every slot starts with the first (#838).
          after = const []
        , buildsOn = const []
        , withAfter = const id
        , -- A span is no child run: no child takes a reviewer.
          childNode = const Untasked
        , settles = absurd
        , finishedAs = OnceIdle
        , enables = absurd
        , releases = OnDoneOrDrop
        , seed = []
        }

-- | Why a reviewer's event is refused.
data ReviewerRefusal
    = -- | A locked reviewer's slot: the kernel's rule seeded it, so it is never dropped.
      KeptLocked Slot
    | SpanRefused (SpanRefusal Slot)
    deriving stock (Eq, Show)

{- | A slot planted at seq @n@ joins the plan, last: refused under an id the
plan has or had. No cap refuses it here:
'pastCap' is checked as the plants are recorded, so a log planted past
today's cap still replays.
-}
planted ::
    Natural -> Placed -> ReviewerWork -> Either ReviewerRefusal ReviewerWork
planted n placed = first (SpanRefused . SpanGraph) . Work.edit kind (Add n placed)

-- | An edit of the plan's slots, which the run logs as an event.
data SlotEdit = PlantSlot Placed | DropSlot Slot
    deriving stock (Eq, Show)

-- | A plan of this many live slots, past its cap at the run's Fuel.
data PastCap = PastCap {slots :: Natural, cap :: Natural}
    deriving stock (Eq, Show)

{- | The plan these reviewers' events leave, past the cap of live slots at
this Fuel: checked as they are recorded, never in the fold.
-}
pastCap :: Fuel -> [SlotEdit] -> ReviewerWork -> Maybe PastCap
pastCap fuel edits work = case compare slots (toInteger cap) of
    GT -> Just (PastCap (fromInteger slots) cap)
    EQ -> Nothing
    LT -> Nothing
  where
    cap = atFuel fuel kind.runsAs.perPlan
    slots =
        genericLength (Work.nodesOf kind work)
            + genericLength [() | PlantSlot _ <- edits]
            - genericLength [() | DropSlot _ <- edits]

{- | The most shards a fresh plan of these locked lanes and groups may have
within the cap at this Fuel, as 'planting' plants it, paired lanes on two
shards a slot: one shard alone, or named shards and 'seamsShard'. None
when even one shard is past the cap.
-}
shardsFit :: Fuel -> [LockedReviewer] -> [NonEmpty RequirementId] -> Natural
shardsFit fuel locked groups =
    genericLength (takeWhile fits [1 .. 2 * atFuel fuel kind.runsAs.perPlan])
  where
    -- A paired lane's slot reads two shards, so past twice the cap no plan fits.
    fits count =
        isNothing
            (pastCap fuel (planting (freshPlan count) locked groups Work.empty) Work.empty)
    freshPlan count =
        fmap
            (\shard -> OrderedShard (Slot.Planned shard) Whole)
            (NonEmpty.prependList (rights (map named [1 .. count - 1])) (seamsShard :| []))
    -- "s1", "s2": one word each, so every one is a shard id.
    named n = newShardId ("s" <> tshow (n :: Natural))

{- | A worker's record naming this slot, refused when the plan holds
reviewers but not this slot: checked as it is recorded, since the fold
skips it ('sent'). A run with no reviewer planted refuses none: a
review-lead working as another run's worker spawns reviewers its run never
planted.
-}
unplanned :: Slot -> ReviewerWork -> Maybe ReviewerRefusal
unplanned slot work = case (work.breakdown, Work.lookupNode kind work slot) of
    (Just _, Nothing) -> Just (SpanRefused (SpanGraph (Work.Unknown slot)))
    (Just _, Just _) -> Nothing
    (Nothing, _) -> Nothing

{- | A group's reviewer's slot leaves the plan, its id never used again:
refused for a locked reviewer's slot, or while its worker runs unstopped.
-}
dropped :: Slot -> ReviewerWork -> Either ReviewerRefusal ReviewerWork
dropped slot work = case slot.reviewer of
    LaneId _ -> Left (KeptLocked slot)
    GroupId _ -> first SpanRefused (Work.dropSpan kind slot work)

{- | The events that plant a review's plan, its shards in order each with
its scope ("Facts.Review.Logic.Log.shardOrder"): each live group reviewer
dropped, then on each shard in order a reviewer for each locked lane it
lacks there whose slots start on it ('readings') and that 'plants' on its
scope, and, on 'seamsShard', else on the only shard, one per group,
numbered past every group the plan ever had, so no id comes back. The
locked slots planted stay.
-}
planting ::
    NonEmpty OrderedShard ->
    [LockedReviewer] ->
    [NonEmpty RequirementId] ->
    ReviewerWork ->
    [SlotEdit]
planting shards locked groups work =
    [DropSlot slot | slot@Slot {reviewer = GroupId _} <- live]
        <> [PlantSlot (Placed reviewer shard) | (shard, reviewer) <- new]
  where
    live = liveSlots work
    kept = [slot | slot@Slot {reviewer = LaneId _} <- live]
    order = [shard.ref | shard <- toList shards]
    newOn shard scope =
        [ Locked reviewer
        | reviewer <- locked
        , let lane = laneOf reviewer
              reach = shardsPerReviewer lane
        , plants scope reach
        , shard `elem` map NonEmpty.head (readings reach order)
        , Slot (LaneId lane) shard `notElem` kept
        ]
            <> [ Grouped n group
               | shard == groupsOn
               , (n, group) <- zip [next ..] groups
               ]
    -- A plan of two or more shards holds seams ("Facts.Review.Logic.Log.planHolds").
    groupsOn =
        fromMaybe (NonEmpty.head shards).ref (find (== Slot.Planned seamsShard) order)
    new =
        [ (shard.ref, reviewer)
        | shard <- toList shards
        , reviewer <- newOn shard.ref shard.shardScope
        ]
    next =
        1
            + maximum
                (0 : [n | Slot {reviewer = GroupId n} <- live <> Set.toList work.dropped])

{- | Whether a lane of this reach starts slots on a shard of this scope: a
single lane ('skippingTests') skips a tests-only shard, a paired one reads
it beside its neighbour.
-}
plants :: ShardScope -> Reach -> Bool
plants scope reach = case (scope, reach) of
    (Whole, Single) -> True
    (Whole, Paired) -> True
    (TestsOnly, Single) -> False
    (TestsOnly, Paired) -> True

-- | The lanes a tests-only shard has no reviewer of ('plants'), as help and advice name them.
skippingTests :: Text
skippingTests =
    Text.intercalate
        ", "
        [ laneText lane
        | lane <- [minBound .. maxBound]
        , spawnable lane
        , not (plants TestsOnly (shardsPerReviewer lane))
        ]

-- | The plan's slots no drop took, in its order, done ones too.
liveSlots :: ReviewerWork -> [Slot]
liveSlots = map placedSlot . Work.nodesOf kind

{- | A duty a reviewer carries in a code or sensitive review: for a lane the
seed rule ("Facts.Review.Logic.Seed.lockedReviewers") left out, the Regressions
steps or asking for a test red before each bug fix; or, under an engineer
run, flagging what the diff adds that nobody asked for.
-}
data Duty = RegressionsSteps | RedFirstTest | UnaskedScope
    deriving stock (Eq, Show)

{- | The duties this slot's reviewer carries, by the review's research
origin and the plan's live slots, at code and sensitive alone. With no
regressions reviewer, the lowest live group's reviewer runs the Regressions
steps: a regroup numbers groups anew. With no tests reviewer, whoever runs
those steps asks for the red-first test. A review that inherited its
research from its parent engineer run has a plan to hold the diff to: the
lowest live group's reviewer checks the diff for unasked scope.
-}
duties :: Tier -> SourceOrigin -> [Slot] -> Slot -> [Duty]
duties tier origin live slot = case tier of
    DocsOnly _ -> []
    Code -> carried
    Sensitive -> carried
  where
    carried =
        [RegressionsSteps | slot `elem` firstGroup, not (onPlan RegressionsLane)]
            <> [RedFirstTest | slot `elem` stepsRunners, not (onPlan TestsLane)]
            <> [UnaskedScope | slot `elem` firstGroup, planned]
    planned = case origin of
        Inherited -> True
        Gathered -> False
    stepsRunners = case onLane RegressionsLane of
        [] -> firstGroup
        lanes -> lanes
    firstGroup = take 1 (sortOn (.reviewer) [s | s@Slot {reviewer = GroupId _} <- live])
    onPlan = not . null . onLane
    onLane lane = [s | s <- live, s.reviewer == LaneId lane]

-- | The line in a reviewer's brief, @Reviewer: <slot>@, names the slot it works.
briefPrefix :: Text
briefPrefix = "Reviewer:"

{- | The slot a worker of this family works, by its first @Reviewer: <slot>@
line. Only the line's first word counts: a lead copies the status line
@Reviewer: G1 (group of R1)@ ('reviewerLine'), and a slot holds no space.
-}
briefSlot :: AgentRole -> Text -> Maybe Slot
briefSlot = Work.briefNode kind briefPrefix (parseSlot <=< listToMaybe . Text.words)

{- | A worker's span started on the slot its brief names: its next attempt,
a respawn while another runs too, refused once the slot took its cap of
workers. A brief naming no slot of the plan moves none: a review-lead
working as another run's worker spawns reviewers the run never planted, and
an older log may hold such a span. The record of one is refused instead
('unplanned'). A span after the lead's record of the same spawn counts as
a second worker: the lead records one only when its hook missed it
('moved').
-}
sent ::
    Fuel -> Slot -> SpanId -> ReviewerWork -> Either ReviewerRefusal ReviewerWork
sent fuel reviewer span' work = case Work.lookupNode kind work reviewer of
    Just _ ->
        first
            SpanRefused
            ( Work.started
                kind
                fuel
                reviewer
                (Work.versionOf work reviewer)
                (Work.Sent span')
                work
            )
    Nothing -> Right work

-- | Why the slot takes no further worker, as 'sent' refuses one before its span is logged.
spent :: Fuel -> Slot -> ReviewerWork -> Maybe ReviewerRefusal
spent fuel reviewer work = case Work.lookupNode kind work reviewer of
    Just _ ->
        either (Just . SpanRefused) (const Nothing) $
            Work.admits kind fuel reviewer (Work.versionOf work reviewer) work
    Nothing -> Nothing

{- | A span on the slot as the fold takes it: 'sent', but a span 'sent'
refuses moves no reviewer. The hook refuses such a spawn as it starts, so
only an older log holds one, written under looser caps: it replays.
-}
spanned :: Fuel -> Slot -> SpanId -> ReviewerWork -> ReviewerWork
spanned fuel reviewer span' work = fromRight work (sent fuel reviewer span' work)

{- | The reviewer's worker that handed over last as span @old@, resumed as
continuation span @new@: its 'Work.continued' attempt. None for a slot the
plan lacks, or whose last worker is not @old@ handed over: the span works
on no slot.
-}
continued ::
    Fuel -> Slot -> SpanId -> SpanId -> ReviewerWork -> Maybe ReviewerWork
continued = Work.continued kind

{- | A reviewer's worker's span ended: @READY@ does the reviewer, @FAILED@
or @BLOCKED@ or no hand-back fails it, so a retry may follow, and a
question or an @AWAIT@ hands it over. A continuation span ends its own
attempt alone ('Work.continuationEnded'), never a successor's. A reviewer
the plan no longer holds moves none, nor one no worker of runs: the lead
recorded its hand-back first.
-}
ended ::
    Slot ->
    SpanId ->
    SpanEnding ->
    ReviewerWork ->
    Either ReviewerRefusal ReviewerWork
ended reviewer span' ending work = case ( Work.lookupNode kind work reviewer
                                        , Work.spanning work reviewer
                                        , continues work reviewer span'
                                        ) of
    (Just _, _, True) ->
        Right (Work.continuationEnded reviewer span' (Work.spanEnding ending) work)
    (Just _, True, False) ->
        first
            SpanRefused
            ( Work.ended
                kind
                reviewer
                (Work.versionOf work reviewer)
                (Work.spanEnding ending)
                work
            )
    (Just _, False, False) -> Right work
    (Nothing, _, _) -> Right work

-- | The span is a continuation of the reviewer's: one of its 'Work.continued' attempts.
continues :: ReviewerWork -> Slot -> SpanId -> Bool
continues work reviewer span' = any ((== Continued span') . (.origin)) (Work.attemptsOf work reviewer)

-- | The span of the reviewer's latest worker sent as a span: none when none was.
lastSent :: ReviewerWork -> Slot -> Maybe SpanId
lastSent work reviewer =
    listToMaybe
        [ span' | Attempt {origin = Sent span'} <- reverse (Work.attemptsOf work reviewer)
        ]

-- | The live reviewers whose resumed agent works now: their latest worker a continuation that runs.
resuming :: ReviewerWork -> [Slot]
resuming work =
    [ slot
    | slot <- liveSlots work
    , Attempt {life = Work.Runs, origin = Continued _} : _ <-
        [reverse (Work.attemptsOf work slot)]
    ]

{- | A reviewer's worker handed back so after its span ended with none: the
failure that end counted ('ended') ends as the hand-back says, so a
@READY@ does the reviewer.
-}
replaced :: Slot -> Told -> ReviewerWork -> ReviewerWork
replaced reviewer told = Work.amended reviewer (Work.toldEnding told)

{- | The lead's record of a reviewer's worker, when a hook missed it: sent,
or handed back with this token; or the kernel's stop of its resumed
worker, which halts it ('Work.halt'). Refused for a reviewer the plan
lacks. A move that holds already, the hook's or the lead's, leaves the work as it
is ('holds').
-}
moved ::
    Fuel ->
    Slot ->
    ReviewerMove ->
    ReviewerWork ->
    Either ReviewerRefusal ReviewerWork
moved fuel reviewer move work =
    first SpanRefused $ case move of
        ReviewerSent -> Work.sent kind fuel reviewer version work
        ReviewerHandedBack told _ -> Work.ended kind reviewer version (Work.toldEnding told) work
        ReviewerStopped -> first SpanGraph (Work.halt kind reviewer work)
  where
    version = Work.versionOf work reviewer

{- | The lead's record of a reviewer's worker as the fold takes it: 'moved',
but a worker past the slot's cap of workers moves none, as 'spanned': not
its send, nor its hand-back once every counted worker ended. The shell
refuses such a record as the lead makes it ('moved'), so only an older log
holds one, written under looser caps: it replays. A log from before a
resumed worker worked its slot ('continued') may record that worker's
send after its continuation did the slot: that send moves none either.
-}
recorded ::
    Fuel ->
    Slot ->
    ReviewerMove ->
    ReviewerWork ->
    Either ReviewerRefusal ReviewerWork
recorded fuel reviewer move work = case (move, moved fuel reviewer move work) of
    (ReviewerSent, Left (SpanRefused (Work.OutOfAttempts _ _))) -> Right work
    (ReviewerSent, Left (SpanRefused (Work.VersionDone _ _)))
        | Attempt {origin = Continued _} : _ <- reverse (Work.attemptsOf work reviewer) ->
            Right work
    (ReviewerHandedBack _ _, Left (SpanRefused (Work.EndedAlready _ _)))
        | Just (AttemptsSpent _) <- closedAt fuel work reviewer -> Right work
    (_, result) -> result

{- | The move holds already on a live reviewer, so recording it again logs
nothing. A reviewer the plan lacks holds nothing: the record is refused.
-}
holds :: Fuel -> Slot -> ReviewerMove -> ReviewerWork -> Bool
holds fuel reviewer move work = moved fuel reviewer move work == Right work

{- | The slots to send a worker to now, in the plan's order: none of its
workers runs, none completed it, and it has not taken its cap of
workers. No more than the kind's 'inFlight' less the workers running.
-}
sendable :: Fuel -> ReviewerWork -> [Placed]
sendable fuel work =
    Work.inFlightRoom
        kind
        work
        [ placed
        | placed <- Work.ready kind [] work
        , isNothing (closedAt fuel work (placedSlot placed))
        ]

{- | The live slots the reviewers' await waits on, in the plan's order: those
not settled ('Work.unsettled'), less each that failed. A failed slot takes
no worker again ('sent' refuses one), so it settles as dropped, with no
event: its files stay uncovered. A spent slice does not settle so: it waits
on the lead.
-}
unsettled :: Fuel -> ReviewerWork -> [Slot]
unsettled fuel work = filter (not . failed fuel work) (Work.unsettled kind work)

{- | The slot failed: it takes no worker again, none of its workers runs and
none completed it.
-}
failed :: Fuel -> ReviewerWork -> Slot -> Bool
failed fuel work slot =
    not (Work.spanning work slot) && case closedAt fuel work slot of
        Just (AttemptsSpent _) -> True
        -- A reviewer's workers are capped in all, never per version: neither is reached.
        Just RetriesSpent -> True
        Just SuccessorsSpent -> True
        Just VersionCompleted -> False
        Nothing -> False

-- | Why the slot's live version takes no worker again at this Fuel, if it is closed.
closedAt :: Fuel -> ReviewerWork -> Slot -> Maybe Closed
closedAt fuel work slot = Work.closed kind fuel work slot (Work.versionOf work slot)

-- | Where a reviewer stands, in order.
data Lifecycle
    = -- | No worker of its live version runs or completed it.
      PlannedSlot
    | -- | A worker of it runs.
      Running
    | -- | A worker completed its live version.
      Done
    | -- | It took its cap of workers, none completed it, and none runs ('failed').
      Failed
    deriving stock (Eq, Ord, Show, Enum, Bounded)

lifecycle :: Fuel -> ReviewerWork -> Slot -> Lifecycle
lifecycle fuel work reviewer =
    case ( Completed `elem` Work.endingsAt work reviewer (Work.versionOf work reviewer)
         , Work.spanning work reviewer
         , failed fuel work reviewer
         ) of
        (True, _, _) -> Done
        (False, True, _) -> Running
        (False, False, True) -> Failed
        (False, False, False) -> PlannedSlot

-- | A slot as @state show@ and @state tasks@ list it: @blockers\@api (locked, deep): planned@.
reviewerLine :: Fuel -> ReviewerWork -> Placed -> Text
reviewerLine fuel work placed =
    slotText (placedSlot placed)
        <> " ("
        <> originText placed.reviewer
        <> "): "
        <> lifecycleText (lifecycle fuel work (placedSlot placed))

lifecycleText :: Lifecycle -> Text
lifecycleText = \case
    PlannedSlot -> "planned"
    Running -> "running"
    Done -> "done"
    Failed -> "failed"

-- The old names below serve the callers that import this module, not the "Facts.Review.Api".

type Refusal = ReviewerRefusal

pattern Planned :: Lifecycle
pattern Planned = PlannedSlot
