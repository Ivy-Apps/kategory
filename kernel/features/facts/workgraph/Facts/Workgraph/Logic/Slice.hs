{- | The engineer's slice as a kind of work ("Engine.Plan.Work"): the slices
the lead plans, a worker sent to each as a span of the lead's session (an
implementer, or a fixer for a fix slice), and the merge of each slice's
branch into the PR branch.

A slice moves Planned, Running, Done, Merged. Only the merge is recorded as
a status, at the slice's live brief version; the rest is read off its
workers: Running while one runs, Done once one completed the live version.
A slice waits on the slices it names merged, as GitHub Actions' @needs@
waits for success, and is settled once merged or dropped: a Done slice
waits on the lead's merge, and takes no worker meanwhile.

The lead adds, changes and drops slices at any step. A change once a
worker was sent makes the brief's next version, so a merge of the older one
no longer settles the slice. A worker's hand-back ends its attempt at the
version its @Brief:@ line names: an older one's leaves the live version
open, for a successor.
-}
module Facts.Workgraph.Logic.Slice (
    roleOf,
    liveFixes,
    dropCommand,
    sliceKind,
    retries,
    successors,
    sliceText,
    sliceAdded,
    sliceChanged,
    sliceDropped,
    sliceMoved,
    sliceHolds,
    liveVersion,
    briefedAt,
    briefHead,
    briefLine,
    briefSlice,
    sliceWorked,
    briefVersion,
    parseVersion,
    worktreeOf,
    revisionsIn,
    standing,
    handbackMissing,

    -- * For task owners: import these from their home, then drop them here
    kind,
    SliceWork,
    Merged (..),
    Standing (..),
    Sending (..),
    Spent (..),
    Count (..),
) where

import Control.Monad (mfilter)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Text.Read
import Engine.Graph.Flow (AgentRole (..))
import Engine.Plan.Work (
    AsSpan (..),
    Attempt (..),
    Closed (..),
    Edit (..),
    Ending (..),
    InFlight (..),
    Kind (..),
    Life (..),
    Releases (..),
    Respawns (..),
    Revision (..),
    Settling (..),
    SpanRefusal (SpanGraph),
    Stamp (..),
 )
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Principal (ChildTask (..))
import Engine.Run.Stored.Span (Checkout (..), SpanStart (..))
import Facts.Workgraph.Data.Derived.SliceWork (
    Count (..),
    Merged (..),
    Sending (..),
    SliceWork,
    Spent (..),
    Standing (..),
 )
import Facts.Workgraph.Data.Stored.Slice (
    Slice (..),
    SliceEnding (..),
    SliceJob (..),
    SliceMove (..),
 )
import Facts.Workgraph.Data.Stored.Step.Fan qualified as Fan
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Fuel (Fuel, PerFuel (..), atFuel)
import Shared.Stored.Id (SliceId, SpanId, parseSliceId, sliceIdText)
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.StepArtifact (Label (..), Sha)
import Shared.Stored.Words (tshow)

{- | The worker a slice's job takes: an implementer builds, a fixer fixes
what a review pick found.
-}
roleOf :: SliceJob -> AgentRole
roleOf = \case
    Builds -> Fan.implementer
    Fixes _ -> Fan.fixer

{- | One job of each shape, so the slice's workers derive from 'roleOf'.
The match in @listed@ breaks the build until a new job is listed here too.
-}
everyJob :: [SliceJob]
everyJob = [Builds, Fixes (pure (Row (Label "")))]
  where
    _listed :: SliceJob -> ()
    _listed = \case
        Builds -> ()
        Fixes _ -> ()

{- | The plan's fix slices not yet settled, in its order, each with the
problems it fixes: a merged or dropped one is no longer live.
-}
liveFixes :: SliceWork -> [(SliceId, NonEmpty Problem)]
liveFixes work =
    [ (slice.id, problems)
    | slice <- Work.nodesOf sliceKind work
    , not (Work.settledAt sliceKind work slice.id)
    , Fixes problems <- [slice.job]
    ]

-- | The command that drops this slice from the plan.
dropCommand :: SliceId -> Text
dropCommand slice = "state slice drop " <> sliceIdText slice

{- | A worker per slice, of the role its job takes ('roleOf'), as a span.
Its caps by Fuel: live slices per plan, retries of a version and successors
of a version ('retries', 'successors').
-}
sliceKind :: Kind AsSpan SliceId Slice Merged
sliceKind =
    Kind
        { noun = "slice"
        , workers = Set.fromList (map roleOf everyJob)
        , runsAs =
            AsSpan
                { respawns = PerVersion {retries, successors}
                , perPlan = PerFuel {low = 36, balanced = 48, max = Work.perPlanAtMax}
                , inFlight = Unbounded
                }
        , key = (.id)
        , after = (.deps)
        , buildsOn = const []
        , withAfter = \deps slice -> slice {deps}
        , -- A span is no child run: no child takes a slice.
          childNode = const Untasked
        , settles = \(Merged _) -> OnceIdle
        , finishedAs = Awaited
        , enables = \(Merged _) -> True
        , releases = OnDone
        , seed = []
        }

-- | For task owners: 'sliceKind' under its old name.
kind :: Kind AsSpan SliceId Slice Merged
kind = sliceKind

-- | A slice version's retries by Fuel: its workers sent after one failed or was stopped.
retries :: PerFuel Natural
retries = PerFuel {low = 1, balanced = 2, max = 5}

-- | A slice version's successors by Fuel: its workers sent after one handed it over unfinished.
successors :: PerFuel Natural
successors = PerFuel {low = 3, balanced = 6, max = 20}

-- | A slice as the lead reads it: @slice S1@.
sliceText :: SliceId -> Text
sliceText = ((sliceKind.noun <> " ") <>) . sliceIdText

{- | A slice added at seq @n@ joins the plan, last: refused under an id the
plan has or had, naming a slice it lacks, or past the plan's cap at this Fuel.
-}
sliceAdded ::
    Fuel -> Natural -> Slice -> SliceWork -> Either (SpanRefusal SliceId) SliceWork
sliceAdded = Work.grow sliceKind

{- | The slice of its id is this one from here on, at any step: refused for a
slice the plan lacks, a dependency it lacks, or a cycle.
-}
sliceChanged :: Slice -> SliceWork -> Either (SpanRefusal SliceId) SliceWork
sliceChanged slice = first SpanGraph . Work.edit sliceKind (Change slice)

{- | The slice leaves the plan, its id never used again: refused while its
worker runs unstopped, or a live slice waits on it.
-}
sliceDropped :: SliceId -> SliceWork -> Either (SpanRefusal SliceId) SliceWork
sliceDropped = Work.dropSpan sliceKind

{- | A worker sent to the slice or stopped ('Work.sent', 'Work.halt'), the
slice merged at its live version, this write's stamp deciding over an
earlier merge of it, or its worktree cut, the latest one kept.
-}
sliceMoved ::
    Fuel ->
    Stamp ->
    SliceId ->
    SliceMove ->
    SliceWork ->
    Either (SpanRefusal SliceId) SliceWork
sliceMoved fuel stamp slice move work = case move of
    WorkerSent version -> Work.sent sliceKind fuel slice (Revision version) work
    WorkerStopped -> first SpanGraph (Work.halt sliceKind slice work)
    WorkerEnded version ending _ ->
        Work.ended sliceKind slice (Revision version) (endingOf ending) work
    SliceMerged sha _ ->
        Work.record stamp slice (Work.versionOf work slice) (Merged sha) work
            <$ first SpanGraph (Work.known sliceKind slice work)
    WorktreeCut worktree ->
        work {Work.notes = Map.insert slice worktree work.notes}
            <$ first SpanGraph (Work.known sliceKind slice work)

{- | The move holds already on a live slice, so recording it again logs
nothing: a worker's move leaves the slice's work as it is ('sliceMoved'), or
the slice merged at this commit. A slice the plan lacks holds nothing: the
record is refused.
-}
sliceHolds :: Fuel -> SliceId -> SliceMove -> SliceWork -> Bool
sliceHolds fuel slice move work = case (Work.known sliceKind slice work, move) of
    (Left _, _) -> False
    -- A merge writes its stamp even at the same commit, so its status decides.
    (Right _, SliceMerged sha _) -> Work.statusOf work slice == Just (Merged sha)
    (Right _, WorkerSent _) -> unchanged
    (Right _, WorkerStopped) -> unchanged
    (Right _, WorkerEnded {}) -> unchanged
    (Right _, WorktreeCut _) -> unchanged
  where
    -- Only a merge reads the stamp.
    unchanged = sliceMoved fuel (Stamp 0) slice move work == Right work

-- | A hand-back's ending as the work graph counts it.
endingOf :: SliceEnding -> Ending
endingOf = \case
    BriefDone -> Completed
    BriefFailed -> Failed
    BriefHandedOver -> HandedOver

-- | The slice's brief version a worker sent now is briefed at.
liveVersion :: SliceWork -> SliceId -> Natural
liveVersion work slice = case Work.versionOf work slice of
    Revision version -> version

{- | The version a hand-back that names none is for: the one its latest
running worker was briefed at, else the live one.
-}
briefedAt :: SliceWork -> SliceId -> Natural
briefedAt work slice = case runningAt work slice of
    Just (Revision version) -> version
    Nothing -> liveVersion work slice

{- | The version the slice's newest running worker was briefed at: a
restart's runs beside the old one until its stop.
-}
runningAt :: SliceWork -> SliceId -> Maybe Revision
runningAt work slice =
    listToMaybe
        [ attempt.briefed
        | attempt <- reverse (Work.attemptsOf work slice)
        , attempt.life == Runs
        ]

{- | The lines an implementer's brief opens with: the slice it works and
the version of the slice's brief, which its hand-back names on a @Brief:@
line. The spawn and hand-back hooks read them back ('briefSlice',
'briefVersion') from the spawn's prompt.
-}
briefHead :: SliceId -> Natural -> [Text]
briefHead slice version = ["Slice: " <> sliceIdText slice, briefLine version]

-- | The @Brief: v<n>@ line naming this version, in a brief and a hand-back ('parseVersion').
briefLine :: Natural -> Text
briefLine version = "Brief: v" <> tshow version

{- | The slice a worker of this family works, by its first @Slice: <id>@
line ('briefHead'), whichever slice worker's family it is: with the plan in
hand, 'sliceWorked' checks the slice's job takes it.
-}
briefSlice :: AgentRole -> Text -> Maybe SliceId
briefSlice =
    Work.briefNode sliceKind "Slice:" (either (const Nothing) Just . parseSliceId)

{- | The slice a worker of this family works by its brief ('briefSlice'),
unless the plan holds that slice for another role's job ('roleOf'). A slice
the plan lacks is still named, so its record is refused by name.
-}
sliceWorked :: SliceWork -> AgentRole -> Text -> Maybe SliceId
sliceWorked work family brief =
    mfilter
        (all ((== family) . roleOf . (.job)) . Work.lookupNode sliceKind work)
        (briefSlice family brief)

-- | The version a prompt's @Brief: v<n>@ line names, its first such line ('briefHead').
briefVersion :: Text -> Maybe Natural
briefVersion = listToMaybe . mapMaybe parseVersion . Work.linesAfter "Brief:"

-- | A brief version as a @Brief:@ line spells it: @v@ and a number from 1.
parseVersion :: Text -> Maybe Natural
parseVersion raw = case Text.Read.decimal <$> Text.stripPrefix "v" (Text.strip raw) of
    Just (Right (version, "")) | version > 0 -> Just version
    _ -> Nothing

-- | The slice's worktree as the lead last cut it ('sliceMoved').
worktreeOf :: SliceWork -> SliceId -> Maybe AbsPath
worktreeOf work slice = Map.lookup slice work.notes

{- | The commits the slice's workers worked from and to, of these spans and
the heads ended ones left, both in log order: its
first worker's base and the head its last ended worker left. None until
both are known. A worker steered here by a rebase brings the rebase's
commits along.
-}
revisionsIn ::
    SliceId -> [(SpanId, SpanStart)] -> [(SpanId, Sha)] -> Maybe (Sha, Sha)
revisionsIn slice spans heads =
    (,)
        <$> listToMaybe [base | (_, InRepo _ base) <- workers]
        <*> listToMaybe
            ( reverse
                [ head'
                | (span', head') <- heads
                , span' `elem` map fst workers
                ]
            )
  where
    workers :: [(SpanId, Checkout)]
    workers =
        [ (span', start.checkout)
        | (span', start) <- spans
        , briefSlice start.family start.brief == Just slice
        ]

-- | Where the slice stands in its plan at this Fuel.
standing :: Fuel -> SliceWork -> Slice -> Standing
standing fuel work slice =
    case ( Work.statusOf work slice.id
         , Work.closed sliceKind fuel work slice.id live
         , runningAt work slice.id
         , NonEmpty.nonEmpty (filter (not . Work.enabled sliceKind work) slice.deps)
         ) of
        (Just (Merged sha), _, _, _) -> MergedAt sha
        (Nothing, Just VersionCompleted, _, _) -> Built
        (Nothing, _, Just briefed, _)
            | briefed == live -> RunsLive
            | otherwise -> RunsStale
        (Nothing, _, Nothing, Just deps) -> Waits deps
        (Nothing, Just RetriesSpent, Nothing, Nothing) -> Spent (RetriesOut retryCap)
        (Nothing, Just SuccessorsSpent, Nothing, Nothing) -> Spent (SuccessorsOut successorCap)
        -- A slice's workers are capped per version: it never spends a cap in all.
        (Nothing, Just (AttemptsSpent most), Nothing, Nothing) -> Spent (AttemptsOut most)
        (Nothing, Nothing, Nothing, Nothing) -> Sendable sending
  where
    live = Work.versionOf work slice.id
    attempts = Work.attemptsOf work slice.id
    retryCap = atFuel fuel retries
    successorCap = atFuel fuel successors
    sending = case (reverse (Work.endingsAt work slice.id live), attempts) of
        (ending : _, _)
            | Work.retried ending ->
                Retry (Count (Work.retriesAt work slice.id live) retryCap)
            | otherwise ->
                Successor (Count (Work.successorsAt work slice.id live) successorCap)
        ([], []) -> Fresh
        ([], _ : _) -> Rebriefed

{- | The slice's worker's closing message, if it left one, when it ended
with no hand-back recorded while the run still counts it running: a stop
or a hand-back recorded since ends its attempt, so the flag clears.
-}
handbackMissing ::
    Map SliceId (Maybe Text) -> SliceId -> Standing -> Maybe (Maybe Text)
handbackMissing unreported slice = \case
    RunsLive -> Map.lookup slice unreported
    RunsStale -> Map.lookup slice unreported
    MergedAt _ -> Nothing
    Built -> Nothing
    Waits _ -> Nothing
    Sendable _ -> Nothing
    Spent _ -> Nothing
