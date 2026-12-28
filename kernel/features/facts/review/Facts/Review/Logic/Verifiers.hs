{- | A pr-review run's verifiers as a kind of work ("Engine.Plan.Work"): a
group of kept findings per node, each worker a span of the lead's session.
Every group starts at once, waiting on none.

The kernel plants the groups as triage is done ('plantingGroups'): each finding
that can block on its own, the rest in batches ('verifyGroups'), up to the
cap at the run's Fuel. The findings past it are logged as such, never
checked. A Minor or worse finding whose group settled with no verdict for
it is planted once more ('replanting'): a Nit never is. Where each finding
stands is derived ('standings').
-}
module Facts.Review.Logic.Verifiers (
    verifierKind,
    minorBatch,
    verifyGroups,
    GroupEdit (..),
    plantingGroups,
    replanting,
    groupPlanted,
    pastCapped,
    standings,
    unsettledGroups,
    sendableGroups,
    groupSpanned,
    groupEnded,
    groupReplaced,
    groupFindings,
    lastRejection,
    verifierBriefPrefix,
    briefMarker,
    briefGroup,
    unbriefed,
    groupText,
    parseGroup,

    -- * For task owners: import these from their home, then drop them here
    kind,
    planting,
    unsettled,
    sendable,
    briefPrefix,
    VerifierWork,
    VerifierNotes (..),
    VerifyGroup (..),
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Either (fromRight, isRight)
import Data.Foldable (toList)
import Data.List (partition, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void, absurd)
import Engine.Graph.Flow (AgentRole)
import Engine.Plan.Work (
    AsSpan (..),
    Closed (..),
    Edit (Add),
    InFlight (..),
    Kind (..),
    Releases (..),
    Respawns (..),
    Settling (OnceIdle),
    Work (notes),
 )
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Principal (ChildTask (..))
import Engine.Run.Stored.Span (SpanEnding (..), Told (..))
import Facts.Review.Data.Derived.Verification (
    GroupStanding (..),
 )
import Facts.Review.Data.Derived.Work (
    VerifierNotes (..),
    VerifierWork,
    VerifyGroup (..),
 )
import Facts.Review.Data.Stored.Finding (
    Decision (..),
    FindingId,
    Severity (Minor),
    blocking,
 )
import Facts.Review.Data.Stored.Verification (VerifierGroup (..))
import Facts.Review.Logic.Roles qualified as Roles
import Numeric.Natural (Natural)
import Shared.Stored.Fuel (Fuel, PerFuel (..), atFuel)
import Shared.Stored.Id (SpanId)
import Shared.Stored.StepArtifact (NonBlank)
import Shared.Stored.Words (parsePositive, tshow)

{- | A group per node, as a span. Its caps by Fuel: groups per run. At every
Fuel: 2 workers in all, the first included, and at most 24 at once.
-}
verifierKind :: Kind AsSpan VerifierGroup VerifyGroup Void
verifierKind =
    Kind
        { noun = "verifier"
        , workers = Set.singleton Roles.verifier
        , runsAs =
            AsSpan
                { respawns = MaxAttempts 2
                , perPlan = PerFuel {low = 8, balanced = 20, max = 60}
                , inFlight = AtMost 24
                }
        , key = (.group)
        , after = const []
        , buildsOn = const []
        , withAfter = const id
        , -- A span is no child run: no child takes a group.
          childNode = const Untasked
        , settles = absurd
        , finishedAs = OnceIdle
        , enables = absurd
        , releases = OnDoneOrDrop
        , seed = []
        }

-- | An edit of the verifier groups, which the run logs as an event.
data GroupEdit
    = PlantGroup VerifierGroup (NonEmpty FindingId)
    | LeavePastCap (NonEmpty FindingId)
    deriving stock (Eq, Show)

-- | The most findings that cannot block on their own one verifier checks.
minorBatch :: Int
minorBatch = 25

{- | The groups these decisions' kept findings are checked in, in order:
by severity, worst first, then by id. A finding whose severity alone keeps
the PR from merging gets a group of its own; the rest share groups of up to
'minorBatch'.
-}
verifyGroups :: Map FindingId Decision -> [NonEmpty FindingId]
verifyGroups decisions =
    map ((:| []) . fst) alone <> batches (map fst shared)
  where
    kept =
        sortOn
            (\(fid, severity) -> (Down severity, fid))
            [(fid, severity) | (fid, Kept severity _) <- Map.toList decisions]
    (alone, shared) = partition (blocks . snd) kept
    batches = \case
        [] -> []
        fid : rest ->
            let (more, later) = splitAt (minorBatch - 1) rest
             in (fid :| more) : batches later

-- | Whether a finding of this severity alone keeps the PR from merging.
blocks :: Severity -> Bool
blocks = isRight . blocking

{- | The events that plant the groups of these decisions' kept findings no
group or cap took yet: the first groups within the cap at this Fuel,
counting the groups planted before, numbered past them, then the findings
of the rest as past the cap. The cap is checked here, as the events are
recorded, never in the fold, so a log replays whatever today's caps.
-}
plantingGroups :: Fuel -> Map FindingId Decision -> VerifierWork -> [GroupEdit]
plantingGroups fuel decisions work =
    plants work within
        <> [ LeavePastCap past
           | Just past <- [NonEmpty.nonEmpty (foldMap toList beyond)]
           ]
  where
    taken = Map.keysSet (findingGroups work) <> work.notes.pastCap
    (within, beyond) = splitAt (room fuel work) (verifyGroups (Map.withoutKeys decisions taken))

{- | The events that plant again, grouped as 'verifyGroups' groups them,
the kept Minor or worse findings that still lack a verdict, whose one group
settled from @before@ to @after@: a finding is planted again once, as it
then sits in two groups. A Nit is never planted again: it is cheap noise,
and a second verifier costs more than it is worth. Only the groups within
the room the cap leaves at this Fuel; the rest stay as their group left
them, never past the cap, since a verifier was sent to each. Checked as the
events are recorded, like 'plantingGroups'.
-}
replanting ::
    Fuel ->
    Map FindingId Decision ->
    -- | The findings with a verdict.
    Set FindingId ->
    -- | Before the event.
    VerifierWork ->
    -- | After it.
    VerifierWork ->
    [GroupEdit]
replanting fuel decisions verified before after =
    plants
        after
        (take (room fuel after) (verifyGroups (Map.restrictKeys decisions left)))
  where
    left =
        Set.fromList
            [ finding
            | (finding, group :| []) <- Map.toList (findingGroups after)
            , settledAt fuel after group
            , not (settledAt fuel before group)
            , Set.notMember finding verified
            , Just (Kept severity _) <- [Map.lookup finding decisions]
            , severity >= Minor
            ]

-- | The events that plant these groups, numbered past every group the work planted.
plants :: VerifierWork -> [NonEmpty FindingId] -> [GroupEdit]
plants work groups =
    [ PlantGroup (VerifierGroup n) findings
    | (n, findings) <- zip [next ..] groups
    ]
  where
    next =
        1
            + maximum
                ( 0
                    : [n | VerifyGroup {group = VerifierGroup n} <- Work.nodesOf verifierKind work]
                )

-- | How many groups more the cap at this Fuel lets the work plant.
room :: Fuel -> VerifierWork -> Int
room fuel work =
    fromIntegral (atFuel fuel verifierKind.runsAs.perPlan)
        - length (Work.nodesOf verifierKind work)

-- | The groups holding each planted finding, in the plan's order: the latest last.
findingGroups :: VerifierWork -> Map FindingId (NonEmpty VerifierGroup)
findingGroups work =
    Map.fromListWith
        (flip (<>))
        [ (finding, node.group :| [])
        | node <- Work.nodesOf verifierKind work
        , finding <- toList node.findings
        ]

{- | A group planted at seq @n@ joins the plan, last. The kernel numbers
each past every group before it, so a number seen again is a log no kernel
wrote: the first group of it stands.
-}
groupPlanted ::
    Natural -> VerifierGroup -> NonEmpty FindingId -> VerifierWork -> VerifierWork
groupPlanted n group findings work =
    fromRight
        work
        (Work.edit verifierKind (Add n (VerifyGroup group findings)) work)

-- | These findings never get a verifier: the cap was spent.
pastCapped :: NonEmpty FindingId -> VerifierWork -> VerifierWork
pastCapped findings work =
    work
        { notes =
            work.notes {pastCap = work.notes.pastCap <> Set.fromList (toList findings)}
        }

{- | Where each grouped finding stands at this Fuel: by the latest group
holding it, 'Settled' once that group settled, else 'Open'; 'PastCap' when
the cap left it out. A finding in no group and past no cap is absent, so it
is pending. Only a plant moves a standing back: a finding planted again
('replanting') is 'Open' in its new group. Any other event never brings a
finding back to 'Open' or pending.
-}
standings :: Fuel -> VerifierWork -> Map FindingId GroupStanding
standings fuel work =
    Map.unionWith
        max'
        (Map.fromSet (const PastCap) work.notes.pastCap)
        (Map.map (standing . NonEmpty.last) (findingGroups work))
  where
    standing group = if settledAt fuel work group then Settled else Open
    max' a b = if rank a >= rank b then a else b
    rank = \case
        Open -> 0 :: Int
        PastCap -> 1
        Settled -> 2

{- | The group settled: a worker completed it, or it took its cap of
workers and none runs.
-}
settledAt :: Fuel -> VerifierWork -> VerifierGroup -> Bool
settledAt fuel work group =
    case ( Work.closed verifierKind fuel work group (Work.versionOf work group)
         , Work.spanning work group
         ) of
        (Just VersionCompleted, _) -> True
        (Just (AttemptsSpent _), running) -> not running
        -- A group's workers are capped in all, never per version: neither is reached.
        (Just RetriesSpent, running) -> not running
        (Just SuccessorsSpent, running) -> not running
        (Nothing, _) -> False

{- | The planted groups the verifiers' await waits on, in the plan's order:
those not settled with a finding left to check ('leftToCheck').
-}
unsettledGroups :: Fuel -> Set FindingId -> VerifierWork -> [VerifierGroup]
unsettledGroups fuel verified work =
    [ node.group
    | node <- Work.nodesOf verifierKind work
    , not (settledAt fuel work node.group)
    , leftToCheck verified node
    ]

{- | The groups to send a worker to now, in the plan's order: none of its
workers runs, none completed it, it has not taken its cap of workers, and
it has a finding left to check ('leftToCheck'). No more than the kind's
'inFlight' less the workers running.
-}
sendableGroups :: Fuel -> Set FindingId -> VerifierWork -> [VerifyGroup]
sendableGroups fuel verified work =
    Work.inFlightRoom
        verifierKind
        work
        [ node
        | node <- Work.ready verifierKind [] work
        , isNothing
            (Work.closed verifierKind fuel work node.group (Work.versionOf work node.group))
        , leftToCheck verified node
        ]

{- | Whether a finding of the group lacks a verdict, given the findings with
one. A group planted again ('replanting') checks nothing once a late
hand-back of its finding's earlier group verified it: its brief would list
no finding.
-}
leftToCheck :: Set FindingId -> VerifyGroup -> Bool
leftToCheck verified node = any (`Set.notMember` verified) node.findings

{- | A worker's span started on the group its brief names: its next
attempt. A group the plan lacks, or one past its cap of workers, moves none:
the hook refuses such a spawn as it starts, so the fold replays any log.
-}
groupSpanned :: Fuel -> VerifierGroup -> SpanId -> VerifierWork -> VerifierWork
groupSpanned fuel group span' work =
    fromRight
        work
        ( Work.started
            verifierKind
            fuel
            group
            (Work.versionOf work group)
            (Work.Sent span')
            work
        )

{- | A worker's span on the group ended: with no hand-back it failed, else as
its token says. The fold ends only a span it holds open, so the work never
refuses the end.
-}
groupEnded :: VerifierGroup -> SpanEnding -> VerifierWork -> VerifierWork
groupEnded group ending work =
    told
        ( fromRight
            work
            ( Work.ended
                verifierKind
                group
                (Work.versionOf work group)
                (Work.spanEnding ending)
                work
            )
        )
  where
    told = case ending of
        WithHandback said _ -> toldBy group said
        NoHandback _ -> id

-- | A real hand-back replaced the hand-back-less end of the group's latest worker.
groupReplaced :: VerifierGroup -> Told -> VerifierWork -> VerifierWork
groupReplaced group told work =
    toldBy group told (Work.amended group (Work.toldEnding told) work)

-- | The group's latest rejection, as this hand-back leaves it.
toldBy :: VerifierGroup -> Told -> VerifierWork -> VerifierWork
toldBy group told work = case told of
    Rejected why -> withRejected (Map.insert group why)
    Told _ -> withRejected (Map.delete group)
    Concerned _ _ -> withRejected (Map.delete group)
    Trimmed _ _ -> withRejected (Map.delete group)
  where
    withRejected change = work {notes = work.notes {rejected = change work.notes.rejected}}

-- | The findings of a group the run planted.
groupFindings :: VerifierGroup -> VerifierWork -> Maybe (NonEmpty FindingId)
groupFindings group work =
    either (const Nothing) (Just . (.findings)) (Work.known verifierKind group work)

{- | Why the kernel rejected the group's latest hand-back, if it did. A
group planted again ('replanting') with none of its own yet gives the
rejection of the latest earlier group that held one of its findings, so its
first worker reads why the last one fell short.
-}
lastRejection :: VerifierGroup -> VerifierWork -> Maybe NonBlank
lastRejection group work =
    Map.lookup group work.notes.rejected
        <|> (earlier >>= (`Map.lookup` work.notes.rejected))
  where
    earlier =
        Set.lookupMax
            ( Set.fromList
                [ before
                | finding <- foldMap toList (groupFindings group work)
                , groups <- toList (Map.lookup finding (findingGroups work))
                , before <- NonEmpty.takeWhile (/= group) groups
                ]
            )

-- | The brief line that names a verifier's group, which its spawn and hand-back hooks read.
verifierBriefPrefix :: Text
verifierBriefPrefix = "Verifier:"

-- | A group as its brief line and spawn name it: its number.
groupText :: VerifierGroup -> Text
groupText (VerifierGroup n) = tshow n

-- | The group a worker of this family checks, by its first @Verifier: <group>@ line.
briefGroup :: AgentRole -> Text -> Maybe VerifierGroup
briefGroup = Work.briefNode verifierKind verifierBriefPrefix parseGroup

{- | The line only the kernel's brief holds, above the findings it lists. A
spawn prompt without it is a brief the lead wrote itself, which drops the
gathered sources the verifier checks against.
-}
briefMarker :: Text
briefMarker = "The findings to check:"

{- | The group of a verifier spawn whose prompt is not the brief @state brief@
prints ('briefMarker'): its spawn is refused. None for a briefed spawn or
another role's.
-}
unbriefed :: AgentRole -> Text -> Maybe VerifierGroup
unbriefed family brief =
    briefGroup family brief <* guard (not (briefMarker `Text.isInfixOf` brief))

-- | A group by the number 'groupText' prints: groups count from 1.
parseGroup :: Text -> Maybe VerifierGroup
parseGroup = fmap VerifierGroup . parsePositive

-- The old names below serve the callers that import this module, not the "Facts.Review.Api".

kind :: Kind AsSpan VerifierGroup VerifyGroup Void
kind = verifierKind

planting :: Fuel -> Map FindingId Decision -> VerifierWork -> [GroupEdit]
planting = plantingGroups

unsettled :: Fuel -> Set FindingId -> VerifierWork -> [VerifierGroup]
unsettled = unsettledGroups

sendable :: Fuel -> Set FindingId -> VerifierWork -> [VerifyGroup]
sendable = sendableGroups

briefPrefix :: Text
briefPrefix = verifierBriefPrefix
