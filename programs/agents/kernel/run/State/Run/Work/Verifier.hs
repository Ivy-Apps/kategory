{- | A pr-review run's verifiers as a kind of work ("State.Run.Work"): a
group of kept findings per node, each worker a span of the lead's session.
Every group starts at once, waiting on none.

The kernel plants the groups as triage is done ('planting'): each finding
that can block on its own, the rest in batches ('verifyGroups'), up to the
cap at the run's Fuel. The findings past it are logged as such, never
checked. Where each finding stands is derived ('standings').
-}
module State.Run.Work.Verifier (
    VerifierWork,
    VerifierNotes (..),
    VerifyGroup (..),
    kind,
    minorBatch,
    verifyGroups,
    planting,
    planted,
    pastCapped,
    standings,
    unsettled,
    sendable,
    spanned,
    ended,
    replaced,
    groupFindings,
    lastRejection,
    briefPrefix,
    briefGroup,
    groupText,
    parseGroup,
) where

import Data.Either (fromRight)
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
import Data.Text.Read (decimal)
import Data.Void (Void, absurd)
import Numeric.Natural (Natural)
import State.Category.Flow (AgentRole)
import State.Category.Fuel (Fuel, PerFuel (..), atFuel)
import State.Review.Finding (
    Decision (..),
    FindingId,
    MergeVerdict (..),
    severityVerdict,
 )
import State.Review.Verification (GroupStanding (..), VerifierGroup (..))
import State.Run.Event (
    ChildTask (..),
    Event (VerifierPlanted, VerifiersPastCap),
    SpanEnding (..),
    Told (..),
 )
import State.Run.Work (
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
import State.Run.Work qualified as Work
import State.Show (tshow)
import State.Step.Artifact (NonBlank)
import State.Step.Fan qualified as Fan

-- | No status is recorded of a group; the notes are 'VerifierNotes'.
type VerifierWork = Work VerifierGroup VerifyGroup Void VerifierNotes

{- | The findings past the cap, and why the kernel rejected each group's
latest hand-back, which its retry's brief gives: none once one is taken.
-}
data VerifierNotes = VerifierNotes
    { pastCap :: Set FindingId
    , rejected :: Map VerifierGroup NonBlank
    }
    deriving stock (Eq, Show)

-- | Only 'Work.empty' combines notes: no two sets of notes ever meet.
instance Semigroup VerifierNotes where
    VerifierNotes a b <> VerifierNotes c d = VerifierNotes (a <> c) (b <> d)

instance Monoid VerifierNotes where
    mempty = VerifierNotes Set.empty Map.empty

-- | A verifier group: the kept findings one verifier checks.
data VerifyGroup = VerifyGroup {group :: VerifierGroup, findings :: NonEmpty FindingId}
    deriving stock (Eq, Show)

{- | A group per node, as a span. Its caps by Fuel: groups per run. At every
Fuel: 2 workers in all, the first included, and at most 24 at once.
-}
kind :: Kind AsSpan VerifierGroup VerifyGroup Void
kind =
    Kind
        { noun = "verifier"
        , workers = Set.singleton Fan.verifier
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
    blocks severity = case severityVerdict severity of
        DontMerge -> True
        ChangesNeeded -> True
        Mergeable -> False
    batches = \case
        [] -> []
        fid : rest ->
            let (more, later) = splitAt (minorBatch - 1) rest
             in (fid :| more) : batches later

{- | The events that plant the groups of these decisions' kept findings no
group or cap took yet: the first groups within the cap at this Fuel,
counting the groups planted before, numbered past them, then the findings
of the rest as past the cap. The cap is checked here, as the events are
recorded, never in the fold, so a log replays whatever today's caps.
-}
planting :: Fuel -> Map FindingId Decision -> VerifierWork -> [Event]
planting fuel decisions work =
    [ VerifierPlanted (VerifierGroup n) findings
    | (n, findings) <- zip [next ..] within
    ]
        <> [ VerifiersPastCap past
           | Just past <- [NonEmpty.nonEmpty (concatMap toList beyond)]
           ]
  where
    planned = Work.nodesOf kind work
    taken = Set.fromList (concatMap (toList . (.findings)) planned) <> work.notes.pastCap
    (within, beyond) =
        splitAt
            (fromIntegral (atFuel fuel kind.runsAs.perPlan) - length planned)
            (verifyGroups (Map.withoutKeys decisions taken))
    next = 1 + maximum (0 : [n | VerifyGroup {group = VerifierGroup n} <- planned])

{- | A group planted at seq @n@ joins the plan, last. The kernel numbers
each past every group before it, so a number seen again is a log no kernel
wrote: the first group of it stands.
-}
planted ::
    Natural -> VerifierGroup -> NonEmpty FindingId -> VerifierWork -> VerifierWork
planted n group findings work =
    fromRight work (Work.edit kind (Add n (VerifyGroup group findings)) work)

-- | These findings never get a verifier: the cap was spent.
pastCapped :: NonEmpty FindingId -> VerifierWork -> VerifierWork
pastCapped findings work =
    work
        { notes =
            work.notes {pastCap = work.notes.pastCap <> Set.fromList (toList findings)}
        }

{- | Where each grouped finding stands at this Fuel: 'Settled' once a group
holding it settled, else 'PastCap' when the cap left it out, else 'Open'.
A finding in no group and past no cap is absent, so it is pending. Each
standing only moves forward: an event never brings a finding back to
'Open' or pending.
-}
standings :: Fuel -> VerifierWork -> Map FindingId GroupStanding
standings fuel work =
    Map.unionsWith
        max'
        ( Map.fromSet (const PastCap) work.notes.pastCap
            : [ Map.fromList [(fid, standing) | fid <- toList node.findings]
              | node <- Work.nodesOf kind work
              , let standing = if settled node.group then Settled else Open
              ]
        )
  where
    settled = settledAt fuel work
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
    case ( Work.closed kind fuel work group (Work.versionOf work group)
         , Work.spanning work group
         ) of
        (Just VersionCompleted, _) -> True
        (Just (AttemptsSpent _), running) -> not running
        -- A group's workers are capped in all, never per version: neither is reached.
        (Just RetriesSpent, running) -> not running
        (Just SuccessorsSpent, running) -> not running
        (Nothing, _) -> False

-- | The planted groups the verifiers' await waits on, in the plan's order: those not settled.
unsettled :: Fuel -> VerifierWork -> [VerifierGroup]
unsettled fuel work =
    [ node.group
    | node <- Work.nodesOf kind work
    , not (settledAt fuel work node.group)
    ]

{- | The groups to send a worker to now, in the plan's order: none of its
workers runs, none completed it, and it has not taken its cap of workers.
No more than the kind's 'inFlight' less the workers running.
-}
sendable :: Fuel -> VerifierWork -> [VerifyGroup]
sendable fuel work =
    trimmed
        [ node
        | node <- Work.ready kind [] work
        , isNothing
            (Work.closed kind fuel work node.group (Work.versionOf work node.group))
        ]
  where
    trimmed = case kind.runsAs.inFlight of
        Unbounded -> id
        AtMost most -> take (fromIntegral most - length (Work.busy kind work))

{- | A worker's span started on the group its brief names: its next
attempt. A group the plan lacks, or one past its cap of workers, moves none:
the hook refuses such a spawn as it starts, so the fold replays any log.
-}
spanned :: Fuel -> VerifierGroup -> VerifierWork -> VerifierWork
spanned fuel group work =
    fromRight work (Work.started kind fuel group (Work.versionOf work group) work)

{- | A worker's span on the group ended: with no hand-back it failed, else as
its token says. The fold ends only a span it holds open, so the work never
refuses the end.
-}
ended :: VerifierGroup -> SpanEnding -> VerifierWork -> VerifierWork
ended group ending work =
    toldBy group (toldOf ending) $
        fromRight work (Work.ended kind group (Work.versionOf work group) endingOf work)
  where
    endingOf = case ending of
        WithHandback told _ -> Work.toldEnding told
        NoHandback _ -> Work.Failed
    toldOf = \case
        WithHandback told _ -> Just told
        NoHandback _ -> Nothing

-- | A real hand-back replaced the hand-back-less end of the group's latest worker.
replaced :: VerifierGroup -> Told -> VerifierWork -> VerifierWork
replaced group told work =
    toldBy group (Just told) (Work.amended group (Work.toldEnding told) work)

-- | The group's latest rejection, as this hand-back, if any, leaves it.
toldBy :: VerifierGroup -> Maybe Told -> VerifierWork -> VerifierWork
toldBy group told work = case told of
    Just (Rejected why) -> withRejected (Map.insert group why)
    Just (Told _) -> withRejected (Map.delete group)
    Just (Concerned _ _) -> withRejected (Map.delete group)
    Just (Trimmed _ _) -> withRejected (Map.delete group)
    Nothing -> work
  where
    withRejected change = work {notes = work.notes {rejected = change work.notes.rejected}}

-- | The findings of a group the run planted.
groupFindings :: VerifierGroup -> VerifierWork -> Maybe (NonEmpty FindingId)
groupFindings group work = either (const Nothing) (Just . (.findings)) (Work.known kind group work)

-- | Why the kernel rejected the group's latest hand-back, if it did.
lastRejection :: VerifierGroup -> VerifierWork -> Maybe NonBlank
lastRejection group work = Map.lookup group work.notes.rejected

-- | The brief line that names a verifier's group, which its spawn and hand-back hooks read.
briefPrefix :: Text
briefPrefix = "Verifier:"

-- | A group as its brief line and spawn name it: its number.
groupText :: VerifierGroup -> Text
groupText (VerifierGroup n) = tshow n

-- | The group a worker of this family checks, by its first @Verifier: <group>@ line.
briefGroup :: AgentRole -> Text -> Maybe VerifierGroup
briefGroup = Work.briefNode kind briefPrefix parseGroup

-- | A group by the number 'groupText' prints.
parseGroup :: Text -> Maybe VerifierGroup
parseGroup raw = case decimal raw of
    Right (n, "") -> Just (VerifierGroup n)
    Right _ -> Nothing
    Left _ -> Nothing
