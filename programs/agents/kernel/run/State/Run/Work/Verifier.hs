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
    VerifyGroup (..),
    kind,
    minorBatch,
    verifyGroups,
    planting,
    planted,
    pastCapped,
    standings,
) where

import Data.Either (fromRight)
import Data.Foldable (toList)
import Data.List (partition, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Void (Void, absurd)
import Numeric.Natural (Natural)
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
import State.Step.Fan qualified as Fan

-- | No status is recorded of a group; the notes are the findings past the cap.
type VerifierWork = Work VerifierGroup VerifyGroup Void (Set FindingId)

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
    taken = Set.fromList (concatMap (toList . (.findings)) planned) <> work.notes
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
pastCapped findings work = work {notes = work.notes <> Set.fromList (toList findings)}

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
        ( Map.fromSet (const PastCap) work.notes
            : [ Map.fromList [(fid, standing) | fid <- toList node.findings]
              | node <- Work.nodesOf kind work
              , let standing = if settled node.group then Settled else Open
              ]
        )
  where
    settled group = case ( Work.closed kind fuel work group (Work.versionOf work group)
                         , Work.spanning work group
                         ) of
        (Just VersionCompleted, _) -> True
        (Just (AttemptsSpent _), running) -> not running
        -- A group's workers are capped in all, never per version: neither is reached.
        (Just RetriesSpent, running) -> not running
        (Just SuccessorsSpent, running) -> not running
        (Nothing, _) -> False
    max' a b = if rank a >= rank b then a else b
    rank = \case
        Open -> 0 :: Int
        PastCap -> 1
        Settled -> 2
