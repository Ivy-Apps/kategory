{- | A run with the child runs it holds, read from their logs alone: the PRs
they hold, and who is at work for them. Whoever lists, merges or ends a
user's root run asks here, so all of them read one answer.

Nothing here reads the clock or GitHub: a reader that compares two answers
sees a change only when a log changed.
-}
module State.Protocol.Lineage (
    Lineage (..),
    Member (..),
    PrClaim (..),
    HeldPr (..),
    heldPrs,
    heldAcross,
    AtWork (..),
    Who (..),
    atWork,
    sessionEnded,
    unread,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import State.Artifact (UrlKind (Pr), uriText)
import State.Artifact qualified as Artifact (Artifact (..))
import State.Category.Graph (OpenGraph)
import State.Protocol.Hook (Claim (..), latestClaim)
import State.Run.Ask (principalShape)
import State.Run.Epic (Epic, epicPr)
import State.Run.Epic qualified as Epic (Epic (..))
import State.Run.Event (
    Child (..),
    ChildTask (..),
    Envelope (..),
    Event (..),
    Session (..),
    Start (..),
    Task (..),
    TaskRef (..),
    TaskState (..),
    artifactsOf,
 )
import State.Run.Fold (ChildId (..), Open (..), RunState (..))
import State.Run.Fold qualified as Fold
import State.Run.Id (RunId)
import State.Run.Observation (Observation (SessionEnded))
import State.Run.Trigger (Trigger (..))
import State.Run.Wake (sinceArmed)
import State.Run.Work (ChildRun (..))
import State.Run.Work qualified as Work
import State.Run.Work.Task (TaskWork)
import State.Run.Work.Task qualified as Task
import State.Step.Artifact (
    PrAddress (..),
    RunFlow (..),
    Shape (..),
    Url (..),
    prAddress,
    repoText,
 )

-- | A run as its log tells it, and the child runs it holds, oldest first.
data Lineage = Lineage
    { logged :: NonEmpty Envelope
    , graph :: OpenGraph
    , state :: RunState
    , children :: [Member]
    }
    deriving stock (Show)

-- | A run read, or one whose log this kernel cannot read: it may hold anything.
data Member = Read Lineage | Unread RunId
    deriving stock (Show)

-- | The runs below this one that this kernel cannot read, at any depth.
unread :: Lineage -> [RunId]
unread lineage = concatMap below lineage.children
  where
    below = \case
        Read child -> unread child
        Unread run -> [run]

{- | Where a PR stands as the log claims, never as GitHub says: a merge by
hand is in no log.
-}
data PrClaim
    = PrWorking
    | -- | Handed over, for its review or merge.
      PrReady
    | -- | Its task was parked: nobody is to merge it.
      PrSetAside
    | PrMerged
    deriving stock (Bounded, Enum, Eq, Show)

{- | The stronger source is on the left and wins, but for a merge: no later
round undoes it, so it absorbs from either side.
-}
instance Semigroup PrClaim where
    PrMerged <> _ = PrMerged
    _ <> PrMerged = PrMerged
    claim <> _ = claim

{- | A PR, and the run that holds it: the newest child run that names it
itself, else the run above that only tracks it. So a 10x's PR points at its
own engineer, not at the 10x, which is at work for the siblings too.
-}
data HeldPr = HeldPr {url :: Url, claim :: PrClaim, holder :: RunId}
    deriving stock (Eq, Show)

{- | The PRs the run and its child runs hold, one per PR whatever the case of
its URL. A run's own facts outweigh its children's, a newer child's an older
one's, and what a hand-back or an artifact only names counts last.

A review run holds none: it only reads its PR. Known gap: an open epic's
draft PR is missing, as no event names it before the epic is ready.
-}
heldPrs :: Lineage -> [HeldPr]
heldPrs = Map.elems . held

{- | The 'heldPrs' of these roots, oldest root first, one per PR: with the
newest root that holds it, its claim joined with the older ones'.
-}
heldAcross :: [Lineage] -> [(Lineage, HeldPr)]
heldAcross roots =
    Map.elems
        (Map.unionsWith newest [(root,) <$> held root | root <- reverse roots])
  where
    newest (root, pr) (_, older) = (root, pr `outweighs` older)

-- | A PR's address, case folded as GitHub reads it.
type PrKey = (Text, Natural)

held :: Lineage -> Map PrKey HeldPr
held lineage = case lineage.state.start.flow of
    Reviews _ _ -> Map.empty
    Leads _ -> Map.unionWith tracks (claimed own) (Map.unionsWith outweighs below)
  where
    own = ownPrs lineage.state
    below =
        [childHeld child | Read child <- reverse lineage.children]
            <> [claimed (namedPrs lineage)]
    childHeld child
        | child.state.run `elem` parked = setAside <$> held child
        | otherwise = held child
    parked = concatMap parkedChildren (plansOf lineage.state)
    claimed prs =
        Map.unionsWith
            outweighs
            [ Map.singleton key (HeldPr url claim lineage.state.run)
            | (url, claim) <- prs
            , Just key <- [prKey url]
            ]
    tracks above child = child {claim = above.claim <> child.claim}

-- | The stronger source's PR and holder, its claim joined with the weaker's.
outweighs :: HeldPr -> HeldPr -> HeldPr
outweighs strong weak = strong {claim = strong.claim <> weak.claim}

prKey :: Url -> Maybe PrKey
prKey url =
    (\pr -> (Text.toCaseFold (repoText pr.repo), pr.number)) <$> prAddress url

setAside :: HeldPr -> HeldPr
setAside pr = case pr.claim of
    PrReady -> pr {claim = PrSetAside}
    PrWorking -> pr
    PrSetAside -> pr
    PrMerged -> pr

-- | What the run itself recorded of its PRs, the strongest first.
ownPrs :: RunState -> [(Url, PrClaim)]
ownPrs state =
    [(url, handedOver) | url <- roundPr <> toList (Fold.recordedPrUrl state)]
        <> [ (url, taskClaim status)
           | plan <- plansOf state
           , task <- Work.nodesOf Task.kind plan
           , Just status <- [Work.statusOf plan task.id]
           , Just url <- [Task.statePr status]
           ]
        <> [ (url, claim)
           | epic <- Map.elems state.epics
           , Just url <- [epicPr epic]
           , Just claim <- [epicClaim epic]
           ]
  where
    handedOver = maybe PrWorking (const PrReady) state.published
    roundPr = case principalShape state.start.principal of
        OwnPr -> []
        RoundOn url -> [url]

taskClaim :: TaskState -> PrClaim
taskClaim = \case
    InCi _ -> PrWorking
    Round _ -> PrWorking
    InReview _ -> PrReady
    Kept _ -> PrReady
    Delivered _ -> PrReady
    Parked _ _ -> PrSetAside
    Merged _ -> PrMerged

epicClaim :: Epic -> Maybe PrClaim
epicClaim = \case
    Epic.Open _ -> Nothing
    Epic.Ready _ -> Just PrReady
    Epic.Merged _ -> Just PrMerged

{- | The PRs the run only names: its children's READYs, newest child first,
then its artifacts, less the voided ones.
-}
namedPrs :: Lineage -> [(Url, PrClaim)]
namedPrs lineage =
    [ ( url
      , if child.child.run `elem` parkedChildren plan then PrSetAside else PrReady
      )
    | plan <- plansOf lineage.state
    , child <- reverse plan.children
    , url <- Task.finishedPrs plan {Work.children = [child]}
    ]
        <> [ (Url (uriText uri), PrReady)
           | (_, Artifact.Url Pr uri) <- artifactsOf kept
           ]
  where
    (kept, _) = Fold.unvoided (toList lineage.logged)

{- | The children of the tasks parked with no PR named: the task cannot say
which PR it set aside, so its child's is.
-}
parkedChildren :: TaskWork -> [RunId]
parkedChildren plan =
    [ child.child.run
    | child <- plan.children
    , Tasked ref <- [child.child.task]
    , Just (Parked _ Nothing) <- [Work.statusOf plan ref.task]
    ]

-- | The plans of the run's fan-outs, each fan-out's newest first: the replaced ones count too.
plansOf :: RunState -> [TaskWork]
plansOf state =
    concat
        [fan : map Work.asWork (reverse fan.replaced) | fan <- Map.elems state.fans]

-- | One at work, and the run it works in.
data AtWork = AtWork {run :: RunId, who :: Who}
    deriving stock (Eq, Show)

-- | The root's lead in its turn, or a span or child run open in the run's 'Fold.ledger'.
data Who = Turn | OpenChild Open
    deriving stock (Eq, Show)

{- | Who works for this root run, in it or in any child run still running.
Everyone counts, untasked children and fixers too: 'State.Protocol.Hook.atWork'
and 'State.Protocol.Relay.AtWork' hold only the workers a handover drains.

The log can be wrong either way, so ask the session too. About 1 in 8 turns
logs nothing: with nobody here, is it idle? One killed with no end logged
still counts: is it alive?

A session's end takes its agents with it. Only the root has a turn: a child
run's lead is a subagent, which its parent's 'OpenChild' holds.
-}
atWork :: Lineage -> [AtWork]
atWork root
    | sessionEnded root = []
    | not (Fold.over root.state) && any inTurn (leadLines root) =
        AtWork root.state.run Turn : openIn root
    | otherwise = openIn root

{- | The last line of the session that leads the run is its end: a line after
it is a session resumed. False for a run none leads.
-}
sessionEnded :: Lineage -> Bool
sessionEnded = any (ended . reverse) . leadLines
  where
    ended = \case
        Envelope {event = Observed (SessionEnded _ _)} : _ -> True
        _ -> False

-- | The run's lines that the session leading it wrote. Nothing when none leads it.
leadLines :: Lineage -> Maybe [Envelope]
leadLines root = linesOf <$> latestClaim root.logged
  where
    linesOf claim =
        filter ((== Just claim.session) . (.session)) (toList root.logged)

{- | The session acted since its turn last ended, or never ended one. Only its
own lines count, as a relay's predecessor ends its turn after its successor
began.
-}
inTurn :: [Envelope] -> Bool
inTurn leads = maybe True (any (acts . (.event))) (sinceArmed leads)
  where
    acts = \case
        Observed _ -> False
        SessionStarted session -> case session.trigger of
            ByInit _ -> True
            ByHarness _ -> False
        _ -> True

-- | The run's open children, in any standing, as an over run may still have a worker, then theirs.
openIn :: Lineage -> [AtWork]
openIn lineage =
    map (AtWork lineage.state.run . OpenChild) open
        <> concat
            [ openIn child
            | Read child <- lineage.children
            , RunChild child.state.run `elem` map (.child) open
            ]
  where
    open = Fold.ledger lineage.graph lineage.state
