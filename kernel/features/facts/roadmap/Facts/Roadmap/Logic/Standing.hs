-- | Where each item stands: what it waits for, and on what its next start builds.
module Facts.Roadmap.Logic.Standing (standings, standing, inOtherRepo) where

import Control.Applicative (asum)
import Control.Monad (guard)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Engine.Plan.Work (Work (dropped))
import Facts.Roadmap.Data.Derived.Roadmap
import Facts.Roadmap.Data.Derived.Standing
import Facts.Roadmap.Data.Stored.Event (
    Park (..),
    Pending (..),
    UnmergedPr (..),
    Why (..),
 )
import Facts.Roadmap.Data.Stored.Item (Item (..), ItemId, Until (..))
import Facts.Roadmap.Logic.Merge (someOf, unmergedNeeds)
import Shared.Stored.Id (SessionId)
import Shared.Stored.StepArtifact (PrAddress (..), sameRepo)

-- | The live items in the roadmap's order. A session with no end here is at work.
standings :: Map SessionId Ended -> Roadmap -> [(Item, Standing)]
standings ended roadmap = found
  where
    -- An item reads the standing of those it needs out of this same list: no
    -- cycle is ever stored, so that ends.
    found = [(item, standingOf item) | item <- items roadmap]
    standingOf item = case progressOf roadmap item.id of
        Landed landing -> ofLanded item.until landing
        Unmerged underway ->
            let needs = [need | need@(other, _) <- found, other.id `Set.member` item.after]
                base = baseOf ended roadmap item.pr underway needs
             in ofUnmerged ended roadmap item underway base

-- | One item's, or nothing for an id the roadmap does not have.
standing :: Map SessionId Ended -> Roadmap -> ItemId -> Maybe Standing
standing ended roadmap item =
    lookup item [(found.id, stands) | (found, stands) <- standings ended roadmap]

ofLanded :: Until -> Landing -> Standing
ofLanded until' landing = case (landing.park, until', landing.deploy) of
    (Just park, _, _) -> Parked (stoppedBy park)
    (Nothing, UntilMerged, _) -> Done
    (Nothing, UntilLive, Live) -> Done
    (Nothing, UntilLive, Requested) -> Deploying
    (Nothing, UntilLive, NotRequested) -> DeployDue

-- | The first that fits is the item's standing.
ofUnmerged ::
    Map SessionId Ended -> Roadmap -> Item -> Underway -> Base -> Standing
ofUnmerged ended roadmap item underway base =
    fromMaybe neverStarted . asum $
        [ Parked . stoppedBy <$> underway.park
        , failure ClosedUnmerged <$ guard (seenClosed underway)
        , heldBy . BaseClosed <$> nonEmpty closedBases
        , ofPullRequest =<< underway.sighting
        , failure OutOfStarts <$ guard (outOfStarts ended underway.starts)
        , NoDraftPr <$ guard (isNothing item.pr)
        , Building worker <$ guard (everStarted underway)
        ]
  where
    starts = allStarts underway.starts
    failure = Parked . ByFailure
    heldBy hold = Held hold worker
    inReview review = InReview review worker

    -- Closed is what counts, also where chief parked the lower item too. One
    -- dropped since is as good as closed: it never merges.
    closedBases =
        [ if lower `Set.member` item.after then DirectBase lower else InheritedBase lower
        | lower <- Set.toList (bases underway)
        , Unmerged below <- [progressOf roadmap lower]
        , seenClosed below || lower `Set.member` roadmap.dropped
        ]

    ofPullRequest sighting = case sighting.seen of
        Unfinished NeedsWork -> Nothing
        Unfinished ChecksRunning -> Just (inReview Checking)
        CanMerge -> Just (finished sighting MergeFirst)
        Cannot (LacksHeadOf lowers) ->
            Just . finished sighting . heldBy . MergeHeld . LacksHeads $ lowers
        Cannot (HasObstacle obstacle) ->
            Just . leftOpenOr sighting . inReview . MergeBlocked $ obstacle
        Closed -> Nothing
    finished sighting free =
        leftOpenOr sighting $
            maybe
                free
                (heldBy . MergeHeld . NeedsNotMerged)
                (unmergedNeeds roadmap item)
    leftOpenOr sighting otherwise' = case underway.leftOpen of
        Just left | left.head == sighting.head -> inReview (OpenAsLeft left.why)
        _ -> otherwise'

    worker
        | all ((`Map.member` ended) . (.session)) starts = Idle base
        | otherwise = AtWork

    neverStarted = case base of
        WaitsFor lowers -> Waiting lowers
        OnBranchesOf lowers -> Ready lowers

stoppedBy :: Park -> Stopped
stoppedBy = \case
    NeedsUser step -> ByUserStep step
    Failed why -> ByFailure (SaidFailed why)

{- | Three starts whose run is over, none with a finished pull request, are too
many. A logged change allows one more.
-}
outOfStarts :: Map SessionId Ended -> Starts -> Bool
outOfStarts ended = \case
    NeverChanged starts -> counted starts >= 3
    SinceChange since _ -> counted since >= 1
  where
    counted = length . filter counts
    counts start =
        start.reached == NoFinishedPr && Map.lookup start.session ended == Just RunOver

{- | What a start builds on, a first one and a later one alike, over the items
it needs. A start that never ran merged in nothing, so its bases are still to
build on.
-}
baseOf ::
    Map SessionId Ended ->
    Roadmap ->
    Maybe PrAddress ->
    Underway ->
    [(Item, Standing)] ->
    Base
baseOf ended roadmap pr underway needs =
    maybe (OnBranchesOf (those OnBranch)) WaitsFor . someOf $ those Waits
  where
    those :: Need -> Set ItemId
    those need =
        Set.fromList [other.id | (other, stands) <- needs, needOf other stands == need]
    needOf other stands
        | isDone other.until (progressOf roadmap other.id) = Met
        | otherwise = case other.until of
            UntilLive -> Waits
            UntilMerged
                | other.id `Set.member` inBranch -> Met
                | bringsBack other.id -> Waits
                | inOtherRepo pr other.pr -> Waits
                | otherwise -> openNeed stands
    inBranch = basesFrom ran underway
    ran start = Map.lookup start.session ended /= Just NeverRan
    bringsBack = not . Set.null . broughtBack roadmap underway.takenOut . Set.singleton

{- | Whether these pull requests are in two repositories. A start cannot merge in
a branch of another one: its commits are not there to fetch.
-}
inOtherRepo :: Maybe PrAddress -> Maybe PrAddress -> Bool
inOtherRepo own needed = case (own, needed) of
    (Just here, Just there) -> not (sameRepo here.repo there.repo)
    (Nothing, _) -> False
    (_, Nothing) -> False

-- | What an item asks of a start that needs it.
data Need
    = -- | Nothing: its code is in main, or in the branch already.
      Met
    | OnBranch
    | Waits
    deriving stock (Eq)

{- | An item not merged yet is built on where its pull request is finished and
chief cannot merge it now. One chief can merge is waited for: it merges first.
-}
openNeed :: Standing -> Need
openNeed = \case
    InReview (OpenAsLeft _) _ -> OnBranch
    InReview (MergeBlocked _) _ -> OnBranch
    InReview Checking _ -> Waits
    Held (MergeHeld _) _ -> OnBranch
    Held (BaseClosed _) _ -> Waits
    MergeFirst -> Waits
    Parked _ -> Waits
    NoDraftPr -> Waits
    Building _ -> Waits
    Waiting _ -> Waits
    Ready _ -> Waits
    Done -> Waits
    Deploying -> Waits
    DeployDue -> Waits
