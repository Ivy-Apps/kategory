{- | Gap clusters: a duplicate gap links to the gap it repeats, across runs,
and every gap of a cluster shares its root's status. A link names any gap,
so a chain of links resolves to a root at any depth. Roots are resolved
here, in Haskell, not in SQL: the read-only authorizer refuses the
recursive CTE a chain needs.

The per-run rules (the dup is exactly open, a closed gap takes nothing)
belong to the fold's 'Facts.Gaps.Data.Stored.Gap.transition'. This module holds the
rules that need every run: the root exists, its cluster is not closed, no
cycle, and a member whose root still holds it takes no change of its own.
-}
module Facts.Gaps.Logic.Cluster (
    Links,
    links,
    linksAmong,
    linkedTo,
    rootOf,
    ClusterStatus (..),
    rootStatus,
    clusterStatus,
    LinkDecision (..),
    LinkRefusal (..),
    decideLink,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Facts.Gaps.Data.Stored.Gap (Closure, GapStatus (..))
import Shared.Stored.Artifact (Uri)
import Shared.Stored.Id (EventRef)

{- | The links that count: each dup gap to the gap it names, both still
logged. Built only by 'links'.
-}
newtype Links = Links (Map EventRef EventRef)
    deriving stock (Eq, Show)

{- | The links between known gaps, from each dup to the gap its @gap_same@
names. A link whose dup or named gap is not known (voided, or never
logged) is dropped, so a voided root's members are roots again.
-}
links :: (EventRef -> Bool) -> Map EventRef EventRef -> Links
links known = Links . Map.filterWithKey (\dup named -> known dup && known named)

{- | The links among these gaps, each by its status: a linked gap to the
gap it names ('links').
-}
linksAmong :: Map EventRef GapStatus -> Links
linksAmong statuses =
    links
        (`Map.member` statuses)
        (Map.fromList [(gap, named) | (gap, Linked named) <- Map.toList statuses])

{- | The gap this one is linked to, while that link counts ('links'). A
gap so linked takes no move of its own and no link elsewhere: its root
moves for it. A member of a voided root is linked to none: open again.
-}
linkedTo :: Links -> EventRef -> Maybe EventRef
linkedTo (Links named) gap = Map.lookup gap named

{- | The root of a gap's cluster: the end of its chain of links, the gap
itself when it names none. The kernel refuses a link that closes a cycle,
so a chain ends; should a log still hold one, each gap on or into the
cycle is its own root, which keeps 'rootOf' total and idempotent.
-}
rootOf :: Links -> EventRef -> EventRef
rootOf (Links named) start = go (Set.singleton start) start
  where
    go seen gap = case Map.lookup gap named of
        Nothing -> gap
        Just next
            | Set.member next seen -> start
            | otherwise -> go (Set.insert next seen) next

{- | Where a cluster's fix stands: its root's status. A member never shows
its own status, so this type has no linked case.
-}
data ClusterStatus = RootOpen | RootFixProposed Uri | RootClosed Closure
    deriving stock (Eq, Show)

-- | The cluster status as the gap status a root holding it shows.
rootStatus :: ClusterStatus -> GapStatus
rootStatus = \case
    RootOpen -> Open
    RootFixProposed pr -> FixProposed pr
    RootClosed closure -> Closed closure

{- | A gap's cluster status, by the status of its root; 'Nothing' when the
root is not a known gap.
-}
clusterStatus ::
    Links -> (EventRef -> Maybe GapStatus) -> EventRef -> Maybe ClusterStatus
clusterStatus named statusOf gap = asCluster <$> statusOf (rootOf named gap)
  where
    asCluster = \case
        Open -> RootOpen
        -- A stored Linked gap that is its own root had its root voided: it is
        -- open again.
        Linked _ -> RootOpen
        FixProposed pr -> RootFixProposed pr
        Closed closure -> RootClosed closure

-- | What @state gap same <dup> <root>@ does, by the rules across runs.
data LinkDecision
    = -- | Append the @gap_same@.
      Link
    | -- | Both resolve to the same root already: succeed, append nothing.
      AlreadyHolds
    | Refused LinkRefusal
    deriving stock (Eq, Show)

-- | Why a link across runs is refused.
data LinkRefusal
    = -- | The named root is no known gap.
      UnknownRoot
    | -- | The named gap's cluster is closed: its resolved root, and how it closed.
      ClosedRoot EventRef Closure
    | -- | The dup is the named gap, or the named gap's chain ends at the dup.
      Cycle
    deriving stock (Eq, Show)

{- | Decide a link from a dup gap to a named root, given the links so far.
A link that already holds wins over a closed root: the goal holds, so it
succeeds. The dup's own state (exactly open, not linked yet) is the
fold's to judge.
-}
decideLink ::
    Links -> (EventRef -> Maybe GapStatus) -> EventRef -> EventRef -> LinkDecision
decideLink named statusOf dup root = case clusterStatus named statusOf root of
    Nothing -> Refused UnknownRoot
    Just status
        | dup == root || resolved == dup -> Refused Cycle
        | rootOf named dup == resolved -> AlreadyHolds
        | otherwise -> case status of
            RootClosed closure -> Refused (ClosedRoot resolved closure)
            RootOpen -> Link
            RootFixProposed _ -> Link
  where
    resolved = rootOf named root
