-- | Where a cluster of gaps stands, and what a link across runs decides.
module Facts.Gaps.Data.Derived.Cluster (
    ClusterStatus (..),
    LinkDecision (..),
    LinkRefusal (..),
) where

import Facts.Gaps.Data.Stored.Gap (Closure)
import Shared.Stored.Artifact (Uri)
import Shared.Stored.Id (EventRef)

{- | Where a cluster's fix stands: its root's status. A member never shows
its own status, so this type has no linked case.
-}
data ClusterStatus = RootOpen | RootFixProposed Uri | RootClosed Closure
    deriving stock (Eq, Show)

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
