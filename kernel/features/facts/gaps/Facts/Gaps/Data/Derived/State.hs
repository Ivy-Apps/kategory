-- | A run's gaps as its log leaves them, and what is asked of them.
module Facts.Gaps.Data.Derived.State (
    Tracked (..),
    GapStatus (..),
    StatusCase (..),
    GapChange (..),
    StatusChange (..),
    Verdict (..),
    Refusal (..),
) where

import Facts.Gaps.Data.Stored.Gap (Closure, Gap, GapMove, GapSource)
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (Uri)
import Shared.Stored.Id (EventRef)

-- | A gap the run logged, and where its fix stands.
data Tracked = Tracked {gap :: Gap, status :: GapStatus}
    deriving stock (Eq, Show)

{- | Where a gap's fix stands. A linked gap duplicates the gap it names,
maybe in another run: that gap's fix is its fix.
-}
data GapStatus = Open | FixProposed Uri | Closed Closure | Linked EventRef
    deriving stock (Eq, Show)

-- | A status by its case alone, its PR, reason and root dropped, as a gap's row spells it.
data StatusCase = OpenCase | FixProposedCase | FixedCase | WontFixCase | LinkedCase
    deriving stock (Eq, Show, Enum, Bounded)

{- | What a later event does to a logged gap, naming it by its seq: move its
status on, name who owns its fix, or link it to the gap it duplicates.
-}
data GapChange = Moves GapMove | Sources GapSource | SameAs EventRef
    deriving stock (Eq, Show)

-- | A change to where a gap's fix stands: a move, or a link to the gap it duplicates.
data StatusChange = Moving GapMove | Linking EventRef
    deriving stock (Eq, Show)

-- | What a gap's event that is not refused does.
data Verdict
    = Takes
    | -- | The PR proposed or the link made already, again: the gaps stay as they are.
      Holds
    deriving stock (Eq, Show)

-- | Why a gap's event is refused, the gap named by its seq.
data Refusal
    = -- | A change naming a seq that is no gap of the run.
      UnknownGap Natural GapChange
    | {- | A change of the status of a gap closed already so: its source, which
      a gap that came back keeps.
      -}
      GapClosed Natural GapSource Closure
    | -- | A link of a gap with a fix proposed in this PR: only an open gap links.
      GapPending Natural Uri
    deriving stock (Eq, Show)
