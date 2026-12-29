{- | Whether a logged gap's event is taken. It judges on replay too, not only
before an append: an old run keeps the refusals it had.
-}
module Facts.Gaps.Logic.Decide (
    decide,
    Transition (..),
    transition,
) where

import Facts.Gaps.Data.Derived.State (
    GapChange (..),
    GapStatus (..),
    Refusal (..),
    StatusChange (..),
    Tracked (..),
    Verdict (..),
 )
import Facts.Gaps.Data.Stored.Event (GapEvent (..))
import Facts.Gaps.Data.Stored.Gap (Closure, Gap (..), GapMove (..))
import Facts.Gaps.Logic.Status (after, statusGapChange)
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (Uri)

-- | The run's gaps, each by the seq that logged it, and the event over them.
decide :: [(Natural, Tracked)] -> GapEvent -> Either Refusal Verdict
decide gaps = \case
    Gapped _ -> Right Takes
    GapMoved target move -> changed target (Moving move)
    GapSourced target source -> Takes <$ known target (Sources source)
    GapSame target root -> changed target (Linking root)
  where
    known target change = maybe (Left (UnknownGap target change)) Right (lookup target gaps)
    changed target change = do
        tracked <- known target (statusGapChange change)
        case transition tracked.status change of
            To _ -> Right Takes
            Again -> Right Holds
            Shut closure -> Left (GapClosed target tracked.gap.source closure)
            Pending pr -> Left (GapPending target pr)

-- | What a status change does to a gap.
data Transition
    = To GapStatus
    | -- | The PR proposed already is proposed again, or the link made already made again: a no-op.
      Again
    | -- | The gap closed already, so: every change is refused.
      Shut Closure
    | -- | A fix is proposed in this PR, so: a link is refused, as only an open gap links.
      Pending Uri
    deriving stock (Eq, Show)

{- | Appendix B's gap table, as one run sees it: an open gap or one with a
fix proposed takes every move, a new PR replacing the last; a closed one
takes none. Only an exactly open gap links. A linked gap takes a move or a
link elsewhere here: whether its root still holds it, so that its root moves
for it, needs the root's run, which 'Facts.Gaps.Logic.Cluster.linkedTo' judges
before the event is logged. A member of a voided root is open again.
-}
transition :: GapStatus -> StatusChange -> Transition
transition status change = case (status, change) of
    (Closed closure, Moving _) -> Shut closure
    (Closed closure, Linking _) -> Shut closure
    (Linked _, Moving _) -> To (after change)
    (Linked root, Linking again) | again == root -> Again
    (Linked _, Linking _) -> To (after change)
    (Open, Moving _) -> To (after change)
    (Open, Linking _) -> To (after change)
    (FixProposed current, Moving (Propose pr)) | pr == current -> Again
    (FixProposed _, Moving _) -> To (after change)
    (FixProposed current, Linking _) -> Pending current
