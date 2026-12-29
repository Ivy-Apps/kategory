-- | Where a gap's fix stands after a change, and whether the gap is open.
module Facts.Gaps.Logic.Status (
    after,
    statusGapChange,
    isOpen,
    statusCase,
    openCase,
) where

import Facts.Gaps.Data.Derived.State (
    GapChange (..),
    GapStatus (..),
    StatusCase (..),
    StatusChange (..),
 )
import Facts.Gaps.Data.Stored.Gap (Closure (..), GapMove (..))

-- | The status a gap has once it takes this change.
after :: StatusChange -> GapStatus
after = \case
    Moving (Propose pr) -> FixProposed pr
    Moving (Close closure) -> Closed closure
    Linking root -> Linked root

-- | A status change as the change a gap command names.
statusGapChange :: StatusChange -> GapChange
statusGapChange = \case
    Moving move -> Moves move
    Linking root -> SameAs root

-- | Open, or a fix proposed and not yet merged: still a gap.
isOpen :: GapStatus -> Bool
isOpen = openCase . statusCase

statusCase :: GapStatus -> StatusCase
statusCase = \case
    Open -> OpenCase
    FixProposed _ -> FixProposedCase
    Closed (Fixed _) -> FixedCase
    Closed (WontFix _) -> WontFixCase
    Linked _ -> LinkedCase

{- | Whether gaps of this case are open: the one open-gap rule, which
'isOpen', resume's open gaps and the runs report's count share. A linked
gap is not: its root counts for it.
-}
openCase :: StatusCase -> Bool
openCase = \case
    OpenCase -> True
    FixProposedCase -> True
    FixedCase -> False
    WontFixCase -> False
    LinkedCase -> False
