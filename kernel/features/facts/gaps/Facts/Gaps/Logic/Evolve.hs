{- | The run's gaps after one more event. Called only once
"Facts.Gaps.Logic.Decide" took the event, so it refuses nothing.
-}
module Facts.Gaps.Logic.Evolve (evolve) where

import Facts.Gaps.Data.Derived.State (
    GapStatus (Open),
    StatusChange (..),
    Tracked (..),
 )
import Facts.Gaps.Data.Stored.Event (GapEvent (..))
import Facts.Gaps.Data.Stored.Gap (Gap (..))
import Facts.Gaps.Logic.Status (after)
import Numeric.Natural (Natural)

-- | The gaps after the event logged at this seq, in the order the run logged them.
evolve :: [(Natural, Tracked)] -> Natural -> GapEvent -> [(Natural, Tracked)]
evolve gaps n = \case
    Gapped gap -> gaps <> [(n, Tracked gap Open)]
    GapMoved target move -> at target (changed (Moving move))
    GapSourced target source ->
        at target (\tracked -> tracked {gap = tracked.gap {source = source}})
    GapSame target root -> at target (changed (Linking root))
  where
    at target change =
        [(m, if m == target then change tracked else tracked) | (m, tracked) <- gaps]
    changed change tracked = tracked {status = after change}
