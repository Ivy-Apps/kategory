{- | The fleet flow, led by @/chief@: one hub that stays open for weeks. Each
@research@ spawns a researcher and returns to the hub at once, and its
hand-back lands there too, so no burst needs an end. @enough@ is the end of
the run: it waits for the researchers still out, then merges their notes.
-}
module State.Flow.Role.Fleet (fleet, FleetS) where

import State.Category.Effect (Eff (PickE), Handler (PickHandler))
import State.Category.Flow (Branches (..), Flow (..), Shape (..))
import State.Category.Meter (AtCap (Extend))
import State.Category.Ty (TyOf (..))
import State.Flow.Block (ResearchLoopS, researchLoop)
import State.Flow.Combinator (upToByFuel)
import State.Step.Fuel (FuelStep (Fuel), Sing (Fuel))
import State.Step.Gather (GatherStep (Research), Sing (Research))

fleet :: Flow (HandleS PickE FleetS) 'Ctx 'Nothing 'Ctx
fleet =
    Handle PickHandler $
        Do Fuel :> researchLoop "fleet" Research workerLimit Extend End
  where
    -- The researchers a run spawns before the user is asked to go on, by
    -- Fuel: far above a design's, as one run lasts for weeks.
    workerLimit = upToByFuel 50 200 1000

type FleetS = DoS Fuel :>> ResearchLoopS Research '[] '[]
