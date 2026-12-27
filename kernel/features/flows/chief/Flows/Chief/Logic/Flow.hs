{- | The fleet flow, led by @/chief@: one hub that stays open for weeks. Each
@research@ spawns a researcher and returns to the hub at once, and its
hand-back lands there too, so no burst needs an end. @enough@ is the end of
the run: it waits for the researchers still out, then merges their notes.
-}
module Flows.Chief.Logic.Flow (fleet, FleetS) where

import Engine.Graph.Combinator (upToByFuel)
import Engine.Graph.Effect (Eff (PickE), Handler (PickHandler))
import Engine.Graph.Flow (Branches (..), Flow (..), Shape (..))
import Engine.Graph.Meter (AtCap (Extend))
import Engine.Graph.Stored.Step.Fuel (FuelStep (Fuel), Sing (Fuel))
import Engine.Graph.Ty (TyOf (..))
import Facts.Planning.Data.Stored.Step.Gather (
    GatherStep (Research),
    Sing (Research),
 )
import Flows.Blocks.Logic.Block (ResearchLoopS, researchLoop)

fleet :: Flow (HandleS PickE FleetS) 'Ctx 'Nothing 'Ctx
fleet =
    Handle PickHandler $
        Do Fuel :> researchLoop "fleet" Research workerLimit Extend End
  where
    -- The researchers a run spawns before the user is asked to go on, by
    -- Fuel: far above a design's, as one run lasts for weeks.
    workerLimit = upToByFuel 50 200 1000

type FleetS = DoS Fuel :>> ResearchLoopS Research '[] '[]
