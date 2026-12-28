{- | The 10x flow of #351: agree on a plan, break it into tasks, run an
engineer per task, and merge their PRs into one. A round that leaves its PRs
open loops back to agree on the next round's plan, in the same run.
-}
module Flows.Tenx.Logic.Flow (tenX, TenXS) where

import Engine.Graph.Combinator (ParallelS, parallel, upToByFuel)
import Engine.Graph.Effect (Eff (PickE), Handler (PickHandler))
import Engine.Graph.Flow (
    CapTarget (..),
    Flow (..),
    Group (..),
    Runner (..),
    Shape (..),
 )
import Engine.Graph.Meter (AtCap (..))
import Engine.Graph.Stored.Step.Fuel (FuelStep (Fuel), Sing (Fuel))
import Engine.Graph.Ty (TyOf (..))
import Facts.Delivery.Data.Stored.Step.Ship (ShipStep (Gaps), Sing (Gaps))
import Facts.Workgraph.Data.Stored.Step.Fan (
    FanStep (Breakdown, Merge),
    Sing (Breakdown, Merge),
    engineers,
 )
import Flows.Blocks.Logic.Block (AgreeS, agree)
import Flows.Engineer.Logic.Flow (EngineerS, engineer)
import Shared.Stored.FlowName (FlowName (EngineerFlow))

{- | Each @next_round@ spends a round, so a stuck loop ends: Max's cap only
guards a runaway loop. @gaps@ runs once, after the last round, over the
whole run: its own gaps and every child engineer's.
-}
tenX :: Flow (HandleS PickE TenXS) 'Ctx 'Nothing 'PR
tenX =
    Handle
        PickHandler
        ( Do Fuel
            :> Loop
                "round"
                ( agree
                    :> Do (Breakdown engineers)
                    :> parallel (Group engineers (ChildRuns EngineerFlow)) engineer
                    :> Capped (upToByFuel 9 15 50) Stop (Step (Merge engineers))
                )
            :> Do Gaps
        )

type TenXS =
    DoS Fuel
        :>> LoopS
                ( AgreeS
                    :>> DoS Breakdown
                    :>> ParallelS (HandleS PickE EngineerS)
                    :>> CappedS (DoS Merge)
                )
        :>> DoS Gaps
