-- | The engineer flow of #351: from a task's context, at the Fuel given it, to a ready PR.
module Flows.Engineer.Logic.Flow (engineer, EngineerS) where

import Engine.Graph.Effect (Eff (PickE), Handler (PickHandler))
import Engine.Graph.Flow (Flow (..), Shape (..))
import Engine.Graph.Stored.Step.Fuel (FuelStep (Fuel), Sing (Fuel))
import Engine.Graph.Ty (TyOf (..))
import Flows.Blocks.Logic.Block (
    AgreeS,
    BuildS,
    DescribeS,
    ReviewS,
    ShipS,
    agree,
    build,
    describe,
    review,
    ship,
 )

engineer :: Flow (HandleS PickE EngineerS) 'Ctx 'Nothing 'PR
engineer = Handle PickHandler (Do Fuel :> agree :> build :> review :> describe :> ship)

type EngineerS =
    DoS Fuel :>> AgreeS :>> BuildS :>> ReviewS :>> DescribeS :>> ShipS
