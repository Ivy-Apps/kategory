module Run.RoleSpec (spec) where

import Data.Either (isRight)
import Data.Type.Equality ((:~:) (..))
import Engine.Graph.Combinator (ParallelS)
import Engine.Graph.Effect (Eff (..), Handler (..))
import Engine.Graph.Flow (
    AgentRole (..),
    Effects,
    Flow (Handle),
    Shape (HandleS),
 )
import Engine.Graph.Graph (graph)
import Engine.Graph.Ty (TyOf (..))
import Engine.Run.Rung (Rung (..))
import Flows.Architect.Logic.Flow (ArchitectS)
import Flows.Blocks.Logic.Block (agree)
import Flows.Chief.Logic.Flow (FleetS)
import Flows.Engineer.Logic.Flow (EngineerS)
import Flows.Tenx.Logic.Flow (TenXS)
import Flows.Upgrader.Logic.Flow (UpgraderS)
import Run.Role (RoleDef (..), SomeFlow (..), flowOut, leads, role)
import Shared.Stored.FlowName (FlowName (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Run.Role" $ do
    describe "RoleDef" $ do
        it "leads a flow that ends in a plan, not a PR" $ do
            let planner =
                    RoleDef
                        (AgentRole "planner")
                        (SomeFlow (Handle AskHandler (Handle PickHandler agree)))
                        Lead
            flowOut planner.flow `shouldBe` Plan
            case planner.flow of
                SomeFlow flow -> graph flow `shouldSatisfy` isRight

        it
            "keeps the engineer's and the 10x's flows ending in a PR, the architect's in its child engineers' PRs, the upgrader's and the fleet's in their context, the review's and the pr-review's in findings"
            $ map (flowOut . (.flow) . role) [minBound .. maxBound]
                `shouldBe` [PR, PR, List PR, Ctx, Ctx, Findings, Findings]

        it "has the upgrader lead its flow from the lead's rung, spawned or not" $
            (leads (AgentRole "upgrader"), (role UpgraderFlow).rung)
                `shouldBe` (Just UpgraderFlow, Lead)

    describe "Effects"
        $ it
            "each registered flow raises picks and questions, one that ships or forks PRs its waits, a forked engineer its questions and waits, a root none: checked as this module compiles"
        $ do
            effectsRaised `shouldBe` (Refl, Refl, Refl, Refl, Refl, Refl)
            rootsHandled `shouldBe` (Refl, Refl, Refl, Refl, Refl)

{- | The effects each registered flow's body leaves to its handlers. The 10x
and the architect fork handled engineers: their picks are their own, their
questions and waits bubble up to the forking flow.
-}
effectsRaised ::
    ( Effects EngineerS :~: '[PickE, AskE, AwaitE]
    , Effects TenXS :~: '[PickE, AskE, AwaitE]
    , Effects ArchitectS :~: '[PickE, AskE, AwaitE]
    , Effects UpgraderS :~: '[PickE, AskE]
    , Effects FleetS :~: '[PickE, AskE]
    , Effects (ParallelS (HandleS PickE EngineerS)) :~: '[AskE, AwaitE]
    )
effectsRaised = (Refl, Refl, Refl, Refl, Refl, Refl)

-- | A registered flow, at the root, leaves nothing: its principal answers its questions, its waits settle there.
rootsHandled ::
    ( Effects (AtRoot EngineerS) :~: '[]
    , Effects (AtRoot TenXS) :~: '[]
    , Effects (AtRoot ArchitectS) :~: '[]
    , Effects (AtRoot UpgraderS) :~: '[]
    , Effects (AtRoot FleetS) :~: '[]
    )
rootsHandled = (Refl, Refl, Refl, Refl, Refl)

-- | A flow under the handlers its root adds.
type AtRoot s = HandleS AskE (HandleS AwaitE (HandleS PickE s))
