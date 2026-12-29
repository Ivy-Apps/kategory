module Run.RoleSpec (spec) where

import Data.Bifunctor (first)
import Data.Either (isRight)
import Data.Type.Equality ((:~:) (..))
import Engine.Graph.Combinator (ParallelS)
import Engine.Graph.Effect (Eff (..), Handler (..))
import Engine.Graph.Flow (
    Effects,
    Flow (..),
    Group (..),
    Name,
    Shape (HandleS),
    branchesWith,
    scoped,
 )
import Engine.Graph.Graph (graph)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Ty (TyOf (..))
import Engine.Run.Rung (Rung (..))
import Facts.Workgraph.Api (engineers)
import Flows.Architect.Api (ArchitectS)
import Flows.Blocks.Api (agree)
import Flows.Chief.Api (FleetS)
import Flows.Engineer.Api (EngineerS)
import Flows.Tenx.Api (TenXS, tenX)
import Flows.Upgrader.Api (UpgraderS)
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

    {- The term holds the fork's body as a task's default flow; each child runs its own task's.
    The registry roots it under its principal; forked, its questions go up to the 10x.
    -}
    it
        "forks the registry's engineer flow, less its root's handlers, as each engineer's body"
        $ (\body -> "Handle AskHandler (Handle AwaitHandler (" <> body <> "))")
            <$> lookup engineers (parBodies tenX)
            `shouldBe` Just (case (role EngineerFlow).flow of SomeFlow flow -> show flow)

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

{- | Each fork's body, by its group, shown. Compared by 'show', not
'graph': 'graph' draws a 'Fork' as one state, and a 'Fork' hides the types
'graph' needs of its body.
-}
parBodies :: Flow s i e o -> [(Name, String)]
parBodies = \case
    Do _ -> []
    Capped {} -> []
    f :> g -> parBodies f <> parBodies g
    Id -> []
    Loop _ body -> parBodies body
    Case branches -> concat (branchesWith parBodies branches)
    Exit -> []
    Each body -> parBodies body
    Fork (Group group _) body -> (group, show body) : parBodies body
    Await _ -> []
    Catch body -> parBodies body
    Scope scope body -> first (scoped scope) <$> parBodies body
    Handle _ body -> parBodies body
