module Flows.Tenx.Logic.FlowSpec (spec) where

import Data.Bifunctor (first)
import Data.Either (isRight)
import Data.Map.Strict qualified as Map
import Engine.Graph.Flow (Flow (..), Group (..), Name, branchesWith, scoped)
import Engine.Graph.Graph (Cap (..), OpenGraph (..), graph)
import Engine.Graph.Meter (AtCap (..), Limit (..), someMeterName)
import Engine.Graph.Stored.StateName (StateName (..))
import Facts.Workgraph.Data.Stored.Step.Fan (engineers)
import Flows.Blocks.Testlib.Skips (skipsKept)
import Flows.Tenx.Logic.Flow (tenX)
import Run.Role (RoleDef (..), SomeFlow (..), role)
import Shared.Stored.FlowName (FlowName (EngineerFlow))
import Shared.Stored.Fuel (PerFuel (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Flows.Tenx.Logic.Flow" $ do
    it "builds: no state has two edges on one event, no loop id is used twice" $
        graph tenX `shouldSatisfy` isRight

    -- Max's cap only guards a runaway loop; a spend past it stops the run.
    it "caps the merge's next rounds at 9, 15 or 50 by Fuel, then stops" $
        lookup "Rounds"
            . map (\cap -> (someMeterName cap.meter, (cap.limit, cap.atCap)))
            . Map.elems
            . (.caps)
            <$> graph tenX
            `shouldBe` Right (Just (UpTo <$> PerFuel 9 15 50, Stop))

    {- The steps #351's Keep law names run inside each engineer, whose own spec
    holds them: here no level may skip the await of the engineers, nor
    the merge their PRs end in, nor the run's closing @gaps@ (#622).
    -}
    it "no_mode_skips_kept_steps" $
        skipsKept (graph tenX) (map StateName ["engineers", "merge", "gaps"])
            `shouldBe` []

    {- The term holds the fork's body as a task's default flow; each child runs its own task's.
    The registry roots it under its principal; forked, its questions go up to the 10x.
    -}
    it
        "forks the registry's engineer flow, less its root's handlers, as each engineer's body"
        $ (\body -> "Handle AskHandler (Handle AwaitHandler (" <> body <> "))")
            <$> lookup engineers (parBodies tenX)
            `shouldBe` Just (case (role EngineerFlow).flow of SomeFlow flow -> show flow)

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
