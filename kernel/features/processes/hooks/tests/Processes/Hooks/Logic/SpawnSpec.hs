module Processes.Hooks.Logic.SpawnSpec (spec) where

import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Engine.Graph.Graph (Node (..), Place (..))
import Engine.Graph.Step (stepName)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Facts.Workgraph.Api (Sing (Refactor))
import Processes.Hooks.Logic.Spawn
import Run.Testlib.RunGen (loadSteps, loadStepsWith)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "the hooks" $ do
    steps <- runIO loadSteps

    describe "a spawn off the advice" $ do
        let refactor = At (Place [] mempty (stepName Refactor))
            role = AgentRole
        it "warns on a flow role that is not the one advised" $
            offAdvice steps refactor (role "refactorer") (role "fixer")
                `shouldBe` Just "state: the advice is SPAWN refactorer, not fixer"

        it
            "takes the advised role, one spawned beside it, a later implementer slice and a role outside the flows"
            $ map
                (offAdvice steps refactor (role "refactorer") . role)
                ["refactorer", "reviewer", "checker", "implementer", "Explore"]
                `shouldBe` replicate 5 Nothing

        it
            "takes a lane's reviewer role for the lane advised, and warns on another family"
            $ map
                (offAdvice steps refactor (role "tests-reviewer") . role)
                ["tests-reviewer", "blockers-reviewer", "fixer"]
                `shouldBe` [Nothing, Nothing, Just "state: the advice is SPAWN tests-reviewer, not fixer"]

        it "takes a member of the advised role's family, its head included" $ do
            members <- loadStepsWith (Map.singleton "quick-fixer" "fixer")
            map
                (offAdvice members refactor (role "quick-fixer") . role)
                ["fixer", "quick-fixer", "refactorer"]
                `shouldBe` [ Nothing
                           , Nothing
                           , Just "state: the advice is SPAWN quick-fixer, not refactorer"
                           ]

        for_ ["implementers", "fixers"] $ \group ->
            it
                ( "takes any slice's worker at the await of the "
                    <> Text.unpack group
                    <> ", and warns on another role"
                )
                $ map
                    ( offAdvice
                        steps
                        (At (Place [] mempty (StateName group)))
                        (role "refactorer")
                        . role
                    )
                    ["implementer", "fixer", "pr-describer"]
                    `shouldBe` [ Nothing
                               , Nothing
                               , Just "state: the advice is SPAWN refactorer, not pr-describer"
                               ]
