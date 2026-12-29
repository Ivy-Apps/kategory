module Engine.Run.Stored.DecisionSpec (spec) where

import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Decision (DecidedBy (..), Decision (..), decisionLine)
import Engine.Run.Stored.Weight (Weight (..))
import Engine.Testlib.DecisionGen (genDecision)
import Hedgehog (assert, forAll)
import Shared.Stored.Text (knownVerbatim)
import Shared.Testlib.TextGen (breaksOrControls)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "decisionLine" $ do
    it "names the lead, and an important decision as such" $
        decisionLine (Decision Lead Important (knownVerbatim "Kept SQLite"))
            `shouldBe` "by the lead, important: Kept SQLite"

    it "names a worker by its role, and no weight on a routine decision" $
        decisionLine
            ( Decision
                (Worker (AgentRole "implementer"))
                Routine
                (knownVerbatim "Kept SQLite")
            )
            `shouldBe` "by worker implementer: Kept SQLite"

    it "is one line with no control character, whatever the role and the words"
        . hedgehog
        $ do
            decision <- forAll genDecision
            assert (not (Text.any breaksOrControls (decisionLine decision)))
