module Engine.Graph.CombinatorSpec (spec) where

import Engine.Graph.Combinator (ChoiceS, SkippableS, choice, skippableBlock)
import Engine.Graph.Flow (Branch (..), Branches (..), Flow (..), Shape (..))
import Engine.Graph.Step (eventText)
import Engine.Graph.Ty (TyOf (..))
import Run.Catalog (flowOutcomes, outcomeEvent, termSteps)
import Shared.Stored.Fuel (SkipWhen (..), always)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Engine.Graph.Combinator" $ do
    -- No layer lists a flow's picks and skips: the flow's term names each way on.
    it
        "names each label of a choice and both ways of a skippable block as the events a run records"
        $ map (eventText . outcomeEvent) (foldMap flowOutcomes (termSteps sized))
            `shouldBe` ["size.small", "size.big", "skip_tidy.skip", "skip_tidy.run"]
  where
    sized ::
        Flow
            ( ChoiceS 'Ctx '[ '("small", 'Ctx), '("big", 'Ctx)] '[IdS, IdS]
                :>> SkippableS 'Ctx IdS
            )
            'Ctx
            'Nothing
            'Ctx
    sized =
        choice "size" (#small :-> Id :& #big :-> Id :& End)
            :> skippableBlock "tidy" (always (AtOrBelow 100)) Id
