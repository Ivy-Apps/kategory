module Run.CatalogSpec (spec) where

import Data.Map.Strict qualified as Map
import Engine.Graph.Combinator (ChoiceS, SkippableS, choice, skippableBlock)
import Engine.Graph.Flow (Branch (..), Branches (..), Flow (..), Shape (..))
import Engine.Graph.Step (eventText)
import Engine.Graph.Ty (TyOf (..))
import Flows.Engineer.Api (engineer)
import Run.Catalog (flowOutcomes, outcomeEvent, termSkips, termSteps)
import Shared.Stored.Fuel (PerFuel (..), SkipWhen (..), always)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Run.Catalog" $ do
    -- No layer lists a flow's picks and skips: the flow's term names each way on.
    it
        "names each label of a choice and both ways of a skippable block as the events a run records"
        $ map (eventText . outcomeEvent) (foldMap flowOutcomes (termSteps sized))
            `shouldBe` ["size.small", "size.big", "skip_tidy.skip", "skip_tidy.run"]

    -- Research is no skip: the gather's agent chooses it, or enough.
    it
        "skips derisk, the plan's refine passes, the refactor and the PR's polish at Low, and the refactor at or below 100 changed lines at Balanced"
        $ Map.fromList (termSkips engineer)
            `shouldBe` Map.fromList
                [ ("derisk", PerFuel Always Never Never)
                , ("refine", PerFuel Always Never Never)
                , ("refactor", PerFuel Always (AtOrBelow 100) Never)
                , ("polish", PerFuel Always Never Never)
                ]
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
