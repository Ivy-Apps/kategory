module Run.TiersSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Run.Tiers (Movable (..), tiersFor)
import Shared.Stored.Tier (Tier (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Run.Tiers" $ do
    it "lets each kind of line take these tiers" $
        [(movable, tiersFor movable) | movable <- [minBound ..]]
            `shouldBe` [ (Item, Core :| [Useful, Archive])
                       , (Rule, Core :| [Useful])
                       , (PastFleetGoal, Core :| [Useful, Archive])
                       , (CurrentFleetGoal, Core :| [Archive])
                       , (CurrentGoal, Core :| [])
                       ]
