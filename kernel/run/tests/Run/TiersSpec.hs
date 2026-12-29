module Run.TiersSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Run.Tiers (Bound (..), Movable (..), tiersFor)
import Shared.Stored.Tier (Tier (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Run.Tiers" $ do
    it "lets each kind of line take these tiers" $
        [(movable, tiersFor movable) | movable <- Free : map Bound [minBound ..]]
            `shouldBe` [ (Free, Core :| [Useful, Archive])
                       , (Bound Rule, Core :| [Useful])
                       , (Bound CurrentFleetGoal, Core :| [Archive])
                       , (Bound CurrentGoal, Core :| [])
                       ]
