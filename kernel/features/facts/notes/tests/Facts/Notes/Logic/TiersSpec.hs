module Facts.Notes.Logic.TiersSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Facts.Notes.Data.Derived.State (Bound (..), Movable (..))
import Facts.Notes.Logic.Tiers (tiersFor)
import Shared.Stored.Tier (Tier (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "the tiers a line may take" $ do
    it "lets each kind of line take these" $
        [(movable, tiersFor movable) | movable <- Free : map Bound [minBound ..]]
            `shouldBe` [ (Free, Core :| [Useful, Archive])
                       , (Bound Rule, Core :| [Useful])
                       , (Bound CurrentFleetGoal, Core :| [Archive])
                       , (Bound CurrentGoal, Core :| [])
                       ]
