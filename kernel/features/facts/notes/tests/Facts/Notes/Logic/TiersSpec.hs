module Facts.Notes.Logic.TiersSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Facts.Notes.Data.Derived.State (Bound (..), Movable (..))
import Facts.Notes.Logic.Tiers (tiersFor)
import Shared.Stored.Tier (Tier (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "the tiers a line may take" $ do
    it "lets each kind of line take these" $
        [ (movable, tiersFor movable)
        | movable <-
            Free : map (Bound . pure) [minBound ..] <> [Bound (Rule :| [CurrentFleetGoal])]
        ]
            `shouldBe` [ (Free, Core :| [Useful, Archive])
                       , (Bound (pure Rule), Core :| [Useful])
                       , (Bound (pure CurrentFleetGoal), Core :| [Archive])
                       , (Bound (pure CurrentGoal), Core :| [])
                       , (Bound (pure Decided), Core :| [Useful])
                       , (Bound (pure NewestPlan), Core :| [])
                       , (Bound (pure NewestBrief), Core :| [])
                       , (Bound (pure FirstMessage), Core :| [])
                       , (Bound (pure MessageInCore), Core :| [])
                       , (Bound (Rule :| [CurrentFleetGoal]), Core :| [])
                       ]
