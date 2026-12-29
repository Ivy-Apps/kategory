-- | The seed rule's laws: today's review-lead rule, over every Fuel, tier and fact.
module Facts.Review.Logic.SeedSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Facts.Review.Data.Stored.Reviewer (
    Depth (..),
    Lane (..),
    LockedReviewer (..),
    laneOf,
    spawnable,
 )
import Facts.Review.Data.Stored.Tier (
    DiffFacts (..),
    Sweep (..),
    Tier (..),
 )
import Facts.Review.Logic.Seed (
    GroupCount (..),
    lockedReviewers,
    noFacts,
 )
import Facts.Review.Testlib.ReviewerGen (genFacts, genTier)
import Hedgehog (PropertyT, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Fuel (Fuel (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "lockedReviewers" $ do
    it "seeds house-rules exactly once, at the head, at every Fuel and tier"
        . hedgehog
        $ do
            (fuel, tier, facts, groups) <- seeding
            let seeded = toList (lockedReviewers fuel tier facts groups)
            take 1 seeded === [HouseRules]
            length (filter (== HouseRules) seeded) === 1

    it "seeds blockers on code and sensitive diffs at every Fuel"
        . hedgehog
        $ do
            (fuel, tier, facts, groups) <- seeding
            let seeded = lockedReviewers fuel tier facts groups
            case tier of
                DocsOnly _ -> pure ()
                Code -> assert (any isBlockers seeded)
                Sensitive -> assert (any isBlockers seeded)

    it "seeds a deep blockers exactly on a sensitive diff" . hedgehog $ do
        (fuel, tier, facts, groups) <- seeding
        (Blockers Deep `elem` lockedReviewers fuel tier facts groups)
            === (tier == Sensitive)

    it "seeds all five spawnable lanes at Max on code and sensitive diffs"
        . hedgehog
        $ do
            (_, _, facts, groups) <- seeding
            tier <- forAll (Gen.element [Code, Sensitive])
            fmap laneOf (lockedReviewers Max tier facts groups)
                === HouseRulesLane
                    :| [BlockersLane, RegressionsLane, DataModelLane, TestsLane]

    it "never seeds a retired lane" . hedgehog $ do
        (fuel, tier, facts, groups) <- seeding
        assert (all (spawnable . laneOf) (lockedReviewers fuel tier facts groups))

    it "seeds at Low only house-rules and blockers, whatever the facts and groups"
        . hedgehog
        $ do
            (_, tier, facts, groups) <- seeding
            fmap laneOf (lockedReviewers Low tier facts groups)
                === HouseRulesLane :| [BlockersLane]

    describe "at Low" $ do
        it "seeds house-rules and standard blockers on a code diff with a model change" $
            lockedReviewers
                Low
                Code
                noFacts {changesModel = True, changesTests = True}
                (GroupCount 0)
                `shouldBe` HouseRules :| [Blockers Standard]

        it "seeds house-rules and deep blockers on a sensitive diff" $
            lockedReviewers
                Low
                Sensitive
                noFacts {changesModel = True}
                (GroupCount 0)
                `shouldBe` HouseRules :| [Blockers Deep]

    describe "at Balanced" $ do
        it "seeds regressions on code only with no requirement group" $
            ( lockedReviewers Balanced Code noFacts (GroupCount 0)
            , lockedReviewers Balanced Code noFacts (GroupCount 1)
            )
                `shouldBe` ( HouseRules :| [Blockers Standard, Regressions]
                           , HouseRules :| [Blockers Standard]
                           )

        it "seeds the model lanes on a model change and tests on a test change" $
            lockedReviewers
                Balanced
                Sensitive
                noFacts {changesModel = True, changesTests = True}
                (GroupCount 2)
                `shouldBe` HouseRules :| [Blockers Deep, DataModel, Tests]

        it
            "seeds on docs-only blockers on a sweep hit, the model lanes on a model change"
            $ ( lockedReviewers Balanced (DocsOnly SweepClean) noFacts (GroupCount 0)
              , lockedReviewers
                    Balanced
                    (DocsOnly SweepHit)
                    noFacts {changesModel = True}
                    (GroupCount 0)
              )
                `shouldBe` ( HouseRules :| []
                           , HouseRules :| [Blockers Standard, DataModel]
                           )

    it "seeds the model lanes on docs-only at Max, and blockers on a sweep hit" $
        ( lockedReviewers Max (DocsOnly SweepClean) noFacts (GroupCount 0)
        , lockedReviewers
            Max
            (DocsOnly SweepHit)
            noFacts
            (GroupCount 0)
        )
            `shouldBe` ( HouseRules :| [DataModel]
                       , HouseRules :| [Blockers Standard, DataModel]
                       )

seeding :: (Monad m) => PropertyT m (Fuel, Tier, DiffFacts, GroupCount)
seeding =
    (,,,)
        <$> forAll Gen.enumBounded
        <*> forAll genTier
        <*> forAll genFacts
        <*> forAll (GroupCount <$> Gen.integral (Range.linear 0 5))

isBlockers :: LockedReviewer -> Bool
isBlockers = \case
    Blockers _ -> True
    Regressions -> False
    HouseRules -> False
    DataModel -> False
    Scream -> False
    Tests -> False
