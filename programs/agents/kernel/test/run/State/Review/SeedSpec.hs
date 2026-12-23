-- | The seed rule's laws: today's review-lead rule, over every Fuel, tier and fact.
module State.Review.SeedSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Hedgehog (PropertyT, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import State.Category.Fuel (Fuel (..))
import State.Review.Reviewer (
    Depth (..),
    Lane (..),
    LockedReviewer (..),
    laneOf,
    spawnable,
 )
import State.Review.Seed (
    DiffFacts (..),
    Sweep (..),
    Tier (..),
    lockedReviewers,
    noFacts,
 )
import State.Run.EventGen (genFacts, genTier)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "lockedReviewers" $ do
    it "seeds house-rules exactly once, at the head, at every Fuel and tier"
        . hedgehog
        $ do
            (fuel, tier, facts) <- seeding
            let seeded = toList (lockedReviewers fuel tier facts)
            take 1 seeded === [HouseRules]
            length (filter (== HouseRules) seeded) === 1

    it "seeds blockers on code and sensitive diffs at every Fuel"
        . hedgehog
        $ do
            (fuel, tier, facts) <- seeding
            let seeded = lockedReviewers fuel tier facts
            case tier of
                DocsOnly _ -> pure ()
                Code -> assert (any isBlockers seeded)
                Sensitive -> assert (any isBlockers seeded)

    it "seeds a deep blockers exactly on a sensitive diff" . hedgehog $ do
        (fuel, tier, facts) <- seeding
        (Blockers Deep `elem` lockedReviewers fuel tier facts)
            === (tier == Sensitive)

    it "seeds all five spawnable lanes at Max on code and sensitive diffs"
        . hedgehog
        $ do
            (_, _, facts) <- seeding
            tier <- forAll (Gen.element [Code, Sensitive])
            fmap laneOf (lockedReviewers Max tier facts)
                === HouseRulesLane
                    :| [BlockersLane, RegressionsLane, DataModelLane, TestsLane]

    it "seeds regressions at Balanced and Max on every code and sensitive diff"
        . hedgehog
        $ do
            (_, _, facts) <- seeding
            fuel <- forAll (Gen.element [Balanced, Max])
            tier <- forAll (Gen.element [Code, Sensitive])
            assert (Regressions `elem` lockedReviewers fuel tier facts)

    it "never seeds a retired lane" . hedgehog $ do
        (fuel, tier, facts) <- seeding
        assert (all (spawnable . laneOf) (lockedReviewers fuel tier facts))

    it "seeds at Low only house-rules and blockers, whatever the facts"
        . hedgehog
        $ do
            (_, tier, facts) <- seeding
            fmap laneOf (lockedReviewers Low tier facts)
                === HouseRulesLane :| [BlockersLane]

    describe "at Low" $ do
        it "seeds house-rules and standard blockers on a code diff with a model change" $
            lockedReviewers
                Low
                Code
                noFacts {changesModel = True, changesTests = True}
                `shouldBe` HouseRules :| [Blockers Standard]

        it "seeds house-rules and deep blockers on a sensitive diff" $
            lockedReviewers
                Low
                Sensitive
                noFacts {changesModel = True}
                `shouldBe` HouseRules :| [Blockers Deep]

    describe "at Balanced" $ do
        it "seeds house-rules, blockers and regressions alone on code with no facts" $
            lockedReviewers Balanced Code noFacts
                `shouldBe` HouseRules :| [Blockers Standard, Regressions]

        it "seeds the model lanes on a model change and tests on a test change" $
            lockedReviewers
                Balanced
                Sensitive
                noFacts {changesModel = True, changesTests = True}
                `shouldBe` HouseRules :| [Blockers Deep, Regressions, DataModel, Tests]

        it
            "seeds on docs-only blockers on a sweep hit, the model lanes on a model change"
            $ ( lockedReviewers Balanced (DocsOnly SweepClean) noFacts
              , lockedReviewers
                    Balanced
                    (DocsOnly SweepHit)
                    noFacts {changesModel = True}
              )
                `shouldBe` ( HouseRules :| []
                           , HouseRules :| [Blockers Standard, DataModel]
                           )

    it "seeds the model lanes on docs-only at Max, and blockers on a sweep hit" $
        ( lockedReviewers Max (DocsOnly SweepClean) noFacts
        , lockedReviewers
            Max
            (DocsOnly SweepHit)
            noFacts
        )
            `shouldBe` ( HouseRules :| [DataModel]
                       , HouseRules :| [Blockers Standard, DataModel]
                       )

seeding :: (Monad m) => PropertyT m (Fuel, Tier, DiffFacts)
seeding =
    (,,)
        <$> forAll Gen.enumBounded
        <*> forAll genTier
        <*> forAll genFacts

isBlockers :: LockedReviewer -> Bool
isBlockers = \case
    Blockers _ -> True
    Regressions -> False
    HouseRules -> False
    DataModel -> False
    Scream -> False
    Tests -> False
