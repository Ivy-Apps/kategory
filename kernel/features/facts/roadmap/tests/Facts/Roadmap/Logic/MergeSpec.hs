module Facts.Roadmap.Logic.MergeSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "what holds a merge" $ do
    describe "the item of a pull request" $ do
        it "is found in any letter case of its repo" $
            (itemOfPr onePrInCapitals <$> decided stacked) `shouldBe` Right (Just lower)

        it "is none for a pull request no item has" $
            (itemOfPr otherPr <$> decided stacked) `shouldBe` Right Nothing

    describe "of the merge guard" $ do
        it "names the needed items that did not merge, in the branch or not" $ do
            held Holds stacked `shouldBe` Right (Just (NeedsNotMerged (pure lower)))
            held Holds [added, ItemAdded (itemOf other), needsBoth]
                `shouldBe` Right (Just (NeedsNotMerged (lower :| [other])))

        it "asks for the order first, then for the final heads" $
            held
                Lacks
                [added, prSet, ItemAdded (itemOf other), needsBoth, onLower, seenMerged]
                `shouldBe` Right (Just (NeedsNotMerged (pure other)))

        it "names the merged items whose final head the branch lacks" $
            held Lacks (stacked <> [seenMerged])
                `shouldBe` Right (Just (LacksHeads (pure lower)))

        it "names an item under the branch it was built on, until that merged too" $ do
            held Holds (chained <> [otherMerged])
                `shouldBe` Right (Just (NeedsNotMerged (pure lower)))
            held Lacks (chained <> [otherMerged, seenMerged])
                `shouldBe` Right (Just (LacksHeads (lower :| [other])))
            held Holds (chained <> [otherMerged, seenMerged]) `shouldBe` Right Nothing
            held Holds (chained <> [otherMerged, takenOut]) `shouldBe` Right Nothing

        it
            "asks for the final head of one that merged under its base before the start, though that base is gone"
            $ held
                Lacks
                [ added
                , prSet
                , ItemAdded (itemWith Engineer [lower] other)
                , ItemPrSet other otherPr
                , building "two" other [lower]
                , seenMerged
                , ItemAdded (itemWith Engineer [other] upper)
                , building "three" upper [other]
                , PrSeen other otherPr sha (SeenUnmerged Closed)
                , CodeTakenOut upper other flakyCheck
                , needing [] upper
                ]
                `shouldBe` Right (Just (LacksHeads (pure lower)))

        it
            "asks for the final head of one taken out once, that a later start brought back merged"
            $ held
                Lacks
                [ added
                , prSet
                , ItemAdded (itemWith Engineer [lower] other)
                , ItemPrSet other otherPr
                , ItemAdded (itemWith Engineer [lower, other] upper)
                , building "one" upper [lower]
                , takenOut
                , building "two" other [lower]
                , seenMerged
                , building "three" upper [other]
                , PrSeen other otherPr sha (SeenUnmerged Closed)
                , CodeTakenOut upper other flakyCheck
                , needing [lower] upper
                ]
                `shouldBe` Right (Just (LacksHeads (pure lower)))

        it "asks for the final heads after a logged change too" $
            held
                Lacks
                (stacked <> [ItemReleased upper (Changed flakyCheck), seenMerged])
                `shouldBe` Right (Just (LacksHeads (pure lower)))

        it "is free once the branch holds the final head" $
            held Holds (stacked <> [seenMerged]) `shouldBe` Right Nothing

        it
            "asks for no head of an item that merged before the start, or that is not needed"
            $ do
                held Lacks [added, prSet, seenMerged, addedUpper, building "one" upper []]
                    `shouldBe` Right Nothing
                held Lacks [added, ItemAdded (itemOf upper)] `shouldBe` Right Nothing

        it "asks for no head of an item whose code was taken out" $
            held Lacks (stacked <> [takenOut, seenMerged]) `shouldBe` Right Nothing

    it "lists the final head of each merged item whose code is in the branch" $ do
        let headsAfter events = (`finalHeads` upper) <$> decided events

        headsAfter stacked `shouldBe` Right Map.empty
        headsAfter (stacked <> [seenMerged])
            `shouldBe` Right (Map.singleton lower sha)

    describe "of a sighting" $ do
        it "cannot merge while the branch lacks a final head, read or not there yet" $ do
            logged Lacks (stacked <> [seenMerged]) canMerge
                `shouldBe` Right (SeenUnmerged lacksLower)
            logged Holds stacked canMerge `shouldBe` Right (SeenUnmerged lacksLower)
            logged Holds (chained <> [otherMerged]) canMerge
                `shouldBe` Right (SeenUnmerged lacksLower)

        it "can merge once the branch holds every final head" $
            logged Holds (stacked <> [seenMerged]) canMerge `shouldBe` Right canMerge

        it "is what GitHub said where that is no merge"
            $ for_
                [ SeenUnmerged draft
                , SeenUnmerged (Unfinished ChecksRunning)
                , SeenUnmerged (Cannot (HasObstacle NotApproved))
                , Merged
                , SeenUnmerged Closed
                ]
            $ \seen ->
                logged Lacks stacked seen `shouldBe` Right seen
  where
    canMerge = SeenUnmerged CanMerge
    needsBoth = ItemAdded (itemWith Engineer [lower, other] upper)
    onLower = building "one" upper [lower]
    held branch events = (\roadmap -> mergeHeld (const branch) roadmap upper) <$> decided events
    logged branch events seen =
        (\roadmap -> sighted (const branch) roadmap upper seen) <$> decided events
