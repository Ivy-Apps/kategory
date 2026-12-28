module Facts.Roadmap.Logic.MergeSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Shared.Stored.StepArtifact (knownNonBlank)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "what holds a merge" $ do
    describe "of the merge guard" $ do
        it "names the needed items that did not merge, in the branch or not" $ do
            held Holds stacked `shouldBe` Right (Just (NeedsNotMerged (pure lower)))
            held Holds [added, ItemAdded (itemOf other), needsBoth]
                `shouldBe` Right (Just (NeedsNotMerged (lower :| [other])))

        it "asks for the order first, then for the final heads" $
            held
                Lacks
                [added, prSet, ItemAdded (itemOf other), needsBoth, onLower, seenAs Merged]
                `shouldBe` Right (Just (NeedsNotMerged (pure other)))

        it "names the merged items whose final head the branch lacks" $
            held Lacks (stacked <> [seenAs Merged])
                `shouldBe` Right (Just (LacksHeads (pure lower)))

        it "is free once the branch holds the final head" $
            held Holds (stacked <> [seenAs Merged]) `shouldBe` Right Nothing

        it
            "asks for no head of an item that merged before the start, or that is not needed"
            $ do
                held Lacks [added, prSet, seenAs Merged, addedUpper, building "one" upper []]
                    `shouldBe` Right Nothing
                held Lacks [added, ItemAdded (itemOf upper)] `shouldBe` Right Nothing

        it "asks for no head of an item whose code was taken out" $
            held Lacks (stacked <> [takenOut, seenAs Merged]) `shouldBe` Right Nothing

    it "lists the final head of each merged item whose code is in the branch" $ do
        let headsAfter events = (`finalHeads` upper) <$> decided events

        headsAfter stacked `shouldBe` Right Map.empty
        headsAfter (stacked <> [seenAs Merged])
            `shouldBe` Right (Map.singleton lower sha)

    describe "of a sighting" $ do
        it "cannot merge while the branch lacks a final head, read or not there yet" $ do
            logged Lacks (stacked <> [seenAs Merged]) CanMerge `shouldBe` Right lacksLower
            logged Holds stacked CanMerge `shouldBe` Right lacksLower

        it "can merge once the branch holds every final head" $
            logged Holds (stacked <> [seenAs Merged]) CanMerge `shouldBe` Right CanMerge

        it "is what GitHub said where that is no merge"
            $ for_
                [ Unfinished NeedsWork
                , Unfinished ChecksRunning
                , Cannot NotApproved
                , Merged
                , Closed
                ]
            $ \seen ->
                logged Lacks stacked seen `shouldBe` Right seen
  where
    addedUpper = ItemAdded (itemWith Engineer [lower] upper)
    needsBoth = ItemAdded (itemWith Engineer [lower, other] upper)
    onLower = building "one" upper [lower]
    stacked = [added, prSet, addedUpper, onLower]
    takenOut = CodeTakenOut upper lower (knownNonBlank "rebased")
    lacksLower = Cannot (LacksHeadOf (pure lower))
    held branch events = (\roadmap -> mergeHeld (const branch) roadmap upper) <$> decided events
    logged branch events seen =
        (\roadmap -> sighted (const branch) roadmap upper seen) <$> decided events
