module Processes.RoadmapWatch.Logic.SightingsSpec (spec) where

import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Facts.Roadmap.Testlib.RoadmapGen (
    Accepted (..),
    genAcceptedAfter,
    genSeen,
 )
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Processes.RoadmapWatch.Api
import Shared.Stored.StepArtifact (PrAddress, Sha (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "the sightings of a tick" $ do
    describe "of one item" $ do
        it "are logged where the state or the head changed" $ do
            ofLower [added, prSet] (look draft) `shouldBe` logs [seenAs draft]
            ofLower [added, prSet, seenAs draft] (look Closed)
                `shouldBe` logs [seenAs Closed]
            ofLower [added, prSet, seenAs draft] (Look onePr otherSha (SeenUnmerged draft))
                `shouldBe` logs [PrSeen lower onePr otherSha (SeenUnmerged draft)]

        it "log a merge by hand" $
            ofLower [added, prSet, seenAs draft] mergedLook
                `shouldBe` logs [seenMerged]

        for_
            [ ("a repeat", [added, prSet, seenAs draft], look draft)
            , ("a merged item", [added, prSet, seenMerged], look draft)
            ,
                ( "a pull request it no longer has"
                , [added, ItemPrSet lower otherPr]
                , look draft
                )
            , ("a dropped item", [added, prSet, ItemDropped lower], look CanMerge)
            ]
            $ \(name, events, seen) ->
                it ("log nothing for " <> name) $ ofLower events seen `shouldBe` logs []

    describe "of an item GitHub would merge, on a merged one" $ do
        it "ask first whether its branch holds the final head" $
            ofUpper Map.empty [seenMerged]
                `shouldBe` Right ([], Map.singleton pair thirdPr)

        it "log what the answer makes of it" $ do
            ofUpper (Map.singleton pair Holds) [seenMerged]
                `shouldBe` logs [upperSeen CanMerge]
            ofUpper (Map.singleton pair Lacks) [seenMerged]
                `shouldBe` logs [upperSeen lacksLower]

        it "ask nothing again once it was logged at this head" $
            ofUpper Map.empty [seenMerged, upperSeen CanMerge] `shouldBe` logs []

    it "ask nothing while the item under it did not merge: it cannot merge anyway" $
        ofUpper Map.empty [] `shouldBe` logs [upperSeen lacksLower]

    it "take a merge of the same tick into account" $
        ofLooks
            Map.empty
            (Map.fromList [(lower, mergedLook), (upper, upperLook)])
            onLower
            `shouldBe` Right ([seenMerged], Map.singleton pair thirdPr)

    it "settle an item once its state is logged and no question on it is open" $ do
        let settledBy ancestry looks =
                fmap ((.settled) . sightings (at 200) ancestry (Map.fromList looks)) . decided
            upperOn ancestry more = settledBy ancestry [(upper, upperLook)] (onLower <> more)

        settledBy Map.empty [] [added, prSet] `shouldBe` Right Set.empty
        settledBy Map.empty [(lower, look draft)] [added, prSet]
            `shouldBe` Right Set.empty
        settledBy Map.empty [(lower, look draft)] [added, prSet, seenAs draft]
            `shouldBe` Right (Set.singleton lower)
        upperOn Map.empty [seenMerged] `shouldBe` Right Set.empty
        upperOn (Map.singleton pair Holds) [seenMerged, upperSeen CanMerge]
            `shouldBe` Right (Set.singleton upper)

    it "come from two replies that agree on the head and the state" $ do
        let told = Map.fromList [(lower, look draft), (upper, upperLook)]

        agreed told told `shouldBe` told
        agreed (Map.insert lower (look CanMerge) told) told
            `shouldBe` Map.delete lower told
        agreed (Map.insert lower (Look onePr otherSha (SeenUnmerged draft)) told) told
            `shouldBe` Map.delete lower told
        agreed Map.empty told `shouldBe` Map.empty

    it "are asked for the pull request of each item that did not merge" $ do
        let asked = fmap (map (fmap (.address)) . openPrs) . decided

        asked onLower `shouldBe` Right [(lower, onePr), (upper, thirdPr)]
        asked (onLower <> [seenMerged]) `shouldBe` Right [(upper, thirdPr)]
        asked [added] `shouldBe` Right []

    it "name an item that truly lacks a head by an answer for its logged head alone" $ do
        let lackedWith ancestry =
                (\roadmap -> trulyLacked ancestry roadmap upper)
                    <$> decided (onLower <> [upperSeen lacksLower, seenMerged])

        lackedWith (Map.singleton pair Lacks) `shouldBe` Right (Set.singleton lower)
        lackedWith (Map.singleton pair Holds) `shouldBe` Right Set.empty
        lackedWith (Map.singleton (HeadPair sha sha) Lacks) `shouldBe` Right Set.empty
        lackedWith Map.empty `shouldBe` Right Set.empty

    modifyMaxSuccess (const 300) $ do
        it "give nothing more once logged" $
            hedgehog $ do
                tick <- forAll genTick
                let found = sightings (at 200) tick.ancestry tick.looks tick.roadmap
                cover 30 "something is logged" $ not (null found.toLog)

                logged <- either (fail . show) pure (loggedOn tick.roadmap found.toLog)
                (sightings (at 200) tick.ancestry tick.looks logged).toLog === []

        it "settle every item looked at once logged, unless a question is open" $
            hedgehog $ do
                tick <- forAll genTick
                let found = sightings (at 200) tick.ancestry tick.looks tick.roadmap
                logged <- either (fail . show) pure (loggedOn tick.roadmap found.toLog)
                let next = sightings (at 200) tick.ancestry tick.looks logged
                    allSettled = next.settled == Map.keysSet tick.looks
                cover 10 "an item was not settled before" (found.settled /= next.settled)
                cover 5 "a question is open" $ not (null next.toRead)

                allSettled === null next.toRead

        it "never say it can merge before every final head is known to be held" $
            hedgehog $ do
                tick <- forAll genTick
                let found = sightings (at 200) tick.ancestry tick.looks tick.roadmap
                logged <- either (fail . show) pure (loggedOn tick.roadmap found.toLog)
                let asked =
                        [ Map.lookup (HeadPair head' final) tick.ancestry
                        | PrSeen item _ head' (SeenUnmerged CanMerge) <- found.toLog
                        , final <- Map.elems (finalHeads logged item)
                        ]
                cover 3 "one on a merged item can merge" $ any isJust asked
                cover 5 "a question is open" $ not (null found.toRead)

                filter (/= Just Holds) asked === []
  where
    logs events = Right (events, Map.empty)
    look = Look onePr sha . SeenUnmerged
    mergedLook = Look onePr sha Merged
    ofLower events seen = ofLooks Map.empty (Map.singleton lower seen) events
    ofUpper ancestry more = ofLooks ancestry (Map.singleton upper upperLook) (onLower <> more)
    onLower = stacked <> [ItemPrSet upper thirdPr]
    upperLook = Look thirdPr otherSha (SeenUnmerged CanMerge)
    upperSeen = PrSeen upper thirdPr otherSha . SeenUnmerged
    pair = HeadPair otherSha sha

ofLooks ::
    Ancestry ->
    Map ItemId Look ->
    [RoadmapEvent] ->
    Either Refusal ([RoadmapEvent], Map HeadPair PrAddress)
ofLooks ancestry looks =
    fmap
        ((\found -> (found.toLog, found.toRead)) . sightings (at 200) ancestry looks)
        . decided

loggedOn :: Roadmap -> [RoadmapEvent] -> Either Refusal Roadmap
loggedOn = replayed decide (at . (+ 200))

data Tick = Tick {roadmap :: Roadmap, looks :: Map ItemId Look, ancestry :: Ancestry}
    deriving stock (Show)

-- | A roadmap, what GitHub shows of some of its items, and some of git's answers.
genTick :: Gen Tick
genTick = do
    begin <-
        Gen.element
            [[], chained, chained <> [seenMerged], chained <> [seenMerged, otherMerged]]
    roadmap <- (.roadmap) <$> genAcceptedAfter 25 begin
    looks <-
        Map.fromList
            <$> ( traverse genLook
                    =<< Gen.subsequence [(item.id, pr) | item <- items roadmap, Just pr <- [item.pr]]
                )
    ancestry <-
        Map.fromList
            <$> ( traverse genAnswer
                    =<< Gen.subsequence [HeadPair branch final | branch <- heads, final <- heads]
                )
    pure Tick {roadmap, looks, ancestry}
  where
    genLook :: (ItemId, PrAddress) -> Gen (ItemId, Look)
    genLook (item, pr) = do
        head' <- Gen.element heads
        seen <- Gen.frequency [(2, pure (SeenUnmerged CanMerge)), (1, genSeen)]
        pure (item, Look pr head' seen)
    genAnswer pair = (pair,) <$> Gen.frequency [(3, pure Holds), (1, pure Lacks)]
    heads = [sha, otherSha, Sha "fedcba9876543210fedcba9876543210fedcba98"]
