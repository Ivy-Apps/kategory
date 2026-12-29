module Processes.RoadmapStart.Logic.BaseSpec (spec) where

import Data.Foldable (for_)
import Data.List (elemIndex, isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Facts.Roadmap.Testlib.RoadmapGen (genEndedRoadmap)
import Hedgehog (annotateShow, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Processes.RoadmapStart.Api
import Shared.Stored.StepArtifact (Sha (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the heads a start merges in" $ do
    it "are main alone for an item that needs none" $
        headsOf lower [added] `shouldBe` Right [mainTip]

    it "are the open lower item's head, without main" $
        headsOf upper [added, prSet, seenAs draft, addedUpper] `shouldBe` Right [sha]

    it "are main alone where the lower item merged before the first start" $
        headsOf upper [added, prSet, seenMerged, addedUpper] `shouldBe` Right [mainTip]

    it "are the lower item's final head, then main, on a restart after it merged" $
        headsOf upper (stacked <> [seenMerged]) `shouldBe` Right [sha, mainTip]

    it "are the open lower item's head again on a restart" $
        headsOf upper (stacked <> [seenAs draft]) `shouldBe` Right [sha]

    it "are the final head, the open one, then main where one of two merged" $
        headsOf upper (onBoth <> [PrSeen other otherPr otherSha Merged, seenAs draft])
            `shouldBe` Right [otherSha, sha, mainTip]

    it "leave out a needed item whose pull request was closed" $
        headsOf upper (stacked <> [seenAs Closed]) `shouldBe` Right [mainTip]

    it "leave out the final head of an item whose code was taken out" $
        headsOf upper (stacked <> [takenOut, seenMerged]) `shouldBe` Right [mainTip]

    it "name no head of a new pull request that was not seen yet" $
        headsOf upper (stacked <> [seenAs draft, ItemPrSet lower otherPr])
            `shouldBe` Right []

    it "leave out an open item whose pull request moved to another repository" $
        headsOf upper (inOneRepo <> [movedAway, seenAway (SeenUnmerged notApproved)])
            `shouldBe` Right [mainTip]

    it "leave out the final head of a pull request in another repository" $
        headsOf upper (inOneRepo <> [movedAway, seenAway Merged])
            `shouldBe` Right [mainTip]

    it "begin with every final head, and have main last if at all" $ hedgehog $ do
        (_, roadmap) <- forAll genEndedRoadmap
        item <- forAll (Gen.element (items roadmap))
        let heads = baseHeads mainTip roadmap item
            away = [need.id | need <- items roadmap, inOtherRepo item.pr need.pr]
            final =
                Map.elems (finalHeads roadmap item.id `Map.withoutKeys` Set.fromList away)
            merged = any (hasMerged roadmap) item.after
        annotateShow heads

        cover 3 "a merged item in the branch" (not (null final))
        cover 10 "a needed item merged" merged
        cover 10 "no main" (mainTip `notElem` heads)
        assert (final `isPrefixOf` heads)
        for_ (elemIndex mainTip heads) (=== length heads - 1)
        assert (not merged || mainTip `elem` heads)
        assert (not (Set.null item.after) || heads == final <> [mainTip])

    it "are logged with the open item each is of, one it was built on before too" $
        openOf upper (stacked <> [seenAs notApproved])
            `shouldBe` Right [(lower, sha)]

    it "bring what an open item was built on since into the bases" $ do
        let builtOnOther =
                [ ItemAdded (itemOf other)
                , needing [other] lower
                , building "two" lower [other]
                , seenAs notApproved
                ]
        basesAfterStart upper (stacked <> builtOnOther)
            `shouldBe` Right (Set.fromList [lower, other])

    it "have one of each open item newly built on, and none of another repository" $ hedgehog $ do
        (ended, roadmap) <- forAll genEndedRoadmap
        let open item = Map.keysSet (openHeads roadmap item)
            starts =
                [ (item, start.onto)
                | (item, stands) <- standings ended roadmap
                , Right start <- [mayStart item.pr stands]
                ]
            abroad =
                [ (item, need.id)
                | item <- items roadmap
                , need <- items roadmap
                , need.id `Set.member` item.after
                , inOtherRepo item.pr need.pr
                ]

        cover 5 "a start on a new one" (not (all (null . snd) starts))
        cover 10 "a needed one is in another repository" (not (null abroad))
        [item.id | (item, onto) <- starts, not (onto `Set.isSubsetOf` open item)] === []
        [(item.id, need) | (item, need) <- abroad, need `Set.member` open item] === []
  where
    headsOf name events = do
        roadmap <- decided events
        pure (foldMap (baseHeads mainTip roadmap) (itemsNamed name roadmap))
    openOf name events = do
        roadmap <- decided events
        pure (foldMap (Map.toList . openHeads roadmap) (itemsNamed name roadmap))
    basesAfterStart name events = do
        open <- openOf name events
        (`basesOf` name) <$> decided (events <> [building "next" name (map fst open)])
    itemsNamed name roadmap = [item | item <- items roadmap, item.id == name]
    inOneRepo = stacked <> [ItemPrSet upper otherPr]
    movedAway = ItemPrSet lower onePrInOtherRepo
    seenAway = PrSeen lower onePrInOtherRepo sha
    notApproved = Cannot (HasObstacle NotApproved)
    onBoth =
        [ added
        , prSet
        , ItemAdded (itemOf other)
        , ItemPrSet other otherPr
        , ItemAdded (itemWith Engineer [lower, other] upper)
        , building "one" upper [lower, other]
        ]

-- | No generated head is this one: they are random.
mainTip :: Sha
mainTip = Sha "ffffffffffffffffffffffffffffffffffffffff"
