module Processes.RoadmapWatch.Logic.WakeSpec (spec) where

import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, fromGregorian)
import Facts.Roadmap.Api hiding (standing)
import Facts.Roadmap.Testlib.Fixtures
import Processes.RoadmapWatch.Api
import Shared.Stored.Id (SessionId (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)

spec :: Spec
spec = describe "the wake of a roadmap item" $ do
    describe "among the items" $ do
        it "comes for each that needs chief alone" $
            keysOf
                Map.empty
                Map.empty
                (const Nothing)
                [added, prSet, addedUpper, ItemPrSet upper thirdPr]
                `shouldBe` Right [["roadmap_item", "lower", "ready"]]

        it "comes for a missing final head only where git said so" $ do
            let lacking ancestry =
                    keysOf ancestry (Map.singleton upper start) (const Nothing) lackingLower

            (lacksHead `elem`) <$> lacking (Map.singleton (HeadPair otherSha sha) Lacks)
                `shouldBe` Right True
            (lacksHead `elem`) <$> lacking Map.empty `shouldBe` Right False

        it "comes for a missing final head only once settled since the run's end" $ do
            let settledSince asked =
                    keysAfterEnds
                        [(SessionId "one", start)]
                        (Map.singleton (HeadPair otherSha sha) Lacks)
                        (foldMap (Map.singleton upper . (`addUTCTime` start)) asked)
                        (const Nothing)
                        lackingLower

            (lacksHead `elem`) <$> settledSince Nothing `shouldBe` Right False
            (lacksHead `elem`) <$> settledSince (Just (-1)) `shouldBe` Right False
            (lacksHead `elem`) <$> settledSince (Just 0) `shouldBe` Right True

        it "comes for a deploy thirty minutes after the item's newest event" $ do
            let deploying quiet =
                    keysOf
                        Map.empty
                        Map.empty
                        (const (Just (addUTCTime (-(quiet * 60)) start)))
                        [added, prSet, seenMerged, DeployRequested lower]

            deploying 29 `shouldBe` Right []
            deploying 30 `shouldBe` Right [["roadmap_item", "lower", "deploying"]]

        for_
            [ ("whose engineer is gone", [prSet, start' "one"], ["building"])
            ,
                ( "whose starts ran out"
                , prSet : map start' ["one", "two", "three"]
                , ["out_of_starts"]
                )
            ]
            $ \(name, events, key) ->
                it ("comes for one " <> name <> " only once its pull request is settled") $ do
                    let settling items' = keysOf Map.empty items' (const Nothing) (added : events)

                    settling Map.empty `shouldBe` Right []
                    settling (Map.singleton lower start)
                        `shouldBe` Right [["roadmap_item", "lower"] <> key]

        it "comes, settled or not, for one with no pull request whose starts ran out" $
            keysOf
                Map.empty
                Map.empty
                (const Nothing)
                (added : map start' ["one", "two", "three"])
                `shouldBe` Right [["roadmap_item", "lower", "out_of_starts"]]

        for_
            [ ("gives one asked as the run was over", [("one", 0)], True)
            , ("gives one asked after the run was over", [("one", -1)], True)
            , ("gives one where no start opened a run", [], True)
            ,
                ( "goes by the older start whose run, once reopened, was over last"
                , [("two", -1), ("one", 1)]
                , False
                )
            ,
                ( "goes by the newest start whose run was over last"
                , [("two", 1), ("one", -1)]
                , False
                )
            , ("goes by the older start where the newest opened no run", [("one", 1)], False)
            ]
            $ \(name, ends, wakes) ->
                it ("a settled pull request " <> name) $
                    keysAfterEnds
                        [(SessionId session, addUTCTime seconds start) | (session, seconds) <- ends]
                        Map.empty
                        (Map.singleton lower start)
                        (const Nothing)
                        [added, prSet, start' "one", start' "two"]
                        `shouldBe` Right [["roadmap_item", "lower", "building"] | wakes]

    describe "comes, with a key stored for good, for one"
        $ for_
            [ ("ready on main", Ready Set.empty, ["ready"])
            ,
                ( "ready on branches"
                , Ready (Set.fromList [other, lower])
                , ["ready", "lower", "other"]
                )
            , ("whose deploy is due", DeployDue, ["deploy_due"])
            , ("whose pull request was closed", Parked (ByFailure ClosedUnmerged), ["closed"])
            , ("whose starts ran out", Parked (ByFailure OutOfStarts), ["out_of_starts"])
            , ("to merge first", MergeFirst, ["merge_first"])
            , ("with no draft pull request", NoDraftPr, ["no_draft_pr"])
            , ("whose engineer is gone, to go on alone", Building onMain, ["building"])
            ,
                ( "whose engineer is gone, to go on with a branch"
                , Building (Idle (OnBranchesOf (Set.singleton other)))
                , ["building", "other"]
                )
            ,
                ( "that lacks a final head, with no engineer"
                , lacksHeads (pure lower) onMain
                , ["lacks_heads", "lower"]
                )
            ,
                ( "that lacks a final head, whose next start must wait"
                , lacksHeads (pure lower) (Idle (WaitsFor (pure other)))
                , ["lacks_heads", "lower"]
                )
            ]
        $ \(name, standing, key) ->
            it name $
                keyWith (Set.singleton lower) standing
                    `shouldBe` Just ("roadmap_item" : "upper" : key)

    describe "does not come for one"
        $ for_
            [ ("done", Done)
            , ("chief parked for the user", Parked (ByUserStep loggingIn))
            , ("chief parked as failed", Parked (ByFailure (SaidFailed buildBroke)))
            , ("on a closed item", Held (BaseClosed (pure (DirectBase lower))) onMain)
            ,
                ( "on an item that did not merge"
                , Held (MergeHeld (NeedsNotMerged (pure lower))) onMain
                )
            ,
                ( "that lacks a final head its engineer can bring in"
                , lacksHeads (pure lower) AtWork
                )
            , ("that lacks a final head by the log alone", lacksHeads (pure other) onMain)
            ,
                ( "with one of its missing heads not read yet"
                , lacksHeads (lower :| [other]) onMain
                )
            , ("whose checks run", InReview Checking onMain)
            , ("chief left open", InReview (OpenAsLeft flakyCheck) onMain)
            , ("that waits for a review", InReview (MergeBlocked NotApproved) onMain)
            , ("at work", Building AtWork)
            ,
                ( "whose engineer is gone, with no base to build on"
                , Building (Idle (WaitsFor (pure lower)))
                )
            , ("that waits for another", Waiting (pure lower))
            ]
        $ \(name, standing) ->
            it name $ keyWith (Set.singleton lower) standing `shouldBe` Nothing

    it "keeps its key as time goes by, and has another on another base" $ do
        let readyOn = Ready . Set.fromList

        keyAfter 7200 Set.empty (readyOn [lower])
            `shouldBe` keyAfter 0 Set.empty (readyOn [lower])
        keyAfter 0 Set.empty (readyOn [lower])
            `shouldNotBe` keyAfter 0 Set.empty (readyOn [other])
  where
    start' session = building session lower []
    lacksHead = ["roadmap_item", "upper", "lacks_heads", "lower"]
    lackingLower =
        stacked
            <> [ ItemPrSet upper thirdPr
               , PrSeen upper thirdPr otherSha (SeenUnmerged lacksLower)
               , seenMerged
               ]
    onMain = Idle (OnBranchesOf Set.empty)
    lacksHeads = Held . MergeHeld . LacksHeads

keyWith :: Set ItemId -> Standing -> Maybe [Text]
keyWith = keyAfter 0

-- | The keys of the wakes of the roadmap these events make, its engineers gone.
keysOf ::
    Ancestry ->
    Map ItemId UTCTime ->
    (ItemId -> Maybe UTCTime) ->
    [RoadmapEvent] ->
    Either Refusal [[Text]]
keysOf = keysAfterEnds []

-- | 'keysOf', the runs of these sessions over at these times.
keysAfterEnds ::
    [(SessionId, UTCTime)] ->
    Ancestry ->
    Map ItemId UTCTime ->
    (ItemId -> Maybe UTCTime) ->
    [RoadmapEvent] ->
    Either Refusal [[Text]]
keysAfterEnds ends ancestry settled newest =
    fmap (map (toList . wakeKey) . wakes) . decided
  where
    wakes = wakesOf start newest ancestry settled (Map.fromList ends) gone
    gone = Map.fromList [(SessionId name, RunOver) | name <- ["one", "two", "three"]]

-- | The key of the upper item's wake, so long after its newest event.
keyAfter :: NominalDiffTime -> Set ItemId -> Standing -> Maybe [Text]
keyAfter quiet lacked =
    fmap (toList . wakeKey) . wakeOf (addUTCTime quiet start) start lacked upper

start :: UTCTime
start = UTCTime (fromGregorian 2026 12 28) 0
