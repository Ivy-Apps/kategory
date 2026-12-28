module Facts.Roadmap.Logic.StandingSpec (spec) where

import Data.Foldable (for_)
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Facts.Roadmap.Testlib.RoadmapGen (
    genEndedRoadmap,
    genWatched,
 )
import Hedgehog (cover, forAll, (===))
import Shared.Stored.StepArtifact (PrAddress (..), sameRepo)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "where each item stands" $ do
    modifyMaxSuccess (const 300) $ do
        it
            "changes at a park for the parked item and those that need it alone, directly or through others"
            $ hedgehog
            $ do
                (ended, roadmap) <- forAll genEndedRoadmap
                let before = byId (standings ended roadmap)
                    moved =
                        [ (item.id, changedFrom before (byId (standings ended parked)))
                        | item <- items roadmap
                        , Right parked <- [decide (at 200) (ItemParked item.id userStep) roadmap]
                        ]
                cover 10 "an item that needs the parked one moved" $
                    any (\(item, ids) -> any (/= item) ids) moved

                [ (item, ids)
                  | (item, ids) <- moved
                  , not (ids `Set.isSubsetOf` thoseNeeding roadmap item)
                  ]
                    === []

        it "is to merge first only once every needed item merged" $
            hedgehog $ do
                (ended, roadmap) <- forAll genEndedRoadmap
                let first = [item | (item, MergeFirst) <- standings ended roadmap]
                cover 3 "an item with needs is to merge first" $
                    any (not . Set.null . (.after)) first

                [ (item.id, need)
                  | item <- first
                  , need <- Set.toList item.after
                  , not (hasMerged roadmap need)
                  ]
                    === []

        it "is to merge first only where nothing holds its merge" $
            hedgehog $ do
                roadmap <- forAll genWatched
                let first = [item.id | (item, MergeFirst) <- standings Map.empty roadmap]
                    restacked =
                        [ item.id
                        | item <- items roadmap
                        , Unmerged underway <- [progressOf roadmap item.id]
                        , any (hasMerged roadmap) (bases underway)
                        ]
                cover 4 "an item is to merge first" $ not (null first)
                cover 3 "an open item is on a merged one" $ not (null restacked)

                [ (item, why)
                  | item <- first
                  , Just why <- [mergeHeld (const Lacks) roadmap item]
                  ]
                    === []

        it "names for a start only branches the log then takes" $
            hedgehog $ do
                (ended, roadmap) <- forAll genEndedRoadmap
                let starts =
                        [ (onto, decide (at 200) (building "next" item.id (Set.toList onto)) roadmap)
                        | (item, stands) <- standings ended roadmap
                        , Just onto <- [nextBase stands]
                        ]
                cover 8 "a start on a branch" $ any (not . Set.null . fst) starts

                [why | (_, Left why) <- starts] === []

        it "names for a start no branch of a repository other than the item's own" $
            hedgehog $ do
                (ended, roadmap) <- forAll genEndedRoadmap
                let listed = standings ended roadmap
                    abroad =
                        [ (item, stands, need, needStands)
                        | (item, stands) <- listed
                        , Just own <- [item.pr]
                        , (need, needStands) <- listed
                        , Just theirs <- [need.pr]
                        , not (sameRepo own.repo theirs.repo)
                        ]
                cover 2 "a needed item is in review in another repository" $
                    or
                        [ need.id `Set.member` item.after
                        | (item, _, need, InReview (MergeBlocked _) _) <- abroad
                        ]

                [ (item.id, need.id)
                  | (item, stands, need, _) <- abroad
                  , any (need.id `Set.member`) (nextBase stands)
                  ]
                    === []

        it "is never ready, nor waiting for its first start, once started" $
            hedgehog $ do
                (ended, roadmap) <- forAll genEndedRoadmap
                let (started, fresh) = partition (wasStarted roadmap . fst) (standings ended roadmap)
                cover 10 "a started item" $ not (null started)
                cover 10 "a ready item" $ or [True | (_, Ready _) <- fresh]

                [stands | (_, stands) <- started, isFirstStart stands] === []

        it "follows the roadmap's order, and moving an item first moves only its place" $
            hedgehog $ do
                (ended, roadmap) <- forAll genEndedRoadmap
                let listed = standings ended roadmap

                map fst listed === items roadmap
                [ item.id
                  | item <- items roadmap
                  , let (it', others) = partition ((== item.id) . (.id) . fst) listed
                  , Right moved <- [decide (at 200) (ItemMovedFirst item.id) roadmap]
                  , standings ended moved /= it' <> others
                  ]
                    === []

    describe "of an item on the one it needs, as issue 272's table says" $ do
        for_
            [ ("from main, once that merged", [seenMerged], onMain)
            , ("not yet, while chief can merge that", [seenAs CanMerge], waits)
            ,
                ( "on its branch, without an approval"
                , [seenAs (Cannot (HasObstacle NotApproved))]
                , onLower
                )
            ,
                ( "on its branch, where that conflicts"
                , [seenAs (Cannot (HasObstacle Conflicting))]
                , onLower
                )
            ,
                ( "on its branch, where chief left that open"
                , [seenAs CanMerge, leftOpenThere]
                , onLower
                )
            ,
                ( "not yet, where that has a new head since it was left open"
                , [leftOpenThere, PrSeen lower onePr otherSha (SeenUnmerged CanMerge)]
                , waits
                )
            , ("on its branch, while one below that is open", belowOpen, onLower)
            ,
                ( "on its branch, while that lacks a final head"
                , [seenAs (Cannot (LacksHeadOf (pure other)))]
                , onLower
                )
            , ("not yet, while that is built", [building "one" lower [], seenAs draft], waits)
            , ("not yet, while the checks of that run", [seenAs checking], waits)
            , ("not yet, before that is started", [], waits)
            ,
                ( "not yet, while that waits for another itself"
                , [ItemAdded (itemOf other), needing [other] lower]
                , waits
                )
            , ("not yet, while that has no pull request", [seenAs Closed, changed], waits)
            ,
                ( "not yet, while that is parked"
                , [seenAs (Cannot (HasObstacle NotApproved)), needsUser]
                , waits
                )
            , ("not yet, once that is closed", [seenAs Closed], waits)
            , ("not yet, while one below that is closed", belowClosed, waits)
            ]
            $ \(name, events, expected) ->
                it ("starts " <> name) $
                    standsAs upper [] (pair <> events) `shouldBe` Right (Just expected)

        for_
            [ ("in review", [seenAs (Cannot (HasObstacle NotApproved))], waits)
            , ("only merged", [seenMerged], waits)
            , ("deploying", [seenMerged, DeployRequested lower], waits)
            , ("parked at its deploy", [seenMerged, failed], waits)
            , ("live", [seenMerged, DeployLive lower], onMain)
            ]
            $ \(name, events, expected) ->
                it ("starts from main once a deploy item is live: it is " <> name) $
                    standsAs upper [] (livePair <> events) `shouldBe` Right (Just expected)

        it "starts on every open branch, and waits for every item that holds it" $ do
            let both =
                    pair
                        <> [ ItemAdded (itemOf other)
                           , ItemPrSet other thirdPr
                           , needing [lower, other] upper
                           , seenAs notApproved
                           ]
                otherSeen = PrSeen other thirdPr sha . SeenUnmerged
            standsAs upper [] (both <> [otherSeen notApproved])
                `shouldBe` Right (Just waitsForOther)
            standsAs upper [] (both <> [endsAtMerge other, otherSeen notApproved])
                `shouldBe` Right (Just (Ready (Set.fromList [lower, other])))

    describe "of an item that needs one of another repository" $ do
        it "waits for that where its branch would else be the base" $
            standsAs upper [] (apart <> [elsewhere notApproved])
                `shouldBe` Right (Just waits)

        it "starts from main, once that merged" $
            standsAs upper [] (apart <> [PrSeen lower onePrInOtherRepo sha Merged])
                `shouldBe` Right (Just onMain)

        it "goes on where its branch holds the code of that already" $
            standsAs
                upper
                [("one", RunOver)]
                (apart <> [elsewhere notApproved, building "one" upper [lower]])
                `shouldBe` Right (Just (Building onNothingNew))

    it "builds on a needed item of the same repository, whatever its letter case" $
        standsAs
            upper
            []
            ( pair
                <> [ ItemPrSet lower onePrInCapitals
                   , PrSeen lower onePrInCapitals sha (SeenUnmerged notApproved)
                   ]
            )
            `shouldBe` Right (Just onLower)

    describe "of the first rule that fits" $ do
        it "1: a merged item is done, or its deploy is due, asked for, live or parked" $ do
            alone [endsAtMerge lower, seenMerged] `shouldBe` Right (Just Done)
            alone [seenMerged] `shouldBe` Right (Just DeployDue)
            alone [seenMerged, DeployRequested lower] `shouldBe` Right (Just Deploying)
            alone [seenMerged, DeployLive lower] `shouldBe` Right (Just Done)
            alone [seenMerged, DeployRequested lower, failed]
                `shouldBe` Right (Just brokeDown)

        it "2: an item is parked by chief, and else by its closed pull request" $ do
            alone [seenAs CanMerge, needsUser]
                `shouldBe` Right (Just (Parked (ByUserStep loggingIn)))
            alone [seenAs Closed, failed] `shouldBe` Right (Just brokeDown)
            alone [seenAs Closed]
                `shouldBe` Right (Just (Parked (ByFailure ClosedUnmerged)))

        it
            "2: a park counts before its own closed pull request, and both before a closed base"
            $ do
                stackedThen [seenAs Closed, upperSeen Closed]
                    `shouldBe` Right (Just (Parked (ByFailure ClosedUnmerged)))
                stackedThen [seenAs Closed, ItemParked upper userStep, upperSeen Closed]
                    `shouldBe` Right (Just (Parked (ByUserStep loggingIn)))

        it
            "3: an item on a closed one is held and names it, finished or not, until that changes"
            $ do
                let heldByClose = Right (Just (Held (BaseClosed (pure (DirectBase lower))) onNothingNew))
                stackedThen [seenAs Closed] `shouldBe` heldByClose
                stackedThen [seenAs Closed, needsUser] `shouldBe` heldByClose
                stackedThen [upperSeen notApproved, seenAs Closed] `shouldBe` heldByClose
                stackedThen [seenAs Closed, changed]
                    `shouldBe` Right (Just (Building onNothingNew))
                stackedThen [seenAs Closed, takenOut]
                    `shouldBe` Right (Just (Building (Idle (WaitsFor (pure lower)))))

        it
            "3: an item is held by a closed one under its base, until its own branch is rid of it"
            $ do
                let over = standsAs upper [("three", RunOver)]

                over closedBelow `shouldBe` heldByInherited
                over (closedBelow <> [otherMerged]) `shouldBe` heldByInherited
                over (closedBelow <> [otherMerged, takenOut])
                    `shouldBe` Right (Just (Building onNothingNew))

        it
            "3: a dropped one under its base holds it as a closed one does, changed or not"
            $ for_ [[], [changed]]
            $ \before -> do
                let dropped =
                        closedBelow
                            <> before
                            <> [ItemDropped lower, PrSeen upper thirdPr sha (SeenUnmerged lacksLower)]
                    needsUpper =
                        [ ItemAdded (itemWith Engineer [upper] fourth)
                        , ItemPrSet fourth onePr {number = 4}
                        ]

                standsAs upper [("three", RunOver)] dropped `shouldBe` heldByInherited
                standsAs fourth [] (dropped <> needsUpper)
                    `shouldBe` Right (Just (Waiting (pure upper)))

        it "3: an item is not ready on one that a closed item still holds" $ do
            let inReview =
                    chained
                        <> [ takenOutOf other
                           , seenAs Closed
                           , PrSeen upper thirdPr sha (SeenUnmerged notApproved)
                           , ItemAdded (itemWith Engineer [upper] fourth)
                           , ItemPrSet fourth onePr {number = 4}
                           ]

            standsAs fourth [] inReview `shouldBe` Right (Just (Waiting (pure upper)))
            standsAs fourth [] (inReview <> [takenOut])
                `shouldBe` Right (Just (Ready (Set.singleton upper)))

        it "3: a closed one under its base that it needs too has a link to drop" $
            standsAs
                upper
                [("three", RunOver)]
                (chained <> [needing [lower, other] upper, seenAs Closed])
                `shouldBe` Right (Just (Held (BaseClosed (pure (DirectBase lower))) onNothingNew))

        it
            "4: a finished one is held by an open item under its base, though its base merged"
            $ do
                standsAs
                    upper
                    [("three", RunOver)]
                    ( chained
                        <> [ PrSeen upper thirdPr sha (SeenUnmerged lacksLower)
                           , otherMerged
                           ]
                    )
                    `shouldBe` Right (Just (Held (MergeHeld (NeedsNotMerged (pure lower))) onNothingNew))

        it
            "4: one chief could merge is held once it starts on another, after that merged too"
            $ standsAs
                upper
                [("one", RunOver)]
                ( single
                    <> [ endsAtMerge lower
                       , ItemAdded (itemOf upper)
                       , ItemPrSet upper otherPr
                       , upperSeen CanMerge
                       , needing [lower] upper
                       , seenAs notApproved
                       , building "one" upper [lower]
                       , seenMerged
                       ]
                )
                `shouldBe` Right (Just (Held (MergeHeld (LacksHeads (pure lower))) onNothingNew))

        it "4: one in review stays so while the item it is on is open" $ do
            stackedThen [upperSeen notApproved]
                `shouldBe` Right (Just (InReview (MergeBlocked NotApproved) onNothingNew))
            stackedThen [upperSeen lacksLower, PrLeftOpen upper sha flakyCheck]
                `shouldBe` Right (Just leftOpenIdle)

        it "4: a finished one is in review, held, or to merge first" $ do
            alone [seenAs CanMerge] `shouldBe` Right (Just MergeFirst)
            alone [seenAs notApproved]
                `shouldBe` Right (Just (InReview (MergeBlocked NotApproved) onNothingNew))
            for_ [CanMerge, notApproved] $ \seen ->
                alone [seenAs seen, leftOpenThere] `shouldBe` Right (Just leftOpenIdle)
            stackedThen [upperSeen lacksLower]
                `shouldBe` Right (Just (Held (MergeHeld (NeedsNotMerged (pure lower))) onNothingNew))
            stackedThen [upperSeen CanMerge]
                `shouldBe` Right (Just (Held (MergeHeld (NeedsNotMerged (pure lower))) onNothingNew))
            stackedThen [upperSeen lacksLower, seenMerged]
                `shouldBe` Right (Just (Held (MergeHeld (LacksHeads (pure lower))) onNothingNew))

        it "5: one whose checks still run is in review, its engineer gone or not" $ do
            standsAs
                lower
                [("one", RunOver)]
                (single <> [building "one" lower [], seenAs checking])
                `shouldBe` Right (Just (InReview Checking onNothingNew))
            standsAs lower [] (single <> [building "one" lower [], seenAs checking])
                `shouldBe` Right (Just (InReview Checking AtWork))

        it "6: it is out of starts after three that ended with no finished pull request" $ do
            let three = [building name lower [] | name <- ["one", "two", "three"]]
                ended = standsAs lower . zip ["one", "two", "three"]
                after ends = ended ends . (single <>)
            after [RunOver, RunOver, RunOver] three `shouldBe` Right (Just outOfStarts)
            ended [RunOver, RunOver, RunOver] (added : three)
                `shouldBe` Right (Just outOfStarts)
            after [RunOver, RunOver] three `shouldBe` Right (Just (Building AtWork))
            after [RunOver, RunOver, NeverRan] three
                `shouldBe` Right (Just (Building onNothingNew))
            after [RunOver, RunOver, RunOver] (three <> [seenAs CanMerge, seenAs draft])
                `shouldBe` Right (Just (Building onNothingNew))
            after [RunOver, RunOver, RunOver] (three <> [seenAs checking])
                `shouldBe` Right (Just (InReview Checking onNothingNew))

        it "6: a logged change allows one more start" $ do
            let changedAfter = single <> [building "one" lower [], failed, changed]
                over = [("one", RunOver), ("two", RunOver)]
            standsAs lower over changedAfter `shouldBe` Right (Just (Building onNothingNew))
            standsAs lower over (changedAfter <> [building "two" lower []])
                `shouldBe` Right (Just outOfStarts)

        it "7: one with no pull request has no draft yet, started or not" $
            for_ [[added], [added, building "one" lower []]] $ \events ->
                standsAs lower [] events `shouldBe` Right (Just NoDraftPr)

        it
            "8: a started one is built, by an engineer at work or by the next one on its base"
            $ do
                stackedThen [] `shouldBe` Right (Just (Building onNothingNew))
                standsAs upper [] onLowerBranch `shouldBe` Right (Just (Building AtWork))
                stackedThen [ItemAdded (itemOf other), needing [lower, other] upper]
                    `shouldBe` Right (Just (Building (Idle (WaitsFor (pure other)))))

        it "8: code taken out is built on again only from main" $ do
            stackedThen [takenOut]
                `shouldBe` Right (Just (Building (Idle (WaitsFor (pure lower)))))
            stackedThen [takenOut, seenMerged]
                `shouldBe` Right (Just (Building onNothingNew))

        it
            "8: the next engineer waits for a branch that would bring back code taken out, unless its own holds that branch"
            $ do
                let after end =
                        standsAs
                            upper
                            [("three", end)]
                            (chained <> [takenOut, PrSeen other otherPr sha (SeenUnmerged notApproved)])

                after NeverRan `shouldBe` Right (Just (Building (Idle (WaitsFor (pure other)))))
                after RunOver `shouldBe` Right (Just (Building onNothingNew))

        it
            "8: the next engineer waits for a deploy item, though its branch holds that one's code"
            $ standsAs
                upper
                [("one", RunOver)]
                (livePair <> [seenAs notApproved, building "one" upper [lower]])
                `shouldBe` Right (Just (Building (Idle (WaitsFor (pure lower)))))

        it "8: the branch of a start that never ran is still to build on" $
            standsAs upper [("one", NeverRan)] onLowerBranch
                `shouldBe` Right (Just (Building (Idle (OnBranchesOf (Set.singleton lower)))))

        it "9: one never started is ready, or waits for the items it names" $ do
            alone [] `shouldBe` Right (Just onMain)
            standsAs upper [] pair `shouldBe` Right (Just waits)

    it "says nothing of an item the roadmap does not have" $
        standsAs other [] single `shouldBe` Right Nothing
  where
    single = [added, prSet]
    livePair = single <> needsLower
    pair = single <> [endsAtMerge lower] <> needsLower
    needsLower = [addedUpper, ItemPrSet upper otherPr]
    apart = pair <> [inOtherRepo]
    inOtherRepo = ItemPrSet lower onePrInOtherRepo
    elsewhere = PrSeen lower onePrInOtherRepo sha . SeenUnmerged
    belowOpen =
        [ ItemAdded (itemOf other)
        , ItemPrSet other thirdPr
        , needing [other] lower
        , building "one" lower [other]
        , seenAs CanMerge
        ]
    belowClosed = belowOpen <> [PrSeen other thirdPr sha (SeenUnmerged Closed)]
    -- The upper item's branch still holds the closed lower one, the other's no more.
    closedBelow = chained <> [takenOutOf other, needing [] other, seenAs Closed]
    heldByInherited =
        Right (Just (Held (BaseClosed (pure (InheritedBase lower))) onNothingNew))
    onLowerBranch = pair <> [seenAs notApproved, building "one" upper [lower]]
    stackedThen events = standsAs upper [("one", RunOver)] (onLowerBranch <> events)
    alone events = standsAs lower [] (single <> events)
    upperSeen = PrSeen upper otherPr sha . SeenUnmerged
    checking = Unfinished ChecksRunning
    notApproved = Cannot (HasObstacle NotApproved)
    onMain = Ready Set.empty
    onLower = Ready (Set.singleton lower)
    waits = Waiting (pure lower)
    waitsForOther = Waiting (pure other)
    onNothingNew = Idle (OnBranchesOf Set.empty)
    leftOpenIdle = InReview (OpenAsLeft flakyCheck) onNothingNew
    brokeDown = Parked (ByFailure (SaidFailed buildBroke))
    outOfStarts = Parked (ByFailure OutOfStarts)

wasStarted :: Roadmap -> Item -> Bool
wasStarted roadmap item = not (null (allStartsOf roadmap item.id))

isFirstStart :: Standing -> Bool
isFirstStart = \case
    Ready _ -> True
    Waiting _ -> True
    Done -> False
    Deploying -> False
    DeployDue -> False
    Parked _ -> False
    Held _ _ -> False
    InReview _ _ -> False
    MergeFirst -> False
    NoDraftPr -> False
    Building _ -> False

-- | The branches the item's next start builds on, where it may have one now.
nextBase :: Standing -> Maybe (Set ItemId)
nextBase = \case
    Ready onto -> Just onto
    Held _ worker -> idleOn worker
    InReview _ worker -> idleOn worker
    Building worker -> idleOn worker
    Waiting _ -> Nothing
    Done -> Nothing
    Deploying -> Nothing
    DeployDue -> Nothing
    Parked _ -> Nothing
    MergeFirst -> Nothing
    NoDraftPr -> Nothing
  where
    idleOn = \case
        Idle (OnBranchesOf onto) -> Just onto
        Idle (WaitsFor _) -> Nothing
        AtWork -> Nothing

byId :: [(Item, Standing)] -> Map ItemId Standing
byId listed = Map.fromList [(item.id, stands) | (item, stands) <- listed]

changedFrom :: Map ItemId Standing -> Map ItemId Standing -> Set ItemId
changedFrom before = Map.keysSet . Map.filter id . Map.intersectionWith (/=) before

-- | The item, and every one that needs it, directly or through others.
thoseNeeding :: Roadmap -> ItemId -> Set ItemId
thoseNeeding roadmap = grown . Set.singleton
  where
    grown found
        | wider == found = found
        | otherwise = grown wider
      where
        wider =
            found
                <> Set.fromList
                    [item.id | item <- items roadmap, not (Set.disjoint item.after found)]
