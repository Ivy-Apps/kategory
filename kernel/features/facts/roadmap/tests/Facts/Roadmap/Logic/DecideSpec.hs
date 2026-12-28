module Facts.Roadmap.Logic.DecideSpec (spec) where

import Data.Either (isRight)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Api hiding (take)
import Facts.Roadmap.Testlib.Fixtures
import Facts.Roadmap.Testlib.RoadmapGen (
    Accepted (..),
    genAccepted,
    genAcceptedAfter,
 )
import Hedgehog (cover, diff, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.StepArtifact (Sha, knownNonBlank)
import Test.Hspec (
    Expectation,
    Spec,
    describe,
    expectationFailure,
    it,
    shouldBe,
 )
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "what may be logged of a roadmap" $ do
    modifyMaxSuccess (const 200) $ do
        it "keeps a merged item as it is, at its final head, whatever is logged after" $
            hedgehog $ do
                accepted <- forAll genAccepted
                logged <- forAll (Gen.int (Range.constant 0 (length accepted.events)))
                let mergedThen = foldMap mergedItems (decided (take logged accepted.events))
                cover 10 "something was logged after a merge" $
                    not (Map.null mergedThen) && logged < length accepted.events

                diff mergedThen Map.isSubmapOf (mergedItems accepted.roadmap)

        it "keeps the need of every item whose code is in the branch" $
            hedgehog $ do
                roadmap <- (.roadmap) <$> forAll genAccepted
                let onBranches =
                        [ (directBases roadmap underway, item.after)
                        | (item, Unmerged underway) <- progresses roadmap
                        ]
                cover 10 "an item on the branch of another" $
                    any (not . Set.null . fst) onBranches

                filter (not . uncurry Set.isSubsetOf) onBranches === []

        it "takes the code of every open base out, dropped or under another one too" $
            hedgehog $ do
                roadmap <- (.roadmap) <$> forAll (genAcceptedAfter 40 chained)
                let taken =
                        [ (base `Set.member` item.after, decide (at 200) (outOf item.id base) roadmap)
                        | (item, Unmerged underway) <- progresses roadmap
                        , base <- Set.toList (bases underway)
                        , not (hasMerged roadmap base)
                        ]
                cover 20 "a base it does not need" $ any (not . fst) taken

                [why | (_, Left why) <- taken] === []

        it "accepts only what the fold then reads back the same" $
            hedgehog $ do
                accepted <- forAll genAccepted

                replayed evolve at emptyRoadmap accepted.events === Right accepted.roadmap

        it "ends an open user's step by a release or a merge alone" $
            hedgehog $ do
                accepted <- forAll genAccepted
                let roadmaps = roadmapsOf accepted.events
                    moves = zip3 roadmaps accepted.events (drop 1 roadmaps)
                    stepsKept =
                        [ (event, openPark (progressOf after item.id) == Just step)
                        | (before, event, after) <- moves
                        , item <- items after
                        , Just step@(NeedsUser _) <- [openPark (progressOf before item.id)]
                        ]
                cover 10 "something was logged while a step was open" $
                    not (null stepsKept)

                [ event
                  | (event, False) <- stepsKept
                  , roadmapEventType event /= ItemReleasedType
                  , null [seen | PrSeen _ _ _ seen@Merged <- [event]]
                  ]
                    === []

        it "leaves no pull request open on an item that has none" $
            hedgehog $ do
                found <- progresses . (.roadmap) <$> forAll genAccepted
                let leftOpenOn =
                        [item | (item, Unmerged underway) <- found, isJust underway.leftOpen]
                cover 5 "left open" $ not (null leftOpenOn)

                [item.id | item <- leftOpenOn, isNothing item.pr] === []

        it "is drawn with every state an item can be in" $
            hedgehog $ do
                found <- progresses . (.roadmap) <$> forAll genAccepted
                let underways = [underway | (_, Unmerged underway) <- found]
                    landings = [landing | (_, Landed landing) <- found]
                    seen = [sighting.seen | Just sighting <- map (.sighting) underways]
                cover 10 "merged" $ not (null landings)
                cover 10 "closed" $ Closed `elem` seen
                cover 10 "to be merged" $ CanMerge `elem` seen
                cover 10 "parked for the user" $
                    or [True | Just (NeedsUser _) <- map (.park) underways]
                cover 10 "parked as failed" $
                    or [True | Just (Failed _) <- map (.park) underways]
                cover 10 "taken out" $ any (not . Set.null . (.takenOut)) underways
                cover 10 "stacked" $ any (not . Set.null . bases) underways
                cover 5 "live" $ any ((== Live) . (.deploy)) landings

    describe "of an item the roadmap lacks" $ do
        it "refuses every event as unknown before it is added" $
            for_ (ItemDropped lower : ofLower) $ \event ->
                ([], event) `refusedAs` ItemGraph (Work.Unknown lower)

        it "refuses every event as dropped after its drop, but for another drop" $ do
            for_ ofLower $ \event ->
                ([added, ItemDropped lower], event) `refusedAs` ItemGraph (Work.Dropped lower)
            decided [added, ItemDropped lower, ItemDropped lower]
                `shouldBe` decided [added, ItemDropped lower]

        it "refuses it as a base too" $ do
            ([alone], takenOut) `refusedAs` ItemGraph (Work.Unknown lower)
            ([alone], building "one" upper [other])
                `refusedAs` ItemGraph (Work.Unknown other)

    describe "of a merged item" $ do
        it "refuses every edit, drop and start"
            $ for_
                [ needing [] lower
                , ItemDropped lower
                , ItemMovedFirst lower
                , ItemPrSet lower otherPr
                , CodeTakenOut lower other (knownNonBlank "rebased")
                , building "one" lower []
                , leftOpenThere
                ]
            $ \event -> (merged, event) `refusedAs` AlreadyMerged lower

        it "ignores a sighting, and refuses none" $
            decided (merged <> [seenAs Closed]) `shouldBe` decided merged

    describe "of a start" $ do
        it "refuses the branch of an item it does not need" $
            ( [added, ItemAdded (itemOf other), addedUpper]
            , building "one" upper [lower, other]
            )
                `refusedAs` BaseNotNeeded upper (pure other)

        it "refuses the branch of an item whose code was taken out" $
            (stacked <> [takenOut], building "one" upper [lower])
                `refusedAs` BaseTakenOut upper (pure lower)

        it "refuses a branch that would bring back code taken out of its own" $ do
            (chained <> [takenOut], building "four" upper [other])
                `refusedAs` BaseTakenOut upper (pure lower)
            isRight
                (decided (chained <> [takenOut, takenOutOf other, building "four" upper [other]]))
                `shouldBe` True

        it "takes a branch that brings back code taken out of its own, once that merged" $
            isRight
                (decided (chained <> [takenOut, seenMerged, building "four" upper [other]]))
                `shouldBe` True

    describe "of the needs" $ do
        it "refuses to drop one whose code is in the branch, no needs at all included" $
            for_ [[], [other]] $ \needs ->
                (ItemAdded (itemOf other) : stacked, needing needs upper)
                    `refusedAs` CodeInBranch upper (pure lower)

        it "names every item whose code is in the branch" $
            (
                [ added
                , ItemAdded (itemOf other)
                , ItemAdded (itemWith Engineer [lower, other] upper)
                , building "one" upper [lower, other]
                ]
            , needing [] upper
            )
                `refusedAs` CodeInBranch upper (lower :| [other])

        it "drops one once its code was taken out" $
            needsAfter [takenOut, needing [] upper] `shouldBe` Right [[], []]

        it "keeps it so after a logged change" $
            (stacked <> [ItemReleased upper (Changed flakyCheck)], needing [] upper)
                `refusedAs` CodeInBranch upper (pure lower)

        it "asks for no link to an item under the branch it was built on" $
            (map (.id) . items <$> decided (chained <> [needing [other] upper]))
                `shouldBe` Right [lower, other, upper]

        it "refuses a new one of an item whose branch holds its code, as a cycle" $ do
            let unlinked = chained <> [takenOutOf other, needing [] other]

            (unlinked, needing [upper] lower)
                `refusedAs` ItemGraph (Work.Cycle (lower :| [upper]))
            isRight (decided (unlinked <> [needing [other] lower])) `shouldBe` True

        it "never drops one that merged with its code in the branch" $
            (stackedOnMerged, needing [] upper)
                `refusedAs` BaseMerged upper (pure lower)

    describe "of code taken out" $ do
        it "refuses an item whose code is not in the branch" $ do
            ([added, addedUpper], takenOut) `refusedAs` NotABase upper lower
            (stacked <> [takenOut], takenOut) `refusedAs` NotABase upper lower

        it
            "takes one under the branch it was built on, once, though that was dropped since"
            $ do
                let droppedBelow =
                        chained
                            <> [takenOutOf other, needing [] other, seenAs Closed, ItemDropped lower]

                (chained <> [takenOut], takenOut) `refusedAs` NotABase upper lower
                (droppedBelow <> [takenOut], takenOut)
                    `refusedAs` ItemGraph (Work.Dropped lower)

        it "refuses an item that merged" $
            (stackedOnMerged, takenOut) `refusedAs` BaseMerged upper (pure lower)

    describe "of a pull request" $ do
        it "refuses the one another item has" $
            ([added, prSet, addedUpper], ItemPrSet upper onePr)
                `refusedAs` PrOfAnother upper onePr lower

        it "refuses to add an item with the one another item has" $
            ([added, prSet], ItemAdded (itemOf upper) {pr = Just onePr})
                `refusedAs` PrOfAnother upper onePr lower

        it "refuses the one another item has in other letter case too" $ do
            ([added, prSet, addedUpper], ItemPrSet upper onePrInCapitals)
                `refusedAs` PrOfAnother upper onePrInCapitals lower
            ([added, prSet], ItemAdded (itemOf upper) {pr = Just onePrInCapitals})
                `refusedAs` PrOfAnother upper onePrInCapitals lower

        it "takes the one it has already, and changes nothing" $ do
            let leftOpenOnce = [added, prSet, seenAs CanMerge, leftOpenThere]

            decided (leftOpenOnce <> [prSet]) `shouldBe` decided leftOpenOnce

        it "takes that of a dropped item" $
            prsAfter
                [ added
                , prSet
                , ItemDropped lower
                , ItemAdded (itemOf other)
                , ItemPrSet other onePr
                ]
                `shouldBe` Right [Just onePr]

        it "refuses to leave one open on an item that has none" $
            ([added], leftOpenThere) `refusedAs` NoPr lower

        it "refuses another while its own is closed, until something changed" $ do
            ([added, prSet, seenAs Closed], ItemPrSet lower otherPr)
                `refusedAs` PrClosed lower onePr
            prsAfter [added, prSet, seenAs Closed, changed, ItemPrSet lower otherPr]
                `shouldBe` Right [Just otherPr]

    describe "of a drop" $ do
        it "refuses an item another one needs" $
            ([added, addedUpper], ItemDropped lower)
                `refusedAs` ItemGraph (Work.Needed lower (pure upper))

        it "refuses a started item while its pull request is open, seen or not" $
            for_ [[], [seenAs CanMerge]] $ \sightings ->
                ([added, prSet, building "one" lower []] <> sightings, ItemDropped lower)
                    `refusedAs` AlreadyStarted lower onePr

        it "takes a started item with no pull request" $
            prsAfter [added, building "one" lower [], ItemDropped lower] `shouldBe` Right []

        it "takes a started item whose pull request was seen closed" $
            prsAfter
                [added, prSet, building "one" lower [], seenAs Closed, ItemDropped lower]
                `shouldBe` Right []

    describe "of a park" $ do
        it "refuses any other while a user's step is open, after the merge too" $
            for_ [[added], merged] $ \before ->
                for_ [failed, anotherStep] $ \park ->
                    (before <> [needsUser], park) `refusedAs` stepOpen

        it "refuses a user's step while a failure is open, after the merge too" $
            for_ [[added], merged] $ \before ->
                (before <> [failed], needsUser) `refusedAs` FailureOpen lower buildBroke

        it "refuses a done item: merged, or live where it goes on until then" $
            for_ [mergedAtEnd, merged <> [DeployLive lower]] $ \done ->
                for_ [needsUser, failed] $ \park ->
                    (done, park) `refusedAs` AlreadyDone lower

        it "takes a merged item that is not live yet" $
            landingAfter [failed]
                `shouldBe` Right (Landed (Landing sha (Just failure) NotRequested))

    describe "of a release" $ do
        it "refuses the user's words where no step of theirs is open" $ do
            ([added], userDid) `refusedAs` NoUserStep lower Nothing
            ([added, failed], userDid)
                `refusedAs` NoUserStep lower (Just buildBroke)

        it "refuses a change while a user's step is open" $
            ([added, needsUser], changed) `refusedAs` stepOpen

        it "takes the user's words on their step, and a change wherever none is open" $ do
            progressAfter [added, needsUser, userDid] `shouldBe` Right untouched
            for_ [[added, changed], [added, failed, changed]] $ \events ->
                (startsOf <$> progressAfter events) `shouldBe` Right (Just (SinceChange [] []))

    describe "of a deploy" $ do
        it "refuses an item not merged yet" $
            for_ deploys $ \deploy ->
                ([added], deploy) `refusedAs` NotMerged lower

        it "refuses an item that is done once merged, before its merge and after" $
            for_ deploys $ \deploy ->
                for_ [[added, endsAtMerge lower], mergedAtEnd] $ \before ->
                    (before, deploy) `refusedAs` EndsAtMerge lower

        it "takes a live one with no request before it, and after one" $
            for_ [[DeployLive lower], [DeployRequested lower, DeployLive lower]] $ \events ->
                landingAfter events `shouldBe` Right (Landed (Landing sha Nothing Live))
  where
    ofLower =
        [ needing [] lower
        , ItemMovedFirst lower
        , prSet
        , CodeTakenOut lower other (knownNonBlank "rebased")
        , building "one" lower []
        , seenMerged
        , leftOpenThere
        , needsUser
        , userDid
        ]
            <> deploys
    deploys = [DeployRequested lower, DeployLive lower]
    alone = ItemAdded (itemOf upper)
    stackedOnMerged = stacked <> [seenMerged]
    merged = [added, prSet, seenMerged]
    mergedAtEnd = [added, endsAtMerge lower, prSet, seenMerged]
    outOf item base = CodeTakenOut item base flakyCheck
    stepOpen = UserStepOpen lower loggingIn
    anotherStep = ItemParked lower (NeedsUser (knownNonBlank "pay the bill"))
    needsAfter events = map (Set.toList . (.after)) . items <$> decided (stacked <> events)
    prsAfter events = map (.pr) . items <$> decided events
    progressAfter events = (`progressOf` lower) <$> decided events
    landingAfter events = progressAfter (merged <> events)
    startsOf = \case
        Unmerged underway -> Just underway.starts
        Landed _ -> Nothing

-- | The events before it are accepted, and this one is refused so.
refusedAs :: ([RoadmapEvent], RoadmapEvent) -> Refusal -> Expectation
refusedAs (before, event) why = case decided before of
    Left early -> expectationFailure ("refused too early: " <> show early)
    Right roadmap -> decide (at 100) event roadmap `shouldBe` Left why

-- | The empty roadmap, then the one after each of these accepted events.
roadmapsOf :: [RoadmapEvent] -> [Roadmap]
roadmapsOf = scanl logging emptyRoadmap . zip [0 ..]
  where
    logging roadmap (n, event) = either (error . show) id (decide (at n) event roadmap)

{- | The bases that must be needed. One that merged and that a start inherits may
be needed no longer: its need can go while its code is out of the branch.
-}
directBases :: Roadmap -> Underway -> Set ItemId
directBases roadmap underway =
    foldMap (.onto) starts
        `Set.difference` underway.takenOut
        `Set.difference` Set.filter (hasMerged roadmap) (foldMap (.inherited) starts)
  where
    starts = allStarts underway.starts

progresses :: Roadmap -> [(Item, Progress)]
progresses roadmap = [(item, progressOf roadmap item.id) | item <- items roadmap]

mergedItems :: Roadmap -> Map ItemId (Item, Sha)
mergedItems roadmap =
    Map.fromList
        [(item.id, (item, landing.head)) | (item, Landed landing) <- progresses roadmap]
