module Facts.Roadmap.Logic.DecideSpec (spec) where

import Control.Monad (foldM)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Facts.Roadmap.Testlib.RoadmapGen (Accepted (..), genAccepted)
import Hedgehog (cover, diff, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Id (SessionId (..))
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
                        [ (bases underway, item.after)
                        | (item, Unmerged underway) <- progresses roadmap
                        ]
                cover 10 "an item on the branch of another" $
                    any (not . Set.null . fst) onBranches

                filter (not . uncurry Set.isSubsetOf) onBranches === []

        it "accepts only what the fold then reads back the same" $
            hedgehog $ do
                accepted <- forAll genAccepted

                foldM
                    (\roadmap (n, event) -> evolve (at n) event roadmap)
                    emptyRoadmap
                    (zip [0 ..] accepted.events)
                    === Right accepted.roadmap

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
        it "refuses every event as unknown before it is added, and as dropped after" $
            for_ ofLower $ \event -> do
                ([], event) `refusedAs` ItemGraph (Work.Unknown lower)
                ([added, ItemDropped lower], event) `refusedAs` ItemGraph (Work.Dropped lower)

        it "refuses it as a base too" $ do
            ([alone], takenOut) `refusedAs` ItemGraph (Work.Unknown lower)
            ([alone], building upper [other])
                `refusedAs` ItemGraph (Work.Unknown other)

    describe "of a merged item" $ do
        it "refuses every edit, drop and start"
            $ for_
                [ ItemChanged lower (needing [])
                , ItemDropped lower
                , ItemMovedFirst lower
                , ItemPrSet lower otherUrl
                , CodeTakenOut lower other (knownNonBlank "rebased")
                , building lower []
                , leftOpenThere
                ]
            $ \event -> (merged, event) `refusedAs` AlreadyMerged lower

        it "ignores a sighting, and refuses none" $
            decided (merged <> [seenAs Closed]) `shouldBe` decided merged

    describe "of a start" $ do
        it "refuses the branch of an item it does not need" $
            ([added, ItemAdded (itemOf other), addedUpper], building upper [lower, other])
                `refusedAs` BaseNotNeeded upper (pure other)

        it "refuses the branch of an item whose code was taken out" $
            (stacked <> [takenOut], building upper [lower])
                `refusedAs` BaseTakenOut upper (pure lower)

    describe "of the needs" $ do
        it "refuses to drop one whose code is in the branch, no needs at all included" $
            for_ [[], [other]] $ \needs ->
                (ItemAdded (itemOf other) : stacked, ItemChanged upper (needing needs))
                    `refusedAs` CodeInBranch upper (pure lower)

        it "names every item whose code is in the branch" $
            (
                [ added
                , ItemAdded (itemOf other)
                , ItemAdded (itemWith Engineer [lower, other] upper)
                , building upper [lower, other]
                ]
            , ItemChanged upper (needing [])
            )
                `refusedAs` CodeInBranch upper (lower :| [other])

        it "drops one once its code was taken out" $
            needsAfter [takenOut, ItemChanged upper (needing [])] `shouldBe` Right [[], []]

        it "never drops one that merged with its code in the branch" $
            (stackedOnMerged, ItemChanged upper (needing []))
                `refusedAs` BaseMerged upper (pure lower)

    describe "of code taken out" $ do
        it "refuses an item whose code is not in the branch" $ do
            ([added, addedUpper], takenOut) `refusedAs` NotABase upper lower
            (stacked <> [takenOut], takenOut) `refusedAs` NotABase upper lower

        it "refuses an item that merged" $
            (stackedOnMerged, takenOut) `refusedAs` BaseMerged upper (pure lower)

    describe "of a pull request" $ do
        it "refuses the one another item has" $
            ([added, prSet, addedUpper], ItemPrSet upper url)
                `refusedAs` PrOfAnother upper url lower

        it "refuses to add an item with the one another item has" $
            ([added, prSet], ItemAdded (itemOf upper) {pr = Just url})
                `refusedAs` PrOfAnother upper url lower

        it "takes the one it has already, and that of a dropped item" $ do
            prsAfter [added, prSet, prSet] `shouldBe` Right [Just url]
            prsAfter
                [added, prSet, ItemDropped lower, ItemAdded (itemOf other), ItemPrSet other url]
                `shouldBe` Right [Just url]

        it "refuses another while its own is closed, until something changed" $ do
            ([added, prSet, seenAs Closed], ItemPrSet lower otherUrl)
                `refusedAs` PrClosed lower url
            prsAfter [added, prSet, seenAs Closed, changed, ItemPrSet lower otherUrl]
                `shouldBe` Right [Just otherUrl]

    describe "of a drop" $ do
        it "refuses an item another one needs" $
            ([added, addedUpper], ItemDropped lower)
                `refusedAs` ItemGraph (Work.Needed lower (pure upper))

        it "refuses a started item while its pull request is open, seen or not" $
            for_ [[], [seenAs CanMerge]] $ \sightings ->
                ([added, prSet, building lower []] <> sightings, ItemDropped lower)
                    `refusedAs` AlreadyStarted lower url

        it "takes a started item with no pull request" $
            prsAfter [added, building lower [], ItemDropped lower] `shouldBe` Right []

        it "takes a started item whose pull request was seen closed" $
            prsAfter [added, prSet, building lower [], seenAs Closed, ItemDropped lower]
                `shouldBe` Right []

    describe "of a park" $ do
        it "refuses a failure while a user's step is open, after the merge too" $
            for_ [[added], merged] $ \before ->
                (before <> [needsUser], failed) `refusedAs` stepOpen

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
                `refusedAs` NoUserStep lower (Just (knownNonBlank "the build broke"))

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
                for_ [[added, endsAtMerge], mergedAtEnd] $ \before ->
                    (before, deploy) `refusedAs` EndsAtMerge lower

        it "takes a live one with no request before it, and after one" $
            for_ [[DeployLive lower], [DeployRequested lower, DeployLive lower]] $ \events ->
                landingAfter events `shouldBe` Right (Landed (Landing sha Nothing Live))
  where
    ofLower =
        [ ItemChanged lower (needing [])
        , ItemDropped lower
        , ItemMovedFirst lower
        , prSet
        , CodeTakenOut lower other (knownNonBlank "rebased")
        , building lower []
        , seenAs Merged
        , leftOpenThere
        , needsUser
        , userDid
        ]
            <> deploys
    deploys = [DeployRequested lower, DeployLive lower]
    alone = ItemAdded (itemOf upper)
    addedUpper = ItemAdded (itemWith Engineer [lower] upper)
    stacked = [added, prSet, addedUpper, building upper [lower]]
    stackedOnMerged = stacked <> [seenAs Merged]
    takenOut = CodeTakenOut upper lower (knownNonBlank "rebased")
    merged = [added, prSet, seenAs Merged]
    endsAtMerge = ItemChanged lower (Change Nothing Nothing Nothing Nothing (Just UntilMerged))
    mergedAtEnd = [added, endsAtMerge, prSet, seenAs Merged]
    stepOpen = UserStepOpen lower (knownNonBlank "log in")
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

-- | The roadmap of these events, each at its place in the list, or the first refusal.
decided :: [RoadmapEvent] -> Either Refusal Roadmap
decided =
    foldM (\roadmap (n, event) -> decide (at n) event roadmap) emptyRoadmap
        . zip [0 ..]

progresses :: Roadmap -> [(Item, Progress)]
progresses roadmap = [(item, progressOf roadmap item.id) | item <- items roadmap]

mergedItems :: Roadmap -> Map ItemId (Item, Sha)
mergedItems roadmap =
    Map.fromList
        [(item.id, (item, landing.head)) | (item, Landed landing) <- progresses roadmap]

building :: ItemId -> [ItemId] -> RoadmapEvent
building item = ItemBuilding item (SessionId "one") . Set.fromList

needing :: [ItemId] -> Change
needing needs =
    Change Nothing Nothing Nothing (Just (Set.fromList needs :: Set ItemId)) Nothing
