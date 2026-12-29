module Facts.Roadmap.Logic.EvolveSpec (spec) where

import Control.Arrow ((&&&))
import Data.Foldable (for_)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (delete)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Facts.Roadmap.Testlib.RoadmapGen (
    Accepted (..),
    genAccepted,
    genItemId,
    genRoadmapEvent,
    genSeen,
 )
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Id (EventRef (..), SessionId (..))
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "the roadmap its events fold into" $ do
    modifyMaxSuccess (const 500) $ do
        it "stores no cycle, and no need of an item it does not have" $
            hedgehog $ do
                tried <- forAll genTried
                cover 5 "a cycle was refused" $
                    or [True | (_, Left (Work.Cycle _)) <- tried.answers]

                let stored = items tried.roadmap
                    live = Set.fromList (map (.id) stored)
                    graph = [(item.id, item.id, Set.toList item.after) | item <- stored]
                [ring | CyclicSCC ring <- stronglyConnComp graph] === []
                assert (all ((`Set.isSubsetOf` live) . (.after)) stored)

        it "keeps the items in the order they were added, but for those moved first" $
            hedgehog $ do
                tried <- forAll genTried
                let accepted = [event | (event, Right ()) <- tried.answers]
                cover 10 "an item moved first" $ or [True | ItemMovedFirst _ <- accepted]

                map (.id) (items tried.roadmap) === foldl ordered [] accepted

        it "is the same after a sighting twice as after it once" $
            hedgehog $ do
                before <- (.roadmap) <$> forAll genTried
                sighting <- forAll (genSighting before)
                let once = evolve (at 100) sighting before
                cover 20 "the sighting changed something" (once /= Right before)

                (once >>= evolve (at 101) sighting) === once

        it "is the same after a start logged twice as after it once" $
            hedgehog $ do
                before <- (.roadmap) <$> forAll genAccepted
                begun <- forAll (genStart before)
                let once = evolve (at 100) begun before
                cover 10 "the start named a base" $
                    or [not (Set.null onto) | ItemBuilding _ _ onto <- [begun]]

                (once >>= evolve (at 101) begun) === once

    describe "of a pull request" $ do
        it "goes on when a closed one is reopened at its url" $
            unmerged [added, prSet, seenAs Closed, seenAs draft]
                `shouldBe` Right fresh {sighting = Just (Sighting sha draft)}

        it
            "leaves a closed one once something changed, and takes it back when it is set again"
            $ do
                let left = [added, prSet, leftOpenThere, seenAs Closed, failed, changed]

                prAndProgress (left <> [seenAs Closed])
                    `shouldBe` Right ([Nothing], Unmerged fresh {starts = SinceChange [] []})
                prAndProgress (left <> [prSet, seenAs CanMerge])
                    `shouldBe` Right ([Just onePr], Unmerged (retriedWith CanMerge))

        it "keeps an open one when something changed" $
            prAndProgress [added, prSet, seenAs draft, failed, changed]
                `shouldBe` Right ([Just onePr], Unmerged (retriedWith draft))

        it "ignores a sighting of another one" $
            folded [added, prSet, PrSeen lower otherPr sha Merged]
                `shouldBe` folded [added, prSet]

        it "ignores a sighting of another repo's with the same number" $
            folded [added, prSet, PrSeen lower onePrInOtherRepo sha Merged]
                `shouldBe` folded [added, prSet]

        it "counts a sighting of its own in other letter case" $
            prAndProgress
                [added, prSet, PrSeen lower onePrInCapitals sha (SeenUnmerged draft)]
                `shouldBe` Right
                    ([Just onePr], Unmerged fresh {sighting = Just (Sighting sha draft)})

        it "changes nothing when its own is set again in other letter case" $ do
            let seenOnce = [added, prSet, seenAs CanMerge, leftOpenThere]

            folded (seenOnce <> [ItemPrSet lower onePrInCapitals])
                `shouldBe` folded seenOnce

        it "forgets what was seen of the old one when it gets another" $
            prAndProgress
                [added, prSet, seenAs CanMerge, leftOpenThere, ItemPrSet lower otherPr]
                `shouldBe` Right ([Just otherPr], untouched)

        it "keeps the head it was left open at, and why" $
            unmerged [added, prSet, leftOpenThere]
                `shouldBe` Right fresh {leftOpen = Just (LeftOpen sha flakyCheck)}

    describe "of a start" $ do
        it "adds up the bases over all starts, less those taken out" $ do
            let twice =
                    [ added
                    , ItemAdded (itemOf other)
                    , ItemAdded (itemOf upper)
                    , building "one" upper [lower]
                    , building "two" upper [other]
                    ]
                basesAfter events = bases . underwayOf upper <$> folded events

            basesAfter twice `shouldBe` Right (Set.fromList [lower, other])
            basesAfter (twice <> [takenOut])
                `shouldBe` Right (Set.singleton other)

        it "holds the items under the branch it builds on too, merged ones as well" $ do
            let onUpper =
                    [ItemAdded (itemWith Engineer [upper] fourth), building "four" fourth [upper]]
                basesOfFourth before =
                    bases . underwayOf fourth <$> folded (chained <> before <> onUpper)

            for_ [[], [seenMerged]] $ \before ->
                basesOfFourth before `shouldBe` Right (Set.fromList [lower, other, upper])

        it "never holds the item itself, though its code comes back with a branch" $ do
            let turned =
                    [ takenOutOf other
                    , needing [] other
                    , needing [upper] lower
                    , building "four" lower [upper]
                    ]
            bases . underwayOf lower <$> folded (chained <> turned)
                `shouldBe` Right (Set.fromList [other, upper])

        it "is one start a session, which gains the bases of each time it is logged" $ do
            let onBoth = [added, ItemAdded (itemOf other), ItemAdded (itemOf upper)]
                sessionsAndBases events =
                    (map (.session) . allStarts . (.starts) &&& bases) . underwayOf upper
                        <$> folded (onBoth <> events)
                once = ([SessionId "one"], Set.fromList [lower, other])
                again = building "one" upper [other]
                changedUpper = ItemReleased upper (Changed flakyCheck)

            sessionsAndBases [building "one" upper [lower], again] `shouldBe` Right once
            sessionsAndBases [building "one" upper [lower], changedUpper, again]
                `shouldBe` Right once

        it "stays before the change it was made before, when it is logged again" $
            startsAfter [added, start "one", failed, changed, start "one"]
                `shouldBe` Right (SinceChange [] [startOf "one" NoFinishedPr])

        it "remembers its finished pull request, though that is a draft again" $
            startsAfter [added, start "one", prSet, seenAs CanMerge, seenAs draft]
                `shouldBe` Right (NeverChanged [startOf "one" FinishedPr])

        it "remembers it began on a finished pull request, though that is a draft again" $
            startsAfter
                [ added
                , prSet
                , seenAs (Cannot (HasObstacle Conflicting))
                , start "one"
                , seenAs draft
                ]
                `shouldBe` Right (NeverChanged [startOf "one" FinishedPr])

        it "gives a finished pull request to the latest start, not to those before it" $
            startsAfter
                [added, prSet, seenAs draft, start "one", start "two", seenAs CanMerge]
                `shouldBe` Right
                    (NeverChanged [startOf "two" FinishedPr, startOf "one" NoFinishedPr])

        it "sets the starts after a change apart from those before it" $
            startsAfter [added, start "one", start "two", failed, changed, start "three"]
                `shouldBe` Right
                    ( SinceChange
                        [startOf "three" NoFinishedPr]
                        [startOf "two" NoFinishedPr, startOf "one" NoFinishedPr]
                    )

    describe "of a park" $ do
        it "ends a user's step by the user's words alone" $ do
            parkAfter [added, needsUser] `shouldBe` Right (Just userStep)
            parkAfter [added, needsUser, changed] `shouldBe` Right (Just userStep)
            parkAfter [added, needsUser, userDid] `shouldBe` Right Nothing

        it "ends a failure by a change alone" $ do
            parkAfter [added, failed] `shouldBe` Right (Just failure)
            parkAfter [added, failed, userDid] `shouldBe` Right (Just failure)
            parkAfter [added, failed, changed] `shouldBe` Right Nothing

        it "is void once the item merged" $
            (`progressOf` lower) <$> folded [added, prSet, failed, seenMerged]
                `shouldBe` landing Nothing NotRequested

    describe "of a merged item" $ do
        it "ignores every later sighting"
            $ for_
                ( Merged
                    : map SeenUnmerged [draft, CanMerge, Cannot (HasObstacle Blocked), Closed]
                )
            $ \seen ->
                merged [PrSeen lower onePr otherSha seen] `shouldBe` merged []

        it "moves its deploy on to live, and never back" $ do
            merged [DeployRequested lower] `shouldBe` landing Nothing Requested
            merged [DeployRequested lower, DeployLive lower] `shouldBe` landing Nothing Live
            merged [DeployLive lower] `shouldBe` landing Nothing Live
            merged [DeployLive lower, DeployRequested lower] `shouldBe` landing Nothing Live

        it "loses its deploy request to a park, and is due again after it" $ do
            merged [DeployRequested lower, failed]
                `shouldBe` landing (Just failure) NotRequested
            merged [DeployRequested lower, failed, changed]
                `shouldBe` landing Nothing NotRequested
            merged [DeployRequested lower, needsUser, userDid]
                `shouldBe` landing Nothing NotRequested

    describe "of an item" $ do
        it "changes only the fields that are set" $
            items <$> folded [added, ItemChanged lower onlyRole]
                `shouldBe` Right [itemWith TenXEngineer [] lower]

        it "keeps the line that first added it, in the run it was taken from too" $ do
            let there = EventRef (runId "20261228-000000-bbbb") 7
                taken = (itemOf other) {source = TakenFrom there}

            (.notes.origins) <$> folded [added, ItemAdded taken]
                `shouldBe` Right (Map.fromList [(lower, at 0), (other, there)])

        it "is not dropped while another needs it" $
            folded [added, addedUpper, ItemDropped lower]
                `shouldBe` Left (Work.Needed lower (pure upper))

        it "is refused an event before it is added, and after it is dropped" $ do
            folded [seenAs CanMerge] `shouldBe` Left (Work.Unknown lower)
            folded [added, ItemDropped lower, seenAs CanMerge]
                `shouldBe` Left (Work.Dropped lower)
  where
    merged events = (`progressOf` lower) <$> folded ([added, prSet, seenMerged] <> events)
    landing park deploy = Right (Landed (Landing sha park deploy))
    unmerged events = underwayOf lower <$> folded events
    startsAfter events = (.starts) <$> unmerged events
    parkAfter events = (.park) <$> unmerged events
    prAndProgress events =
        (\roadmap -> (map (.pr) (items roadmap), progressOf roadmap lower))
            <$> folded events
    retriedWith seen =
        fresh {starts = SinceChange [] [], sighting = Just (Sighting sha seen)}
    onlyRole = Change Nothing Nothing (Just TenXEngineer) Nothing Nothing

-- | Every event tried in turn, what the fold said to it, and the roadmap of those it took.
data Tried = Tried
    { answers :: [(RoadmapEvent, Either (Work.Refusal ItemId) ())]
    , roadmap :: Roadmap
    }
    deriving stock (Show)

-- | Some items to begin with, then any events, with new needs often, as those can close a cycle.
genTried :: Gen Tried
genTried = do
    begin <- Gen.list (Range.linear 0 8) (ItemAdded . itemOf <$> genItemId)
    rest <-
        Gen.list
            (Range.linear 0 40)
            (Gen.frequency [(3, genRoadmapEvent), (2, genNewNeeds)])
    pure (foldl step (Tried [] emptyRoadmap) (zip [0 ..] (begin <> rest)))
  where
    genNewNeeds =
        needing . Set.toList <$> Gen.set (Range.linear 0 2) genItemId <*> genItemId
    step tried (n, event) = case evolve (at n) event tried.roadmap of
        Left refusal -> tried {answers = tried.answers <> [(event, Left refusal)]}
        Right roadmap -> Tried (tried.answers <> [(event, Right ())]) roadmap

-- | A sighting of an item's own pull request, or of an unknown item where none has one.
genSighting :: Roadmap -> Gen RoadmapEvent
genSighting roadmap = case [(found.id, own) | found <- items roadmap, Just own <- [found.pr]] of
    [] -> PrSeen lower onePr <$> genSha <*> genSeen
    watched -> do
        (name, own) <- Gen.element watched
        PrSeen name own <$> genSha <*> genSeen

-- | A start of a live item on some of those it needs, or of an unknown item where there is none.
genStart :: Roadmap -> Gen RoadmapEvent
genStart roadmap = case items roadmap of
    [] -> pure (start "one")
    live -> do
        item <- Gen.element live
        session <- Gen.element ["session-1", "session-4"]
        building session item.id . Set.toList <$> Gen.subset item.after

-- | The order by hand: the ids alone, moved by the accepted events.
ordered :: [ItemId] -> RoadmapEvent -> [ItemId]
ordered ids = \case
    ItemAdded new -> ids <> [new.id]
    ItemDropped gone -> delete gone ids
    ItemMovedFirst name -> name : delete name ids
    ItemChanged _ _ -> ids
    ItemPrSet _ _ -> ids
    CodeTakenOut {} -> ids
    ItemBuilding {} -> ids
    PrSeen {} -> ids
    PrLeftOpen {} -> ids
    ItemParked _ _ -> ids
    ItemReleased _ _ -> ids
    DeployRequested _ -> ids
    DeployLive _ -> ids

-- | The roadmap of these events, each at its place in the list, or the first refusal.
folded :: [RoadmapEvent] -> Either (Work.Refusal ItemId) Roadmap
folded = replayed evolve at emptyRoadmap

underwayOf :: ItemId -> Roadmap -> Underway
underwayOf name roadmap = expectUnderway (progressOf roadmap name)

fresh :: Underway
fresh = expectUnderway untouched

expectUnderway :: Progress -> Underway
expectUnderway = \case
    Unmerged underway -> underway
    Landed landing -> error ("an unmerged item expected: " <> show landing)

start :: Text -> RoadmapEvent
start name = building name lower []

startOf :: Text -> Reached -> Start
startOf name = Start (SessionId name) Set.empty Set.empty
