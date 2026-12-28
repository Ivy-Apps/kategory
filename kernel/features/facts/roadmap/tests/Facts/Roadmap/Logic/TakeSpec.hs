module Facts.Roadmap.Logic.TakeSpec (spec) where

import Data.Bifunctor (first)
import Data.Either (fromRight, isRight)
import Data.Foldable (for_)
import Data.List (inits, sort)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Facts.Roadmap.Testlib.RoadmapGen (
    Accepted (..),
    genAccepted,
    genAcceptedAfter,
 )
import Hedgehog (Gen, cover, evalEither, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Stored.Id (EventRef (..))
import Shared.Stored.StepArtifact (Url (..))
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)
import Prelude hiding (take)

spec :: Spec
spec = describe "what a run takes of another run's roadmap" $ do
    modifyMaxSuccess (const 300) $ do
        it "adds items the fold accepts in that order" $
            hedgehog $ do
                (theirs, mine) <- forAll genTakenBefore
                let taken = take theirs mine
                cover 10 "several items are added" $
                    either (const False) ((> 1) . length . (.adds)) taken

                for_ taken $ \found -> do
                    after <- evalEither (replayed decide later mine (loggedOf found))
                    idsOf (items after) === idsOf (items mine <> found.adds)

        it "parks each item it adds as it is parked there, and no item already here" $
            hedgehog $ do
                (theirs, mine) <- forAll genTakenBefore
                let taken = take theirs mine
                    parkIn roadmap item = openPark (progressOf roadmap item)
                cover 10 "a park is taken" $ either (const False) (not . null . (.parks)) taken

                for_ taken $ \found -> do
                    after <- evalEither (replayed decide later mine (loggedOf found))
                    let new = idsOf found.adds
                        old = idsOf (items mine)
                    map (parkIn after) new === map (parkIn theirs) new
                    map (parkIn after) old === map (parkIn mine) old
                    [ item
                      | (item, _) <- found.parks
                      , Just (Parked _) <- [standing Map.empty after item]
                      ]
                        === map fst found.parks

        it "takes nothing the second time, and lists the same differences" $
            hedgehog $ do
                (theirs, mine) <- forAll genTakenBefore
                let taken = take theirs mine
                cover 10 "something is added" $
                    either (const False) (not . null . (.adds)) taken
                cover 10 "something differs" $
                    either (const False) (not . null . (.differences)) taken

                for_ taken $ \found -> do
                    once <- evalEither (replayed decide later mine (loggedOf found))
                    take theirs once
                        === Right (Taken [] [] (filter (not . isLinkLeftOut) found.differences))

        it "lists the changes that make the items the same" $
            hedgehog $ do
                (theirs, mine) <- forAll genTakenBefore
                let edited = do
                        taken <- take theirs mine
                        let changes = [ItemChanged item change | Edited item change <- taken.differences]
                        once <- first NotAdded (replayed decide later mine (loggedOf taken))
                        same <- first (NotAdded . ItemGraph) (replayed evolve later once changes)
                        Right (changes, same)
                    asThere = Map.fromList [(item.id, item) | item <- items theirs]
                    fields item = (item.issues, item.brief, item.role, item.until)
                cover 10 "an item was edited" $
                    either (const False) (not . null . fst) edited

                for_ edited $ \(_, same) ->
                    [ (item, there)
                    | item <- items same
                    , Just there <- [Map.lookup item.id asThere]
                    , fields item /= fields there
                        || item.after /= there.after `Set.difference` same.dropped
                    ]
                        === []

        it "makes one list of two roadmaps, each item once and after those it needs" $
            hedgehog $ do
                one <- forAll (genUnstarted "one" (genAcceptedAfter 8 []))
                two <- forAll (genUnstarted "two" (genAcceptedAfter 8 []))
                fromOne <- evalEither (take one emptyRoadmap)
                onlyOne <- evalEither (replayed decide later emptyRoadmap (loggedOf fromOne))
                let fromTwo = take two onlyOne
                cover 10 "both have items, and both are taken" $
                    isRight fromTwo
                        && not (null (items one))
                        && not (null (items two))

                for_ fromTwo $ \taken -> do
                    list <- evalEither (replayed decide later onlyOne (loggedOf taken))
                    sort (idsOf (items list)) === sort (idsOf (items one <> items two))
                    [ item.id
                      | (before, item) <- zip (inits (items list)) (items list)
                      , not (item.after `Set.isSubsetOf` Set.fromList (idsOf before))
                      ]
                        === []

    describe "of a new item" $ do
        it "keeps the line that first added it, through a second run too" $ do
            let second =
                    inRun "second" [ItemAdded (itemOf lower) {source = TakenFrom (line "first" 0)}]
                fromFirst = [(itemOf lower) {source = TakenFrom (line "first" 0)}]

            adding (inRun "first" [added]) emptyRoadmap `shouldBe` Right fromFirst
            adding second emptyRoadmap `shouldBe` Right fromFirst

        it "adds the first one whose needs are in, again and again" $
            adding
                ( inRun
                    "first"
                    [ ItemAdded (itemOf upper)
                    , ItemAdded (itemOf other)
                    , added
                    , needing [lower] upper
                    ]
                )
                emptyRoadmap
                `shouldBe` Right
                    [ (itemOf other) {source = TakenFrom (line "first" 1)}
                    , (itemOf lower) {source = TakenFrom (line "first" 2)}
                    , (itemWith Engineer [lower] upper) {source = TakenFrom (line "first" 0)}
                    ]

        it "leaves out its need of an item dropped here, and lists the link" $
            take
                (inRun "first" [added, addedUpper])
                (inRun "mine" [addedFromFirst, ItemDropped lower])
                `shouldBe` Right
                    Taken
                        { adds = [(itemOf upper) {source = TakenFrom (line "first" 1)}]
                        , parks = []
                        , differences = [LinkLeftOut upper lower]
                        }

        it "takes its open park too" $
            take (inRun "first" [added, needsUser]) emptyRoadmap
                `shouldBe` Right
                    Taken
                        { adds = [(itemOf lower) {source = TakenFrom (line "first" 0)}]
                        , parks = [(lower, userStep)]
                        , differences = []
                        }

    describe "of an item it has from the same line" $ do
        it "does not add one again that was dropped here" $
            take (inRun "first" [added]) (inRun "mine" [addedFromFirst, ItemDropped lower])
                `shouldBe` Right (Taken [] [] [])

        it "takes nothing back from a run that took it from here" $
            take (inRun "second" [addedFromFirst]) (inRun "first" [added])
                `shouldBe` Right (Taken [] [] [])

        it "leaves its park there" $
            take (inRun "first" [added, needsUser]) (inRun "mine" [addedFromFirst])
                `shouldBe` Right (Taken [] [] [])

        it "lists what was changed there, but for its pull request" $
            differing
                [ ItemAdded (itemOf other)
                , ItemChanged
                    lower
                    Change
                        { issues = Just [issue]
                        , brief = Just (at 7)
                        , role = Just TenXEngineer
                        , after = Just (Set.singleton other)
                        , until = Just UntilMerged
                        }
                , prSet
                ]
                `shouldBe` Right
                    [ Edited
                        lower
                        Change
                            { issues = Just [issue]
                            , brief = Just (at 7)
                            , role = Just TenXEngineer
                            , after = Just (Set.singleton other)
                            , until = Just UntilMerged
                            }
                    ]

        it "lists no need of an item dropped here" $
            take
                (inRun "first" [added, addedUpper])
                ( inRun
                    "mine"
                    [ addedFromFirst
                    , ItemAdded (itemOf upper) {source = TakenFrom (line "first" 1)}
                    , ItemDropped lower
                    ]
                )
                `shouldBe` Right (Taken [] [] [])

        it "lists only the fields that differ" $
            differing [endsAtMerge lower]
                `shouldBe` Right
                    [Edited lower (Change Nothing Nothing Nothing Nothing (Just UntilMerged))]

        it "lists one dropped there" $
            differing [ItemDropped lower] `shouldBe` Right [DroppedThere lower]

        it "skips one started there, and adds the later ones" $
            adding
                (inRun "first" [added, building "one" lower [], ItemAdded (itemOf other)])
                (inRun "mine" [addedFromFirst])
                `shouldBe` Right [(itemOf other) {source = TakenFrom (line "first" 2)}]

    it "says nothing of an item dropped there, where another item has its id here" $
        take (inRun "first" [added, ItemDropped lower]) (inRun "mine" [added])
            `shouldBe` Right (Taken [] [] [])

    describe "of what it refuses" $ do
        it "refuses an id that another item has here" $
            take (inRun "first" [added]) (inRun "mine" [added])
                `shouldBe` Left (NotAdded (ItemGraph (Work.Exists lower)))

        it "refuses an id that another item had here before its drop" $
            take (inRun "first" [added]) (inRun "mine" [added, ItemDropped lower])
                `shouldBe` Left (NotAdded (ItemGraph (Work.Dropped lower)))

        it "refuses new items started there, and names them all" $
            take
                ( inRun
                    "first"
                    [ added
                    , ItemAdded (itemOf upper)
                    , ItemAdded (itemOf other)
                    , building "one" lower []
                    , building "two" other []
                    ]
                )
                emptyRoadmap
                `shouldBe` Left (StartedThere (lower :| [other]))

        it "refuses a new item merged there" $
            take (inRun "first" [added, prSet, seenMerged]) emptyRoadmap
                `shouldBe` Left (StartedThere (pure lower))

        it "refuses a new item never started there, whose pull request was left open" $
            take (inRun "first" [added, prSet, seenAs CanMerge, leftOpenThere]) emptyRoadmap
                `shouldBe` Left (StartedThere (pure lower))

        it "refuses a new item whose pull request another item has here" $
            take
                (inRun "first" [added, prSet])
                (inRun "mine" [ItemAdded (itemOf other) {pr = Just onePr}])
                `shouldBe` Left (NotAdded (PrOfAnother lower onePr other))
  where
    addedFromFirst = ItemAdded (itemOf lower) {source = TakenFrom (line "first" 0)}
    adding theirs mine = (.adds) <$> take theirs mine
    -- The lower item was taken, then these events were logged there.
    differing events =
        (.differences)
            <$> take (inRun "first" (added : events)) (inRun "mine" [addedFromFirst])
    issue = Url "https://github.com/acme/widgets/issues/1"
    isLinkLeftOut = \case
        LinkLeftOut _ _ -> True
        Edited _ _ -> False
        DroppedThere _ -> False
    idsOf = map (.id)

-- | A line of this run after all those its roadmap was made of.
later :: Natural -> EventRef
later = at . (+ 1000)

-- | What a run logs of a take: the adds, then their parks.
loggedOf :: Taken -> [RoadmapEvent]
loggedOf taken = map ItemAdded taken.adds <> map (uncurry ItemParked) taken.parks

{- | A roadmap, and that of a run which took it at an earlier moment and went on
with events of its own.
-}
genTakenBefore :: Gen (Roadmap, Roadmap)
genTakenBefore = do
    events <- filter leavesUnstarted . (.events) <$> genAccepted
    before <- Gen.int (Range.constant 0 (length events))
    let earlier = takenOf (acceptedIn "first" (List.take before events))
    mine <- (.roadmap) <$> genAcceptedAfter 5 earlier
    pure (acceptedIn "first" events, mine)
  where
    takenOf roadmap = either (const []) loggedOf (take roadmap emptyRoadmap)

-- | A roadmap of this run in which no item was started, left open or merged.
genUnstarted :: Text -> Gen Accepted -> Gen Roadmap
genUnstarted run gen = acceptedIn run . filter leavesUnstarted . (.events) <$> gen

leavesUnstarted :: RoadmapEvent -> Bool
leavesUnstarted = \case
    ItemBuilding {} -> False
    PrLeftOpen {} -> False
    PrSeen _ _ _ Merged -> False
    PrSeen _ _ _ (SeenUnmerged _) -> True
    ItemAdded _ -> True
    ItemChanged _ _ -> True
    ItemDropped _ -> True
    ItemMovedFirst _ -> True
    ItemPrSet _ _ -> True
    CodeTakenOut {} -> True
    ItemParked _ _ -> True
    ItemReleased _ _ -> True
    DeployRequested _ -> True
    DeployLive _ -> True

-- | The roadmap of a run that logged those of these events it accepts.
acceptedIn :: Text -> [RoadmapEvent] -> Roadmap
acceptedIn run = foldl logging emptyRoadmap . zip [0 ..]
  where
    logging roadmap (n, event) = fromRight roadmap (decide (line run n) event roadmap)

-- | The roadmap of a run that logged all of these events.
inRun :: Text -> [RoadmapEvent] -> Roadmap
inRun run =
    either (error . show) id
        . replayed decide (line run) emptyRoadmap

line :: Text -> Natural -> EventRef
line = EventRef . runId
