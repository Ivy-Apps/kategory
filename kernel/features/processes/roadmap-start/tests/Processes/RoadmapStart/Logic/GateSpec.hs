module Processes.RoadmapStart.Logic.GateSpec (spec) where

import Data.Either (isRight)
import Data.Foldable (for_)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Roadmap.Api hiding (take)
import Facts.Roadmap.Testlib.Fixtures
import Facts.Roadmap.Testlib.RoadmapGen (genEndedRoadmap)
import Hedgehog (annotateShow, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Processes.RoadmapStart.Api
import Shared.Github.PullRequest (PrBranches (..))
import Shared.Stored.StepArtifact (Branch (..), PrAddress, parseEpicName)
import Shared.Testlib.Spelled (fromRight')
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "whether an item may start" $ do
        it "takes a first start, on the open items it needs" $
            mayStart (Just onePr) (Ready (Set.singleton other))
                `shouldBe` Right (Planned onePr (Set.singleton other) FirstStart)

        for_ restarts $ \(name, cause, standsWith) -> do
            it ("starts again where no agent is at work: " <> name) $
                mayStart (Just onePr) (standsWith (Idle (OnBranchesOf (Set.singleton other))))
                    `shouldBe` Right (Planned onePr (Set.singleton other) cause)

            it ("refuses while an agent is at work: " <> name) $
                mayStart (Just onePr) (standsWith AtWork) `shouldBe` Left StillAtWork

            it ("refuses while the next start waits for items: " <> name) $
                mayStart (Just onePr) (standsWith (Idle (WaitsFor (pure other))))
                    `shouldBe` Left (NeedsFirst (pure other))

        for_ refusals $ \(name, stands, why) ->
            it ("refuses " <> name) $ mayStart (Just onePr) stands `shouldBe` Left why

        it "refuses a held item that has no pull request" $
            mayStart
                Nothing
                (Held (BaseClosed (pure (DirectBase other))) (Idle (OnBranchesOf Set.empty)))
                `shouldBe` Left HasNoPr

    describe "an item's starts, by its log" $ do
        it "refuses one with no pull request" $
            startOf lower [] [added] `shouldBe` Just (Left HasNoPr)

        it "refuses a second start while the first agent works" $
            startOf lower [] [added, prSet, building "one" lower []]
                `shouldBe` Just (Left StillAtWork)

        it "takes a third start after two failed ones" $
            startOf lower (take 2 allOver) (take 4 threeStarts)
                `shouldBe` Just (Right (Planned onePr Set.empty EndedEarly))

        it "refuses a fourth start after three failed ones" $
            startOf lower allOver threeStarts
                `shouldBe` Just (Left (IsParked (ByFailure OutOfStarts)))

        it "takes one more once a change is logged, and only one" $ do
            let changedSince = threeStarts <> [failed, changed]
            startOf lower allOver changedSince
                `shouldBe` Just (Right (Planned onePr Set.empty EndedEarly))
            startOf
                lower
                (("four", RunOver) : allOver)
                (changedSince <> [building "four" lower []])
                `shouldBe` Just (Left (IsParked (ByFailure OutOfStarts)))

        it "takes one only with a pull request, and once each earlier session ended" $
            hedgehog $ do
                (ended, roadmap) <- forAll genEndedRoadmap
                (item, stands) <- forAll (Gen.element (standings ended roadmap))
                let judged = mayStart item.pr stands
                    sessions = map (.session) (allStartsOf roadmap item.id)
                annotateShow judged

                cover 5 "allowed" (isRight judged)
                cover 1 "allowed again" (isRight judged && not (null sessions))
                for_ judged $ \start -> do
                    item.pr === Just start.pr
                    assert (all (`Map.member` ended) sessions)

    describe "a start of a pull request in conflict" $ do
        for_
            [ ("a red check", SeenUnmerged (Unfinished NeedsWork), EndedEarly)
            , ("changes asked for", seenWith ChangesRequested, Obstructed ChangesRequested)
            , ("a comment", seenWith Commented, Obstructed Commented)
            ,
                ( "checks that run"
                , SeenUnmerged (Unfinished ChecksRunning)
                , Obstructed Conflicting
                )
            , ("no approval", seenWith NotApproved, Obstructed Conflicting)
            , ("nothing", SeenUnmerged CanMerge, Obstructed Conflicting)
            ]
            $ \(hidden, seen, cause) ->
                it ("is for " <> show cause <> " where the conflict hides " <> hidden) $
                    behindConflict seen (Planned onePr Set.empty (Obstructed Conflicting))
                        `shouldBe` Planned onePr Set.empty cause

    describe "a start whose merges brought nothing" $ do
        it "is refused where the item only conflicts with main and one it needs is open" $
            bringingNothing (onLower <> [upperSeen Conflicting])
                `shouldBe` Just (Left (NothingToBring (pure lower)))

        it "goes on for changes the user asked for" $
            bringingNothing (onLower <> [upperSeen ChangesRequested])
                `shouldBe` Just (Right ())

        it "goes on to take out the code of a closed item" $
            bringingNothing (onLower <> [upperSeen Conflicting, seenAs Closed])
                `shouldBe` Just (Right ())

        it "goes on once the item it needs merged" $
            bringingNothing (onLower <> [upperSeen Conflicting, seenMerged])
                `shouldBe` Just (Right ())

        it "goes on where the item it needs is in another repository" $
            bringingNothing
                ( onLower
                    <> [ upperSeen Conflicting
                       , ItemPrSet lower onePrInOtherRepo
                       , PrSeen lower onePrInOtherRepo sha (SeenUnmerged draft)
                       ]
                )
                `shouldBe` Just (Right ())

        it "goes on where a planned base is not logged yet" $
            bringingNothing
                [ added
                , endsAtMerge lower
                , prSet
                , seenAs (Cannot (HasObstacle NotApproved))
                , ItemAdded (itemOf upper)
                , ItemPrSet upper otherPr
                , building "one" upper []
                , needing [lower] upper
                , upperSeen Conflicting
                ]
                `shouldBe` Just (Right ())

    describe "the lead an item's branches fit" $ do
        it "is an engineer on any branch to the default one" $
            leadOn main (PrBranches (Branch "roadmap-log") main) Engineer
                `shouldBe` Right LeadsPr

        it "is a 10x on the branch of an epic" $
            Just (leadOn main (PrBranches (Branch "epic-log") main) TenXEngineer)
                `shouldBe` (Right . LeadsEpic <$> parseEpicName "log")

        it "is no 10x on another branch" $
            leadOn main (PrBranches (Branch "roadmap-log") main) TenXEngineer
                `shouldBe` Left (NoEpicBranch (Branch "roadmap-log"))

        it "is none for a pull request to another branch" $
            leadOn main (PrBranches (Branch "epic-log") (Branch "develop")) TenXEngineer
                `shouldBe` Left (TargetsOther (Branch "develop") (Branch "main"))
  where
    main = Branch "main"
    restarts =
        [ ("not finished", EndedEarly, Building)
        , ("held by a closed item", HeldBack closed, Held closed)
        , ("held by an open item", HeldBack waits, Held waits)
        , ("left open", KeptOpen flakyCheck, InReview (OpenAsLeft flakyCheck))
        ]
            <> [ ( "blocked by " <> show obstacle
                 , Obstructed obstacle
                 , InReview (MergeBlocked obstacle)
                 )
               | obstacle <- [minBound .. maxBound]
               ]
    closed = BaseClosed (pure (DirectBase lower))
    waits = MergeHeld (NeedsNotMerged (pure lower))
    refusals =
        [ ("one that waits for others", Waiting (pure other), NeedsFirst (pure other))
        , ("one with no draft", NoDraftPr, HasNoPr)
        , ("one chief can merge", MergeFirst, ReadyToMerge)
        , ("one parked for the user", Parked userStop, IsParked userStop)
        , ("one parked as failed", Parked failStop, IsParked failStop)
        , ("a merged one, its deploy due", DeployDue, IsMerged)
        , ("one that deploys", Deploying, IsMerged)
        , ("a done one", Done, IsMerged)
        ,
            ( "one whose checks run"
            , InReview Checking (Idle (OnBranchesOf Set.empty))
            , ChecksStillRun
            )
        , ("one at work whose checks run", InReview Checking AtWork, StillAtWork)
        ]
    userStop = ByUserStep loggingIn
    failStop = ByFailure (SaidFailed buildBroke)
    threeStarts = [added, prSet] <> [building name lower [] | name <- ["one", "two", "three"]]
    allOver = [(name, RunOver) | name <- ["one", "two", "three"]]
    -- The upper item was built on the open lower one, and has a pull request.
    onLower = stacked <> [endsAtMerge lower, ItemPrSet upper otherPr]
    upperSeen = PrSeen upper otherPr otherSha . seenWith
    seenWith = SeenUnmerged . Cannot . HasObstacle

-- | What the gate says of the item after these events, the named sessions ended so.
startOf ::
    ItemId ->
    [(Text, Ended)] ->
    [RoadmapEvent] ->
    Maybe (Either StartRefusal Planned)
startOf name ends events =
    mayStart (prOf name (roadmapOf events))
        <$> fromRight' (standsAs name ends events)

{- | What the upper item's start says when every merge changed nothing, its one
session over. Nothing where it has no start at all.
-}
bringingNothing :: [RoadmapEvent] -> Maybe (Either StartRefusal ())
bringingNothing events = do
    item <- find ((== upper) . (.id)) (items roadmap)
    start <- either (const Nothing) Just =<< startOf upper [("one", RunOver)] events
    pure (mayBringNothing roadmap item start)
  where
    roadmap = roadmapOf events

prOf :: ItemId -> Roadmap -> Maybe PrAddress
prOf name roadmap = (.pr) =<< find ((== name) . (.id)) (items roadmap)
