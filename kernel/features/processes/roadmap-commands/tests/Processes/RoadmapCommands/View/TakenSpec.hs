module Processes.RoadmapCommands.View.TakenSpec (spec) where

import Data.Text (Text)
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Numeric.Natural (Natural)
import Processes.RoadmapCommands.Api
import Shared.Stored.Id (EventRef (..), RunId)
import Shared.Stored.StepArtifact (prUrl)
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Prelude hiding (take)

spec :: Spec
spec = describe "what a take prints" $ do
    it "names each new item, and the park that came with it" $
        printed [added, needsUser, addedUpper, ItemParked upper failure] []
            `shouldBe` [ "added lower"
                       , "  parked, as there: the user does: log in"
                       , "added upper"
                       , "  parked, as there: failed: the build broke"
                       ]

    it "says that a second take finds nothing new" $
        printed [added] [tookFrom 0 (itemOf lower)]
            `shouldBe` ["no new items in run there"]

    it "says that the other run has no items" $
        printed [] [added] `shouldBe` ["run there has no items"]

    it
        "gives both values of each field that differs, and the command that makes it as there"
        $ printed
            [ added
            , ItemChanged lower $
                Change
                    (Just [prUrl onePr])
                    (Just (at 7))
                    (Just TenXEngineer)
                    Nothing
                    (Just UntilMerged)
            ]
            [tookFrom 0 (itemOf lower)]
            `shouldBe` [ "no new items in run there"
                       , "lower differs, and stays as it is here"
                       , "  brief here: 20261228-000000-aaaa:0; there: 20261228-000000-aaaa:7"
                       , "  role here: engineer; there: 10x-engineer"
                       , "  issues here: none; there: https://github.com/acme/widgets/pull/1"
                       , "  until here: live; there: merged"
                       , "  to make it as there: state roadmap change lower --brief '20261228-000000-aaaa:7' --role 10x-engineer --until merged --issue 'https://github.com/acme/widgets/pull/1'"
                       ]

    it "gives no command for an item that merged here, as it changes no more" $
        printed
            [ added
            , ItemChanged lower (Change Nothing Nothing (Just TenXEngineer) Nothing Nothing)
            , ItemAdded (itemOf other)
            , needing [other] lower
            ]
            [tookFrom 0 (itemOf lower), tookFrom 2 (itemOf other), prSet, seenMerged]
            `shouldBe` [ "no new items in run there"
                       , "lower merged here, so it stays as it is, though it differs"
                       , "  role here: engineer; there: 10x-engineer"
                       , "  needs here: none; there: other"
                       ]

    it
        "gives both lists of needs that differ, and no command that would wipe the links made here"
        $ printed
            [added, addedUpper]
            [ tookFrom 0 (itemOf lower)
            , tookFrom 1 (itemWith Engineer [lower] upper)
            , needing [] upper
            ]
            `shouldBe` [ "no new items in run there"
                       , "upper differs, and stays as it is here"
                       , "  needs here: none; there: lower"
                       , "  if you change its needs: --after replaces the whole list, links made here too"
                       ]

    it "says that an item was dropped there, and how to drop it here" $
        printed [added, ItemDropped lower] [tookFrom 0 (itemOf lower)]
            `shouldBe` [ "run there has no items"
                       , "lower was dropped there, and stays here"
                       , "  to drop it here too: state roadmap drop lower"
                       ]

    it "gives no command to drop an item that merged here" $
        printed
            [added, ItemDropped lower]
            [tookFrom 0 (itemOf lower), prSet, seenMerged]
            `shouldBe` [ "run there has no items"
                       , "lower was dropped there, and stays here, as it merged"
                       ]

    it "warns of a need left out, as the item may start too early" $
        printed [added, addedUpper] [tookFrom 0 (itemOf lower), ItemDropped lower]
            `shouldBe` [ "added upper"
                       , "warning: upper was added without its need of lower, which was dropped here: it may start too early"
                       ]

-- | The lines of a take from a run with these events, into one with those.
printed :: [RoadmapEvent] -> [RoadmapEvent] -> [Text]
printed theirs mine =
    either
        (error . show)
        (takenLines there theirRoadmap myRoadmap)
        (take theirRoadmap myRoadmap)
  where
    theirRoadmap = replayedAt (EventRef there) theirs
    myRoadmap = replayedAt at mine
    replayedAt line = either (error . show) id . replayed decide line emptyRoadmap

-- | The add of an item an earlier take brought from this line of the other run.
tookFrom :: Natural -> Item -> RoadmapEvent
tookFrom line item = ItemAdded item {source = TakenFrom (EventRef there line)}

there :: RunId
there = runId "there"
