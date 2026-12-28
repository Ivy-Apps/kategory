module Processes.RoadmapCommands.Logic.EditSpec (spec) where

import Data.Either (isRight)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Roadmap.Api hiding (Item (..))
import Facts.Roadmap.Testlib.Fixtures
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Processes.RoadmapCommands.Logic.Edit
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.StepArtifact (NonBlank, Url (..), knownNonBlank)
import Shared.Testlib.Spelled (verbatim)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "a change of an item" $ do
        it "logs exactly the flags given, in the one fixed order" $ hedgehog $ do
            events <- forAll genEvents
            cover 10 "several flags" $ length events > 1
            cover 5 "one flag" $ length events == 1

            changeEvents upper (foldr flagFor noFlags events)
                === maybe (Left (NothingToChange upper)) Right (nonEmpty events)

        it "may take the code of an item out and drop the link to it at once" $ do
            let flags =
                    noFlags
                        { tookOut = Just (lower, rebased)
                        , change = noFlags.change {after = Just Set.empty}
                        }

            (decided . (stacked <>) . toList <$> changeEvents upper flags)
                `shouldSatisfy` either (const False) isRight

    describe "a retry" $ do
        for_
            [ ("chief parked", [added, failed], Map.empty)
            , ("whose pull request was closed", [added, prSet, seenAs Closed], Map.empty)
            , ("whose starts ran out", [added, prSet] <> threeStarts, allOver)
            ]
            $ \(name, events, ended) ->
                it ("by a change releases an item " <> name) $
                    retried ended events byChange `shouldBe` Right (ItemReleased lower byChange)

        for_
            [ ("that did not fail", [added])
            , ("with starts still at work", [added, prSet] <> threeStarts)
            ]
            $ \(name, events) ->
                it ("by a change is refused for an item " <> name) $
                    retried Map.empty events byChange `shouldBe` Left (NotFailed lower)

        it "by the user's words is left to the roadmap's rules" $
            for_ [[added, needsUser], [added]] $ \events ->
                retried Map.empty events byWords `shouldBe` Right (ItemReleased lower byWords)

        it
            "by a change is refused by the roadmap where the user's step is open, as only their words end it"
            $ do
                let released = retried Map.empty [added, needsUser] byChange

                (decided . ([added, needsUser] <>) . pure <$> released)
                    `shouldBe` Right (Left (UserStepOpen lower loggingIn))

        it "of a dropped item is left to the roadmap's rules" $
            retried Map.empty [added, ItemDropped lower] byChange
                `shouldBe` Right (ItemReleased lower byChange)

    describe "leaving a pull request open" $ do
        for_ [("that can merge", CanMerge), ("that cannot merge", lacksLower)] $
            \(name, seen) ->
                it ("takes the head last seen of one " <> name) $
                    leaving [added, prSet, seenAs seen] `shouldBe` Right leftOpenThere

        for_
            [ ("the watch never saw", [added, prSet])
            , ("that is a draft", [added, prSet, seenAs draft])
            , ("whose checks still run", [added, prSet, seenAs (Unfinished ChecksRunning)])
            , ("that was closed", [added, prSet, seenAs Closed])
            ]
            $ \(name, events) ->
                it ("is refused for one " <> name) $
                    leaving events `shouldBe` Left (NothingToLeaveOpen lower)

        it "is left to the roadmap's rules once it merged" $
            leaving [added, prSet, seenMerged] `shouldBe` Right leftOpenThere

-- | Events of the upper item, some of the four in the order they are logged.
genEvents :: Gen [RoadmapEvent]
genEvents = do
    change <- Gen.element oneFieldChanges
    Gen.subsequence
        [ takenOut
        , ItemChanged upper change
        , ItemPrSet upper otherPr
        , ItemMovedFirst upper
        ]

-- | The flag that asks for this event.
flagFor :: RoadmapEvent -> ChangeFlags -> ChangeFlags
flagFor event flags = case event of
    CodeTakenOut _ below how -> flags {tookOut = Just (below, how)}
    ItemChanged _ change -> flags {change = change}
    ItemPrSet _ pr -> flags {pr = Just pr}
    ItemMovedFirst _ -> flags {first = True}
    _ -> error ("no flag of a change: " <> show event)

-- | One per field: each alone is a change.
oneFieldChanges :: [Change]
oneFieldChanges =
    [ none {issues = Just [Url "https://github.com/acme/widgets/issues/1"]}
    , none {brief = Just (at 7)}
    , none {role = Just TenXEngineer}
    , none {after = Just Set.empty}
    , none {until = Just UntilMerged}
    ]
  where
    none = Change Nothing Nothing Nothing Nothing Nothing

retried ::
    Map SessionId Ended ->
    [RoadmapEvent] ->
    Release ->
    Either EditRefusal RoadmapEvent
retried ended events = retry ended (roadmapOf events) lower

leaving :: [RoadmapEvent] -> Either EditRefusal RoadmapEvent
leaving events = leaveOpen (roadmapOf events) lower flakyCheck

roadmapOf :: [RoadmapEvent] -> Roadmap
roadmapOf = either (error . show) id . decided

threeStarts :: [RoadmapEvent]
threeStarts = [building session lower [] | session <- sessions]

allOver :: Map SessionId Ended
allOver = Map.fromList [(SessionId session, RunOver) | session <- sessions]

sessions :: [Text]
sessions = ["one", "two", "three"]

byChange, byWords :: Release
byChange = Changed (knownNonBlank "a new brief")
byWords = UserDid (verbatim "done")

-- | How 'takenOut' says the code left.
rebased :: NonBlank
rebased = knownNonBlank "rebased"
