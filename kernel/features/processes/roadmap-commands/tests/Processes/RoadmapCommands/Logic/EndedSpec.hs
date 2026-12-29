module Processes.RoadmapCommands.Logic.EndedSpec (spec) where

import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time (UTCTime (..), fromGregorian)
import Facts.Roadmap.Api (Ended (..))
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.RoadmapCommands.Logic.Ended
import Shared.Stored.Id (SessionId (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "which starts are over" $ do
    for_
        [ ("is over once its own run is over", OwnRunOver over, Just RunOver, False)
        , ("is at work while its own run goes on", OwnRunGoesOn, Nothing, False)
        , ("never ran if it died with no run", NoRunAndDead, Just NeverRan, True)
        , ("is at work until proven dead", NoRunMaybeAlive, Nothing, True)
        ]
        $ \(name, known, ended, noRun) ->
            it name $ do
                let starts = Map.singleton one known

                Map.lookup one (endedStarts starts) `shouldBe` ended
                Set.member one (withNoRun starts) `shouldBe` noRun

    it "gives when a run was over, and nothing for a start with none that is" $
        runEnds
            ( Map.fromList
                [ (one, OwnRunOver over)
                , (SessionId "two", OwnRunGoesOn)
                , (SessionId "three", NoRunAndDead)
                , (SessionId "four", NoRunMaybeAlive)
                ]
            )
            `shouldBe` Map.singleton one over

    it "gives a session at work no entry, and leaves the others as they are" $
        hedgehog $ do
            starts <- forAll genStarts
            session <- forAll genSession
            atWork <- forAll (Gen.element [OwnRunGoesOn, NoRunMaybeAlive])
            cover 10 "the session was over before" $
                Map.member session (endedStarts starts)

            endedStarts (Map.insert session atWork starts)
                === Map.delete session (endedStarts starts)

one :: SessionId
one = SessionId "one"

over :: UTCTime
over = UTCTime (fromGregorian 2026 12 28) 0

genStarts :: Gen (Map SessionId StartSession)
genStarts =
    Gen.map (Range.linear 0 4) $
        (,)
            <$> genSession
            <*> Gen.element [OwnRunOver over, OwnRunGoesOn, NoRunAndDead, NoRunMaybeAlive]

genSession :: Gen SessionId
genSession = SessionId <$> Gen.element ["one", "two", "three", "four"]
