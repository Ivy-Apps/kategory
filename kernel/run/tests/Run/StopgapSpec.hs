-- | The newest value of each stopgap in force, over a whole run's log.
module Run.StopgapSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Engine.Run.Stored.Child (Stop (..), StopCause (Gave), StopReason (..))
import Engine.Run.Stored.Event (EngineEvent (..), Note (..), RefusalCode (..))
import Facts.Notes.Api (NoteEvent (..), Stopgap (..), StopgapAt (..))
import Facts.Notes.Testlib.StopgapGen (genStopgapAt, stopgapKey)
import Hedgehog (Gen, PropertyT, evalEither, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Run.Event (Event (..))
import Run.Fold (replay)
import Run.Lifecycle (Barred (..))
import Run.State (Refusal (..), RunState (..))
import Run.Testlib.LogLines (logOf, started)
import Run.Testlib.RunGen (g)
import Shared.Stored.Codec (IJson)
import Shared.Testlib.JsonGen (genIJson)
import Shared.Testlib.Spelled (ijson, run, titled)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec =
    describe "the fold" $ do
        it "keeps the newest value set: a set after a set replaces it" . hedgehog $ do
            at <- forAll genStopgapAt
            older <- forAll genIJson
            newer <- forAll genIJson
            stopgaps <-
                live [OfNote (StopgapSet at older reason), OfNote (StopgapSet at newer reason)]
            Map.lookup at stopgaps === Just newer

        it "drops a value unset" . hedgehog $ do
            at <- forAll genStopgapAt
            value <- forAll genIJson
            stopgaps <-
                live [OfNote (StopgapSet at value reason), OfNote (StopgapUnset at reason)]
            Map.lookup at stopgaps === Nothing

        it "takes an unset of a key not set, which changes nothing" . hedgehog $ do
            pool <- forAll genPool
            events <- forAll (genStopgapEvents pool)
            at <- forAll (Gen.element pool)
            before <- live events
            after <- live (events <> [OfNote (StopgapUnset at reason)])
            after === Map.delete at before

        it "leaves every other key and scope as it was" . hedgehog $ do
            pool <- forAll genPool
            events <- forAll (genStopgapEvents pool)
            at <- forAll (Gen.element pool)
            change <- forAll (genChange at)
            before <- live events
            after <- live (events <> [change])
            Map.delete at after === Map.delete at before

        it "keeps the refusal the run logged last: the run moves on no stopgap" $
            (.refused)
                <$> replayed [OfEngine (Refused note), OfNote (StopgapSet place (ijson "1") reason)]
                `shouldBe` Right (Just note)

        it "refuses a stopgap after the run stopped" $
            replayed [OfEngine (Stopped halt), OfNote (StopgapSet place (ijson "1") reason)]
                `shouldBe` Left (Barred run (AfterStop halt))
  where
    reason = titled "no typed event holds it"
    place = StopgapAt Nothing (stopgapKey "deploy.window")
    note = Note (RefusalCode "no_edge") "no edge" "state next"
    halt = Stop (Gave Blocked) "why"

-- | A run of these events after its start, at seq 0.
replayed :: [Event] -> Either Refusal RunState
replayed events = replay g (logOf (started :| events))

-- | The value of each stopgap in force after these events.
live :: (Monad m) => [Event] -> PropertyT m (Map.Map StopgapAt IJson)
live events = Map.map (.value) . (.stopgaps) <$> evalEither (replayed events)

-- | A few places, so the events drawn from them write the same key often.
genPool :: Gen [StopgapAt]
genPool = Gen.list (Range.singleton 3) genStopgapAt

genStopgapEvents :: [StopgapAt] -> Gen [Event]
genStopgapEvents pool = Gen.list (Range.linear 0 8) (Gen.element pool >>= genChange)

-- | A set or an unset of this place.
genChange :: StopgapAt -> Gen Event
genChange at =
    Gen.choice
        [ (\value -> OfNote (StopgapSet at value (titled "set"))) <$> genIJson
        , pure (OfNote (StopgapUnset at (titled "unset")))
        ]
