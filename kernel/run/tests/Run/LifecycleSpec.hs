-- | The lifecycle table: which events a run takes in each standing.
module Run.LifecycleSpec (spec) where

import Engine.Run.Stored.Child (Stop (..), StopCause (Gave), StopReason (..))
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Testlib.ChildGen (genStop)
import Facts.Gaps.Api (GapEvent (..))
import Facts.Gaps.Testlib.GapGen (genGap)
import Hedgehog (Gen, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Run.Event (Event (..))
import Run.Lifecycle
import Run.Testlib.EventGen (genEvent)
import Run.Testlib.SessionGen (genStanding)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Run.Lifecycle" $ do
    it "has one row for each effect in each standing" $
        [ ((effect, standing), transition effect standing)
        | effect <- [Logs, Works, Stops halt, Reopens]
        , standing <- [RunActive, RunStopped stop, RunFinished]
        ]
            `shouldBe` [ ((Logs, RunActive), Right RunActive)
                       , ((Logs, RunStopped stop), Right (RunStopped stop))
                       , ((Logs, RunFinished), Right RunFinished)
                       , ((Works, RunActive), Right RunActive)
                       , ((Works, RunStopped stop), Left (AfterStop stop))
                       , ((Works, RunFinished), Left AfterFinish)
                       , ((Stops halt, RunActive), Right (RunStopped halt))
                       , ((Stops halt, RunStopped stop), Left (AfterStop stop))
                       , ((Stops halt, RunFinished), Left AfterFinish)
                       , ((Reopens, RunActive), Left NotStopped)
                       , ((Reopens, RunStopped stop), Right RunActive)
                       , ((Reopens, RunFinished), Left AfterFinish)
                       ]

    it "logs a fact in any standing, leaving it as it stood" . hedgehog $ do
        standing <- forAll genStanding
        transition Logs standing === Right standing

    it "logs a harness gap in any standing, as it logs the gap's moves"
        . hedgehog
        $ do
            gap <- forAll genGap
            effectOf (OfGap (Gapped gap)) === Logs

    it "takes a stopped run back to live on a reopen, whatever stopped it"
        . hedgehog
        $ do
            stopped <- forAll genStop
            transition Reopens (RunStopped stopped) === Right RunActive

    it "never leaves a finished run" . hedgehog $ do
        effect <- forAll genEffect
        assert
            (transition effect RunFinished `elem` [Right RunFinished, Left AfterFinish])

    it "gives only a stop its stop, and only a reopen a reopen" . hedgehog $ do
        event <- forAll genEvent
        case (event, effectOf event) of
            (OfEngine (Stopped stopped), effect) -> effect === Stops stopped
            (OfEngine (Reopened _), effect) -> effect === Reopens
            (_, effect) -> assert (effect `elem` [Logs, Works])
  where
    stop = Stop (Gave Blocked) "the base is red"
    halt = Stop (Gave Failed) "the tests fail"

genEffect :: Gen Effect
genEffect = Gen.choice [pure Logs, pure Works, Stops <$> genStop, pure Reopens]
