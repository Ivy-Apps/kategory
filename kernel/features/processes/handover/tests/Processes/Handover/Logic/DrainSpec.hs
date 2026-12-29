module Processes.Handover.Logic.DrainSpec (spec) where

import Hedgehog (forAll, (===))
import Processes.Handover.Data.Derived.Drain
import Processes.Handover.Logic.Context
import Processes.Handover.Logic.Drain
import Processes.Handover.Testlib.RelayGen (
    drainStarted,
    genHandover,
    genLog,
    genTokens,
    numbered,
    predecessor,
    successorSession,
 )
import Run.Event (Event (..))
import Run.Testlib.LogLines (inSession)
import Shared.Stored.FlowName (FlowName (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Handover.Logic.Drain" $ do
    describe "handover mode" $ do
        it "drains, then stays handed over in the session that drained until it ends"
            . hedgehog
            $ do
                events <- forAll genLog
                handover <- forAll genHandover
                let drained = events <> [drainStarted]
                    handedOver = map (inSession predecessor) . numbered $ drained <> [handover]
                modeOf Nothing (numbered drained) === HandsOver Drains
                modeOf (Just predecessor) handedOver === HandsOver HandedOn
                modeOf (Just successorSession) handedOver === Leads
                modeOf Nothing handedOver === Leads

        it "leaves a later session leading after a drain with no handover"
            . hedgehog
            $ do
                events <- forAll genLog
                let drained = map (inSession predecessor) . numbered $ events <> [drainStarted]
                modeOf (Just predecessor) drained === HandsOver Drains
                modeOf (Just successorSession) drained === Leads

        it "starts at the warn limit and lasts past the hard stop" . hedgehog $ do
            events <- forAll genLog
            tokens <- forAll genTokens
            let logged = map (SelfResumed . crossedStep tokens)
                warned = events <> logged [WarnCrossed]
            modeOf Nothing (numbered warned) === HandsOver Drains
            modeOf Nothing (numbered (warned <> logged [StopCrossed]))
                === HandsOver Drains

        it
            "judges a draining fleet lead's spawn as a leading one's, and changes no other lead or mode"
            $ [ (flow, mode, judged)
              | flow <- [minBound .. maxBound]
              , mode <- [Leads, HandsOver Drains, HandsOver HandedOn]
              , let judged = spawnMode (paceOf flow) mode
              , judged /= mode
              ]
                `shouldBe` [(FleetFlow, HandsOver Drains, Leads)]
