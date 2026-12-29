module Processes.Handover.Logic.MarksSpec (spec) where

import Hedgehog (assert, forAll)
import Processes.Handover.Data.Stored.SelfResume (SelfResume (..))
import Processes.Handover.Logic.Marks (draining)
import Processes.Handover.Testlib.RelayGen (genHandover, genLog, genTokens)
import Run.Event (Event (..))
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Handover.Logic.Marks" $ do
    describe "draining" $ do
        it "drains from a drain_started until the next handover" . hedgehog $ do
            events <- forAll genLog
            tokens <- forAll genTokens
            handover <- forAll genHandover
            let started = events <> [SelfResumed (DrainStarted tokens)]
            assert (draining started)
            assert . not . draining $ started <> [handover]
