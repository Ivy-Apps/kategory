module Processes.Handover.Logic.MarksSpec (spec) where

import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.Data.Stored.Handout (Handout (TakenOver))
import Processes.Handover.Data.Stored.SelfResume (SelfResume (..))
import Processes.Handover.Logic.Marks (draining, sinceOwnClaim)
import Processes.Handover.Testlib.RelayGen (
    genHandover,
    genLog,
    genTokens,
    numbered,
    predecessor,
    successorSession,
 )
import Run.Event (Envelope, Event (..))
import Run.Testlib.LogLines (inSession)
import Run.Testlib.SessionGen (sessionBegun)
import Shared.Stored.Id (SessionId)
import Shared.Stored.Trigger (Trigger (..))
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

    describe "sinceOwnClaim" $ do
        it "starts after the session's own newest bind or takeover" . hedgehog $ do
            earlier <- forAll genTaken
            taking <- forAll genTaking
            others <- forAll (Gen.list (Range.linear 0 8) (genBy successorSession))
            let logged = linesOf (earlier <> [(predecessor, taking)] <> others)
            cover 20 "taken over with no bind" (taking == HandedOut TakenOver)
            cover 20 "taken by another since" (any ((`elem` takings) . snd) others)
            sinceOwnClaim (Just predecessor) logged
                === drop (length earlier + 1) logged

        it "keeps every line for a session that took nothing, and for no session"
            . hedgehog
            $ do
                logged <-
                    linesOf <$> forAll (Gen.list (Range.linear 0 8) (genBy successorSession))
                sinceOwnClaim (Just predecessor) logged === logged
                sinceOwnClaim Nothing logged === logged

genTaken :: Gen [(SessionId, Event)]
genTaken =
    Gen.list (Range.linear 0 8) $
        genBy =<< Gen.element [predecessor, successorSession]

-- | A line this session logs: a taking of the run, a handover or a drain.
genBy :: SessionId -> Gen (SessionId, Event)
genBy session =
    (session,)
        <$> Gen.choice [genTaking, genHandover, SelfResumed . DrainStarted <$> genTokens]

genTaking :: Gen Event
genTaking = Gen.element takings

-- | A bind by the hook, and a takeover that needs none.
takings :: [Event]
takings = [sessionBegun (ByInit Nothing), HandedOut TakenOver]

linesOf :: [(SessionId, Event)] -> [Envelope]
linesOf logged = zipWith (inSession . fst) logged (numbered (map snd logged))
