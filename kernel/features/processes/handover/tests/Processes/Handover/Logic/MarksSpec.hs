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
            earlier <- forAll (genLines [Just predecessor, Just successorSession, Nothing])
            taking <- forAll genTaking
            others <- forAll (genLines [Just successorSession, Nothing])
            let logged = linesOf (earlier <> [(Just predecessor, taking)] <> others)
            cover 20 "taken over with no bind" (taking == HandedOut TakenOver)
            cover 20 "taken by another since" (any ((`elem` takings) . snd) others)
            sinceOwnClaim (Just predecessor) logged
                === drop (length earlier + 1) logged

        it "keeps every line for a session that took nothing, and for no session"
            . hedgehog
            $ do
                logged <- forAll (genLines [Just successorSession, Nothing])
                cover 5 "taken over by no known session" $
                    (Nothing, HandedOut TakenOver) `elem` logged
                sinceOwnClaim (Just predecessor) (linesOf logged) === linesOf logged
                sinceOwnClaim Nothing (linesOf logged) === linesOf logged

-- | What these sessions, or a caller of none, log: takings of the run, handovers and drains.
genLines :: [Maybe SessionId] -> Gen [(Maybe SessionId, Event)]
genLines sessions =
    Gen.list (Range.linear 0 8) $
        (,)
            <$> Gen.element sessions
            <*> Gen.choice [genTaking, genHandover, SelfResumed . DrainStarted <$> genTokens]

genTaking :: Gen Event
genTaking = Gen.element takings

-- | A bind by the hook, and a takeover that needs none.
takings :: [Event]
takings = [sessionBegun (ByInit Nothing), HandedOut TakenOver]

linesOf :: [(Maybe SessionId, Event)] -> [Envelope]
linesOf logged = zipWith (maybe id inSession . fst) logged (numbered (map snd logged))
