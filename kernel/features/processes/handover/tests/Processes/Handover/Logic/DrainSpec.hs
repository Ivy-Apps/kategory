module Processes.Handover.Logic.DrainSpec (spec) where

import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.Data.Derived.Drain
import Processes.Handover.Data.Stored.SelfResume (Tokens (..))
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
import Run.Event (Envelope, Event (..))
import Run.Testlib.LogLines (inSession)
import Run.Testlib.SessionGen (sessionBegun)
import Shared.Stored.FlowName (FlowName (..))
import Shared.Stored.Id (SessionId)
import Shared.Stored.Trigger (Trigger (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Handover.Logic.Drain" $ do
    describe "handover mode" $ do
        it
            "drains, then stays handed over in the session that drained while none binds it again"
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

        it
            "leads again once a successor binds the run in the same session, until its own drain"
            . hedgehog
            $ do
                events <- forAll genLog
                handover <- forAll genHandover
                let cycled = events <> [drainStarted, handover, bind]
                    modeAfter = modeOf (Just predecessor) . map (inSession predecessor) . numbered
                modeAfter cycled === Leads
                modeAfter (cycled <> [drainStarted]) === HandsOver Drains
                modeAfter (cycled <> [drainStarted, handover]) === HandsOver HandedOn
                modeAfter (cycled <> [drainStarted, handover, bind]) === Leads

        it "reads a session's mode and crossings from its own latest bind on" . hedgehog $ do
            past <- forAll genRelayedLog
            since <- forAll genRelayedLog
            let bound = (predecessor, bind) : since
                whole = relayedLines (past <> bound)
                crossed = crossings (Limits (Tokens 1) (Tokens 2)) (Tokens 2) (Just predecessor)
            cover 20 "drained before the bind" ((predecessor, drainStarted) `elem` past)
            cover 20 "drained since the bind" ((predecessor, drainStarted) `elem` since)
            modeOf (Just predecessor) whole
                === modeOf (Just predecessor) (relayedLines bound)
            crossed whole === crossed (relayedLines bound)

        it "keeps a session's mode whatever other session binds the run, wherever"
            . hedgehog
            $ do
                before <- forAll genRelayedLog
                after <- forAll genRelayedLog
                let modeIn = modeOf (Just predecessor) . relayedLines
                cover 20 "in handover mode" (modeIn (before <> after) /= Leads)
                modeIn (before <> [(successorSession, bind)] <> after)
                    === modeIn (before <> after)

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

-- | What the predecessor and its successor session logged of drains, handovers and binds, in order.
genRelayedLog :: Gen [(SessionId, Event)]
genRelayedLog =
    Gen.list (Range.linear 0 12) $
        (,)
            <$> Gen.element [predecessor, successorSession]
            <*> Gen.frequency
                [ (3, pure drainStarted)
                , (2, genHandover)
                , (1, pure bind)
                ]

-- | The lines of these events, each of its session, from seq 1.
relayedLines :: [(SessionId, Event)] -> [Envelope]
relayedLines logged = zipWith inSession (map fst logged) (numbered (map snd logged))

-- | A lead's @state init@.
bind :: Event
bind = sessionBegun (ByInit Nothing)
