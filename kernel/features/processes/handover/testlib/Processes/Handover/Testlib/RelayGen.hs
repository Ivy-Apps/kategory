-- | Logs of a run's handovers and drains, by the sessions that led it.
module Processes.Handover.Testlib.RelayGen (
    genLog,
    genHandover,
    genTokens,
    drainStarted,
    numbered,
    predecessor,
    successorSession,
) where

import Engine.Run.Stored.Event (EngineEvent (..))
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (
    SelfResume (..),
    Tokens (..),
 )
import Run.Event (Envelope, Event (..))
import Run.Testlib.LogLines (line)
import Run.Testlib.ObservationGen (genSelfResume)
import Shared.Stored.Id (SessionId (..))
import Shared.Testlib.TextGen (genVerbatim)

{- | A log of what a relay reads, among the restarts a session start logs;
a quarter open with 40 to 60 handovers, about the cap.
-}
genLog :: Gen [Event]
genLog = do
    bulk <- Gen.frequency [(3, pure 0), (1, Gen.int (Range.linear 40 60))]
    (<>)
        <$> Gen.list (Range.singleton bulk) genHandover
        <*> Gen.list
            (Range.linear 0 40)
            ( Gen.frequency
                [ (2, genHandover)
                , (3, SelfResumed <$> genSelfResume)
                , (1, pure (OfEngine Restarted))
                ]
            )

genHandover :: Gen Event
genHandover =
    HandedOver
        <$> ( Handover
                <$> Gen.enumBounded
                <*> genVerbatim
                <*> Gen.nonEmpty (Range.linear 1 2) genVerbatim
                <*> pure mempty
            )

-- | The size of a context, up to a million tokens.
genTokens :: Gen Tokens
genTokens = Tokens <$> Gen.integral (Range.linear 0 1000000)

-- | The main session's context reached the handover limit.
drainStarted :: Event
drainStarted = SelfResumed (DrainStarted (Tokens 1))

-- | The lines of these events, from seq 1.
numbered :: [Event] -> [Envelope]
numbered = zipWith line [1 ..]

predecessor, successorSession :: SessionId
predecessor = SessionId "predecessor"
successorSession = SessionId "successor"
