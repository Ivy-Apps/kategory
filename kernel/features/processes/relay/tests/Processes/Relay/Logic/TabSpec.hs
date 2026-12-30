module Processes.Relay.Logic.TabSpec (spec) where

import Data.List (isPrefixOf)
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Processes.Relay.Data.Derived.Process
import Processes.Relay.Data.Derived.Ticket (Ticket (..))
import Processes.Relay.Logic.Tab
import Processes.Relay.Testlib.TicketGen (genTicket, mostly)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = do
    describe "the new tab" $ do
        it "starts the agent only in its folder and with the ticket taken" . hedgehog $ do
            ticket <- forAll genTicket
            entered <- forAll Gen.bool
            taken <- forAll Gen.bool

            let (deleted, started) = opening entered taken (tab ticket)

            cover 10 "started" started
            started === (entered && taken)
            deleted === not entered

    -- Enough walks that no seed falls under a floor by chance.
    describe "the wait beside the agent" . modifyMaxSuccess (const 400) $ do
        it "signals only after the run is bound, and only the old agent" . hedgehog $ do
            ticket <- forAll genTicket
            seen <- forAll (walked ticket)

            let before = takeWhile (/= Bound 0) seen
                signals = [signal | Sent signal _ <- seen]

            cover 5 "never bound" (Ended NeverBound `elem` seen)
            cover 5 "SIGINT ended it" (signals == [Interrupt])
            cover 5 "SIGTERM too" (signals == [Interrupt, Terminate])
            cover 5 "agent ended first" (Cut `elem` seen)
            [() | Sent _ _ <- before] === []
            assert (signals `isPrefixOf` [Interrupt, Terminate])
            assert (and [pid == ticket.old.pid | Sent _ pid <- seen])

        it "checks who the old agent is right before each signal" . hedgehog $ do
            ticket <- forAll genTicket
            seen <- forAll (walked ticket)

            let priors = [prior | (prior, Sent _ _) <- zip seen (drop 1 seen)]

            cover 10 "a signal" (not (null priors))
            cover 5 "another process has its id" (Read Reused `elem` seen)
            assert (all (== Read Same) priors)

        it "lets the new agent go idle first, then gives each signal time" . hedgehog $ do
            ticket <- forAll genTicket
            seen <- forAll (walked ticket)

            let before = takeWhile (/= Idle) seen
                nexts = [next | (Sent _ _, next) <- zip seen (drop 1 seen)]

            cover 10 "a signal" (not (null nexts))
            [() | Sent _ _ <- before] === []
            assert (all (== GivenTime ticket.old) nexts)

        it "logs the end exactly when the old agent is gone" . hedgehog $ do
            ticket <- forAll genTicket
            seen <- forAll (walked ticket)

            cover 5 "still runs" (Ended OldStillRuns `elem` seen)
            cover 5 "ended" (Recorded `elem` seen)
            (Recorded `elem` seen) === any (`elem` map Read [Reused, Absent, Dead]) seen

        it "keeps waiting on every code but 0 and 2" . hedgehog $ do
            ticket <- forAll genTicket
            code <- forAll (Gen.filter (/= 2) (Gen.element ([1 .. 255] <> [-15 .. -1])))

            afterBound code (waitOf ticket) === "sleeps, then asks again"

        it "gives up when the run will never bind" . hedgehog $ do
            ticket <- forAll genTicket

            afterBound 2 (waitOf ticket) === "gives up"

-- | What the shell saw, with each answer it gave.
data Seen
    = Bound Int
    | Read Now
    | Sent Signal Pid
    | Idle
    | -- | To end by itself.
      GivenTime Process
    | Recorded
    | Ended Outcome
    | -- | The new agent ended, so the wait was cancelled.
      Cut
    deriving stock (Eq, Show)

-- | Who has the old agent's id now.
data Now = Same | Reused | Dead | Absent
    deriving stock (Eq, Show)

opening :: Bool -> Bool -> TabAction -> (Bool, Bool)
opening entered taken = \case
    EnterFolder _ next -> opening entered taken (next entered)
    DeleteTicket next -> (True, snd (opening entered taken next))
    TakeTicket next -> opening entered taken (next taken)
    StartAgent {} -> (False, True)
    Stop _ -> (False, False)

waitOf :: Ticket -> Wait
waitOf ticket = go (tab ticket)
  where
    go = \case
        EnterFolder _ next -> go (next True)
        DeleteTicket next -> go next
        TakeTicket next -> go (next True)
        StartAgent _ _ wait -> wait
        Stop why -> error (show why)

afterBound :: Int -> Wait -> String
afterBound code = \case
    AwaitBound next -> case next code of
        Sleep _ (AwaitBound _) -> "sleeps, then asks again"
        Waited (Finished NeverBound) -> "gives up"
        _ -> "goes on"
    _ -> "never asks"

-- | Weighted so that each way to end comes well over its floor.
walked :: Ticket -> Gen [Seen]
walked ticket = waiting (waitOf ticket)
  where
    waiting wait =
        mostly False [True] >>= \case
            True -> pure [Cut]
            False -> case wait of
                AwaitBound next -> do
                    code <- Gen.frequency [(5, pure 0), (1, pure 2), (2, Gen.element [1, 127])]
                    (Bound code :) <$> waiting (next code)
                Sleep _ next -> waiting next
                AwaitIdle next -> (Idle :) <$> waiting next
                Waited end -> ending end
    ending = \case
        ReadFacts _ next -> do
            now <- Gen.frequency [(3, pure Same), (2, Gen.element [Reused, Dead, Absent])]
            (Read now :) <$> ending (next (factsOf now))
        Send signal pid next -> (Sent signal pid :) <$> ending next
        AwaitGone process next -> (GivenTime process :) <$> ending next
        RecordEnded _ next -> (Recorded :) <$> ending next
        Finished outcome -> pure [Ended outcome]
    factsOf = \case
        Same -> Observed (facts ticket.old.start Living)
        Reused -> Observed (facts later Living)
        Dead -> Observed (facts ticket.old.start Zombie)
        Absent -> NoProcess
    facts start standing = Facts {parent = Nothing, start, standing}
    StartTime started = ticket.old.start
    later = StartTime (started <> "1")
