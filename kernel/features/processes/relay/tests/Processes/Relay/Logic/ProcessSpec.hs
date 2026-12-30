module Processes.Relay.Logic.ProcessSpec (spec) where

import Data.Foldable (for_)
import Data.Functor.Identity (Identity (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Relay.Data.Derived.Environment (knownName)
import Processes.Relay.Data.Derived.Process
import Processes.Relay.Data.Derived.Ticket (Ticket (..))
import Processes.Relay.Logic.Process (alive, ancestors, gone, oldAgent)
import Processes.Relay.Logic.Tab
import Processes.Relay.Testlib.ProcessGen (genPid, knownPid)
import Processes.Relay.Testlib.TicketGen (genTicket)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "a process id" $ do
        it "is never one that kill reads as a group" $
            for_ ["0", "-1", "2147483648", "4294967295", "", "7x"] $ \raw ->
                parsePid raw `shouldSatisfy` isNothing

        it "goes up to the largest a system can give" $
            fmap pidNumber (parsePid "2147483647") `shouldBe` Just maxBound

    describe "the ancestors" $ do
        it "are the process, then each one above it in order" . hedgehog $ do
            chain <- forAll (Gen.filter distinct (Gen.list (Range.linear 1 6) genPid))
            let parents = map Just (drop 1 chain) <> [Nothing]
                table = Map.fromList (zip chain (map (facts "1") parents))

            let found = ancestorsIn table (knownFirst chain)

            map (.pid) found === chain

        it "end where a process cannot be read" $
            ancestorsIn (Map.singleton child (facts "5" (Just parent))) child
                `shouldBe` [Process {pid = child, start = StartTime "5"}]

        it "are none when the process itself cannot be read" $
            ancestorsIn Map.empty child `shouldBe` []

    describe "the old agent" $ do
        it "is the process above the relay that the variable names" $
            oldAgent (knownName "PID") [("PID", "20")] [old] `shouldBe` Just old

        it "is none when the variable is missing or names another session's" $
            for_ [[], [("PID", "10")], [("PID", "x")]] $ \environment ->
                oldAgent (knownName "PID") environment [old] `shouldBe` Nothing

    describe "a process that cannot be read" $ do
        it "has not gone" $
            map
                (gone old)
                [ NoProcess
                , Observed (facts "6" Nothing)
                , Observed (facts "5" Nothing)
                , Unreadable
                ]
                `shouldBe` [True, True, False, False]

        it "gets no further signal, and its end is not logged" . hedgehog $ do
            readable <- forAll (Gen.int (Range.linear 0 2))
            ticket <- forAll genTicket

            let running = Facts {parent = Nothing, start = ticket.old.start, standing = Living}
                looks = replicate readable (Observed running) <> [Unreadable]

            endedBy looks (tab ticket) === (readable, False, Just OldUnreadable)

    describe "a process is alive" $ do
        it "when its id still has its start time" $
            alive old (Just (facts "5" Nothing)) `shouldBe` True

        it "not when nothing has its id" $
            alive old Nothing `shouldBe` False

        it "not when a later process has its id" $
            alive old (Just (facts "6" Nothing)) `shouldBe` False

        it "not when it is a zombie" $
            alive old (Just ((facts "5" Nothing) {standing = Zombie})) `shouldBe` False
  where
    child = knownPid 20
    parent = knownPid 10
    old = Process {pid = child, start = StartTime "5"}
    ancestorsIn table =
        runIdentity
            . ancestors (Identity . maybe NoProcess Observed . (`Map.lookup` table))
    distinct pids = Map.size (Map.fromList (map (,()) pids)) == length pids
    knownFirst = foldr const child
    facts start above =
        Facts {parent = above, start = StartTime start, standing = Living}

-- | The signals sent, whether the end was logged, and the outcome.
endedBy :: [Observed] -> TabAction -> (Int, Bool, Maybe Outcome)
endedBy looks = \case
    EnterFolder _ next -> endedBy looks (next True)
    DeleteTicket next -> endedBy looks next
    TakeTicket next -> endedBy looks (next True)
    StartAgent _ _ wait -> waiting wait
    Stop _ -> (0, False, Nothing)
  where
    waiting = \case
        AwaitBound next -> waiting (next 0)
        Sleep _ next -> waiting next
        AwaitIdle next -> waiting next
        Waited end -> ending looks end
    ending left = \case
        ReadFacts _ next -> case left of
            now : later -> ending later (whenRead next now)
            [] -> (0, False, Nothing)
        Send _ _ next ->
            let (sent, logged, outcome) = ending left next in (sent + 1, logged, outcome)
        AwaitGone _ next -> ending left next
        RecordEnded _ next -> let (sent, _, outcome) = ending left next in (sent, True, outcome)
        Finished outcome -> (0, False, Just outcome)
