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
import Processes.Relay.Logic.Process (alive, ancestors, oldAgent)
import Processes.Relay.Testlib.ProcessGen (genPid, knownPid)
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
    ancestorsIn table = runIdentity . ancestors (Identity . (`Map.lookup` table))
    distinct pids = Map.size (Map.fromList (map (,()) pids)) == length pids
    knownFirst = foldr const child
    facts start above =
        Facts {parent = above, start = StartTime start, standing = Living}
