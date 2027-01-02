module Processes.Factory.Logic.EndSpec (spec) where

import Data.Foldable (for_)
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Hedgehog (assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Numeric.Natural (Natural)
import Processes.Factory.Api
import Processes.Factory.Testlib.FactoryGen
import Processes.Relay.Api (Pid, Signal (..), pidNumber)
import Processes.Relay.Testlib.ProcessGen (knownPid)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "ends" $ do
        it "never holds the caller's pane or its repository's server and tabs"
            . hedgehog
            $ do
                caller <- forAll genCaller
                request <- forAll (Gen.element [Stop, Restart] <*> genScope)
                found <- forAll genFound
                let planned = concat (ends chief caller request found)
                cover 20 "ends something" (not (null planned))
                for_ planned $ \program -> do
                    assert (paneOf program.kind /= Just caller.pane)
                    assert
                        ( isNothing (paneOf program.kind)
                            || any ((`Set.notMember` caller.repositories) . (.repository)) program.place
                        )

        it "restarts servers only, and only the named" . hedgehog $ do
            caller <- forAll genCaller
            named <- forAll genRepositories
            found <- forAll genFound
            for_ (concat (ends chief caller (Restart (Only named)) found)) $ \program -> do
                assert (isServing program.kind)
                assert (any ((`Set.member` named) . (.repository)) program.place)

        it "stops chief, then the agents, then the other servers" $
            ends chief nobody (Stop Everything) [server 1, relayed 2, detached 3, server 0]
                `shouldBe` [[server 0], [relayed 2, detached 3], [server 1]]

        it "leaves chief's agents when a repository is named" $
            ends
                chief
                nobody
                (Stop (Only (Set.singleton (repositoryAt 1))))
                [server 1, relayed 1, detached 1, server 2]
                `shouldBe` [[relayed 1], [server 1]]

        it "leaves a program whose folder is gone" $
            ends chief nobody (Stop Everything) [lost (server 1)] `shouldBe` []

    describe "a program whose folder is gone" $ do
        it "fails a command for all when it is a server" $
            leavesLost Everything [lost (server 1)] `shouldBe` True

        it "does not fail one for named folders, as nothing tells that it is of theirs" $
            leavesLost (Only (Set.singleton (repositoryAt 1))) [lost (server 1)]
                `shouldBe` False

        it "does not fail a command for all when it is an agent" $
            leavesLost Everything [lost (relayed 1), lost (detached 1), server 1]
                `shouldBe` False

    describe "step" $ do
        it "interrupts, then terminates, then gives up on a program that never ends" $
            signalsOf 5 (replicate 12 [[server 1], [server 2]])
                `shouldBe` ( [(0, Interrupt, 1), (5, Terminate, 1), (10, Interrupt, 2)]
                           , Nothing
                           )

        it "starts the next stage once the one before is gone" $
            signalsOf
                5
                [[[server 0], [server 1]], [[server 0], [server 1]], [[server 1]], []]
                `shouldBe` ([(0, Interrupt, 0), (2, Interrupt, 1)], Just [])

        it "interrupts a tab a handover opened meanwhile" $
            signalsOf 5 [[[relayed 1]], [[relayed 2]], []]
                `shouldBe` ([(0, Interrupt, 1), (1, Interrupt, 2)], Just [])

        it "always ends, and names what is left" . hedgehog $ do
            found <- forAll genFound
            let stages = ends chief nobody (Stop Everything) found
            snd (signalsOf 1 (replicate 20 stages)) === Just (concat stages)
  where
    chief = repositoryAt 0
    nobody = Caller {pane = paneAt 99, repositories = Set.empty}
    server n = runs (Server (paneAt n) (pid n)) n
    relayed n = runs (Relayed (paneAt n) (pid n)) n
    detached n = runs (Detached (pid n)) n
    runs kind n = Found {kind, place = Just (servedAt n)}
    lost program = program {place = Nothing}

-- | One look a second: each signal with its second, and what is left if it is done.
signalsOf ::
    Natural -> [[[Found place]]] -> ([(Natural, Signal, Int)], Maybe [Found place])
signalsOf limit = go 0 mempty
  where
    go _ _ [] = ([], Nothing)
    go now asked (stages : later) = case step limit now asked stages of
        Done left -> ([], Just left)
        Send due asked' ->
            let (sent, end) = go (now + 1) asked' later
             in ([(now, signal, numberOf target) | (signal, target) <- due] <> sent, end)
    numberOf = \case
        Group process -> number process
        Single process -> number process
    number process = fromIntegral (pidNumber process) - 100

-- | Above 0 for each number of a case.
pid :: Int -> Pid
pid = knownPid . fromIntegral . (+ 100)
