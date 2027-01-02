{-# LANGUAGE OverloadedLists #-}

module Processes.Factory.Logic.SavedSpec (spec) where

import Data.Set qualified as Set
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Processes.Factory.Api
import Processes.Factory.Testlib.FactoryGen
import Shared.Stored.Artifact (absPath, absPathText)
import Shared.Testlib.Spelled (spelled)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "start" $ do
        it "twice equals once" . hedgehog $ do
            now <- forAll genNow
            named <- forAll genServed
            saved <- forAll genSaved
            let once = afterStart now named saved
                later = now {running = now.running <> Set.fromList (toOpen now once.placed)}
            cover 10 "opens something" (not (null (toOpen now once.placed)))
            afterStart later named once === once
            toOpen later once.placed === []

        it "opens each named folder whose repository does not run" . hedgehog $ do
            now <- forAll genNow
            named <- forAll genServed
            saved <- forAll genSaved
            let trees = map worktreeOf named
                new = toOpen now (filter ((`Set.notMember` now.homes) . (.repository)) trees)
                opened = toOpen now (afterStart now trees saved).placed
            cover 10 "names a folder to open" (not (null new))
            filter (`elem` opened) new === new

        it "of a new path, then its stop, restores the set" . hedgehog $ do
            saved <- forAll genSaved
            others <- forAll genRunning
            let now = Now {homes = [], running = Set.insert (servedAt 8) others, caller = []}
                started = afterStart now [servedAt 9] saved
            afterStop now (Only [repositoryAt 9]) started === saved

        it "replaces the set from off, also when a home runs" $
            afterStart
                off {homes = [repositoryAt 0], running = [servedAt 0]}
                [servedAt 2]
                Saved {missing = ["/gone"], placed = [servedAt 1]}
                `shouldBe` allPlaced [servedAt 2]

        it "keeps a folder git does not know while another repository runs" $
            afterStart
                off {running = [servedAt 1]}
                [servedAt 2]
                Saved {missing = ["/gone"], placed = []}
                `shouldBe` Saved {missing = ["/gone"], placed = [servedAt 2]}

        it "keeps the caller's repository from off, as it goes on running" $
            afterStart
                off {running = [servedAt 1], caller = [repositoryAt 1]}
                [servedAt 2]
                (allPlaced (map servedAt [1, 3]))
                `shouldBe` allPlaced (map servedAt [1, 2])

        it "keeps the saved folder of a repository that runs" $
            afterStart
                off {running = [servedAt 1]}
                [worktreeOf (servedAt 1)]
                (allPlaced [servedAt 1])
                `shouldBe` allPlaced [servedAt 1]

        it "saves the folder it names, unless the saved one runs" . hedgehog $ do
            now <- forAll genNow
            named <- forAll genServed
            saved <- forAll genSaved
            let trees = map worktreeOf named
                new = filter ((`Set.notMember` now.homes) . (.repository)) trees
                placed = (afterStart now trees saved).placed
                idle = filter (`Set.notMember` now.running) saved.placed
                replaced = filter ((`Set.member` repositoriesOf new) . (.repository)) idle
            cover 1 "names a repository whose saved folder is off" (not (null replaced))
            filter (`elem` placed) replaced === []
            repositoriesOf new `Set.difference` repositoriesOf placed === []

        it "ignores a home it names" . hedgehog $ do
            -- Most repositories are homes, so that often only homes are named.
            now <- (\now -> now {homes = Set.map repositoryAt [0 .. 3]}) <$> forAll genNow
            named <- forAll genServed
            saved <- forAll genSaved
            let others = filter ((`Set.notMember` now.homes) . (.repository)) named
            cover 5 "names only homes" (null others && not (null named))
            afterStart now named saved === afterStart now others saved

        it "keeps the set from off when only a home is named" $
            afterStart
                off {homes = [repositoryAt 0]}
                [servedAt 0]
                Saved {missing = ["/gone"], placed = [servedAt 1]}
                `shouldBe` Saved {missing = ["/gone"], placed = [servedAt 1]}

        it "keeps the set when nothing is named" $
            afterStart off [] (allPlaced [servedAt 1]) `shouldBe` allPlaced [servedAt 1]

        it "never saves a home" $
            afterStart off {homes = [repositoryAt 0]} (map servedAt [0, 1]) (allPlaced [])
                `shouldBe` allPlaced [servedAt 1]

    describe "stop" $ do
        it "of everything keeps the set" $
            afterStop off Everything (allPlaced [servedAt 1])
                `shouldBe` allPlaced [servedAt 1]

        it "keeps the caller's own repository" $
            afterStop
                off {caller = [repositoryAt 1]}
                (Only (Set.map repositoryAt [1, 2]))
                (allPlaced (map servedAt [1, 2, 3]))
                `shouldBe` allPlaced (map servedAt [1, 3])
  where
    off = Now {homes = [], running = [], caller = []}
    genNow = Now <$> genRepositories <*> genRunning <*> genRepositories
    -- Each in its main folder or in a worktree.
    genRunning =
        Set.fromList
            <$> ( traverse (\served -> Gen.element ([served, worktreeOf served] :: [Served]))
                    =<< genServed
                )
    genSaved = Saved <$> Gen.subsequence ["/gone", "/away"] <*> genServed
    allPlaced = Saved []
    worktreeOf served =
        Served
            { repository = served.repository
            , folder = spelled "no path" absPath (absPathText served.folder <> "-tree")
            }
