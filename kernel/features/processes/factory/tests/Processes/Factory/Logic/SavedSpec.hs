{-# LANGUAGE OverloadedLists #-}

module Processes.Factory.Logic.SavedSpec (spec) where

import Data.Set qualified as Set
import Hedgehog (cover, forAll, (===))
import Processes.Factory.Api
import Processes.Factory.Testlib.FactoryGen
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "start" $ do
        it "twice equals once" . hedgehog $ do
            now <- forAll genNow
            named <- forAll genServed
            saved <- forAll genServed
            let once = afterStart now named saved
                later = now {running = now.running <> repositoriesOf (once <> named)}
            cover 10 "opens something" (not (null (toOpen now once)))
            afterStart later named once === once
            toOpen later once === []

        it "of a new path, then its stop, restores the set" . hedgehog $ do
            saved <- forAll genServed
            others <- forAll genRepositories
            let now = Now {homes = [], running = Set.insert (repositoryAt 8) others, caller = []}
                started = afterStart now [servedAt 9] saved
            afterStop now (Only [repositoryAt 9]) started === saved

        it "replaces the set from off, also when a home runs" $
            afterStart
                off {homes = [repositoryAt 0], running = [repositoryAt 0]}
                [servedAt 2]
                [servedAt 1]
                `shouldBe` [servedAt 2]

        it "keeps the caller's repository from off, as it goes on running" $
            afterStart
                off {running = [repositoryAt 1], caller = [repositoryAt 1]}
                [servedAt 2]
                (map servedAt [1, 3])
                `shouldBe` map servedAt [1, 2]

        it "keeps the set when nothing is named" $
            afterStart off [] [servedAt 1] `shouldBe` [servedAt 1]

        it "never saves a home" $
            afterStart off {homes = [repositoryAt 0]} (map servedAt [0, 1]) []
                `shouldBe` [servedAt 1]

    describe "stop" $ do
        it "of everything keeps the set" $
            afterStop off Everything [servedAt 1] `shouldBe` [servedAt 1]

        it "keeps the caller's own repository" $
            afterStop
                off {caller = [repositoryAt 1]}
                (Only (Set.map repositoryAt [1, 2]))
                (map servedAt [1, 2, 3])
                `shouldBe` map servedAt [1, 3]
  where
    off = Now {homes = [], running = [], caller = []}
    genNow = Now <$> genRepositories <*> genRepositories <*> genRepositories
    repositoriesOf = Set.fromList . map (.repository)
