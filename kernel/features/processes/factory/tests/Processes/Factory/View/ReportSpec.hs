module Processes.Factory.View.ReportSpec (spec) where

import Data.Set qualified as Set
import Hedgehog (forAll, (===))
import Processes.Factory.Api
import Processes.Factory.Testlib.FactoryGen
import Processes.Relay.Testlib.ProcessGen (knownPid)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the status of a folder" $ do
        it "is that it runs, also beside a server that waits" $
            statusText [waiting, server] (servedAt 1) `shouldBe` "runs                  /r1"

        it "is that its server waits to start again" $
            statusText [relayed, waiting] (servedAt 1)
                `shouldBe` "waits to start again  /r1"

        it "is off when only agents run there" $
            statusText [relayed, detached] (servedAt 1)
                `shouldBe` "off                   /r1"

    describe "what a command could not end" $
        it "is named with its folder" $
            map
                (leftText . (`found` Just (servedAt 1)))
                [server, waiting, relayed, detached]
                `shouldBe` [ "a server still runs in /r1"
                           , "a server that waits to start again still runs in /r1"
                           , "an agent in a tab of its own still runs in /r1"
                           , "an agent in tmux still runs in /r1"
                           ]

    describe "what a stop tells" whatAStopTells

whatAStopTells :: Spec
whatAStopTells = do
    it "names each program that is still there when it ends all" . hedgehog $ do
        caller <- forAll genRepositories
        there <- forAll genFound
        length (leftByStop caller Everything (map Ours there)) === length there

    it "names each program it leaves in the named folder, and why" $
        leftByStop Set.empty (only 1) [one detached 1, Users (Just (servedAt 1))]
            `shouldBe` [ "an agent in tmux still runs in /r1"
                       , "left alone, as you started it by hand: an agent in /r1"
                       ]

    it "names an agent whose folder is gone, as it may be one of the named" $
        leftByStop Set.empty (only 1) [Ours (found detached Nothing)]
            `shouldBe` ["an agent in tmux still runs, in a folder git does not know"]

    it "says why it keeps the caller's server and tab, but not of an agent in tmux" $
        leftByStop
            (Set.singleton (repositoryAt 1))
            (only 1)
            [one server 1, one relayed 1, one detached 1]
            `shouldBe` [ "left running, as you may reach this machine through it: a server in /r1"
                       , "left running, as you may reach this machine through it: an agent in a tab of its own in /r1"
                       , "an agent in tmux still runs in /r1"
                       ]

    it "says nothing of other folders" $
        leftByStop
            (Set.singleton (repositoryAt 2))
            (only 1)
            [one server 2, one detached 3, Users (Just (servedAt 3))]
            `shouldBe` []
  where
    only = Only . Set.singleton . repositoryAt
    one kind = Ours . found kind . Just . servedAt

found :: Kind -> Maybe Served -> Found (Maybe Served)
found kind place = Found {kind, place}

server, waiting, relayed, detached :: Kind
server = Server (paneAt 1) (knownPid 1)
waiting = Waiting (paneAt 1) (knownPid 1)
relayed = Relayed (paneAt 1) (knownPid 1)
detached = Detached (knownPid 1)
