module Processes.Factory.View.ReportSpec (spec) where

import Data.Set qualified as Set
import Hedgehog (forAll, (===))
import Processes.Factory.Api
import Processes.Factory.Testlib.FactoryGen
import Processes.Relay.Testlib.ProcessGen (knownPid)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "what a stop tells" $ do
    it "names each program that is still there when it ends all" . hedgehog $ do
        caller <- forAll genRepositories
        there <- forAll genFound
        length (leftByStop caller Everything (map Ours there)) === length there

    it "names each program it leaves in the named folder, and why" $
        leftByStop Set.empty (only 1) [one Detached 1, Users (Just (servedAt 1))]
            `shouldBe` [ "an agent in tmux still runs in /r1"
                       , "left alone, as you started it by hand: an agent in /r1"
                       ]

    it "names an agent whose folder is gone, as it may be one of the named" $
        leftByStop Set.empty (only 1) [Ours (found Detached Nothing)]
            `shouldBe` ["an agent in tmux still runs, in a folder git does not know"]

    it "says why it keeps the caller's server and tab, but not of an agent in tmux" $
        leftByStop
            (Set.singleton (repositoryAt 1))
            (only 1)
            [one Server 1, one Relayed 1, one Detached 1]
            `shouldBe` [ "left running, as you may reach this machine through it: a server in /r1"
                       , "left running, as you may reach this machine through it: an agent in a tab of its own in /r1"
                       , "an agent in tmux still runs in /r1"
                       ]

    it "says nothing of other folders" $
        leftByStop
            (Set.singleton (repositoryAt 2))
            (only 1)
            [one Server 2, one Detached 3, Users (Just (servedAt 3))]
            `shouldBe` []
  where
    only = Only . Set.singleton . repositoryAt
    one kind = Ours . found kind . Just . servedAt
    found kind place =
        Found {kind, pane = Nothing, target = Single (knownPid 1), place}
