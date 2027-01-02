{-# LANGUAGE OverloadedLists #-}

module Processes.Factory.Logic.FindSpec (spec) where

import Data.Text (Text)
import Processes.Factory.Api
import Processes.Factory.Testlib.FactoryGen (paneAt)
import Processes.Relay.Api (Pid, pidOf)
import Shared.Testlib.Spelled (spelled)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "seen" $ do
    it "finds a server beside its keep-awake program and its agents" $
        look
            [ ["/bin/awake", "/x/agent", "serve"]
            , ["/x/agent", "--print"]
            , ["/x/agent", "serve", "--name", "a"]
            ]
            `shouldBe` Just (Ours (found Server (Group (pid 99)) "/3"))

    it "finds the loop that waits to start its server again" $
        look [["bash", "/x/agent-loop", "--name", "a"], ["sleep", "30"]]
            `shouldBe` Just (Ours (found Waiting (Group (pid 99)) "/1"))

    it "ends only the agent of a relayed tab, as the relay closes the tab" $
        look
            [ ["/x/agent-relay", "--data", "f"]
            , ["/x/agent-relay", "tab", "f", "t"]
            , ["/x/agent", "--remote", "a"]
            ]
            `shouldBe` Just (Ours (found Relayed (Single (pid 3)) "/3"))

    it "leaves an agent the user started by hand" $
        look [["/x/agent"]] `shouldBe` Just (Users (Just "/1"))

    it "leaves a relayed agent without remote control" $
        look [["/x/agent-relay", "tab", "f", "t"], ["/x/agent"]]
            `shouldBe` Just (Users (Just "/2"))

    it "leaves another program with a server's argument" $
        look [["vim", "serve"]] `shouldBe` Nothing

    it "finds nothing in an empty shell" $ look [["-zsh"]] `shouldBe` Nothing
  where
    found kind target folder = Found {kind, pane = Just (paneAt 1), target, place = Just folder}

-- | A pane with these programs. Each runs in a folder named after its number.
look :: [[Text]] -> Maybe (Seen (Maybe Text))
look commands =
    seen
        names
        Pane
            { pane = paneAt 1
            , group = pid 99
            , programs = zipWith program [1 ..] commands
            }
  where
    program n argv =
        Program {pid = pid n, argv, folder = lookup n [(1, "/1"), (2, "/2"), (3, "/3")]}
    names =
        Names
            { agents = ["agent"]
            , serve = "serve"
            , remoteFlag = "--remote"
            , loop = "agent-loop"
            , relay = "agent-relay"
            }

pid :: Int -> Pid
pid = spelled "no pid" (pidOf . fromIntegral)
