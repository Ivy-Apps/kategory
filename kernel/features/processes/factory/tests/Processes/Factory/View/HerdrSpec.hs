module Processes.Factory.View.HerdrSpec (spec) where

import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.Text qualified as Text
import Processes.Factory.Api
import Processes.Factory.Testlib.FactoryGen (paneAt)
import Processes.Relay.Api (Command (..), WorkspaceId (..))
import Processes.Relay.Testlib.ProcessGen (knownPid)
import Shared.Stored.StepArtifact (knownNonBlank)
import Shared.Testlib.Spelled (absolutePath)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The answers are HERDR 0.9.5's own, with our ids and without the keys nobody reads.
spec :: Spec
spec = describe "HERDR's command line" $ do
    it "lists the panes" $
        readPanes
            "{\"id\":\"cli:pane:list\",\"result\":{\"panes\":[{\"pane_id\":\"1\",\"focused\":false},{\"pane_id\":\"2\"}],\"type\":\"pane_list\"}}"
            `shouldBe` Just [paneAt 1, paneAt 2]

    it "tells what runs in a pane" $
        readPane
            ( info
                "\"foreground_process_group_id\":7,\"foreground_processes\":[{\"argv\":[\"/bin/agent\",\"serve\"],\"argv0\":\"agent\",\"cwd\":\"/r1\",\"pid\":8},{\"argv\":null,\"cwd\":null,\"pid\":9}],"
            )
            `shouldBe` Just
                ( Just
                    Pane
                        { pane = paneAt 1
                        , group = knownPid 7
                        , programs =
                            [ Program {pid = knownPid 8, argv = ["/bin/agent", "serve"], folder = Just "/r1"}
                            , Program {pid = knownPid 9, argv = [], folder = Nothing}
                            ]
                        }
                )

    it "tells that nothing runs in a pane" $
        for_ ["", "\"foreground_process_group_id\":null,"] $ \none ->
            readPane (info none) `shouldBe` Just Nothing

    it "tells the caller's pane and the workspace it is in now" $
        readHere
            "{\"id\":\"cli:pane:get\",\"result\":{\"pane\":{\"pane_id\":\"1\",\"workspace_id\":\"w2\"},\"type\":\"pane_info\"}}"
            `shouldBe` Just (paneAt 1, workspace)

    it "tells the pane of a new tab" $
        readRoot
            "{\"id\":\"cli:tab:create\",\"result\":{\"root_pane\":{\"pane_id\":\"3\"},\"tab\":{\"tab_id\":\"t\"},\"type\":\"tab_created\"}}"
            `shouldBe` Just (paneAt 3)

    it "has no answer in what it cannot read" $
        for_ ["", "{", "{\"error\":{\"code\":\"x\"}}", "{\"result\":{}}"] $ \odd' -> do
            readPanes odd' `shouldBe` Nothing
            readPane odd' `shouldBe` Nothing
            readHere odd' `shouldBe` Nothing
            readRoot odd' `shouldBe` Nothing

    it "tells a pane that closed from any other failure" $ do
        isPaneGone (failure "pane_not_found") `shouldBe` True
        isPaneGone (failure "invalid_request") `shouldBe` False
        isPaneGone "could not connect" `shouldBe` False

    it "opens a tab behind the user's" $
        createTab workspace (absolutePath "/r1") "r1"
            `shouldBe` [ "tab"
                       , "create"
                       , "--workspace"
                       , "w2"
                       , "--cwd"
                       , "/r1"
                       , "--label"
                       , "r1"
                       , "--no-focus"
                       ]

    it "types each word of a command as one word, whatever it holds" $
        runIn
            (paneAt 1)
            Command
                { program = absolutePath "/bin/a b"
                , arguments = ["it's", "$(x) `y`; \"z\"", ""]
                }
            `shouldBe` [ "pane"
                       , "run"
                       , "1"
                       , Text.unwords ["'/bin/a b'", "'it'\\''s'", "'$(x) `y`; \"z\"'", "''", "&& exit"]
                       ]
  where
    workspace = WorkspaceId (knownNonBlank "w2")

info :: ByteString -> ByteString
info programs =
    "{\"id\":\"cli:pane:process-info\",\"result\":{\"process_info\":{"
        <> programs
        <> "\"pane_id\":\"1\",\"shell_pid\":7},\"type\":\"pane_process_info\"}}"

failure :: ByteString -> ByteString
failure code =
    "{\"error\":{\"code\":\""
        <> code
        <> "\",\"message\":\"m\"},\"id\":\"cli:pane:get\"}"
