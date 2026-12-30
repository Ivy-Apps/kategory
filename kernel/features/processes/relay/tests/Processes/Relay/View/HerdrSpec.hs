module Processes.Relay.View.HerdrSpec (spec) where

import Data.Aeson (Value, decodeStrict)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Processes.Relay.Data.Derived.Answer
import Processes.Relay.Data.Derived.Backend (Command (..))
import Processes.Relay.Data.Derived.Environment (knownName)
import Processes.Relay.Data.Derived.Host (
    PaneId (..),
    Tab (..),
    WorkspaceId (..),
 )
import Processes.Relay.Testlib.ProcessGen (knownPid)
import Processes.Relay.View.Herdr (herdr)
import Processes.Relay.View.Host
import Shared.Stored.Artifact (AbsPath, absPath)
import Shared.Stored.StepArtifact (knownNonBlank)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The answers are HERDR 0.9.5's own, with our ids.
spec :: Spec
spec = describe "HERDR's socket" $ do
    it "tells the pane's root process" $
        readReply herdr (herdr.rootPid pane) (Line processInfo)
            `shouldBe` Clear (knownPid 1784945)

    it "is unclear when it names no root process, which its schema allows" $
        readReply herdr (herdr.rootPid pane) (Line noRoot)
            `shouldBe` Unclear
                Report
                    { method = "pane.process_info"
                    , cause =
                        Odd
                            Oddity
                                { size = Char8.length noRoot
                                , kind = ResultOnly
                                , code = Nothing
                                , reason = UnreadableResult
                                }
                    }

    it "tells the workspace the pane is in now" $
        readReply herdr (herdr.workspace pane) (Line paneInfo)
            `shouldBe` Clear (WorkspaceId (knownNonBlank "w1"))

    it "tells each error by its code" $
        for_ errors $ \(name, code) ->
            readReply herdr (herdr.workspace pane) (Line (refusal name))
                `shouldBe` Refused code

    it "is asked for a pane by its id, on one line" $ do
        sent (herdr.rootPid pane)
            `shouldBe` json
                "{\"id\":\"pane.process_info\",\"method\":\"pane.process_info\",\"params\":{\"pane_id\":\"w1:p1\"}}"
        sent (herdr.workspace pane)
            `shouldBe` json
                "{\"id\":\"pane.get\",\"method\":\"pane.get\",\"params\":{\"pane_id\":\"w1:p1\"}}"

    it "is asked for a tab behind the user's, on one line" $ do
        tab <- aTab

        sent (herdr.openTab tab)
            `shouldBe` json
                "{\"id\":\"layout.apply\",\"method\":\"layout.apply\",\"params\":{\"workspace_id\":\"w1\",\"tab_label\":\"relay 2\",\"focus\":false,\"root\":{\"type\":\"pane\",\"label\":\"relay 2\",\"cwd\":\"/work\",\"command\":[\"/bin/prog\",\"arg\"],\"env\":{\"OURS\":\"two\\nlines\",\"EMPTY\":\"\"}}}}"

    it "opened the tab when it gives a result" $ do
        tab <- aTab

        readReply herdr (herdr.openTab tab) (Line layoutApplied) `shouldBe` Clear ()
  where
    pane = PaneId (knownNonBlank "w1:p1")
    errors =
        [ ("pane_not_found", PaneNotFound)
        , ("workspace_not_found", WorkspaceNotFound)
        , ("layout_apply_failed", LayoutApplyFailed)
        , ("invalid_layout", InvalidLayout)
        , ("invalid_request", InvalidRequest)
        , ("unknown_method", OtherCode)
        ]

aTab :: IO Tab
aTab = do
    folder <- known "/work"
    program <- known "/bin/prog"
    pure
        Tab
            { workspace = WorkspaceId (knownNonBlank "w1")
            , label = "relay 2"
            , folder
            , command = Command {program, arguments = ["arg"]}
            , environment =
                Map.fromList [(knownName "OURS", "two\nlines"), (knownName "EMPTY", "")]
            }

known :: FilePath -> IO AbsPath
known path = maybe (fail (path <> " is not absolute")) pure (absPath path)

-- | Each line sent, read back.
sent :: Request a -> [Maybe Value]
sent = map decodeStrict . Char8.lines . requestLine herdr

json :: ByteString -> [Maybe Value]
json text = [decodeStrict text]

processInfo, noRoot, paneInfo, layoutApplied :: ByteString
processInfo =
    "{\"id\":\"pane.process_info\",\"result\":{\"type\":\"pane_process_info\",\"process_info\":{\"pane_id\":\"w1:p1\",\"shell_pid\":1784945,\"foreground_process_group_id\":1784945,\"foreground_processes\":[{\"pid\":1784945,\"name\":\"bash\",\"argv\":[\"/bin/bash\"],\"cmdline\":\"/bin/bash\",\"cwd\":\"/work\"}]}}}\n"
noRoot =
    "{\"id\":\"pane.process_info\",\"result\":{\"type\":\"pane_process_info\",\"process_info\":{\"pane_id\":\"w1:p1\",\"foreground_processes\":[]}}}\n"
paneInfo =
    "{\"id\":\"pane.get\",\"result\":{\"type\":\"pane_info\",\"pane\":{\"pane_id\":\"w1:p2\",\"terminal_id\":\"term_1\",\"workspace_id\":\"w1\",\"tab_id\":\"w1:t2\",\"focused\":false,\"cwd\":\"/work\",\"foreground_cwd\":\"/work\",\"label\":\"successor\",\"agent_status\":\"unknown\",\"scroll\":{\"offset_from_bottom\":0,\"max_offset_from_bottom\":0,\"viewport_rows\":40},\"revision\":0}}}\n"
layoutApplied =
    "{\"id\":\"layout.apply\",\"result\":{\"type\":\"layout_apply\",\"layout\":{\"workspace_id\":\"w1\",\"tab_id\":\"w1:t2\",\"zoomed\":false,\"focused_pane_id\":\"w1:p2\",\"root\":{\"type\":\"pane\",\"pane_id\":\"w1:p2\",\"label\":\"successor\",\"cwd\":\"/work\",\"command\":[\"/bin/prog\"]}}}}\n"

refusal :: ByteString -> ByteString
refusal code =
    "{\"id\":\"pane.get\",\"error\":{\"code\":\""
        <> code
        <> "\",\"message\":\"pane w1:p99 not found\"}}\n"
