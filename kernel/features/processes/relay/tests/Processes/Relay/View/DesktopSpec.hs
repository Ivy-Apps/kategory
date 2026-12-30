module Processes.Relay.View.DesktopSpec (spec) where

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
import Processes.Relay.Data.Derived.Process (Process (..), StartTime (..))
import Processes.Relay.Logic.Inside (Inside (..), inside)
import Processes.Relay.Testlib.ProcessGen (knownPid)
import Processes.Relay.View.Desktop (desktop)
import Processes.Relay.View.Host
import Shared.Stored.StepArtifact (knownNonBlank)
import Shared.Testlib.Spelled (absolutePath)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The answers are herdr-core 0.1.23's own, with our ids and shortened.
spec :: Spec
spec = describe "the desktop app's socket" $ do
    it "tells the terminal's root process" $
        readReply desktop (desktop.rootPid pane) (Line live)
            `shouldBe` Clear (knownPid 4031653)

    it "is unclear while the terminal has no process yet" $
        readReply desktop (desktop.rootPid pane) (Line (got "\"live\"" "null" "{}"))
            `shouldBe` unreadable (got "\"live\"" "null" "{}")

    it "puts the relay outside of a terminal that was removed" $
        relayWith removed `shouldBe` Outside

    it
        "puts the relay outside of a finished terminal, which keeps its old process id"
        $ relayWith finished `shouldBe` Outside

    it "tells the space of the terminal by its label" $
        readReply desktop (desktop.workspace pane) (Line live)
            `shouldBe` Clear (WorkspaceId (knownNonBlank "spa1"))

    it "tells no workspace without a label, or with an empty one" $
        for_ ["{}", "{\"herdr.space\":\"\"}", "{\"herdr\":{\"space\":\"spa1\"}}"] $ \labels -> do
            let answer = got "\"live\"" "4031653" labels
            readReply desktop (desktop.workspace pane) (Line answer)
                `shouldBe` unreadable answer

    it "tells each error by its kind, not by its number" $
        for_ errors $ \(answer, code) ->
            readReply desktop (desktop.openTab tab) (Line answer) `shouldBe` Refused code

    it "is asked for a terminal by its id, on one line" $
        for_ [sent (desktop.rootPid pane), sent (desktop.workspace pane)] $ \asked ->
            asked
                `shouldBe` json
                    "{\"jsonrpc\":\"2.0\",\"id\":\"terminal.get\",\"method\":\"terminal.get\",\"params\":{\"terminal\":\"t3\"}}"

    it
        "is asked for a tab in our space that outlives ours, with no name, on one line"
        $ sent (desktop.openTab tab)
            `shouldBe` json
                "{\"jsonrpc\":\"2.0\",\"id\":\"terminal.run\",\"method\":\"terminal.run\",\"params\":{\"argv\":[\"/bin/prog\",\"arg\"],\"cwd\":\"/work\",\"env\":{\"OURS\":\"two\\nlines\",\"EMPTY\":\"\"},\"labels\":{\"herdr.space\":\"spa1\"},\"no_parent\":true}}"

    it "opened the tab when it gives a result" $
        readReply desktop (desktop.openTab tab) (Line opened) `shouldBe` Clear ()
  where
    pane = PaneId (knownNonBlank "t3")
    unreadable :: ByteString -> Answer a
    unreadable answer =
        Unclear
            Report
                { method = "terminal.get"
                , cause = Odd (Char8.length answer) UnreadableResult
                }
    relayWith answer =
        inside
            [Process {pid = knownPid 20, start = StartTime "1"}]
            (Just ((), readReply desktop (desktop.rootPid pane) (Line answer)))
    errors =
        [ (refusal "-32000" "not_found" "no terminal \\\"t999\\\"", PaneNotFound)
        , (refusal "-32000" "spawn_failed" "the holder did not answer", SpawnFailed)
        ,
            ( refusal "-32000" "unavailable" "the operation may already have completed"
            , Unavailable
            )
        , (refusal "-32602" "invalid_params" "missing field `terminal`", OtherCode)
        ]

tab :: Tab
tab =
    Tab
        { workspace = WorkspaceId (knownNonBlank "spa1")
        , label = "relay 2"
        , folder = absolutePath "/work"
        , command = Command {program = absolutePath "/bin/prog", arguments = ["arg"]}
        , environment =
            Map.fromList [(knownName "OURS", "two\nlines"), (knownName "EMPTY", "")]
        }

-- | Each line sent, read back.
sent :: Request a -> [Maybe Value]
sent = map decodeStrict . Char8.lines . requestLine desktop

json :: ByteString -> [Maybe Value]
json text = [decodeStrict text]

live, finished, removed, opened :: ByteString
live = got "\"live\"" "4031653" "{\"herdr.space\":\"spa1\"}"
finished =
    got
        "\"finished\",\"signal\":1,\"reason\":\"killed\""
        "4031653"
        "{\"herdr.space\":\"spa1\"}"
removed =
    "{\"error\":{\"code\":-32000,\"data\":{\"hint\":\"see `hc ls --all`\",\"kind\":\"not_found\"},\"message\":\"no terminal \\\"t999\\\"\"},\"id\":\"terminal.get\",\"jsonrpc\":\"2.0\"}\n"
opened =
    "{\"id\":\"terminal.run\",\"jsonrpc\":\"2.0\",\"result\":{\"address\":\"t4\",\"pid\":4031700,\"labels\":{\"herdr.space\":\"spa1\"},\"state\":\"live\"}}\n"

-- | An answer to @terminal.get@, given the state, the process id and the labels.
got :: ByteString -> ByteString -> ByteString -> ByteString
got state pid labels =
    "{\"id\":\"terminal.get\",\"jsonrpc\":\"2.0\",\"result\":{\"address\":\"t3\",\"argv\":[\"/bin/bash\"],\"cwd\":\"/work\",\"keep\":false,\"labels\":"
        <> labels
        <> ",\"name\":null,\"parent\":null,\"pid\":"
        <> pid
        <> ",\"title\":\"my title\",\"foreground\":{\"argv\":[\"/bin/bash\"],\"cwd\":\"/work\",\"name\":\"bash\",\"pid\":4031653},\"state\":"
        <> state
        <> "}}\n"

refusal :: ByteString -> ByteString -> ByteString -> ByteString
refusal number kind message =
    "{\"error\":{\"code\":"
        <> number
        <> ",\"data\":{\"hint\":\"see `hc schema`\",\"kind\":\""
        <> kind
        <> "\"},\"message\":\""
        <> message
        <> "\"},\"id\":\"terminal.run\",\"jsonrpc\":\"2.0\"}\n"
