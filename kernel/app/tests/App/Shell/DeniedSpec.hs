-- | @state-hook denied@ over the test doubles: which run logs a blocked call, and how often.
module App.Shell.DeniedSpec (spec) where

import App.Testlib.World
import Data.Aeson (Value (Null, String), object, (.=))
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (IORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import Processes.Hooks.Data.Stored.Denial (
    DeniedCall (..),
    Denial (..),
    Denier (..),
    GuardName (..),
    ToolCallId (..),
 )
import Processes.Hooks.Data.Stored.Observation (Observation (CallDenied))
import Run.Event (Envelope (..), Event (Observed))
import Shared.Stored.Id (AgentId (..), Key (..), SessionId (..))
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = before newWorld . describe "state-hook denied over the doubles" $ do
    it "logs a blocked shell call once, whole, however often its hook fires" $ \world -> do
        _ <- boundRun world

        said <- hook world "denied" (blockedSleep Null "wait-guard")
        hookSucceeds world "denied" (blockedSleep Null "wait-guard")

        rows <- denials world
        (said.code, said.out, said.err) `shouldBe` (0, [], [])
        rows `shouldBe` [(Just (SessionId "s1"), sleepBy Main "wait-guard")]

    it "logs a call two guards block once for each" $ \world -> do
        _ <- boundRun world

        hookSucceeds world "denied" (blockedSleep Null "wait-guard")
        hookSucceeds world "denied" (blockedSleep Null "secret-guard")

        rows <- denials world
        map snd rows `shouldBe` [sleepBy Main "wait-guard", sleepBy Main "secret-guard"]

    it "adds no denial to a held spawn, which the spawn hook logged as refused" $ \world -> do
        _ <- boundRun world
        drained world
        let asked = spawned "implementer"

        held <- hook world "route" asked
        hookSucceeds world "spawn" (deniedEarlier asked)
        hookSucceeds world "denied" (blockedSpawn Null "state-route")

        denialOf held `shouldSatisfy` isJust
        refusalsAndDenials world >>= (`shouldBe` ["spawn_refused"])

    it "logs a bound worker's spawn the route hook holds, which no other hook logs" $ \world -> do
        _ <- boundRun world
        hookSucceeds world "spawn" (spawned "researcher")
        hookSucceeds world "bind" (spawnResult "researcher")
        drained world
        let worker = subagentOf "researcher" "a1"

        hookSucceeds world "denied" (blockedSpawn worker "state-route")

        refusalsAndDenials world >>= (`shouldBe` ["tool_denied"])

    describe "of an agent bound to no run" $ do
        it "logs a nested agent's block in its session's run" $ \world -> do
            _ <- boundRun world

            hookSucceeds world "denied" (blockedSleep (subagentOf "Explore" "a7") "wait-guard")

            rows <- denials world
            map snd rows `shouldBe` [sleepBy (AgentKey (AgentId "a7")) "wait-guard"]

        it "logs a nested lead's spawn before its init in its session's run" $ \world -> do
            _ <- boundRun world

            hookSucceeds world "denied" (blockedSpawn (subagentOf "engineer" "a7") "state-route")

            refusalsAndDenials world >>= (`shouldBe` ["tool_denied"])

    it "logs nothing for a session bound to no run, though one stands in its worktree" $ \world -> do
        _ <- startedRun world

        hookSucceeds world "denied" (blockedSleep Null "wait-guard")

        denials world >>= (`shouldBe` [])

    it "logs in a run that stopped" $ \world -> do
        _ <- boundRun world
        stopRun world

        hookSucceeds world "denied" (blockedSleep Null "wait-guard")

        length <$> denials world >>= (`shouldBe` 1)

-- | The run's denials, each with the session its line names.
denials :: IORef World -> IO [(Maybe SessionId, Denial)]
denials world = do
    envelopes <- logged world
    pure [(line.session, denial) | line@Envelope {event = Observed (CallDenied denial)} <- envelopes]

-- | The run's refused spawns and hand-backs, and its denials, by event name.
refusalsAndDenials :: IORef World -> IO [Text]
refusalsAndDenials =
    fmap (filter (`elem` ["spawn_refused", "handback_refused", "tool_denied"])) . loggedEvents

-- | This agent's (the lead: 'Null') @sleep 60@, blocked by this hook.
blockedSleep :: Value -> Text -> LBS.ByteString
blockedSleep agent =
    blocked agent "toolu_sleep" (object ["type" .= String "shell", "command" .= String "sleep 60"])

-- | The spawn 'spawned' asks for, by this agent, blocked by this hook.
blockedSpawn :: Value -> Text -> LBS.ByteString
blockedSpawn agent =
    blocked agent (spawnCall "a1") (object ["type" .= String "other", "tool_name" .= String "Agent"])

blocked :: Value -> Text -> Value -> Text -> LBS.ByteString
blocked agent call denied guard' =
    hookEvent
        agent
        [ "event" .= String "toolDenied"
        , "call" .= call
        , "denied" .= denied
        , "denier" .= object ["type" .= String "guard", "hook" .= guard']
        , "reason" .= String "no waiting"
        ]

-- | What 'blockedSleep' logs, by its caller and hook.
sleepBy :: Key -> Text -> Denial
sleepBy caller guard' =
    Denial
        { caller
        , toolCall = Just (ToolCallId "toolu_sleep")
        , denied = ShellCall "sleep 60"
        , denier = Guard (GuardName guard')
        , reason = "no waiting"
        }
