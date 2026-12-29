-- | @state-hook denied@ over the test doubles: which run logs a blocked call, and how often.
module App.Shell.DeniedSpec (spec) where

import App.Effects.Log (Log)
import App.Effects.Log qualified as Log
import App.Testlib.Store (atStore, writeLogs)
import App.Testlib.World
import Data.Aeson (Value (Null, String), object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.Functor ((<&>))
import Data.IORef (IORef)
import Data.List.NonEmpty (nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Effectful (Eff, (:>))
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.Query (Bounds (..), Window (..), reportName)
import Facts.Gaps.Api (Format (Json, Tsv))
import Numeric.Natural (Natural)
import Processes.Hooks.Api (
    Denial (..),
    DeniedCall (..),
    Denier (..),
    GuardName (..),
    Observation (CallDenied),
    ToolCallId (..),
 )
import Run.Event (Envelope (..), Event (Observed))
import Shared.Stored.Id (AgentId (..), Key (..), RunId, SessionId (..))
import Shared.Stored.Words (tshow)
import System.IO.Temp (withSystemTempDirectory)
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
        hookSucceeds world "denied" (blockedSpawn Null "a1" "state-route")

        denialOf held `shouldSatisfy` isJust
        refusalsAndDenials world >>= (`shouldBe` ["spawn_refused"])

    it "logs a bound worker's spawn the route hook holds, which no other hook logs" $ \world -> do
        _ <- boundRun world
        agentBound world "researcher" "a1"
        drained world
        let asked = byAgent researcher (spawnedAs "Explore" "a2")

        held <- hook world "route" asked
        hookSucceeds world "spawn" (deniedEarlier asked)
        beforeDenied <- refusalsAndDenials world
        hookSucceeds world "denied" (blockedSpawn researcher "a2" "state-route")

        denialOf held `shouldSatisfy` isJust
        beforeDenied `shouldBe` []
        refusalsAndDenials world >>= (`shouldBe` ["tool_denied"])

    it "adds no denial to a verifier's spawn off its brief, logged as refused" $ \world -> do
        _ <- boundRun world

        refused <-
            hook world "spawn" (spawnedWith "verifier" "a1" "Verifier: 1\nCheck it.\n")
        hookSucceeds world "denied" (blockedSpawn Null "a1" "state-spawn")

        denialOf refused `shouldSatisfy` isJust
        refusalsAndDenials world >>= (`shouldBe` ["spawn_refused"])

    it "adds no denial to a refused hand-back" $ \world -> do
        sliceBound world

        refused <-
            hook world "handback" (handedBackBy "implementer" "a1" "Done, all green.\n")
        hookSucceeds world "denied" (blockedHandback (subagentOf "implementer" "a1"))

        denialOf refused `shouldSatisfy` isJust
        refusalsAndDenials world >>= (`shouldBe` ["handback_refused"])

    describe "of an agent bound to no run" $ do
        it "logs a nested agent's block in its session's run" $ \world -> do
            _ <- boundRun world

            hookSucceeds
                world
                "denied"
                (blockedSleep (subagentOf "Explore" "a7") "wait-guard")

            rows <- denials world
            map snd rows `shouldBe` [sleepBy (AgentKey (AgentId "a7")) "wait-guard"]

        it "logs a nested lead's spawn before its init in its session's run" $ \world -> do
            _ <- boundRun world

            hookSucceeds
                world
                "denied"
                (blockedSpawn (subagentOf "engineer" "a7") "a8" "state-route")

            refusalsAndDenials world >>= (`shouldBe` ["tool_denied"])

    it
        "logs nothing for a session bound to no run, though one stands in its worktree"
        $ \world -> do
            _ <- startedRun world

            hookSucceeds world "denied" (blockedSleep Null "wait-guard")

            denials world >>= (`shouldBe` [])

    it "logs in a run that stopped" $ \world -> do
        _ <- boundRun world
        stopRun world

        hookSucceeds world "denied" (blockedSleep Null "wait-guard")

        rows <- denials world
        map snd rows `shouldBe` [sleepBy Main "wait-guard"]

    describe "of a call whose command and reason hold a secret" $ do
        it "prints neither in any report, state show or the resume packet" $ \world -> do
            -- The PR block shows a decision's words only for a run that names its repo.
            withOrigin world "git@github.com:o/r.git"
            leadStarted world ["--notes", "/notes", "--flow", "review", "--pr", prUrl]
            sessionExported world
            succeeds world ["record", "decision", "Kept SQLite"]
            hookSucceeds world "denied" blockedSecret

            printed <- (<>) <$> printedByShell world <*> printedByStore world

            [name | (name, text) <- printed, Text.null text] `shouldBe` []
            [name | (name, text) <- printed, "wait-guard" `Text.isInfixOf` text]
                `shouldBe` ["show", "signals", "friction"]
            ["Kept SQLite" `Text.isInfixOf` text | ("decisions", text) <- printed]
                `shouldBe` [True, True]
            [name | (name, text) <- printed, "SECRET" `Text.isInfixOf` text]
                `shouldBe` []

        it "prints neither in a finished review's markdown" $ \world -> do
            _ <- atPlanAt "balanced" world ["--pr", prUrl]
            takenOverBy world "s1" Null =<< runOf world
            hookSucceeds world "denied" blockedSecret
            reviewFinished world

            rows <- denials world
            markdown <- state world ["report", "review", "--pr", prUrl, "--markdown"]

            [(denial.denied, denial.reason) | (_, denial) <- rows]
                `shouldBe` [(ShellCall "login SECRET-COMMAND", "not with SECRET-REASON")]
            shouldSucceedCleanly markdown
            Text.unlines markdown.out `shouldSatisfy` ("Mergeable" `Text.isInfixOf`)
            Text.unlines markdown.out `shouldSatisfy` (not . ("SECRET" `Text.isInfixOf`))

        it "names state dump for both in state show of its line" $ \world -> do
            run <- boundRun world
            hookSucceeds world "denied" blockedSecret
            seqs <- denialSeqs world

            shown <- traverse (called world . denialShown run) seqs

            map Text.unlines shown
                `shouldBe` [ "call denied (main agent) by hook wait-guard\n\
                             \its command and reason may hold a secret: state dump "
                                <> run
                                <> " prints both\n"
                           ]

        it "names state dump for a line of a newer version, which it cannot read" $ \world -> do
            run <- boundRun world
            hookSucceeds world "denied" blockedSecret
            seqs <- denialSeqs world
            editLog world newerDenials

            shown <- traverse (called world . denialShown run) seqs

            map Text.unlines shown
                `shouldBe` [ "call denied, in a line this state cannot read\n\
                             \its command and reason may hold a secret: state dump "
                                <> run
                                <> " prints both\n"
                           ]

        it "covers every report the kernel has" $ \world -> do
            _ <- boundRun world
            listed <- commandsIn <$> called world ["report", "--help"]
            byShell <- printedByShell world
            byStore <- printedByStore world

            [name | name <- listed, name `notElem` map fst (byShell <> byStore)]
                `shouldBe` []

{- | What each command that reads the log without SQL prints of the run, by
name: a report's is its own. The review report's @--markdown@ prints nothing
before the review finished, so a test of its own reads it.
-}
printedByShell :: IORef World -> IO [(Text, Text)]
printedByShell world =
    traverse
        (traverse (fmap (Text.unlines . (.out)) . state world))
        [ ("show", ["show"])
        , ("resume", ["resume"])
        , ("review", ["report", "review", "--pr", prUrl])
        ,
            ( "review"
            , ["report", "review", "--pr", prUrl, "--json", "--sha", Text.replicate 40 "a"]
            )
        ]

-- | A review at its @review_plan@ driven to its end: every reviewer clean, both requirements met.
reviewFinished :: IORef World -> IO ()
reviewFinished world = do
    addRequirements world
    succeeds world ["record", "review_plan.done", "code", "R1,R2"]
    reviewersHandBackClean world =<< called world ["tasks"]
    succeeds world (["record", "triage.done"] <> bothMet)
    succeeds world ["record", "handback.done"]

-- | What each report SQLite computes prints of the run, by its name: the world has no SQL, so its log goes to a real store.
printedByStore :: IORef World -> IO [(Text, Text)]
printedByStore world = do
    now <- clockOf world
    log' <- maybe (fail "no run logged") pure . nonEmpty =<< logged world
    withSystemTempDirectory "state-denied" $ \dir ->
        atStore dir (writeLogs [log'] >> storeReports now (NonEmpty.head log').run)

storeReports :: (Log :> es) => UTCTime -> RunId -> Eff es [(Text, Text)]
storeReports now run =
    traverse sequenceA $
        [(reportName kind, Log.report kind everything) | kind <- [minBound .. maxBound]]
            <> [("gaps", Log.gapsReport everything Nothing format) | format <- [Tsv, Json]]
            <> [
                   ( "usage"
                   , Log.usageReport (Bounds Nothing Nothing) Nothing [minBound .. maxBound]
                   )
               , ("friction", Log.frictionReport now Nothing)
               , ("decisions", Log.decisionsReport everything)
               , ("decisions", Log.decisionsBlock run)
               ]
  where
    everything = Window Nothing Nothing

-- | The commands a help text lists, each at an indent of two.
commandsIn :: [Text] -> [Text]
commandsIn help =
    [ Text.takeWhile (/= ' ') command
    | line <- drop 1 (dropWhile (/= "Available commands:") help)
    , Just command <- [Text.stripPrefix "  " line]
    , not (" " `Text.isPrefixOf` command)
    ]

-- | The worker @agentBound world "researcher" "a1"@ binds.
researcher :: Value
researcher = subagentOf "researcher" "a1"

-- | The run's denials, each with the session its line names.
denials :: IORef World -> IO [(Maybe SessionId, Denial)]
denials world = do
    envelopes <- logged world
    pure
        [ (line.session, denial)
        | line@Envelope {event = Observed (CallDenied denial)} <- envelopes
        ]

-- | The seq of each of the run's denials.
denialSeqs :: IORef World -> IO [Natural]
denialSeqs world =
    logged world <&> \envelopes ->
        [line.seq | line@Envelope {event = Observed (CallDenied _)} <- envelopes]

-- | The run's rows, its denials of a version no state reads yet.
newerDenials :: [EventRow] -> [EventRow]
newerDenials rows =
    [ if row.eventType == "tool_denied" then row {schemaVersion = 99} else row
    | row <- rows
    ]

-- | The arguments that print this line of the run.
denialShown :: Text -> Natural -> [Text]
denialShown run n = ["show", run <> ":" <> tshow n]

-- | The run's refused spawns and hand-backs, and its denials, by event name.
refusalsAndDenials :: IORef World -> IO [Text]
refusalsAndDenials =
    fmap (filter (`elem` ["spawn_refused", "handback_refused", "tool_denied"]))
        . loggedEvents

-- | This agent's (the lead: 'Null') @sleep 60@, blocked by this hook.
blockedSleep :: Value -> Text -> LBS.ByteString
blockedSleep agent =
    blocked
        agent
        (String "toolu_sleep")
        (object ["type" .= String "shell", "command" .= String "sleep 60"])

-- | The lead's shell call the guard blocked, a secret in its command and in the guard's reason.
blockedSecret :: LBS.ByteString
blockedSecret =
    editedEvent
        ( KeyMap.insert "reason" (String "not with SECRET-REASON")
            . KeyMap.insert
                "denied"
                (object ["type" .= String "shell", "command" .= String "login SECRET-COMMAND"])
        )
        (blockedSleep Null "wait-guard")

-- | This agent's spawn of that one, by the call 'spawnCall' names, blocked by this hook.
blockedSpawn :: Value -> Text -> Text -> LBS.ByteString
blockedSpawn agent child = blocked agent (String (spawnCall child)) (otherCall "Agent")

-- | This agent's hand-back, blocked by the kernel's hook. Like 'handedBackBy', it names no call.
blockedHandback :: Value -> LBS.ByteString
blockedHandback agent = blocked agent Null (otherCall "SubagentHandback") "state-handback"

-- | A call of this tool, no shell call, as a blocked call names it.
otherCall :: Text -> Value
otherCall tool = object ["type" .= String "other", "tool_name" .= tool]

blocked :: Value -> Value -> Value -> Text -> LBS.ByteString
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
