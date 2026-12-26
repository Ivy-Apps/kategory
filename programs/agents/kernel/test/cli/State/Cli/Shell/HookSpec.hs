{- | @state-hook@'s events over the test doubles: the reply it prints, its
exit and the log it writes. The e2e specs prove the same over a real repo and
binary.
-}
module State.Cli.Shell.HookSpec (spec) where

import Control.Monad (replicateM, replicateM_, void)
import Data.Aeson (Value (Null, String), encode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_)
import Data.Functor ((<&>))
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Traversable (for)
import Doubles.FileSystem (Disk (..))
import Effects.Sessions (SessionState (Dead, Idle))
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Artifact (absPath)
import State.Category.Flow (scopePath)
import State.Category.Fuel (Fuel (Balanced))
import State.Category.Step (StateName (..))
import State.Cli.Render qualified as Render
import State.Cli.Shell.ChiefWorld (
    clearedTo,
    deeds,
    handedOverThen,
    lastVoided,
    otherRun,
    toldS2,
 )
import State.Cli.Shell.World
import State.Protocol.Advice (Readiness (..))
import State.Role (FlowName (EngineerFlow), leadOf)
import State.Run.ChiefEvent qualified as ChiefEvent
import State.Run.Event (
    AgentId (..),
    AgentRole (..),
    Branch (..),
    Checkout (..),
    Envelope (..),
    Event (
        Gapped,
        Instructed,
        Observed,
        SessionStarted,
        SpanBound,
        SpanEnded,
        SpanStarted
    ),
    Harness (..),
    Instruction (..),
    InstructionKind (GoalInstruction),
    Model (..),
    ModelId (..),
    Provider (..),
    Response (..),
    Session (..),
    SessionId (..),
    Sha,
    SpanEnding (WithHandback),
    SpanId (..),
    SpanOrigin (..),
    SpanStart (..),
    TokenWord (ReadyWord),
    Told (Told),
    runIdText,
    tookIn,
    verbatimText,
 )
import State.Run.Event qualified as Event
import State.Run.EventGen (verbatim)
import State.Run.Gap (Gap (..), gapTextText)
import State.Run.HandbackRefusal (Refusal (NoArea, NoToken, Why))
import State.Run.Id (Key (AgentKey))
import State.Run.Observation (Observation (HandbackRefused))
import State.Run.RunGen (plainTask, resumeTail)
import State.Run.Trigger (StartSource (Startup), Trigger (..))
import State.Show (tshow)
import State.Step.Gather (Outcome (ResearchSpawned))
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldContain,
    shouldReturn,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (evalIO, hedgehog)

spec :: Spec
spec = describe "state-hook over the doubles" $ do
    before newWorld $ do
        describe "resume" $ do
            it "is silent in a worktree with no run" $ \world -> do
                said <- hook world "resume" sessionStart

                (said.code, said.out, said.err) `shouldBe` (0, [], [])

            it "tells a resumed session where its run stands" $ \world -> do
                _ <- drive world [Record ["fuel.set", "balanced"]]

                said <- hook world "resume" sessionStart

                (said.code, said.err) `shouldBe` (0, [])
                contextOf said `shouldSatisfy` maybe False ("step: gather" `Text.isInfixOf`)

            it "tells a resumed session its lead's Fuel rows at the run's level" $ \world -> do
                _ <- drive world [Record ["fuel.set", "balanced"], Record ["gather.enough"]]

                said <- hook world "resume" sessionStart

                let block =
                        "Your Fuel rows at Balanced:\n\n"
                            <> Render.fuelAt Balanced (Render.Lead (leadOf EngineerFlow))
                contextOf said `shouldSatisfy` maybe False (block `Text.isInfixOf`)

            it "logs the session's start, by its harness, transcript, launch dir and source" $ \world -> do
                _ <- drive world [Record ["fuel.set", "balanced"]]

                said <- hook world "resume" sessionStart

                events <- map (.event) <$> logged world
                (said.code, take 1 (reverse events))
                    `shouldBe` ( 0
                               ,
                                   [ SessionStarted
                                        ( Session
                                            (Harness "claude-code")
                                            (absPath transcriptFile)
                                            (absPath "/work")
                                            (ByHarness Startup)
                                            Nothing
                                        )
                                   ]
                               )
                contextOf said `shouldSatisfy` maybe False ("session_started" `Text.isInfixOf`)

            it "is silent off the branch the draft PR bound the run to" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                modifyIORef' world (\w -> w {branch = Just (Branch "other")})

                said <- succeeded =<< hook world "resume" sessionStart

                said `shouldBe` []

            it
                "is silent on a log of another version, as only a spawn or a hand-back is lost there"
                $ \world -> do
                    _ <- startedRun world
                    editLog
                        world
                        newerStart

                    said <- succeeded =<< hook world "resume" sessionStart

                    said `shouldBe` []

            it "tells a log line it does not read, as context" $ \world -> do
                _ <- drive world []
                editLog world appendUnread

                said <- hook world "resume" sessionStart

                said.code `shouldBe` 0
                contextOf said
                    `shouldSatisfy` maybe False ("seq 2, type no_such_event (schema_version 1)" `Text.isInfixOf`)

            it
                "tells a git that cannot start, before any run is found, as context naming none, and still exits 0"
                $ \world -> do
                    _ <- drive world [Record ["fuel.set", "balanced"]]
                    modifyIORef' world (\w -> w {gitOnPath = False})

                    said <- hook world "resume" sessionStart

                    said.code `shouldBe` 0
                    contextOf said
                        `shouldSatisfy` maybe False ("state hook resume: " `Text.isPrefixOf`)

            it "names the run of the session's own worktree in what resume and spawn tell" $ \world -> do
                _ <- drive world [Record ["fuel.set", "balanced"]]
                run <- runOf world
                _ <- succeeded =<< state world ["ask", "--kind", "Design", "which", "store?"]

                said <-
                    traverse
                        (uncurry (hook world))
                        [("resume", sessionStart), ("spawn", spawned "researcher")]

                map contextOf said
                    `shouldSatisfy` all (maybe False (("run " <> run <> ": ") `Text.isPrefixOf`))

            it "names the run of the session's own worktree on a log line it does not read" $ \world -> do
                _ <- drive world [Record ["fuel.set", "balanced"]]
                run <- runOf world
                editLog world appendUnread

                said <- hook world "resume" sessionStart

                contextOf said
                    `shouldSatisfy` maybe False (("run " <> run <> ": ") `Text.isPrefixOf`)

            it "names the run of the session's own worktree on a disk failure" $ \world -> do
                _ <- drive world [Record ["fuel.set", "balanced"]]
                run <- runOf world
                storeDown world

                said <- hook world "resume" sessionStart

                contextOf said
                    `shouldSatisfy` maybe False (("run " <> run <> ": state hook resume: ") `Text.isPrefixOf`)

            it "is silent for a session bound to a run whose worktree was removed since" $ \world -> do
                _ <- drive world [Record ["fuel.set", "balanced"]]
                run <- runOf world
                putFile
                    world
                    (bindings <> "/main")
                    ("run " <> run <> "\n")
                removeWorktree world "/work"
                before' <- logged world

                said <- hook world "resume" sessionStart

                after <- logged world
                (said.code, said.out, length after) `shouldBe` (0, [], length before')

        describe "handback" $ do
            it "records a hand-back seen twice once, telling what it recorded as context" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                _ <- hook world "spawn" (spawnedSlice "s1")
                _ <- hook world "bind" (spawnResult "implementer")
                before' <- logged world
                run <- runOf world

                first <- hook world "handback" (handedBack "implementer")
                once <- logged world
                again <- hook world "handback" (handedBack "implementer")
                twice <- logged world

                first.code `shouldBe` 0
                contextOf first
                    `shouldBe` Just
                        ( "run "
                            <> run
                            <> ": state: recorded 26 slice_handed_back -> implementers\nstate: recorded 27 span_ended -> implementers\n"
                        )
                first.out `shouldSatisfy` not . any (Text.isInfixOf "updatedInput")
                length once `shouldSatisfy` (> length before')
                (again.out, length twice) `shouldBe` ([], length once)

            it
                "logs a refused hand-back seen twice once, with its agent and span, shows it, and tells the worker why"
                $ \world -> do
                    _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                    _ <- hook world "spawn" (spawnedSlice "s1")
                    _ <- hook world "bind" (spawnResult "implementer")
                    let report = "READY done\nTouches: kernel src, tests\n"

                    first <- hook world "handback" (handedBackBy "implementer" "a1" report)
                    _ <- hook world "handback" (handedBackBy "implementer" "a1" report)
                    envelopes <- logged world
                    shown <- succeeded =<< state world ["show"]
                    let started =
                            take 1 (reverse [SpanId e.seq | e <- envelopes, SpanStarted _ <- [e.event]])

                    Text.unlines first.out
                        `shouldSatisfy` Text.isInfixOf "Touches: names kernel src"
                    [seen | Observed seen@HandbackRefused {} <- map (.event) envelopes]
                        `shouldBe` [ HandbackRefused
                                        (AgentKey (AgentId "a1"))
                                        (AgentRole "implementer")
                                        (Just span')
                                        (NoArea "kernel src")
                                        report
                                   | span' <- started
                                   ]
                    -- Each line of state show leads with its seq.
                    let refusedLines =
                            [ Text.unwords (drop 1 (Text.words shownLine))
                            | shownLine <- shown
                            , "hand-back refused" `Text.isInfixOf` shownLine
                            ]
                    refusedLines
                        `shouldBe` [ "hand-back refused (implementer, subagent a1, span "
                                        <> tshow span'.spanSeq
                                        <> "): no_area"
                                   | span' <- started
                                   ]

            it
                "denies a worker's hand-back with no token once, telling it what to fix, then lets its retry through"
                $ \world -> do
                    _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                    _ <- hook world "spawn" (spawnedSlice "s1")
                    _ <- hook world "bind" (spawnResult "implementer")
                    let report = "Done, all green.\n"
                        refusals envelopes =
                            [why | Observed (HandbackRefused _ _ _ why _) <- map (.event) envelopes]

                    first <- hook world "handback" (handedBackBy "implementer" "a1" report)
                    once <- logged world
                    same <- hook world "handback" (handedBackBy "implementer" "a1" report)
                    sameLogged <- logged world
                    other <- hook world "handback" (handedBackBy "implementer" "a1" "Done.\n")
                    otherLogged <- logged world

                    let reason = denialOf first
                    ( fmap (Text.isInfixOf "Hand back again") reason
                        , fmap (Text.isInfixOf "READY") reason
                        )
                        `shouldBe` (Just True, Just True)
                    fmap (Text.isInfixOf "state handback") reason `shouldBe` Just False
                    refusals once `shouldBe` [NoToken]
                    (same.code, denialOf same, refusals sameLogged)
                        `shouldBe` (0, Nothing, [NoToken])
                    (other.code, denialOf other, refusals otherLogged)
                        `shouldBe` (0, Nothing, [NoToken, NoToken])

            it
                "tells the lead how to settle a stashed hand-back with no token, replayed once the worker is gone"
                $ \world -> do
                    _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                    _ <- hook world "spawn" (spawnedSlice "s1")
                    _ <-
                        succeeded
                            =<< hook world "handback" (handedBackBy "implementer" "a1" "Done, all green.\n")

                    bound <- hook world "bind" (spawnResult "implementer")

                    ( fmap (Text.isInfixOf "state handback") (contextOf bound)
                        , fmap (Text.isInfixOf "Hand back again") (contextOf bound)
                        )
                        `shouldBe` (Just True, Just False)

            it
                "denies a foreground worker's hand-back with no token to the worker, as its start bound it by its prompt"
                $ \world -> do
                    _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                    _ <- hook world "spawn" (spawnedSlice "s1")
                    let prompted = withPrompt (slicePrompt "s1")
                    _ <- succeeded =<< hook world "begin" (prompted (agentStarted "implementer"))

                    back <-
                        hook
                            world
                            "handback"
                            (prompted (handedBackBy "implementer" "a1" "Done, all green.\n"))

                    fmap (Text.isInfixOf "Hand back again") (denialOf back) `shouldBe` Just True

            -- Every choice of which events come twice, as each world costs a run driven to its slice.
            it
                "logs a worker's hook events, any of them delivered twice, as it logs each once"
                $ \once -> do
                    let prompted = withPrompt (slicePrompt "s1")
                        events =
                            [ ("begin", prompted (agentStarted "implementer"))
                            , ("handback", prompted (handedBack "implementer"))
                            , ("bind", spawnResult "implementer")
                            ]
                        deliveredIn world times = do
                            _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                            _ <- hook world "spawn" (spawnedSlice "s1")
                            for_ (zip events times) $ \((name, event), again) ->
                                replicateM_ (if again then 2 else 1) (hook world name event)
                            loggedEvents world
                    single <- deliveredIn once (map (const False) events)
                    repeated <-
                        for
                            [times | times <- replicateM (length events) [False, True], or times]
                            (\times -> newWorld >>= (`deliveredIn` times))
                    repeated `shouldBe` map (const single) repeated

            it "lets a worker's hand-back refused for another reason through" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                _ <- hook world "spawn" (spawnedSlice "s1")
                _ <- hook world "bind" (spawnResult "implementer")

                said <-
                    hook
                        world
                        "handback"
                        (handedBackBy "implementer" "a1" "READY done\nBrief: banana\n")
                envelopes <- logged world

                (said.code, denialOf said) `shouldBe` (0, Nothing)
                [why | Observed (HandbackRefused _ _ _ (Why why) _) <- map (.event) envelopes]
                    `shouldBe` ["Brief: banana is no brief version: v<n>, as its brief names it"]

            it
                "takes a ci-fixer's and a fixer's hand-back in a 10x run, whose flow runs neither, and ends each span with it"
                $ \world -> do
                    _ <- tenXAtFanOutOf world [plainTask "t1" []]
                    -- Each with the agents still running as it stops.
                    let workers = [("ci-fixer", "f1", ["f2"]), ("fixer", "f2", [])]
                    for_ workers $ \(role, agent, _) -> do
                        _ <- succeeded =<< hook world "spawn" (spawnedAs role agent)
                        succeeded =<< hook world "bind" (spawnResultOf role agent)
                    before' <- logged world

                    said <- for workers $ \(role, agent, running) -> do
                        back <- hook world "handback" (handedBackBy role agent "READY fixed\n")
                        _ <- succeeded =<< hook world "stop" (agentStop role agent running)
                        pure (back.code, denialOf back)
                    events <- map (.event) . drop (length before') <$> logged world

                    said `shouldBe` [(0, Nothing), (0, Nothing)]
                    [seen | Observed seen@HandbackRefused {} <- events] `shouldBe` []
                    [ending | SpanEnded _ ending _ _ <- events]
                        `shouldBe` replicate 2 (WithHandback (Told ReadyWord) "READY fixed\n")

            it
                "takes a ci-fixer's hand-back the 10x lead pipes in, and ends its span with it"
                $ \world -> do
                    _ <- tenXAtFanOutOf world [plainTask "t1" []]
                    _ <- succeeded =<< hook world "spawn" (spawnedAs "ci-fixer" "f1")
                    _ <- succeeded =<< hook world "bind" (spawnResultOf "ci-fixer" "f1")
                    before' <- logged world

                    piped <- stateIn world "READY fixed\n" ["handback", "ci-fixer"]
                    events <- map (.event) . drop (length before') <$> logged world

                    piped.code `shouldBe` 0
                    [ending | SpanEnded _ ending _ _ <- events]
                        `shouldBe` [WithHandback (Told ReadyWord) "READY fixed\n"]

            let gapped = "READY fixed\nGap: harness tool papercut the CI log is cut\n" :: Text
            for_
                [
                    ( "its hook"
                    , \world -> hook world "handback" (handedBackBy "ci-fixer" "f1" gapped)
                    )
                ,
                    ( "the lead's pipe"
                    , \world -> stateIn world (encodeUtf8 gapped) ["handback", "ci-fixer"]
                    )
                ]
                $ \(route, handBack) ->
                    it ("logs the gap a 10x run's ci-fixer hands back by " <> route) $ \world -> do
                        _ <- tenXAtFanOutOf world [plainTask "t1" []]
                        _ <- succeeded =<< hook world "spawn" (spawnedAs "ci-fixer" "f1")
                        _ <- succeeded =<< hook world "bind" (spawnResultOf "ci-fixer" "f1")
                        before' <- logged world

                        _ <- succeeded =<< handBack world
                        events <- map (.event) . drop (length before') <$> logged world

                        [(gap.reporter, gapTextText gap.text) | Gapped gap <- events]
                            `shouldBe` [(AgentRole "ci-fixer", "the CI log is cut")]

            it "refuses a fixer's hand-back in an engineer run at a step no fixer runs" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                _ <- hook world "spawn" (spawnedAs "fixer" "f1")
                _ <- hook world "bind" (spawnResultOf "fixer" "f1")

                _ <- hook world "handback" (handedBackBy "fixer" "f1" "READY fixed\n")
                envelopes <- logged world

                [why | Observed (HandbackRefused _ _ _ (Why why) _) <- map (.event) envelopes]
                    `shouldBe` ["implement_slice is run by implementer, not fixer"]

            it
                "records a simplify-plan's hand-back at the step it runs, the plan simplification"
                $ \world -> do
                    _ <- drive world (Record ["fuel.set", "balanced"] : throughDerisk <> [Planned])
                    _ <- hook world "bind" (spawnResult "simplify-plan")

                    said <- hook world "handback" (handedBack "simplify-plan")

                    said.code `shouldBe` 0
                    contextOf said
                        `shouldSatisfy` maybe False ("simplify_plan.done -> generalize_plan" `Text.isInfixOf`)

            it "leaves a child run's hand-back in the lead's worktree be" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                before' <- logged world

                said <- hook world "handback" (handedBack "engineer")

                after <- logged world
                (said.code, said.out, length after) `shouldBe` (0, [], length before')

            describe "the engineer's child review run" $ do
                it
                    "ends its lead's span at the lead's own hand-back, once the child handed back, and stays at pick"
                    $ \world -> do
                        engineer <- reviewSpawned world
                        _ <-
                            childReview
                                world
                                engineer
                                ["R1,R2"]
                                0
                                ["--verdict", "R1=met", "--verdict", "R2=met"]
                        before' <- loggedEvents world

                        said <-
                            hook world "handback" (handedBackBy "review-lead" "a1" "READY\nReviewed.\n")

                        after <- loggedEvents world
                        shown <- succeeded =<< state world ["show"]
                        said.code `shouldBe` 0
                        contextOf said
                            `shouldSatisfy` maybe True (not . Text.isInfixOf "state handback:")
                        drop (length before') after `shouldBe` ["span_ended"]
                        shown `shouldContain` ["step: pick"]

                it "waits at the review's await on the child run alone, not its lead's span too" $ \world -> do
                    engineer <- reviewSpawned world
                    _ <-
                        childJudged
                            world
                            engineer
                            ["R1,R2"]
                            0
                            ["--verdict", "R1=met", "--verdict", "R2=met"]
                    atWorktree world "/work"

                    advice <- succeeded =<< state world ["next"]

                    advice `shouldSatisfy` any ("until the 1 open hand back" `Text.isInfixOf`)

                it
                    "settles the review's await at its lead's hand-back, for a child whose own never came"
                    $ \world -> do
                        engineer <- reviewSpawned world
                        _ <-
                            childJudged
                                world
                                engineer
                                ["R1,R2"]
                                0
                                ["--verdict", "R1=met", "--verdict", "R2=met"]
                        atWorktree world "/work"

                        said <-
                            hook world "handback" (handedBackBy "review-lead" "a1" "READY\nReviewed.\n")

                        events <- loggedEvents world
                        shown <- succeeded =<< state world ["show"]
                        said.code `shouldBe` 0
                        drop (length events - 3) events
                            `shouldBe` ["spawned", "handed_back", "span_ended"]
                        shown `shouldContain` ["step: pick"]

                it
                    "leaves its lead's span open at the child's hand-back, and moves on, when the lead's own hooks never fire"
                    $ \world -> do
                        engineer <- reviewSpawned world
                        before' <- logged world
                        _ <-
                            childReview
                                world
                                engineer
                                ["R1,R2"]
                                0
                                ["--verdict", "R1=met", "--verdict", "R2=met"]

                        events <- logged world
                        shown <- succeeded =<< state world ["show"]
                        [() | SpanEnded {} <- map (.event) (drop (length before') events)]
                            `shouldBe` []
                        shown `shouldContain` ["step: pick"]

                it
                    "ends its lead's span with the lead's model at its own stop hook, after the child handed back"
                    $ \world -> do
                        engineer <- reviewSpawned world
                        _ <-
                            childReview
                                world
                                engineer
                                ["R1,R2"]
                                0
                                ["--verdict", "R1=met", "--verdict", "R2=met"]

                        _ <-
                            succeeded
                                =<< hook
                                    world
                                    "stop"
                                    (agentStopAnsweredBy "review-lead" "a1" "claude-opus-4-5" [])

                        events <- logged world
                        [response.responseModel | SpanEnded _ _ response _ <- map (.event) events]
                            `shouldBe` [Just (ModelId "claude-opus-4-5")]

                it
                    "ends the await, and no lead's span, with a child's hand-back while two leads of its role are at work"
                    $ \world -> do
                        engineer <- reviewSpawned world
                        _ <- succeeded =<< hook world "spawn" (spawnedAs "review-lead" "a2")
                        _ <- succeeded =<< hook world "bind" (spawnResultOf "review-lead" "a2")
                        before' <- logged world
                        _ <-
                            childReview
                                world
                                engineer
                                ["R1,R2"]
                                0
                                ["--verdict", "R1=met", "--verdict", "R2=met"]

                        events <- logged world
                        shown <- succeeded =<< state world ["show"]
                        [() | SpanEnded {} <- map (.event) (drop (length before') events)]
                            `shouldBe` []
                        shown `shouldContain` ["step: pick"]

                it "hands a finished run back READY past a review-lead span left open" $ \world -> do
                    _ <- startedIn world ["--child"]
                    _ <- driveOn world (Record ["fuel.set", "balanced"] : toImplement)
                    for_ ["a1", "a2"] $ \lead -> do
                        _ <- succeeded =<< hook world "spawn" (spawnedAs "review-lead" lead)
                        succeeded =<< hook world "bind" (spawnResultOf "review-lead" lead)
                    _ <-
                        driveOn
                            world
                            [ ChildReview [] 0 []
                            , Record ["pick.final"]
                            , Handback "pr-describer" ready
                            , Handback "pr-visualizer" ready
                            , Handback "pr-simplifier" simplified
                            , Record ["await_ci.green"]
                            , Record ["ready.done", prUrl]
                            , Record ["gaps.done"]
                            ]

                    done <- succeeded =<< state world ["next"]
                    take 1 done `shouldBe` ["HANDBACK READY " <> prUrl]

                it "keeps the review-leads' span ends after the run finished" $ \world -> do
                    _ <- startedIn world ["--child"]
                    _ <- driveOn world (Record ["fuel.set", "balanced"] : toImplement)
                    for_ ["a1", "a2"] $ \lead -> do
                        _ <- succeeded =<< hook world "spawn" (spawnedAs "review-lead" lead)
                        succeeded =<< hook world "bind" (spawnResultOf "review-lead" lead)
                    _ <-
                        driveOn
                            world
                            [ ChildReview [] 0 []
                            , Record ["pick.final"]
                            , Handback "pr-describer" ready
                            , Handback "pr-visualizer" ready
                            , Handback "pr-simplifier" simplified
                            , Record ["await_ci.green"]
                            , Record ["ready.done", prUrl]
                            , Record ["gaps.done"]
                            ]
                    finished <- logged world

                    stopped <-
                        hook
                            world
                            "stop"
                            (agentStopAnsweredBy "review-lead" "a2" "claude-opus-4-5" [])

                    events <- drop (length finished) <$> logged world
                    -- a2's own end keeps its model; a1, no longer running, ends with none.
                    ( stopped.code
                        , [response.responseModel | SpanEnded _ _ response _ <- map (.event) events]
                        )
                        `shouldBe` (0, [Just (ModelId "claude-opus-4-5"), Nothing])

                it
                    "ends no other lead's span by the fallback for a child that handed back already"
                    $ \world -> do
                        engineer <- reviewSpawned world
                        child <-
                            childReview
                                world
                                engineer
                                ["R1,R2"]
                                0
                                ["--verdict", "R1=met", "--verdict", "R2=met"]
                        _ <- succeeded =<< hook world "spawn" (spawnedAs "review-lead" "a2")
                        _ <- succeeded =<< hook world "bind" (spawnResultOf "review-lead" "a2")
                        before' <- logged world

                        _ <-
                            succeeded
                                =<< stateIn
                                    world
                                    "READY\nReviewed.\n"
                                    ["handback", "review-lead", "--child", child]

                        after <- logged world
                        length after `shouldBe` length before'

                it
                    "logs no gap again by the fallback for a child that handed back already"
                    $ \world -> do
                        engineer <- reviewSpawned world
                        child <-
                            childReview
                                world
                                engineer
                                ["R1,R2"]
                                0
                                ["--verdict", "R1=met", "--verdict", "R2=met"]
                        before' <- logged world

                        _ <-
                            succeeded
                                =<< stateIn
                                    world
                                    "READY\nReviewed.\nGap: harness tool papercut the review tool is slow\n"
                                    ["handback", "review-lead", "--child", child]

                        after <- logged world
                        length after `shouldBe` length before'

                it
                    "takes the lead's fallback for a child that handed back already as done"
                    $ \world -> do
                        engineer <- reviewSpawned world
                        child <-
                            childReview
                                world
                                engineer
                                ["R1,R2"]
                                0
                                ["--verdict", "R1=met", "--verdict", "R2=met"]
                        before' <- logged world

                        settled <-
                            stateIn
                                world
                                "READY\nReviewed.\n"
                                ["handback", "review-lead", "--child", child]

                        after <- logged world
                        (settled.code, take 1 settled.out)
                            `shouldBe` (0, ["child " <> child <> " handed back already: nothing written"])
                        length after `shouldBe` length before'

                it
                    "settles the child by the lead's fallback, its span left open, for a child whose own never came"
                    $ \world -> do
                        engineer <- reviewSpawned world
                        child <-
                            childJudged
                                world
                                engineer
                                ["R1,R2"]
                                0
                                ["--verdict", "R1=met", "--verdict", "R2=met"]
                        atWorktree world "/work"

                        _ <-
                            succeeded
                                =<< stateIn
                                    world
                                    "READY\nReviewed.\n"
                                    ["handback", "review-lead", "--child", child]

                        events <- loggedEvents world
                        shown <- succeeded =<< state world ["show"]
                        drop (length events - 2) events
                            `shouldBe` ["spawned", "handed_back"]
                        shown `shouldContain` ["step: pick"]

            describe "two engineer leads of a 10x, spawned by the hook" $ do
                it
                    "ends the await once both children handed back, never while one runs, when neither lead's hooks fire"
                    $ \world -> do
                        tenX <- twoLeadsSpawned world
                        first' <- childOf world tenX "t1"
                        second' <- childOf world tenX "t2"

                        handedUp world first' "1"
                        between <- succeeded =<< state world ["show"]
                        handedUp world second' "2"
                        after <- succeeded =<< state world ["show"]

                        between `shouldContain` ["step: engineers"]
                        after `shouldContain` ["step: merge"]

                it "holds the await while a spawned lead's child is yet to start" $ \world -> do
                    tenX <- twoLeadsSpawned world
                    first' <- childOf world tenX "t1"
                    handedUp world first' "1"

                    gap <- succeeded =<< state world ["show"]
                    second' <- childOf world tenX "t2"
                    handedUp world second' "2"
                    after <- succeeded =<< state world ["show"]

                    gap `shouldContain` ["step: engineers"]
                    after `shouldContain` ["step: merge"]

                it "ends the await when one lead's stop hook fired and the other's missed" $ \world -> do
                    tenX <- twoLeadsSpawned world
                    first' <- childOf world tenX "t1"
                    second' <- childOf world tenX "t2"
                    handedUp world first' "1"

                    _ <- succeeded =<< hook world "stop" (agentStop "engineer" "e1" [])
                    between <- succeeded =<< state world ["show"]
                    handedUp world second' "2"
                    after <- succeeded =<< state world ["show"]

                    between `shouldContain` ["step: engineers"]
                    after `shouldContain` ["step: merge"]

                it
                    "writes nothing for a repeated fallback while the other lead's child runs, then ends the await"
                    $ \world -> do
                        tenX <- twoLeadsSpawned world
                        first' <- childOf world tenX "t1"
                        second' <- childOf world tenX "t2"
                        handedUp world first' "1"
                        before' <- logged world

                        handedUp world first' "1"
                        again <- logged world
                        between <- succeeded =<< state world ["show"]
                        handedUp world second' "2"
                        after <- succeeded =<< state world ["show"]

                        length again `shouldBe` length before'
                        between `shouldContain` ["step: engineers"]
                        after `shouldContain` ["step: merge"]

            it "is silent once the drafted PR is merged or closed" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                _ <- hook world "bind" (spawnResult "implementer")
                before' <- logged world

                for_ [IsMerged, IsClosed] $ \over -> do
                    modifyIORef' world (\w -> w {pr = draftPr over})
                    resumed <- succeeded =<< hook world "resume" sessionStart
                    handed <- succeeded =<< hook world "handback" (handedBack "implementer")
                    (resumed, handed) `shouldBe` ([], [])

                after <- logged world
                length after `shouldBe` length before'

        describe "begin" $ do
            let twoSlices =
                    Record ["fuel.set", "balanced"]
                        : toSliceStep
                            <> [ Slicing ["add", "s1", "Build", "one"]
                               , Slicing ["add", "s2", "Build", "two"]
                               , Record ["slice.done"]
                               ]
                sliceBrief world slice =
                    Text.unlines
                        <$> (succeeded =<< state world ["brief", "implementer", "--slice", slice])
                started world agent = hook world "begin" (agentStartedAs "implementer" agent)
                startedBy world agent prompt =
                    hook world "begin" (withPrompt prompt (agentStartedAs "implementer" agent))

            it "tells a reviewer started with no run in its worktree nothing" $ \world -> do
                said <- hook world "begin" (agentStarted "reviewer")

                (said.code, contextOf said) `shouldBe` (0, Nothing)

            it "names the worktree the lead cut for a slice in its brief" $ \world -> do
                _ <- drive world (twoSlices <> [Slicing ["worktree", "s1", "/w/s1"]])

                briefs <- traverse (sliceBrief world) ["s1", "s2"]

                map (elem "Worktree: /w/s1" . Text.lines) briefs `shouldBe` [True, False]

            it "gives each of two implementers spawned one at a time its own slice's brief" $ \world -> do
                _ <- drive world twoSlices
                _ <- hook world "spawn" (spawnedSliceBy "s1" "i1")
                first <- started world "i1"
                _ <- hook world "spawn" (spawnedSliceBy "s2" "i2")
                second <- started world "i2"

                briefs <- traverse (sliceBrief world) ["s1", "s2"]
                [contextOf first, contextOf second] `shouldBe` map Just briefs

            it
                "gives each of two implementers started while both slices' spans are open its own slice's brief, by its prompt"
                $ \world -> do
                    _ <- drive world twoSlices
                    _ <- hook world "spawn" (spawnedSliceBy "s1" "i1")
                    _ <- hook world "spawn" (spawnedSliceBy "s2" "i2")

                    second <- startedBy world "i2" (slicePrompt "s2")
                    first <- startedBy world "i1" (slicePrompt "s1")

                    briefs <- traverse (sliceBrief world) ["s1", "s2"]
                    [contextOf first, contextOf second] `shouldBe` map Just briefs

            it
                "tells an implementer started with no prompt while two slices' spans are open nothing, binding none"
                $ \world -> do
                    _ <- drive world twoSlices
                    _ <- hook world "spawn" (spawnedSliceBy "s1" "i1")
                    _ <- hook world "spawn" (spawnedSliceBy "s2" "i2")

                    said <- started world "i1"

                    bound <- spanBinds world
                    (said.code, contextOf said, bound) `shouldBe` (0, Nothing, [])

            it
                "binds an implementer whose start named no prompt at its next hook naming one, so its hand-back ends its own span"
                $ \world -> do
                    _ <- drive world twoSlices
                    _ <- hook world "spawn" (spawnedSliceBy "s1" "i1")
                    _ <- hook world "spawn" (spawnedSliceBy "s2" "i2")
                    _ <- started world "i2"

                    back <-
                        hook
                            world
                            "handback"
                            (withPrompt (slicePrompt "s2") (handedBackBy "implementer" "i2" "READY\nDone.\n"))

                    spans <- spanStarts world
                    bound <- spanBinds world
                    (bound, fmap (Text.isInfixOf "span_ended") (contextOf back))
                        `shouldBe` ([(span', AgentId "i2") | span' <- drop 1 spans], Just True)

            it
                "binds an implementer to the newest of two spans its prompt briefed, as a failed spawn leaves the older open"
                $ \world -> do
                    _ <- drive world twoSlices
                    _ <- hook world "spawn" (spawnedSliceBy "s1" "i1")
                    _ <- hook world "spawn" (spawnedSliceBy "s1" "i2")

                    _ <- startedBy world "i2" (slicePrompt "s1")

                    spans <- spanStarts world
                    bound <- spanBinds world
                    bound `shouldBe` [(span', AgentId "i2") | span' <- drop 1 spans]

            it
                "keeps a resumed implementer's own slice while another span of its role is open"
                $ \world -> do
                    _ <- drive world twoSlices
                    _ <- hook world "spawn" (spawnedSliceBy "s1" "i1")
                    _ <- started world "i1"
                    _ <- hook world "spawn" (spawnedSliceBy "s2" "i2")

                    resumed <- started world "i1"

                    brief <- sliceBrief world "s1"
                    contextOf resumed `shouldBe` Just brief

            it
                "keeps two implementers spawned at once with one prompt on the spans their starts bound, as their spawns' calls end"
                $ \world -> do
                    _ <- drive world twoSlices
                    _ <- hook world "spawn" (spawnedSliceBy "s1" "i1")
                    _ <- hook world "spawn" (spawnedSliceBy "s1" "i2")
                    -- Each start takes the newest span its prompt briefed that no other agent holds.
                    _ <- startedBy world "i1" (slicePrompt "s1")
                    _ <- startedBy world "i2" (slicePrompt "s1")
                    atStart <- spanBinds world

                    _ <- hook world "bind" (spawnResultOf "implementer" "i1")
                    _ <- hook world "bind" (spawnResultOf "implementer" "i2")

                    spans <- spanStarts world
                    bound <- spanBinds world
                    (atStart, bound)
                        `shouldBe` ( [(span', AgentId agent) | (span', agent) <- zip (reverse spans) ["i1", "i2"]]
                                   , atStart
                                   )

            it
                "binds no worker by its spawn's call to the span another worker's start took, as its call ends before it starts"
                $ \world -> do
                    _ <- drive world twoSlices
                    _ <- hook world "spawn" (spawnedSliceBy "s1" "i1")
                    _ <- hook world "spawn" (spawnedSliceBy "s1" "i2")
                    -- i1's start takes the newest span, the one i2's call started.
                    _ <- startedBy world "i1" (slicePrompt "s1")
                    _ <- hook world "bind" (spawnResultOf "implementer" "i2")
                    _ <- startedBy world "i2" (slicePrompt "s1")

                    spans <- spanStarts world
                    spanBinds world
                        `shouldReturn` [(span', AgentId agent) | (span', agent) <- zip (reverse spans) ["i1", "i2"]]

            it "logs a worker's bind once when its start and its spawn's call both link it" $ \world -> do
                _ <- drive world twoSlices
                _ <- hook world "spawn" (spawnedSliceBy "s1" "i1")
                _ <- started world "i1"
                _ <- hook world "bind" (spawnResultOf "implementer" "i1")

                filter (== "span_bound") <$> loggedEvents world `shouldReturn` ["span_bound"]

            it
                "continues an implementer's ended span when it starts again, so its stop ends the continuation"
                $ \world -> do
                    _ <- drive world twoSlices
                    _ <- hook world "spawn" (spawnedSliceBy "s1" "i1")
                    _ <- started world "i1"
                    _ <-
                        succeeded
                            =<< hook world "handback" (handedBackBy "implementer" "i1" "READY\nDone.\n")

                    _ <- started world "i1"
                    _ <- succeeded =<< hook world "stop" (agentStop "implementer" "i1" [])

                    spans <- spanStarts world
                    origins <- spanOrigins world
                    bound <- spanBinds world
                    ends <- spanEnds world
                    origins `shouldBe` Fresh : map Continues (take 1 spans)
                    bound `shouldBe` [(span', AgentId "i1") | span' <- spans]
                    ends `shouldBe` spans

            -- An older kernel reads the continues key away, but refuses the span_bound right after it (ADR 0023).
            it "logs a continuation's span_bound right after its span_started" $ \world -> do
                _ <- drive world twoSlices
                _ <- hook world "spawn" (spawnedSliceBy "s1" "i1")
                _ <- started world "i1"
                _ <-
                    succeeded
                        =<< hook world "handback" (handedBackBy "implementer" "i1" "READY\nDone.\n")

                _ <- started world "i1"

                envelopes <- logged world
                let continuations =
                        [ continued.seq
                        | continued@Envelope {event = SpanStarted SpanStart {origin = Continues _}} <-
                            envelopes
                        ]
                    followers =
                        [ next.event
                        | (continued, next) <- zip envelopes (drop 1 envelopes)
                        , continued.seq `elem` continuations
                        ]
                (length continuations, followers)
                    `shouldBe` (1, [SpanBound (SpanId seq') (AgentId "i1") | seq' <- continuations])

            it "starts a continuation at the commit its worktree is at as it starts again" $ \world -> do
                _ <- drive world twoSlices
                _ <- hook world "spawn" (spawnedSliceBy "s1" "i1")
                _ <- started world "i1"
                _ <-
                    succeeded
                        =<< hook world "handback" (handedBackBy "implementer" "i1" "READY\nDone.\n")
                spawnedAt <- (.commits) <$> readIORef world
                modifyIORef' world (\w -> w {commits = w.commits + 1})

                _ <- started world "i1"

                envelopes <- logged world
                [revision start.checkout | Envelope {event = SpanStarted start} <- envelopes]
                    `shouldBe` map (Just . headOf) [spawnedAt, spawnedAt + 1]

            it
                "logs nothing more for an implementer's start replayed after it continued its span"
                $ \world -> do
                    _ <- drive world twoSlices
                    _ <- hook world "spawn" (spawnedSliceBy "s1" "i1")
                    _ <- started world "i1"
                    _ <-
                        succeeded
                            =<< hook world "handback" (handedBackBy "implementer" "i1" "READY\nDone.\n")
                    _ <- started world "i1"
                    before' <- logged world

                    _ <- started world "i1"

                    logged world `shouldReturn` before'

            it
                "continues a spawned lead's span its hand-back ended, in its spawner's run, when it starts again"
                $ \world -> do
                    tenX <- twoLeadsSpawned world
                    child <- childOf world tenX "t1"
                    handedUp world child "1"
                    _ <-
                        succeeded
                            =<< hook
                                world
                                "handback"
                                (handedBackBy "engineer" "e1" ("READY https://pr/1\nRun: " <> child <> "\n"))
                    before' <- spanBinds world

                    _ <- hook world "begin" (agentStartedAs "engineer" "e1")

                    spans <- spanStarts world
                    origins <- spanOrigins world
                    bound <- spanBinds world
                    let newest = length spans - 1
                    (drop newest origins, drop (length before') bound)
                        `shouldBe` ( [Continues span' | (span', AgentId "e1") <- before']
                                   , [(span', AgentId "e1") | span' <- drop newest spans]
                                   )

        describe "spawn" $ do
            it "records no spawn of a lead its run binds none of, as the route denies it" $ \world -> do
                _ <- drive world atResearch
                before' <- loggedEvents world
                _ <- succeeded =<< hook world "begin" (typedSkill "engineer" Nothing)

                routed <- hook world "route" (spawned "researcher")
                said <- hook world "spawn" (spawned "researcher")

                after <- loggedEvents world
                (isJust (denialOf routed), said.code, after) `shouldBe` (True, 0, before')

            it
                "names the record by hand on a log of another version, as it records nothing there"
                $ \world -> do
                    _ <- startedRun world
                    editLog
                        world
                        newerStart

                    said <- hook world "spawn" (spawned "researcher")

                    said.code `shouldBe` 0
                    contextOf said
                        `shouldSatisfy` maybe False ("state handback <role>" `Text.isInfixOf`)

            it "warns the lead spawning a role off the advice" $ \world -> do
                _ <-
                    drive world ([Record ["fuel.set", "balanced"]] <> throughDerisk <> [Planned])

                said <- hook world "spawn" (spawned "implementer")

                said.code `shouldBe` 0
                contextOf said
                    `shouldSatisfy` maybe
                        False
                        ("state: the advice is SPAWN simplify-plan, not implementer" `Text.isInfixOf`)

            it
                "tells a lead spawning the advised role only what it recorded, not the advice again"
                $ \world -> do
                    _ <-
                        drive world ([Record ["fuel.set", "balanced"]] <> throughDerisk <> [Planned])

                    said <- hook world "spawn" (spawned "simplify-plan")

                    run <- runOf world
                    contextOf said
                        `shouldBe` Just ("run " <> run <> ": recorded 11 span_started -> simplify_plan\n")

            it
                "records a researcher's spawn at its research state, and its hand-back and return, which moves the waiting gather on to its notes"
                $ \world -> do
                    _ <- drive world atResearch

                    spawn <- hook world "spawn" (spawned "researcher")
                    _ <- hook world "bind" (spawnResult "researcher")
                    enough <- state world ["record", "gather.enough"]
                    back <- hook world "handback" (handedBack "researcher")

                    (contextOf spawn, enough.code, contextOf back)
                        `shouldSatisfy` \case
                            (Just opened, 0, Just closed) ->
                                "recorded event 4 gather/research.spawned -> gather" `Text.isInfixOf` opened
                                    && "recorded event 8 gather/research.handed_back -> gather/researchers"
                                        `Text.isInfixOf` closed
                                    && "recorded 9 span_ended -> gather/notes" `Text.isInfixOf` closed
                            _ -> False

            it
                "records a researcher family member's spawn and hand-back as a researcher's, under its own role at the step it was spawned at, and the gather moves on to its notes"
                $ \world -> do
                    joinFamily world "spike" "researcher"
                    _ <- drive world atResearch

                    spawn <- hook world "spawn" (spawned "spike")
                    _ <- hook world "bind" (spawnResult "spike")
                    enough <- state world ["record", "gather.enough"]
                    back <- hook world "handback" (handedBack "spike")
                    spans <-
                        logged world <&> \envelopes ->
                            [ (start.role, start.family, start.step)
                            | Envelope {event = SpanStarted start} <- envelopes
                            ]

                    (contextOf spawn, enough.code, contextOf back)
                        `shouldSatisfy` \case
                            (Just opened, 0, Just closed) ->
                                "recorded event 4 gather/research.spawned -> gather" `Text.isInfixOf` opened
                                    && "recorded event 8 gather/research.handed_back -> gather/researchers"
                                        `Text.isInfixOf` closed
                                    && "recorded 9 span_ended -> gather/notes" `Text.isInfixOf` closed
                            _ -> False
                    spans
                        `shouldBe` [ (AgentRole "spike", AgentRole "researcher", Just (StateName "gather/research"))
                                   ]

            it
                "gives a researcher whose spawn led back to the gather's pick the research section of its brief alone"
                $ \world -> do
                    _ <- drive world atResearch
                    _ <- hook world "spawn" (spawned "researcher")
                    section <-
                        succeeded =<< state world ["brief", "researcher", "--section", "research"]

                    said <- hook world "begin" (agentStarted "researcher")

                    contextOf said `shouldBe` Just (Text.unlines section)

            it
                "records the pick into research and the spawn of a researcher spawned at the gather, and tells the researchers left, not the advice"
                $ \world -> do
                    _ <- drive world atResearch
                    first <- hook world "spawn" (spawned "researcher")

                    said <- hook world "spawn" (spawned "researcher")

                    run <- runOf world
                    (contextOf first, contextOf said)
                        `shouldBe` ( Just
                                        ( Text.unlines
                                            [ "run " <> run <> ": recorded event 4 gather/research.spawned -> gather"
                                            , "  researchers: 9 of 10 left"
                                            , "  next: spawn more, the hook records gather.research before each; or end your turn until they hand back"
                                            ]
                                        )
                                   , Just
                                        ( Text.unlines
                                            [ "run " <> run <> ": recorded event 7 gather/research.spawned -> gather"
                                            , "  researchers: 8 of 10 left"
                                            , "  next: spawn more, the hook records gather.research before each; or end your turn until they hand back"
                                            , "state: recorded 6 gather.research -> gather/research"
                                            ]
                                        )
                                   )

            it
                "tells a 10x lead spawning an engineer at its fan-out only what it recorded, not the advice"
                $ \world -> do
                    tenX <- tenXAtFanOutOf world [plainTask "t1" [], plainTask "t2" []]

                    said <- hook world "spawn" (spawnedAs "engineer" "e1")

                    contextOf said
                        `shouldBe` Just ("run " <> tenX <> ": recorded 7 span_started -> engineers\n")

            it "records_each_of_k_researchers_spawned_at_the_gather" $ \_ -> hedgehog $ do
                k <- forAll (Gen.int (Range.linear 1 4))
                spawns <- evalIO $ do
                    world <- newWorld
                    _ <- drive world atResearch
                    for_ [1 .. k] (const (hook world "spawn" (spawned "researcher")))
                    length . filter isSpawn . map (.event) <$> logged world
                spawns === k

            it "tells a spawn that spends the researchers' budget only to wait" $ \world -> do
                _ <- drive world [Record ["fuel.set", "low"], Record ["gather.research"]]

                said <- hook world "spawn" (spawned "researcher")

                run <- runOf world
                contextOf said
                    `shouldBe` Just
                        ( Text.unlines
                            [ "run " <> run <> ": recorded event 4 gather/research.spawned -> gather"
                            , "  researchers: none of 1 left"
                            , "  next: end your turn until they hand back"
                            ]
                        )

            it "records the span of a researcher spawned past the researchers' budget" $ \world -> do
                _ <- drive world [Record ["fuel.set", "low"], Record ["gather.research"]]
                _ <- hook world "spawn" (spawnedAs "researcher" "a1")

                _ <- hook world "spawn" (spawnedAs "researcher" "a2")

                length . filter (== "span_started") <$> loggedEvents world `shouldReturn` 2

            it "tells a researcher's hand-back with another still running to wait for it" $ \world -> do
                _ <- drive world atResearch
                _ <- hook world "spawn" (spawnedAs "researcher" "a0")
                _ <- hook world "bind" (spawnResultOf "researcher" "a0")
                _ <- state world ["record", "gather.research"]
                _ <- hook world "spawn" (spawned "researcher")
                _ <- hook world "bind" (spawnResult "researcher")

                said <- hook world "handback" (handedBack "researcher")

                run <- runOf world
                contextOf said
                    `shouldBe` Just
                        ( Text.unlines
                            [ "run " <> run <> ": recorded event 11 gather/research.handed_back -> gather"
                            , "  researchers: 1 running, 8 of 10 left"
                            , "  next: end your turn until it hands back"
                            , "state: recorded 12 span_ended -> gather"
                            ]
                        )

            it "tells the last researcher's hand-back to ask state next" $ \world -> do
                _ <- drive world atResearch
                _ <- hook world "spawn" (spawned "researcher")
                _ <- hook world "bind" (spawnResult "researcher")

                said <- hook world "handback" (handedBack "researcher")

                run <- runOf world
                contextOf said
                    `shouldBe` Just
                        ( Text.unlines
                            [ "run " <> run <> ": recorded event 7 gather/research.handed_back -> gather"
                            , "  researchers: none running, 9 of 10 left"
                            , "  next: state next"
                            , "state: recorded 8 span_ended -> gather"
                            ]
                        )

            it "opens no child for a spawn past the researchers' cap, and tells the refusal" $ \world -> do
                _ <- drive world [Record ["fuel.set", "low"], Record ["gather.research"]]
                _ <- hook world "spawn" (spawned "researcher")
                picked <- state world ["record", "gather.research"]

                said <- hook world "spawn" (spawned "researcher")

                (picked.code, said.code) `shouldBe` (2, 0)
                contextOf said
                    `shouldSatisfy` maybe False ("Researchers allows 1" `Text.isInfixOf`)
                loggedEvents world
                    `shouldReturn` [ "started"
                                   , "fuel.set"
                                   , "gather.research"
                                   , "gather/research.spawned"
                                   , "span_started"
                                   , "refused"
                                   ]

            it "records only its span on a spawn of a role whose step opens no child" $ \world -> do
                _ <- drive world [Record ["fuel.set", "balanced"]]

                _ <- hook world "spawn" (spawned "implementer")

                loggedEvents world `shouldReturn` ["started", "fuel.set", "span_started"]

            it "records a subagent's own spawn under its span, telling nothing" $ \world -> do
                _ <- drive world [Record ["fuel.set", "balanced"]]
                _ <- hook world "spawn" (spawned "implementer")
                _ <- hook world "bind" (spawnResult "implementer")
                before' <- logged world
                let byWorker = KeyMap.insert "agent" (subagentOf "implementer" "a1")

                said <- hook world "spawn" (editedEvent byWorker (spawnedAs "explorer" "a2"))

                new <- drop (length before') <$> logged world
                (said.code, said.out) `shouldBe` (0, [])
                [(started.role, started.parent) | SpanStarted started <- map (.event) new]
                    `shouldBe` [ (AgentRole "explorer", Just (SpanId e.seq))
                               | e@Envelope {event = SpanStarted _} <- before'
                               ]

            it "sends a slice's worker at the live version when its brief names none" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                _ <- succeeded =<< state world ["slice", "change", "s1", "Build more"]

                said <-
                    hook world "spawn" (spawnedWith "implementer" "a1" "Slice: s1\n\nBuild it.\n")

                shown <- succeeded =<< state world ["show"]
                (contextOf said, filter ("slice s1" `Text.isInfixOf`) shown)
                    `shouldBe` ( Just
                                    "run 00010203: recorded 25 span_started -> implementers\nrecorded 26 slice_spawned -> implementers\n"
                               , ["slice s1: running at brief v2"]
                               )

            it
                "leaves a child's hand-back at a fan-out with no child running"
                $ \world -> do
                    _ <- tenXAtFanOutOf world [plainTask "t1" []]
                    before' <- loggedEvents world
                    let unnamed = KeyMap.insert "agent" (object ["id" .= Null, "role" .= String "engineer"])

                    said <- hook world "handback" (editedEvent unnamed (handedBack "engineer"))

                    after <- loggedEvents world
                    (said.code, said.out, after) `shouldBe` (0, [], before')

            it
                "leaves a researcher's hand-back off the gather to the lead, logging only its span"
                $ \world -> do
                    _ <- drive world (Record ["fuel.set", "balanced"] : throughDerisk)
                    _ <- hook world "spawn" (spawned "researcher")
                    _ <- hook world "bind" (spawnResult "researcher")

                    said <- hook world "handback" (handedBack "researcher")

                    (said.code, said.out) `shouldBe` (0, [])
                    loggedEvents world
                        `shouldReturn` [ "started"
                                       , "fuel.set"
                                       , "gather.enough"
                                       , "gather/notes.done"
                                       , "skip_derisk.run"
                                       , "derisk.enough"
                                       , "derisk/notes.done"
                                       , "span_started"
                                       , "span_bound"
                                       , "span_ended"
                                       ]

        describe "context" $ do
            it "tells limits it cannot read, logging nothing" $ \world -> do
                _ <- startedRun world
                exported world "AGENT_CONTEXT_LIMITS" "/etc/none.json"

                said <- hook world "context" (contextAt 90 150)

                events <- loggedEvents world
                (said.code, contextOf said, events)
                    `shouldBe` ( 0
                               , Just
                                    "state hook context: AGENT_CONTEXT_LIMITS /etc/none.json: no such file\n"
                               , ["started"]
                               )

            it
                "holds a subagent no flow runs to its own role's limits, not the main session's"
                $ \world -> do
                    started <- succeeded =<< state world ["init", "--notes", "/notes"]
                    let other = subagentOf "general-purpose" "e1"
                    _ <- hook world "bind" (initRanBy other (Text.unlines started))
                    let own warn stop = object ["warn" .= (warn :: Int), "stop" .= (stop :: Int)]
                        limits =
                            object
                                [ "main" .= own 1000 2000
                                , "roles" .= object ["general-purpose" .= own 100 200]
                                , "other" .= own 1000 2000
                                ]
                    putBytes world "/etc/limits.json" (LBS.toStrict (encode limits))
                    exported world "AGENT_CONTEXT_LIMITS" "/etc/limits.json"
                    let calledBy agent =
                            calledAt agent "read" (object ["file_path" .= String "/work/a.hs"]) 90 150

                    lead <- hook world "context" (calledBy Null)
                    subagent <- hook world "context" (calledBy other)

                    (contextOf lead, take 2 . Text.lines <$> contextOf subagent)
                        `shouldBe` ( Nothing
                                   , Just
                                        [ "context 0k · draining · hard stop 0k"
                                        , "run 00010203: recorded 3 drain_started -> fuel"
                                        ]
                                   )

        describe "bind" $ do
            it
                "leaves an unbound worker's hand-back unrecorded until its spawner's hook binds it, then records it once"
                $ \world -> do
                    _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                    _ <- hook world "spawn" (spawnedSlice "s1")
                    before' <- logged world

                    early <- hook world "handback" (handedBack "implementer")
                    unbound <- logged world
                    bound <- hook world "bind" (spawnResult "implementer")
                    once <- logged world
                    again <- hook world "bind" (spawnResult "implementer")
                    twice <- logged world

                    (early.code, early.out, length unbound) `shouldBe` (0, [], length before')
                    contextOf bound
                        `shouldSatisfy` maybe
                            False
                            ( "state: recorded 26 slice_handed_back -> implementers\nstate: recorded 27 span_ended -> implementers"
                                `Text.isInfixOf`
                            )
                    (length once, length twice) `shouldBe` (length before' + 3, length once)
                    contextOf again `shouldSatisfy` maybe False (not . Text.isInfixOf "recorded")

            it
                "logs the goal typed with a lead skill as the run's instructed goal at its init's bind, once, then removes it"
                $ \world -> do
                    _ <-
                        succeeded
                            =<< hook world "begin" (typedSkill "engineer" (Just "fix  the build\nnow"))
                    stashed <- fileBytes world goalStash
                    started <- state world ["init", "--notes", "/notes"]

                    _ <- succeeded =<< hook world "bind" (leadInitRan (Text.unlines started.out))
                    _ <- succeeded =<< hook world "bind" (leadInitRan (Text.unlines started.out))

                    goals <- goalsLogged world
                    left <- fileBytes world goalStash
                    (stashed, goals, left)
                        `shouldBe` (Just "fix  the build\nnow", ["fix  the build\nnow"], Nothing)

            it "keeps the goal init was given, and removes the typed one" $ \world -> do
                _ <-
                    succeeded =<< hook world "begin" (typedSkill "engineer" (Just "typed goal"))
                started <- state world ["init", "--notes", "/notes", "--goal", "init's goal"]

                _ <- succeeded =<< hook world "bind" (leadInitRan (Text.unlines started.out))

                goals <- goalsLogged world
                left <- fileBytes world goalStash
                (goals, left) `shouldBe` (["init's goal"], Nothing)

            it "stashes no goal for a take-over, and drops one typed before it" $ \world -> do
                run <- startedRun world
                _ <-
                    succeeded =<< hook world "begin" (typedSkill "engineer" (Just "an older goal"))

                _ <-
                    succeeded
                        =<< hook world "begin" (typedSkill "engineer" (Just ("resume " <> run)))
                resumed <- state world ["init", "--resume", run]
                _ <- succeeded =<< hook world "bind" (leadInitRan (Text.unlines resumed.out))

                goals <- goalsLogged world
                left <- fileBytes world goalStash
                (goals, left) `shouldBe` ([], Nothing)

            it
                "logs the model the lead's session started with, before its run was, on its init's bind"
                $ \world -> do
                    _ <- succeeded =<< hook world "resume" (startedWith (Just leadModel))
                    started <- state world ["init", "--notes", "/notes"]

                    _ <- succeeded =<< hook world "bind" (leadInitRan (Text.unlines started.out))

                    leadModels world `shouldReturn` [Just leadModel]

            it "logs no model on the bind when the session's latest start named none" $ \world -> do
                _ <- succeeded =<< hook world "resume" (startedWith (Just leadModel))
                _ <- succeeded =<< hook world "resume" (startedWith Nothing)
                started <- state world ["init", "--notes", "/notes"]

                _ <- succeeded =<< hook world "bind" (leadInitRan (Text.unlines started.out))

                leadModels world `shouldReturn` [Nothing]

            it "binds a take-over whose output a tail cut to its last line" $ \world -> do
                run <- startedRun world
                resumed <- succeeded =<< state world ["init", "--resume", run]

                _ <-
                    succeeded
                        =<< hook
                            world
                            "bind"
                            (leadInitRan (Text.unlines (drop (length resumed - 1) resumed)))

                fileBytes world (bindings <> "/main")
                    `shouldReturn` Just (encodeUtf8 ("run " <> run <> "\n"))

            it "records a worker's hand-back made after its spawner's hook bound it" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                _ <- hook world "spawn" (spawnedSlice "s1")
                run <- runOf world

                bound <- hook world "bind" (spawnResult "implementer")
                back <- hook world "handback" (handedBack "implementer")

                contextOf bound
                    `shouldBe` Just ("run " <> run <> ": state: implementer a1 works in this run\n")
                contextOf back
                    `shouldBe` Just
                        ( "run "
                            <> run
                            <> ": state: recorded 26 slice_handed_back -> implementers\nstate: recorded 27 span_ended -> implementers\n"
                        )

            it
                "ends a worker's span with its stashed hand-back, replayed after a stop ended the span it linked"
                $ \world -> do
                    _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                    _ <- hook world "spawn" (spawnedSlice "s1")
                    run <- runOf world
                    spans <-
                        logged world <&> \envelopes ->
                            [ Text.pack (show envelope.seq)
                            | envelope@Envelope {event = SpanStarted _} <- envelopes
                            ]
                    _ <- succeeded =<< hook world "handback" (handedBack "implementer")
                    -- The spawner's bind linked the one span, then the stop ran before it bound the worker.
                    putFile world (bindings <> "/span-a1") (Text.unwords ("span" : run : spans))
                    _ <- succeeded =<< hook world "stop" (agentStop "implementer" "a1" [])

                    _ <- succeeded =<< hook world "bind" (spawnResult "implementer")
                    said <- succeeded =<< state world ["next"]

                    take 1 said `shouldBe` ["RUN state slice merged s1 <sha>"]
                    filter ("no hand-back recorded" `Text.isInfixOf`) said `shouldBe` []

            it "binds no subagent no flow knows, whose hand-back stays its own" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)

                said <- hook world "bind" (spawnResult "Explore")

                (said.code, said.out) `shouldBe` (0, [])

            it
                "records a worker's hand-back at no newer run its worktree holds, only at its own stopped run, which takes none"
                $ \world -> do
                    _ <- drive world [Record ["fuel.set", "balanced"]]
                    _ <- hook world "bind" (spawnResult "researcher")
                    _ <- succeeded =<< state world ["stop", "blocked", "moved", "on"]
                    _ <- succeeded =<< state world ["init", "--notes", "/notes2"]
                    _ <- hook world "spawn" (spawned "researcher")
                    before' <- (,) <$> logged world <*> loggedIn world "/notes2"

                    _ <- hook world "handback" (handedBack "researcher")

                    ((,) <$> logged world <*> loggedIn world "/notes2") `shouldReturn` before'

            it "names the run when it removes a stashed hand-back that is no step's" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                run <- runOf world
                let stash = bindings <> "/handback-a1.json"
                putFile world stash "{}"

                said <- hook world "bind" (spawnResult "implementer")

                contextOf said
                    `shouldBe` Just
                        ( Text.concat
                            [ "run " <> run <> ": state: implementer a1 works in this run\n"
                            , "run "
                                <> run
                                <> ": state: the hand-back stashed at "
                                <> Text.pack stash
                                <> " is no hand-back; removed\n"
                            ]
                        )

            it
                "names the run a bound worker's hand-back failed at, on a log line it does not read"
                $ \world -> do
                    _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                    run <- runOf world
                    _ <- hook world "bind" (spawnResult "implementer")
                    editLog world appendUnread

                    said <- hook world "handback" (handedBack "implementer")

                    contextOf said
                        `shouldSatisfy` maybe False (("run " <> run <> ": ") `Text.isPrefixOf`)

            it "names the run a bound worker's hand-back failed at, on a disk failure" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                run <- runOf world
                _ <- hook world "bind" (spawnResult "implementer")
                storeDown world

                said <- hook world "handback" (handedBack "implementer")

                contextOf said
                    `shouldSatisfy` maybe False (("run " <> run <> ": state hook handback: ") `Text.isPrefixOf`)

            it "names the spawner's run a stashed hand-back failed at, on a disk failure" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                run <- runOf world
                _ <- hook world "handback" (handedBack "implementer")
                storeDown world

                said <- hook world "bind" (spawnResult "implementer")

                contextOf said
                    `shouldSatisfy` maybe False (("run " <> run <> ": state hook bind: ") `Text.isInfixOf`)

            it "names a bound spawner's run when it binds its worker" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                run <- runOf world
                putFile
                    world
                    (bindings <> "/main")
                    ("run " <> run <> "\n")

                said <- hook world "bind" (spawnResult "implementer")

                contextOf said
                    `shouldBe` Just ("run " <> run <> ": state: implementer a1 works in this run\n")

            it
                "binds no worker for a spawner bound to a run whose worktree was removed since, and stays silent"
                $ \world -> do
                    _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                    run <- runOf world
                    putFile
                        world
                        (bindings <> "/main")
                        ("run " <> run <> "\n")
                    removeWorktree world "/work"

                    said <- hook world "bind" (spawnResult "implementer")

                    (said.code, said.out) `shouldBe` (0, [])

            it
                "tells a git that cannot start as context naming the run, never as a removed worktree"
                $ \world -> do
                    _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                    run <- runOf world
                    _ <- hook world "bind" (spawnResult "implementer")
                    modifyIORef' world (\w -> w {gitOnPath = False})

                    said <- hook world "handback" (handedBack "implementer")

                    contextOf said
                        `shouldSatisfy` maybe False (("run " <> run <> ": state hook handback: ") `Text.isPrefixOf`)

            it
                "records nothing and stays silent for a worker bound to a run whose worktree was removed since"
                $ \world -> do
                    _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                    run <- runOf world
                    putFile
                        world
                        (bindings <> "/a1")
                        ("run " <> run <> "\n")
                    removeWorktree world "/work"
                    before' <- logged world

                    said <- hook world "handback" (handedBack "implementer")

                    after <- logged world
                    (said.code, said.out, length after) `shouldBe` (0, [], length before')

        describe "route" $ do
            it
                "lets a session bound to an engineer or an architect run edit, commit and push"
                $ \_ ->
                    for_ [[], ["--flow", "architect"]] $ \flow -> do
                        world <- newWorld
                        run <- startedIn world flow
                        putFile
                            world
                            (bindings <> "/main")
                            ("run " <> run <> "\n")

                        said <- traverse (hook world "route") (editCall : map stateCall writing)

                        map (.out) said `shouldBe` map (const []) (editCall : map stateCall writing)

            it
                "lets the refactorer, bound to the lead's run, read the run's requirements from its worktree"
                $ \world -> do
                    _ <- drive world (Record ["fuel.set", "balanced"] : atImplement <> built)
                    addRequirements world
                    _ <- succeeded =<< hook world "spawn" (spawned "refactorer")
                    _ <- succeeded =<< hook world "bind" (spawnResult "refactorer")

                    routed <-
                        hook
                            world
                            "route"
                            (stateCallFrom (subagentOf "refactorer" "a1") "state requirements")
                    listed <- succeeded =<< state world ["requirements"]

                    (routed.code, routed.out, listed)
                        `shouldBe` (0, [], ["- R1 (v1): One", "- R2 (v1): Two"])

            it "denies a bound session's state call at another run, naming its own" $ \world -> do
                atWorktree world "/other"
                run <- startedIn world ["--notes", "/other-notes"]
                atWorktree world "/work"
                addWorktree world "/other"
                _ <- startedRun world
                putFile
                    world
                    (bindings <> "/main")
                    ("run " <> run <> "\n")

                said <- succeeded =<< hook world "route" (stateCall "state next")

                said `shouldSatisfy` any (Text.isInfixOf ("bound to run " <> run))

            it
                "lets a parent run the command its child's AWAIT ci hand-back prints, which records it in the child's run"
                $ \world -> do
                    parent <- startedRun world
                    _ <- directChildAt world parent
                    _ <-
                        succeeded
                            =<< state world ["override", "await_ci", "the", "test", "starts", "here"]
                    handback <- succeeded =<< state world ["next"]
                    let green = "cd " <> Text.pack childWorktree <> " && state record await_ci.green"
                    putFile
                        world
                        (bindings <> "/main")
                        ("run " <> parent <> "\n")
                    inDir world "/work"

                    said <- hook world "route" (stateCall green)
                    inDir world childWorktree
                    recordedThere <- succeeded =<< state world ["record", "await_ci.green"]

                    handback
                        `shouldContain` [ "Parent runs: " <> green
                                        , "Parent runs: cd "
                                            <> Text.pack childWorktree
                                            <> " && state record await_ci.red <check>..."
                                        ]
                    (said.code, said.out) `shouldBe` (0, [])
                    recordedThere `shouldSatisfy` any ("await_ci.green -> ready" `Text.isSuffixOf`)

            it "lets a parent run any call in its child's run (#660)" $ \world -> do
                parent <- startedRun world
                _ <- directChildAt world parent
                putFile
                    world
                    (bindings <> "/main")
                    ("run " <> parent <> "\n")
                inDir world "/work"
                let there = "cd " <> Text.pack childWorktree <> " && "

                said <-
                    traverse
                        (hook world "route" . stateCall . (there <>))
                        [ "state answer 0a0a0a0a:1 postgres"
                        , "state stop failed died"
                        , "state next"
                        , "state retry t1 --why died"
                        ]

                map (any (Text.isInfixOf "is not this agent's") . (.out)) said
                    `shouldBe` [False, False, False, False]

            it
                "denies a review-lead's init with commands after it, as the one that left the lead bound to its parent"
                $ \world -> do
                    parent <- reviewSpawned world

                    said <-
                        hook
                            world
                            "route"
                            ( stateCallFrom
                                reviewLead
                                ( "cd /work && state init --flow review --parent "
                                    <> parent
                                    <> " --pr https://github.com/o/r/pull/7 && state record fuel.set max && state next"
                                )
                            )

                    said.out `shouldSatisfy` any (Text.isInfixOf "run state init alone")

            it
                "lets a review-lead its init left bound to the parent drive the child review run from its worktree"
                $ \world -> do
                    parent <- reviewSpawned world
                    _ <-
                        startedIn
                            world
                            [ "--notes"
                            , "/review"
                            , "--parent"
                            , parent
                            , "--flow"
                            , "review"
                            , "--pr"
                            , "https://github.com/o/r/pull/7"
                            ]
                    child <- readIORef world <&> (.disk.cwd)
                    inDir world "/work"

                    said <-
                        hook
                            world
                            "route"
                            (stateCallFrom reviewLead ("cd " <> Text.pack child <> " && state next"))

                    (said.code, said.out) `shouldBe` (0, [])

            it
                "tells a subagent's parentless init its parent first, even with commands after it"
                $ \world -> do
                    said <-
                        hook
                            world
                            "route"
                            (stateCallFrom reviewLead "state init --notes /n && state next")

                    said.out `shouldSatisfy` any (Text.isInfixOf "starts a user's run")

            it "denies a subagent's chief command, bound to a run or to none" $ \world -> do
                let merges = stateCallFrom reviewLead "timeout 30 chief merge 7"
                unbound <- hook world "route" merges
                _ <- reviewSpawned world
                bound <- hook world "route" merges

                map
                    (any (Text.isInfixOf "chief's commands are its lead's alone") . (.out))
                    [unbound, bound]
                    `shouldBe` [True, True]

            it
                "denies a subagent's relayed answer, and lets its plain answer and a lead's relayed one be"
                $ \world -> do
                    let relayed = "state answer \"K52 A, N7 3\" --said 'A, 3'"
                    denied <- hook world "route" (stateCallFrom reviewLead relayed)
                    plain <-
                        hook world "route" (stateCallFrom reviewLead "state answer 0e0e0e0e:1 A")
                    lead <- hook world "route" (stateCall relayed)

                    denied.out
                        `shouldSatisfy` any (Text.isInfixOf "chief's commands are its lead's alone")
                    [plain.out, lead.out] `shouldBe` [[], []]

            it "lets a lead run a chief command" $ \world -> do
                unbound <- hook world "route" (stateCall "chief merge 7 && state chief list")
                _ <- startedRun world
                bound <- hook world "route" (stateCall "chief merge 7")

                map (\said -> (said.code, said.out)) [unbound, bound]
                    `shouldBe` [(0, []), (0, [])]

            it "denies a lead's init with a command after it" $ \world -> do
                said <- hook world "route" (stateCall "state init --notes /n | tail -3")

                said.out `shouldSatisfy` any (Text.isInfixOf "run state init alone")

            it "denies a non-parent run a record or a stop in the child's run" $ \world -> do
                parent <- startedRun world
                _ <- directChildAt world parent
                addWorktree world "/other"
                inDir world "/other"
                other <- startedIn world ["--notes", "/other-notes"]
                putFile
                    world
                    (bindings <> "/main")
                    ("run " <> other <> "\n")

                let there = "cd " <> Text.pack childWorktree <> " && "

                said <-
                    traverse
                        (hook world "route" . stateCall . (there <>))
                        ["state record await_ci.green", "state stop failed died"]

                map (any (Text.isInfixOf ("bound to run " <> other)) . (.out)) said
                    `shouldBe` [True, True]

            it "is silent for a session bound to a run whose worktree was removed since" $ \world -> do
                run <- startedRun world
                putFile
                    world
                    (bindings <> "/main")
                    ("run " <> run <> "\n")
                removeWorktree world "/work"

                said <- succeeded =<< hook world "route" (stateCall "state next")

                said `shouldBe` []

            it
                "denies a session's state call once another session took its run over, naming no place to follow it"
                $ \world -> do
                    run <- boundThenTakenOver world

                    said <- succeeded =<< hook world "route" (stateCall "state next")

                    said
                        `shouldSatisfy` any
                            (Text.isInfixOf ("run " <> run <> " was taken over by session s2 at seq "))
                    said
                        `shouldSatisfy` any (Text.isInfixOf "fix: stop: make no more calls for this run")
                    said `shouldSatisfy` (not . any (Text.isInfixOf "cd "))

            it "lets the session that took a run over call state on it" $ \world -> do
                _ <- boundThenTakenOver world

                said <-
                    succeeded =<< hook world "route" (asSession "s2" (stateCall "state next"))

                said `shouldBe` []

            it
                "lets a bound session call state while another session only started in its worktree"
                $ \world -> do
                    started <- state world ["init", "--notes", "/notes"]
                    _ <- succeeded =<< hook world "bind" (leadInitRan (Text.unlines started.out))
                    _ <- succeeded =<< hook world "resume" (asSession "s2" sessionStart)

                    said <- succeeded =<< hook world "route" (stateCall "state next")

                    said `shouldBe` []

        describe "stop" $ do
            it
                "records a child run's agent ended with no hand-back once, at its stop and its spawner's stop call, saying nothing"
                $ \world -> do
                    _ <- engineerAtWork world

                    stopped <- hook world "stop" (agentStop "engineer" "e1" ["e1"])
                    called <- hook world "stop" (stopCall "e1")

                    (stopped.code, stopped.out, called.code, called.out) `shouldBe` (0, [], 0, [])
                    filter (== "agent_ended") <$> loggedEventsIn world "/child"
                        `shouldReturn` ["agent_ended"]

            it "lists a child whose agent stopped with no hand-back, with its resume step" $ \world -> do
                child <- engineerAtWork world
                _ <- hook world "stop" (agentStop "engineer" "e1" ["e1"])
                atWorktree world "/work"

                listed <- succeeded =<< state world ["tasks"]
                listed
                    `shouldSatisfy` any
                        (Text.isPrefixOf ("child " <> child <> " engineer stopped, no hand-back at "))
                listed
                    `shouldContain` [ "  RESUME "
                                        <> child
                                        <> " stopped, no hand-back: a fresh engineer from its notes /child"
                                        <> resumeTail child
                                    ]

            it "records nothing in a child run at the stop of a worker its lead spawned" $ \world -> do
                _ <- engineerAtWork world
                _ <-
                    succeeded
                        =<< hook world "bind" (spawnResultBy "engineer" "e1" "implementer" "w1")
                before' <- loggedEventsIn world "/child"

                said <- hook world "stop" (agentStop "implementer" "w1" ["e1"])

                (said.code, said.out) `shouldBe` (0, [])
                loggedEventsIn world "/child" `shouldReturn` before'

            it
                "records nothing in a child run at the lead's stop for a worker there that runs no more"
                $ \world -> do
                    _ <- engineerAtWork world
                    _ <-
                        succeeded
                            =<< hook world "bind" (spawnResultBy "engineer" "e1" "implementer" "w1")
                    before' <- loggedEventsIn world "/child"
                    atWorktree world "/work"

                    _ <- hook world "stop" (leadStop ["e1"])

                    loggedEventsIn world "/child" `shouldReturn` before'

            it "records the agent its spawner's stop call names ended" $ \world -> do
                _ <- engineerAtWork world

                _ <- hook world "stop" (stopCall "e1")

                filter (== "agent_ended") <$> loggedEventsIn world "/child"
                    `shouldReturn` ["agent_ended"]

            it "lists a child at work as before, with no resume step" $ \world -> do
                child <- engineerAtWork world
                atWorktree world "/work"

                listed <- succeeded =<< state world ["tasks"]

                listed
                    `shouldSatisfy` any (Text.isPrefixOf ("child " <> child <> " engineer at "))
                listed `shouldSatisfy` not . any (Text.isInfixOf "RESUME")

            it
                "records nothing for a child run that handed back, by a question up or by its stop"
                $ \world -> do
                    _ <- engineerAtWork world
                    _ <- succeeded =<< state world ["ask", "--kind", "Design", "which", "store?"]
                    asked <- loggedEventsIn world "/child"
                    _ <- hook world "stop" (agentStop "engineer" "e1" [])
                    afterAsked <- loggedEventsIn world "/child"
                    _ <- succeeded =<< state world ["stop", "failed", "no", "access"]
                    over <- loggedEventsIn world "/child"
                    _ <- hook world "stop" (agentStop "engineer" "e1" [])

                    afterAsked `shouldBe` asked
                    loggedEventsIn world "/child" `shouldReturn` over

            it "records nothing for a plain worker's stop" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                _ <- hook world "bind" (spawnResult "implementer")
                before' <- logRows world

                said <- hook world "stop" (agentStop "implementer" "a1" [])

                (said.code, said.out) `shouldBe` (0, [])
                logRows world `shouldReturn` before'

            -- The double keeps no usage row: the store's specs and the E2E prove the rows.
            it "takes a stop's requests, telling nothing and logging no line" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
                before' <- logRows world

                said <-
                    hook world "stop" (agentStopRequesting "implementer" "a1" [request "req_1"])

                (said.code, said.out, said.err) `shouldBe` (0, [], [])
                logRows world `shouldReturn` before'

            it "counts on stderr the requests a stop drops, storing the rest" $ \world -> do
                _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)

                said <-
                    hook
                        world
                        "stop"
                        ( agentStopRequesting
                            "implementer"
                            "a1"
                            [request "req_1", request "", object ["request_id" .= String "req_2"]]
                        )

                (said.code, said.out, said.err)
                    `shouldBe` (0, [], ["state-hook stop: dropped 2 of 3 requests' token counts"])

            it "records the lead's child ended at the lead's stop once it runs no more" $ \world -> do
                _ <- engineerAtWork world
                atWorktree world "/work"

                _ <- hook world "stop" (leadStop ["e1"])
                running <- filter (== "agent_ended") <$> loggedEventsIn world "/child"
                stopped <- hook world "stop" (leadStop [])

                (running, stopped.code, stopped.out) `shouldBe` ([], 0, [])
                filter (== "agent_ended") <$> loggedEventsIn world "/child"
                    `shouldReturn` ["agent_ended"]

        describe "sent" $ do
            it "logs a message chief sent itself, by its own session, and says nothing" $ \world -> do
                _ <- chiefOf world
                exported world "STATE_SESSION" "s8"

                said <- hook world "sent" (sentTo "c1" "uds:/s2" "go on")

                (said.code, said.out, said.err) `shouldBe` (0, [], [])
                deeds world `shouldReturn` [rawTo "uds:/s2" "go on"]
                lines' <- logged world
                [line.session | line@Envelope {event = Event.Chief _} <- lines']
                    `shouldBe` [Just (SessionId "s1")]

            it "logs no message a command logged, but the same text to another agent" $ \world -> do
                told <- toldGoOn world

                _ <- hook world "sent" (sentTo "c1" "uds:/s2" "go on\n")
                once <- deeds world
                _ <- hook world "sent" (sentTo "c2" "uds:/s4" "go on")

                once `shouldBe` [told]
                deeds world `shouldReturn` [told, rawTo "uds:/s4" "go on"]

            it "logs a message whose command's line was voided" $ \world -> do
                told <- toldGoOn world
                lastVoided world

                _ <- hook world "sent" (sentTo "c1" "uds:/s2" "go on")

                deeds world `shouldReturn` [told, rawTo "uds:/s2" "go on"]

            it "logs no message told again once its agent takes them elsewhere" $ \world -> do
                told <- toldGoOn world
                clearedTo world "s3"
                modifyIORef' world $ \w ->
                    w {sessions = [(SessionId "s2", Dead), (SessionId "s3", Idle)]}
                again <- tellGoOn world

                _ <- hook world "sent" (sentTo "c1" "uds:/s3" "go on")

                take 1 again `shouldBe` ["address: uds:/s3"]
                deeds world `shouldReturn` [told]

            it "logs a send once however often its hook runs, and each send of one text" $ \world -> do
                _ <- chiefOf world

                for_ ["c1", "c1", "c2"] $ \toolCall ->
                    hook world "sent" (sentTo toolCall "uds:/s2" "go on")

                deeds world `shouldReturn` replicate 2 (rawTo "uds:/s2" "go on")

            it
                "logs nothing for a session that is not chief's, though it is at chief's worktree"
                $ \world -> do
                    _ <- chiefOf world

                    said <- hook world "sent" (asSession "s2" (sentTo "c1" "uds:/s3" "go on"))

                    (said.code, said.out, said.err) `shouldBe` (0, [], [])
                    deeds world `shouldReturn` []

            it
                "logs nothing for a subagent, a refused send, an output that is text or no message"
                $ \world -> do
                    _ <- chiefOf world
                    let sent = sentTo "c1" "uds:/s2" "go on"
                        with key value = editedEvent (KeyMap.insert key value) sent

                    said <-
                        traverse
                            (hook world "sent")
                            [ with "agent" (subagentOf "researcher" "a1")
                            , with "output" (object ["success" .= False, "message" .= String "refused"])
                            , with "output" (String "sent")
                            , with "input" (object ["to" .= String "uds:/s2"])
                            ]

                    [(ran.code, ran.out, ran.err) | ran <- said] `shouldBe` replicate 4 (0, [], [])
                    deeds world `shouldReturn` []

        describe "usage" $ do
            it "exits 2 on stdin that is no hook event" $ \world -> do
                said <- hook world "resume" "not json"

                said.code `shouldBe` 2
                take 1 said.err `shouldSatisfy` all ("state-hook resume: " `Text.isPrefixOf`)

            it "exits 2 on a hook name it does not know, printing its help" $ \world -> do
                said <- hook world "nowhere" sessionStart

                (said.code, take 1 said.err) `shouldBe` (2, ["Invalid argument `nowhere'"])
                said.err `shouldSatisfy` elem "Usage: state-hook COMMAND"

            it "exits 2 at an event its hook does not run at" $ \world -> do
                said <- hook world "resume" (stopCall "e1")

                (said.code, said.err)
                    `shouldBe` (2, ["state-hook resume does not run at afterTool"])

            it "appends nothing on bad usage" $ \world -> do
                _ <- drive world [Record ["fuel.set", "balanced"]]
                before' <- logRows world

                _ <- hook world "handback" "not json"

                after <- logRows world
                after `shouldBe` before'

-- | A message chief sent there with no command.
rawTo :: Text -> Text -> ChiefEvent.Deed
rawTo to = ChiefEvent.Told (ChiefEvent.SentTo (ChiefEvent.Recipient to)) . verbatim

-- | Chief told the run of session @s2@ to go on: what that logged.
toldGoOn :: IORef World -> IO ChiefEvent.Deed
toldGoOn world = do
    _ <- handedOverThen world []
    _ <- tellGoOn world
    (`toldS2` "go on") <$> otherRun world

tellGoOn :: IORef World -> IO [Text]
tellGoOn world = do
    run' <- otherRun world
    succeeded =<< state world ["chief", "tell", runIdText run', "go on"]

-- | Calls that change code: a commit, a push, a PR opened.
writing :: [Text]
writing = ["git commit -m x", "git push -u origin HEAD", "gh pr create --draft"]

{- | A direct child of this run, started in 'childWorktree' beside the
parent's @/work@, where later calls run; its id.
-}
directChildAt :: IORef World -> Text -> IO Text
directChildAt world parent = do
    addWorktree world childWorktree
    inDir world childWorktree
    startedIn world ["--notes", "/child", "--parent", parent]

{- | A Balanced engineer run holding requirements R1 and R2, whose review
fork's review-lead @a1@ the spawn and bind hooks saw; its id.
-}
reviewSpawned :: IORef World -> IO Text
reviewSpawned world = do
    _ <- drive world (Record ["fuel.set", "balanced"] : toImplement)
    addRequirements world
    _ <- succeeded =<< hook world "spawn" (spawned "review-lead")
    _ <- succeeded =<< hook world "bind" (spawnResult "review-lead")
    runOf world

-- | The review-lead @a1@ 'reviewSpawned' spawns, as a hook names its agent.
reviewLead :: Value
reviewLead = subagentOf "review-lead" "a1"

-- | A 10x run at its fan-out of tasks t1 and t2, its engineer leads e1 and e2 spawned and bound by the hooks; its id.
twoLeadsSpawned :: IORef World -> IO Text
twoLeadsSpawned world = do
    tenX <- tenXAtFanOutOf world [plainTask "t1" [], plainTask "t2" []]
    for_ ["e1", "e2"] $ \lead -> do
        _ <- succeeded =<< hook world "spawn" (spawnedAs "engineer" lead)
        succeeded =<< hook world "bind" (spawnResultOf "engineer" lead)
    pure tenX

-- | The 10x's child for this task, started in a worktree of its own; later calls run in the 10x's. Its id.
childOf :: IORef World -> Text -> Text -> IO Text
childOf world tenX task = do
    atWorktree world ("/child-work-" <> Text.unpack task)
    child <-
        startedIn world ["--notes", "/child-" <> task, "--parent", tenX, "--task", task]
    atWorktree world "/work"
    pure child

-- | The lead's fallback for its child, piped with no hook: the child's READY with this PR number.
handedUp :: IORef World -> Text -> Text -> IO ()
handedUp world child pr =
    void . succeeded
        =<< stateIn
            world
            (encodeUtf8 ("READY https://pr/" <> pr <> "\nRun: " <> child <> "\n"))
            ["handback", "engineer", "--child", child]

-- | Later calls run in this directory, in whichever worktree holds it.
inDir :: IORef World -> FilePath -> IO ()
inDir world dir = modifyIORef' world (\w -> w {disk = w.disk {cwd = dir}})

-- | Session @s1@'s bindings, under the world's @HOME@.
bindings :: FilePath
bindings = "/home/.local/state/state/bindings/s1"

-- | Where the lead's typed goal waits for its run.
goalStash :: FilePath
goalStash = bindings <> "/goal-main"

-- | The instructed goals the world's run logged, oldest first.
goalsLogged :: IORef World -> IO [Text]
goalsLogged world =
    logged world <&> \envelopes ->
        [ verbatimText text
        | envelope <- envelopes
        , Instructed (Instruction GoalInstruction text Nothing) _ <- [envelope.event]
        ]

-- | The model an OpenCode lead asks for in CI.
leadModel :: Model
leadModel = Model "deepseek-v4-pro" (Just (Provider "deepseek"))

-- | The lead's session starting fresh, asking for this model, if any.
startedWith :: Maybe Model -> LBS.ByteString
startedWith model =
    hookEvent
        Null
        [ "event" .= String "sessionStart"
        , "source" .= String "startup"
        , "request_model" .= ((.name) <$> model)
        , "provider_name" .= (fmap (\(Provider name) -> name) . (.provider) =<< model)
        ]

-- | The model of each session start the world's run logged, oldest first.
leadModels :: IORef World -> IO [Maybe Model]
leadModels world =
    logged world <&> \envelopes ->
        [ started.model
        | envelope <- envelopes
        , SessionStarted started <- [envelope.event]
        ]

-- | A researcher's spawn, as the hook records it at the gather's research state.
isSpawn :: Event -> Bool
isSpawn = (== tookIn (scopePath "gather") ResearchSpawned)

{- | A 10x at its fan-out, and its engineer @e1@ on task t1, bound by its
init's hook to the child run in @/child@, where later calls run; the child's id.
-}
engineerAtWork :: IORef World -> IO Text
engineerAtWork world = do
    parent <- tenXAtFanOut world
    child <- childRun world parent "/child" "t1"
    _ <-
        succeeded
            =<< hook
                world
                "bind"
                ( initRan
                    "engineer"
                    "e1"
                    ( "started "
                        <> child
                        <> "\nrun "
                        <> child
                        <> "\n"
                    )
                )
    pure child

-- | A run session @s1@'s init bound, then taken over by session @s2@; the run's id.
boundThenTakenOver :: IORef World -> IO Text
boundThenTakenOver world = do
    run <- boundRun world
    run <$ takenOverBy world "s2" Null run

-- | A Claude Code request as a hook reports it, by this id: an empty one makes no row.
request :: Text -> Value
request requestId =
    object
        [ "request_id" .= requestId
        , "time" .= String "2026-12-16T01:00:00.000Z"
        , "model" .= String "claude-opus-4-5"
        , "source" .= String "hook"
        , "input_tokens" .= (10 :: Int)
        , "cache_read_input_tokens" .= (50 :: Int)
        , "cache_write_input_tokens" .= (40 :: Int)
        , "output_tokens" .= (20 :: Int)
        ]

-- | The spans the run's log started, oldest first.
spanStarts :: IORef World -> IO [SpanId]
spanStarts world =
    (\envelopes -> [SpanId e.seq | e <- envelopes, SpanStarted _ <- [e.event]])
        <$> logged world

-- | How each span the run's log started began, oldest first.
spanOrigins :: IORef World -> IO [SpanOrigin]
spanOrigins world =
    (\envelopes -> [start.origin | e <- envelopes, SpanStarted start <- [e.event]])
        <$> logged world

-- | The spans the run's log ended, oldest first.
spanEnds :: IORef World -> IO [SpanId]
spanEnds world =
    (\envelopes -> [span' | e <- envelopes, SpanEnded span' _ _ _ <- [e.event]])
        <$> logged world

-- | The commit a span's checkout is at, if it is in a repository.
revision :: Checkout -> Maybe Sha
revision = \case
    InRepo _ sha -> Just sha
    NoRepo -> Nothing

-- | The binds the run's log holds, each span to its agent, oldest first.
spanBinds :: IORef World -> IO [(SpanId, AgentId)]
spanBinds world =
    ( \envelopes -> [(span', agent) | e <- envelopes, SpanBound span' agent <- [e.event]]
    )
        <$> logged world
