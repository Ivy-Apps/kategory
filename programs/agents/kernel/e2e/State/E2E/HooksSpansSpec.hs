{- | The e2e scenarios of #360 on the built @state@ binary: the hooks: spans,
relays, binding agents to runs, held writes, and how work begins.
-}
module State.E2E.HooksSpansSpec (spec) where

import Control.Monad (replicateM_, (<=<))
import Data.Aeson (Value (Null, Number, String), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Foldable (for_)
import Data.List (isInfixOf)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import State.Cli.Shell.World (
    childHandback,
    plantedReviewers,
    ready,
    reviewerRole,
 )
import State.E2E.Drive
import State.E2E.Harness
import System.Directory (createDirectory, doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))
import Test.Hspec (
    Spec,
    describe,
    it,
    shouldBe,
    shouldNotSatisfy,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = stateSpec $ \bin hookBin -> do
    describe "the hooks" $ do
        describe "log each subagent as a span" $ do
            it
                "log 4 agents spawned in one message as 4 spans, each ended by its hand-back, a foreground one's made before its bind"
                $ \repo -> do
                    run <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                    let explorer agent = worker agent "Explore"
                        spawn agent = succeeded =<< hook hookBin repo "spawn" (spawnedAs repo Null "Explore" agent)
                        bind agent =
                            succeeded =<< hook hookBin repo "bind" (spawnResult repo Null "Explore" agent)
                        handBack agent message =
                            succeeded
                                =<< hook hookBin repo "handback" (reportedBy repo (explorer agent) message)
                        request requestId input output =
                            object
                                [ "request_id" .= String requestId
                                , "time" .= String "2999-01-01T00:00:01.000Z"
                                , "model" .= String "claude-opus-5-5"
                                , "source" .= String "hook"
                                , "input_tokens" .= (input :: Int)
                                , "cache_read_input_tokens" .= (0 :: Int)
                                , "cache_write_input_tokens" .= (0 :: Int)
                                , "output_tokens" .= (output :: Int)
                                ]
                    for_ ["e1", "e2", "e3", "e4", "e1"] spawn
                    for_ ["e1", "e2", "e3"] bind
                    _ <- handBack "e1" (ready "")
                    _ <- handBack "e1" (ready "")
                    _ <- handBack "e2" "BLOCKED no access\n"
                    _ <- handBack "e3" researched
                    early <- handBack "e4" (ready "")
                    bound <- bind "e4"
                    _ <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "stop"
                                ( stoppedRequesting
                                    repo
                                    (explorer "e1")
                                    [request "req_1" 1000 200, request "req_2" 200 100]
                                )

                    spans <- spanEvents repo run
                    (early, bound) `shouldSatisfy` \case
                        ([], said) -> mentions "span_ended" said
                        _ -> False
                    map fst spans
                        `shouldBe` replicate 4 "span_started" <> replicate 4 "span_ended"
                    [ map (`field` payload) ["status_code", "handback_token", "handback"]
                      | ("span_ended", payload) <- spans
                      ]
                        `shouldBe` [ [Just "ok", Just "ready", Just (String (ready ""))]
                                   , [Just "ok", Just "blocked", Just "BLOCKED no access\n"]
                                   , [Just "ok", Just "ready", Just (String researched)]
                                   , [Just "ok", Just "ready", Just (String (ready ""))]
                                   ]
                    -- A span's tokens are its agent's requests: its end reports none.
                    ( succeeded
                            =<< state
                                bin
                                repo
                                [ "sql"
                                , "SELECT harness_agent_id, total_input_tokens, total_output_tokens, context_peak_tokens FROM v_spans ORDER BY harness_agent_id"
                                ]
                        )
                        `shouldReturn` [ "harness_agent_id\ttotal_input_tokens\ttotal_output_tokens\tcontext_peak_tokens"
                                       , "e1\t1200\t300\t\\N"
                                       , "e2\t\\N\t\\N\t\\N"
                                       , "e3\t\\N\t\\N\t\\N"
                                       , "e4\t\\N\t\\N\t\\N"
                                       ]
                    [field "brief" payload | ("span_started", payload) <- take 1 spans]
                        `shouldBe` [Just "state brief"]

            it "end a span its agent stops with no hand-back in error, and no span twice" $ \repo -> do
                run <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                for_ ["e5", "e6"] $ \agent -> do
                    _ <-
                        succeeded =<< hook hookBin repo "spawn" (spawnedAs repo Null "Explore" agent)
                    succeeded =<< hook hookBin repo "bind" (spawnResult repo Null "Explore" agent)
                _ <-
                    succeeded
                        =<< hook
                            hookBin
                            repo
                            "handback"
                            (reportedBy repo (worker "e6" "Explore") (ready ""))
                for_ ["e5", "e6"] $ \agent ->
                    succeeded
                        =<< hook hookBin repo "stop" (stoppedWith repo (worker agent "Explore") [agent])

                spans <- spanEvents repo run
                [ map
                    (`field` payload)
                    ["span", "status_code", "error_type", "handback_token", "handback"]
                  | ("span_ended", payload) <- spans
                  ]
                    `shouldBe` [ [Just (Number 5), Just "ok", Nothing, Just "ready", Just (String (ready ""))]
                               , [Just (Number 3), Just "error", Just "no_handback", Nothing, Nothing]
                               ]

            it
                "log an agent started again after its hand-back as a span continuing the ended one"
                $ \repo -> do
                    run <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                    let researcher = worker "e1" "researcher"
                        handBack =
                            succeeded
                                =<< hook hookBin repo "handback" (reportedBy repo researcher researched)
                    _ <-
                        succeeded =<< hook hookBin repo "spawn" (spawnedAs repo Null "researcher" "e1")
                    _ <-
                        succeeded =<< hook hookBin repo "bind" (spawnResult repo Null "researcher" "e1")
                    _ <- handBack

                    _ <- succeeded =<< hook hookBin repo "begin" (agentStarted repo researcher)
                    _ <- handBack

                    spans <- eventsOf ["span_started", "span_bound", "span_ended"] repo run
                    [(kind, map (`field` payload) ["span", "continues"]) | (kind, payload) <- spans]
                        `shouldBe` [ ("span_started", [Nothing, Nothing])
                                   , ("span_bound", [Just (Number 3), Nothing])
                                   , ("span_ended", [Just (Number 3), Nothing])
                                   , ("span_started", [Nothing, Just (Number 3)])
                                   , ("span_bound", [Just (Number 6), Nothing])
                                   , ("span_ended", [Just (Number 6), Nothing])
                                   ]

            it "log nothing of a spawn an earlier hook denied, the lead's or a subagent's" $ \repo -> do
                run <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                _ <-
                    succeeded =<< hook hookBin repo "spawn" (spawnedAs repo Null "Explore" "e1")
                _ <-
                    succeeded =<< hook hookBin repo "bind" (spawnResult repo Null "Explore" "e1")
                before <- logLines bin repo
                denied <-
                    traverse
                        (succeeded <=< hook hookBin repo "spawn")
                        [ spawnedDenied repo Null "Explore" "e2"
                        , spawnedDenied repo (worker "e1" "Explore") "Explore" "e3"
                        ]
                after <- logLines bin repo

                (denied, after) `shouldBe` ([[], []], before)
                map fst <$> spanEvents repo run `shouldReturn` ["span_started"]

            it
                "ends a span on the closing message its agent stops with, which its real hand-back replaces"
                $ \repo -> do
                    run <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                    _ <-
                        succeeded =<< hook hookBin repo "spawn" (spawnedAs repo Null "Explore" "e7")
                    _ <-
                        succeeded =<< hook hookBin repo "bind" (spawnResult repo Null "Explore" "e7")
                    let explorer = worker "e7" "Explore"
                        stop message =
                            succeeded
                                =<< hook hookBin repo "stop" (stoppedSaying repo explorer ["e7"] message)
                    _ <- stop "The codec is in Codec.hs."
                    closed <- spanEvents repo run
                    _ <-
                        succeeded
                            =<< hook hookBin repo "handback" (reportedBy repo explorer (ready ""))
                    -- Claude stops the agent once more after its hand-back: that ends no span.
                    _ <- stop Null
                    replaced <- spanEvents repo run
                    let ends events =
                            [ map
                                (`field` payload)
                                ["status_code", "error_type", "final_message", "handback"]
                            | ("span_ended", payload) <- events
                            ]
                    (ends closed, ends replaced)
                        `shouldBe` ( [[Just "error", Just "no_handback", Just "The codec is in Codec.hs.", Nothing]]
                                   ,
                                       [ [Just "error", Just "no_handback", Just "The codec is in Codec.hs.", Nothing]
                                       , [Just "ok", Nothing, Nothing, Just (String (ready ""))]
                                       ]
                                   )
                    ( succeeded
                            =<< state
                                bin
                                repo
                                ["sql", "SELECT status_code, handback IS NOT NULL AS said FROM spans"]
                        )
                        `shouldReturn` ["status_code\tsaid", "ok\t1"]

            it
                "end the span of a reviewer whose hand-back the lead pipes, once, piped again or met by a late hook"
                $ \repo -> do
                    run <-
                        initBound
                            bin
                            hookBin
                            repo
                            Null
                            repo
                            ["--notes", repo.notes, "--flow", "review", "--base", "main", "--child"]
                    let lead = succeeded <=< state bin repo
                    mapM_
                        lead
                        [ ["record", "fuel.set", "low"]
                        , ["override", "review_plan", "the sources are gathered"]
                        , ["requirement", "add", "--source", "plan", "The change holds"]
                        , ["record", "review_plan.done", "code", "R1"]
                        ]
                    tasks <- lead ["tasks"]
                    reviewer <- case plantedReviewers tasks of
                        first : _ -> pure first
                        [] -> fail ("no reviewer planted: " <> show tasks)
                    let role = reviewerRole reviewer
                        agent = "a-" <> reviewer
                        report = childHandback 0 tasks reviewer
                        pipe =
                            succeeded
                                =<< stateIn
                                    bin
                                    repo
                                    (Text.unpack report)
                                    ["handback", Text.unpack role, "--reviewer", Text.unpack reviewer]
                    _ <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "spawn"
                                (spawnedWith repo role agent ("Reviewer: " <> reviewer <> "\nReview it.\n"))
                    _ <- succeeded =<< hook hookBin repo "bind" (spawnResult repo Null role agent)
                    _ <- pipe
                    _ <- pipe
                    piped <- spanEvents repo run
                    _ <-
                        succeeded
                            =<< hook hookBin repo "handback" (reportedBy repo (worker agent role) report)
                    late <- spanEvents repo run

                    (map fst piped, late) `shouldBe` (["span_started", "span_ended"], piped)
                    [field "handback" payload | ("span_ended", payload) <- piped]
                        `shouldBe` [Just (String report)]

            it
                "keep each worker's model and provider on its span, and the lead's in its session"
                $ \repo -> do
                    _ <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                    _ <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "resume"
                                ( hookEvent
                                    repo
                                    Null
                                    [ "event" .= String "sessionStart"
                                    , "source" .= String "compact"
                                    , "request_model" .= String "claude-opus-5-5"
                                    , "provider_name" .= String "anthropic"
                                    ]
                                )
                    let spawn child provider =
                            succeeded
                                =<< hook
                                    hookBin
                                    repo
                                    "spawn"
                                    ( hookEvent
                                        repo
                                        Null
                                        ( [ "event" .= String "beforeTool"
                                          , "tool" .= String "delegate"
                                          , "call" .= spawnCall child
                                          , "input"
                                                .= object
                                                    [ "subagent_type" .= String "Explore"
                                                    , "prompt" .= String "state brief"
                                                    , "model" .= String "deepseek-v4"
                                                    ]
                                          , "history" .= ([] :: [Text])
                                          ]
                                            <> provider
                                        )
                                    )
                    _ <- spawn "e1" ["provider_name" .= String "deepseek"]
                    _ <- spawn "e2" ["provider_name" .= Null]
                    _ <- spawn "e3" []
                    let sql query = succeeded =<< state bin repo ["sql", query]
                    sql "SELECT request_model, provider_name FROM spans ORDER BY id"
                        `shouldReturn` [ "request_model\tprovider_name"
                                       , "deepseek-v4\tdeepseek"
                                       , "deepseek-v4\t\\N"
                                       , "deepseek-v4\t\\N"
                                       ]
                    sql "SELECT request_model, provider_name FROM v_sessions"
                        `shouldReturn` ["request_model\tprovider_name", "claude-opus-5-5\tanthropic"]

            it
                "store the requests each stop reports once, and report their tokens by role, model and effort"
                $ \repo -> do
                    _ <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                    -- Two stops of the lead, the second resending the first's requests.
                    stops <-
                        either fail pure =<< Aeson.eitherDecodeFileStrict "test/golden/usage/stops.json"
                    for_ (stops :: [[Value]]) $ \requests ->
                        succeeded =<< hook hookBin repo "stop" (stoppedRequesting repo Null requests)
                    let report by =
                            succeeded
                                =<< state
                                    bin
                                    repo
                                    ( [ "report"
                                      , "usage"
                                      , "--since"
                                      , "2999-01-01T00:00:00Z"
                                      , "--until"
                                      , "2999-01-01T01:00:00Z"
                                      ]
                                        <> by
                                    )
                    report ["--by", "role,model,effort"]
                        `shouldReturn` [ "role\tmodel\teffort\tinput\tcache_read\tcache_write\tcache_write_5m\tcache_write_1h\toutput\treasoning\testimated"
                                       , "lead\tclaude-opus-5-5\thigh\t2408\t2200\t200\t0\t200\t130\t10\t1"
                                       , "lead\tclaude-sonnet-5\tlow\t307\t0\t300\t100\t200\t40\t4\t1"
                                       ]
                    -- The differential: each request of the fixture once, by jq, frozen:
                    -- jq '[.[][]] | unique_by(.request_id) | map(select(.time < "2999-01-01T01:00:00.000Z"))
                    --   | [map(.input_tokens + .cache_read_input_tokens + .cache_write_input_tokens), map(.output_tokens)]
                    --   | map(add)' stops.json  ==>  [2715, 170]
                    let inputAndOutput line = case Text.splitOn "\t" line of
                            input : _ : _ : _ : _ : output : _ -> [input, output]
                            cells -> cells
                    map inputAndOutput . drop 1
                        <$> report []
                        `shouldReturn` [["2715", "170"]]

            it
                "keep the model the lead's session started with before its run in its session"
                $ \repo -> do
                    _ <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "resume"
                                ( hookEvent
                                    repo
                                    Null
                                    [ "event" .= String "sessionStart"
                                    , "source" .= String "startup"
                                    , "request_model" .= String "deepseek-v4-pro"
                                    , "provider_name" .= String "deepseek"
                                    ]
                                )
                    _ <- initBound bin hookBin repo Null repo ["--notes", repo.notes]

                    ( succeeded
                            =<< state bin repo ["sql", "SELECT request_model, provider_name FROM v_sessions"]
                        )
                        `shouldReturn` ["request_model\tprovider_name", "deepseek-v4-pro\tdeepseek"]

            it
                "records failed agents' errors in their session's run, ending their spans, a foreground one's at its bind, then the session's end"
                $ \repo -> do
                    run <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                    for_ ["e7", "e8"] $ \agent ->
                        succeeded =<< hook hookBin repo "spawn" (spawnedAs repo Null "Explore" agent)
                    let bind agent =
                            succeeded =<< hook hookBin repo "bind" (spawnResult repo Null "Explore" agent)
                        erred agent =
                            succeeded
                                =<< hook
                                    hookBin
                                    repo
                                    "stop"
                                    (erredWith repo (worker agent "Explore") "invalid_request" "no such model")
                    _ <- bind "e7"
                    failed <- traverse erred ["e7", "e8"]
                    -- A foreground agent fails before its spawner's hook links it: its bind ends its span.
                    _ <- bind "e8"
                    ended <- succeeded =<< hook hookBin repo "stop" (sessionEndedFor repo "exited")
                    observed <- eventsOf ["span_ended", "agent_error", "session_ended"] repo run
                    (failed, ended, map fst observed)
                        `shouldBe` ( [[], []]
                                   , []
                                   , ["agent_error", "span_ended", "agent_error", "span_ended", "session_ended"]
                                   )
                    ( [field "agent" payload | ("agent_error", payload) <- observed]
                        , [field "error_type" payload | ("span_ended", payload) <- observed]
                        , [payload | ("session_ended", payload) <- observed]
                        )
                        `shouldBe` ( [Just "e7", Just "e8"]
                                   , [Just "no_handback", Just "no_handback"]
                                   , [object ["reason" .= String "exited", "context_peak_tokens" .= (180000 :: Int)]]
                                   )
                    take 1 [payload | ("agent_error", payload) <- observed]
                        `shouldBe` [ object
                                        [ "agent" .= String "e7"
                                        , "error_type" .= String "invalid_request"
                                        , "detail" .= String "no such model"
                                        ]
                                   ]

            it
                "records the watchdog's waits the lead's stop names in its session's run, oldest first"
                $ \repo -> do
                    run <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                    let waited from to tries status =
                            object
                                [ "start_time" .= String from
                                , "end_time" .= String to
                                , "attempts" .= (tries :: Int)
                                , "http_response_status_code" .= (status :: Int)
                                ]
                        waits =
                            [ waited "2026-12-04T00:18:11.717Z" "2026-12-04T03:50:04.135Z" 425 429
                            , waited "2026-12-04T03:52:00.000Z" "2026-12-04T03:52:30.500Z" 2 529
                            ]
                    stopped <-
                        succeeded =<< hook hookBin repo "stop" (stoppedAfter repo Null [] Null waits)
                    quiet <- succeeded =<< hook hookBin repo "stop" (stoppedWith repo Null [])
                    observed <- eventsOf ["watchdog_wait"] repo run
                    (stopped, quiet, observed)
                        `shouldBe` ([], [], map ("watchdog_wait",) waits)

            it "logs the observations of a hook fired twice once" $ \repo -> do
                run <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                let wait =
                        object
                            [ "start_time" .= String "2026-12-04T00:18:11.717Z"
                            , "end_time" .= String "2026-12-04T00:20:04.135Z"
                            , "attempts" .= (3 :: Int)
                            , "http_response_status_code" .= (529 :: Int)
                            ]
                    twice input = replicateM_ 2 (succeeded =<< hook hookBin repo "stop" input)
                twice (stoppedAfter repo Null [] Null [wait])
                twice (sessionEndedFor repo "exited")
                map fst <$> eventsOf ["watchdog_wait", "session_ended"] repo run
                    `shouldReturn` ["watchdog_wait", "session_ended"]

            it "arms no sleeper without a run, logging nothing" $ \repo -> do
                armed <- state bin repo ["wake", "arm"]
                (armed.code, armed.err) `shouldBe` (1, ["no run here: no lead to wake"])

            it
                "arms the lead's sleeper and lets a fresh run's lead sleep, both listed in state show"
                $ \repo -> do
                    run <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                    armed <- state bin repo ["wake", "arm"]
                    checked <- state bin repo ["wake", "check"]
                    shown <- succeeded =<< state bin repo ["show"]
                    observed <- eventsOf ["wake_armed", "wake_checked"] repo run
                    ( (armed.code, armed.out)
                        , (checked.code, checked.out)
                        , [Text.dropWhile (/= 'w') line | line <- shown, "wake " `Text.isInfixOf` line]
                        , observed
                        )
                        `shouldBe` ( (0, ["wake armed: wakes the lead past 30m quiet"])
                                   , (0, ["wake checked: slept (recent), quiet 0m"])
                                   ,
                                       [ "wake armed: wakes the lead past 30m quiet"
                                       , "wake checked: slept (recent), quiet 0m"
                                       ]
                                   ,
                                       [ ("wake_armed", object ["after_seconds" .= (1800 :: Int)])
                                       ,
                                           ( "wake_checked"
                                           , object
                                                [ "decision" .= String "slept"
                                                , "reason" .= String "recent"
                                                , "quiet_seconds" .= (0 :: Int)
                                                ]
                                           )
                                       ]
                                   )

            it "runs each state sql load line the resume packet prints, each returning rows" $ \repo -> do
                _ <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                _ <-
                    succeeded =<< hook hookBin repo "spawn" (spawnedAs repo Null "Explore" "e7")
                _ <-
                    succeeded =<< hook hookBin repo "bind" (spawnResult repo Null "Explore" "e7")
                _ <-
                    succeeded
                        =<< hook
                            hookBin
                            repo
                            "handback"
                            (reportedBy repo (worker "e7" "Explore") (ready ""))
                _ <-
                    succeeded
                        =<< state bin repo ["note", "--topic", "traps", "--tier", "useful", "it's \"cold\""]
                for_ ["v1\n", "v2\n"] $ \text -> do
                    writeFile (repo.work </> "plan $1.md") text
                    succeeded
                        =<< state bin repo ["artifact", "plan $1.md", "--kind", "plan", "--tier", "core"]
                loads <- mapMaybe sqlLoaded <$> (succeeded =<< state bin repo ["resume"])
                -- Each through state sql itself: its rows, under its header.
                counts <-
                    traverse
                        ( \sql ->
                            subtract 1 . length <$> (succeeded =<< state bin repo ["sql", Text.unpack sql])
                        )
                        loads
                (length loads, counts) `shouldBe` (2, [1, 1])

            it
                "log the session of a run its state init made mid-session once, and its transcript at a handover"
                $ \repo -> do
                    Text.writeFile (transcriptOf repo) "{}\n"
                    run <-
                        initBound
                            bin
                            hookBin
                            repo
                            Null
                            repo
                            ["--notes", repo.notes, "--goal", "ship it"]
                    resumed <- succeeded =<< state bin repo ["init", "--notes", repo.notes]
                    _ <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "bind"
                                (ranShell repo Null ("state init --notes " <> repo.notes) resumed)
                    _ <-
                        succeeded =<< state bin repo contextHandover

                    logged <- eventsOf ["session_started", "artifact"] repo run
                    ( [field "source" payload | ("session_started", payload) <- logged]
                        , [ (field "artifact_kind" payload, field "location" payload >>= field "path")
                          | ("artifact", payload) <- logged
                          ]
                        )
                        `shouldBe` ( [Just "init"]
                                   , [(Just "transcript", Just (String (Text.pack (transcriptOf repo))))]
                                   )

            it "leave no event of a scripted session without its session id" $ \repo -> do
                -- The env STATE_SESSION as the Claude adapter's SessionStart exports it.
                let session = exporting "STATE_SESSION" "s1" repo
                run <-
                    initBound
                        bin
                        hookBin
                        session
                        Null
                        session
                        ["--notes", repo.notes, "--goal", "ship it"]
                _ <- succeeded =<< state bin session ["record", "fuel.set", "balanced"]
                _ <-
                    succeeded
                        =<< hook hookBin session "spawn" (spawnedAs session Null "Explore" "e1")
                _ <-
                    succeeded
                        =<< hook hookBin session "bind" (spawnResult session Null "Explore" "e1")
                _ <-
                    succeeded
                        =<< hook
                            hookBin
                            session
                            "handback"
                            (reportedBy session (worker "e1" "Explore") (ready ""))
                _ <-
                    succeeded =<< state bin session contextHandover

                rows <- storedRows repo run
                ( length rows > 5
                    , [ (kind, sessionId)
                      | (_, _, kind, _, sessionId, _, _, _) <- rows
                      , sessionId /= Just "s1"
                      ]
                    )
                    `shouldBe` (True, [])

        describe "name the directory a relayed successor starts in" $ do
            it "name where the run's lead was launched, a worktree apart from the run's" $ \repo -> do
                launched <- handedOverLaunchedApart bin hookBin repo

                relayed <- succeeded =<< state bin repo relaySuccessor

                relayed `shouldSatisfy` elem ("successor dir: " <> Text.pack launched.work)

            it "name the run's worktree once the launch worktree is gone" $ \repo -> do
                launched <- handedOverLaunchedApart bin hookBin repo
                git repo ["worktree", "remove", launched.work]

                relayed <- succeeded =<< state bin repo relaySuccessor

                relayed `shouldSatisfy` elem ("successor dir: " <> Text.pack repo.work)

            it
                "name a relay worktree of the launch's repo for a run in a repo of its own, the same at every restart"
                $ \repo -> do
                    (tenX, bridge, run) <- handedOverTenX bin hookBin repo
                    let relayDir = relayWorktreeOf repo run
                        named = "successor dir: " <> Text.pack relayDir

                    first <- succeeded =<< state bin tenX relaySuccessor
                    first `shouldSatisfy` elem named
                    -- The remote-control server removes the bridge worktree once its session ends.
                    git repo ["worktree", "remove", bridge.work]
                    _ <- resumedBy "s2" bin hookBin repo {work = relayDir} run
                    _ <- succeeded =<< state bin tenX contextHandover
                    second <- succeeded =<< state bin tenX relaySuccessor

                    second `shouldSatisfy` elem named
                    gitOut repo {work = relayDir} ["rev-parse", "--show-toplevel"]
                        `shouldReturn` (relayDir <> "\n")

            it "name the run's worktree, and why, where git adds no relay worktree" $ \repo -> do
                (tenX, _, run) <- handedOverTenX bin hookBin repo
                -- No origin: its fetch fails, and origin/main goes with it.
                git repo ["remote", "remove", "origin"]

                relayed <- succeeded =<< state bin tenX relaySuccessor

                let relayDir = Text.pack (relayWorktreeOf repo run)
                drop 3 relayed
                    `shouldBe` [ "relay worktree "
                                    <> relayDir
                                    <> " starts at the local origin/main, as its fetch failed: git fetch --quiet --no-write-fetch-head origin +refs/heads/main:refs/remotes/origin/main: fatal: 'origin' does not appear to be a git repository"
                               , "relay worktree "
                                    <> relayDir
                                    <> " not added: origin/main names no commit to start it at"
                               , "successor dir: " <> Text.pack tenX.work
                               ]

            it
                "start the relay worktree at the local origin/main where its fetch fails, and say so"
                $ \repo -> do
                    (tenX, _, run) <- handedOverTenX bin hookBin repo
                    -- An origin no fetch reaches, its remote-tracking main kept.
                    git repo ["remote", "set-url", "origin", repo.root </> "gone"]
                    local <- gitOut repo ["rev-parse", "origin/main"]

                    relayed <- succeeded =<< state bin tenX relaySuccessor

                    let relayDir = relayWorktreeOf repo run
                    relayed
                        `shouldSatisfy` any
                            ( Text.isPrefixOf
                                ( "relay worktree "
                                    <> Text.pack relayDir
                                    <> " starts at the local origin/main, as its fetch failed: "
                                )
                            )
                    relayed `shouldSatisfy` elem ("successor dir: " <> Text.pack relayDir)
                    gitOut repo {work = relayDir} ["rev-parse", "HEAD"] `shouldReturn` local

            it
                "start the relay worktree at origin's main as a fetch finds it, ahead of the local one"
                $ \repo -> do
                    (tenX, _, run) <- handedOverTenX bin hookBin repo
                    git repo ["commit", "-q", "--allow-empty", "-m", "ahead"]
                    git repo ["push", "-q", "origin", "HEAD:main"]
                    git repo ["update-ref", "refs/remotes/origin/main", "HEAD~1"]
                    ahead <- gitOut repo ["rev-parse", "HEAD"]

                    _ <- succeeded =<< state bin tenX relaySuccessor

                    let relayDir = relayWorktreeOf repo run
                    gitOut repo {work = relayDir} ["rev-parse", "HEAD"] `shouldReturn` ahead

            it
                "name the run's worktree of the launch's repo, never the bridge worktree it was launched in"
                $ \repo -> do
                    bridge <- bridgeWorktree repo
                    _ <-
                        initBound
                            bin
                            hookBin
                            bridge
                            Null
                            repo
                            ["--notes", repo.notes, "--goal", "ship it"]
                    _ <- succeeded =<< state bin repo contextHandover

                    relayed <- succeeded =<< state bin repo relaySuccessor

                    relayed `shouldSatisfy` elem ("successor dir: " <> Text.pack repo.work)

        describe "remove a run's relay worktree once the run is over, only if clean" $ do
            it "remove a clean one, the run ended from a repo of its own" $ \repo -> do
                (tenX, relayDir) <- relayedTenX bin hookBin repo

                _ <- succeeded =<< state bin tenX runStopped

                listed <- gitOut repo ["worktree", "list"]
                doesDirectoryExist relayDir `shouldReturn` False
                listed `shouldNotSatisfy` isInfixOf relayDir

            it "keep one holding an untracked file, and say why" $ \repo -> do
                (tenX, relayDir) <- relayedTenX bin hookBin repo
                writeFile (relayDir </> "notes.txt") "mine\n"

                said <- succeeded =<< state bin tenX runStopped

                said `shouldSatisfy` any (stays relayDir)
                doesDirectoryExist relayDir `shouldReturn` True

            it "keep one holding a staged change, and say why" $ \repo -> do
                (tenX, relayDir) <- relayedTenX bin hookBin repo
                writeFile (relayDir </> "new.txt") "staged\n"
                git repo {work = relayDir} ["add", "new.txt"]

                said <- succeeded =<< state bin tenX runStopped

                said `shouldSatisfy` any (stays relayDir)
                doesDirectoryExist relayDir `shouldReturn` True

            it "keep one holding only ignored files, and say why" $ \repo -> do
                (tenX, relayDir) <- relayedTenX bin hookBin repo
                writeFile (relayDir </> ".gitignore") ".gitignore\n*.log\n"
                writeFile (relayDir </> "build.log") "mine\n"

                said <- succeeded =<< state bin tenX runStopped

                said `shouldSatisfy` any (stays relayDir)
                doesFileExist (relayDir </> "build.log") `shouldReturn` True

            it "keep one holding a commit no branch reaches, and say why" $ \repo -> do
                (tenX, relayDir) <- relayedTenX bin hookBin repo
                git repo {work = relayDir} ["commit", "-q", "--allow-empty", "-m", "only here"]

                said <- succeeded =<< state bin tenX runStopped

                said `shouldSatisfy` any (stays relayDir)
                doesDirectoryExist relayDir `shouldReturn` True

            it "keep one another live run works in" $ \repo -> do
                (tenX, relayDir) <- relayedTenX bin hookBin repo
                _ <-
                    succeeded
                        =<< state
                            bin
                            repo {work = relayDir}
                            ["init", "--notes", relayDir, "--goal", "other"]

                said <- succeeded =<< state bin tenX runStopped

                said `shouldSatisfy` any (stays relayDir)
                doesDirectoryExist relayDir `shouldReturn` True

        describe "bind each agent to its run, wherever its hooks fire" $ do
            it
                "record the main session's worker spawn and hand-back in the run its init bound it to"
                $ \repo -> do
                    run <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                    _ <- succeeded =<< state bin repo ["record", "fuel.set", "balanced"]
                    _ <- succeeded =<< state bin repo ["record", "gather.research"]

                    said <- workerAt hookBin repo Null "w1"

                    said `shouldSatisfy` mentions ("run " <> run <> ": recorded event")
                    loggedTypes bin repo
                        `shouldReturnContaining` ["gather/research.spawned", "gather/research.handed_back"]

            it "record a 10x session's, whose run is outside the repo its hooks fire in" $ \repo -> do
                let tenX = repo.root </> "tenx"
                createDirectory tenX
                git repo {work = tenX} ["init", "-q"]
                run <-
                    initBound
                        bin
                        hookBin
                        repo
                        Null
                        repo {work = tenX}
                        ["--notes", tenX, "--flow", "10x"]
                _ <- succeeded =<< state bin repo {work = tenX} ["record", "gather.research"]

                said <- workerAt hookBin repo Null "w1"

                said `shouldSatisfy` mentions ("run " <> run <> ": recorded event")
                loggedTypes bin repo {work = tenX}
                    `shouldReturnContaining` ["gather/research.spawned", "gather/research.handed_back"]

            it
                "record a child engineer's worker spawn in its own run, not its parent's, at depth 1"
                $ \repo -> do
                    (engineer, w1) <- childEngineer bin hookBin repo
                    _ <- succeeded =<< state bin w1 ["record", "gather.research"]
                    before <- logLines bin repo

                    said <-
                        succeeded
                            =<< hook hookBin repo "spawn" (spawnedAs repo engineer "researcher" "w2")

                    after <- logLines bin repo
                    said `shouldSatisfy` mentions "gather/research.spawned"
                    loggedTypes bin w1 `shouldReturnContaining` ["gather/research.spawned"]
                    after `shouldBe` before

            it
                "record a depth-2 worker's hand-back made before its spawner's hook bound it, as a foreground one is"
                $ \repo -> do
                    (engineer, w1) <- childEngineer bin hookBin repo
                    _ <- succeeded =<< state bin w1 ["record", "gather.research"]
                    _ <-
                        succeeded
                            =<< hook hookBin repo "spawn" (spawnedAs repo engineer "researcher" "w2")

                    early <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "handback"
                                (reportedBy repo (worker "w2" "researcher") researched)
                    bound <-
                        succeeded
                            =<< hook hookBin repo "bind" (spawnResult repo engineer "researcher" "w2")

                    early `shouldBe` []
                    bound `shouldSatisfy` mentions "state: recorded"
                    loggedTypes bin w1
                        `shouldReturnContaining` ["gather/research.spawned", "gather/research.handed_back"]

            it
                "record a depth-2 worker's hand-back made after its spawner's hook bound it, as a background one is"
                $ \repo -> do
                    (engineer, w1) <- childEngineer bin hookBin repo
                    _ <- succeeded =<< state bin w1 ["record", "gather.research"]
                    _ <-
                        succeeded
                            =<< hook hookBin repo "spawn" (spawnedAs repo engineer "researcher" "w2")

                    _ <-
                        succeeded
                            =<< hook hookBin repo "bind" (spawnResult repo engineer "researcher" "w2")
                    back <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "handback"
                                (reportedBy repo (worker "w2" "researcher") researched)

                    back `shouldSatisfy` mentions "state: recorded"
                    loggedTypes bin w1
                        `shouldReturnContaining` ["gather/research.spawned", "gather/research.handed_back"]

            it
                "hold a child engineer's hand-back while its worker is at work, and hand it back once the worker returned"
                $ \repo -> do
                    (engineer, w1) <- childEngineer bin hookBin repo
                    _ <-
                        succeeded
                            =<< state bin w1 ["override", "await_ci", "the", "test", "starts", "here"]
                    _ <-
                        succeeded
                            =<< hook hookBin repo "spawn" (spawnedAs repo engineer "researcher" "r1")
                    _ <-
                        succeeded
                            =<< hook hookBin repo "bind" (spawnResult repo engineer "researcher" "r1")
                    before <- logLines bin repo

                    held <- succeeded =<< state bin w1 ["next"]
                    heldUp <- logLines bin repo
                    _ <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "handback"
                                (reportedBy repo (worker "r1" "researcher") researched)
                    released <- succeeded =<< state bin w1 ["next"]
                    after <- logLines bin repo

                    take 1 held
                        `shouldBe` [ "AWAIT worker researcher (spawned at event 5) - end your turn; its hand-back wakes you"
                                   ]
                    held
                        `shouldSatisfy` mentions
                            "state handback: researcher (spawned at event 5) is still at work - its hand-back is not recorded"
                    heldUp `shouldBe` before
                    take 1 released `shouldSatisfy` mentions "HANDBACK AWAIT ci"
                    after `shouldSatisfy` (> before)

            it
                "record a child engineer's own hand-back in its parent's log by its state call, its hand-back hook adding nothing"
                $ \repo -> do
                    (engineer, w1) <- childEngineer bin hookBin repo

                    _ <- succeeded =<< state bin w1 ["stop", "failed", "no", "access"]
                    once <- logLines bin repo
                    hooked <-
                        succeeded
                            =<< hook hookBin repo "handback" (reportedBy repo engineer "FAILED no access\n")
                    after <- logLines bin repo

                    loggedTypes bin repo `shouldReturnContaining` ["handed_back"]
                    (hooked, after) `shouldBe` ([], once)

            it
                "record a child engineer's handover in its parent's log, whose next resumes it as a fresh engineer"
                $ \repo -> do
                    (engineer, w1) <- childEngineer bin hookBin repo

                    said <-
                        succeeded
                            =<< state
                                bin
                                w1
                                ["handover", "--reason", "user", "--summary", "s", "--next", "go on"]
                    -- The hand-back the handover prints, recorded by the parent's hook.
                    let handback =
                            take 2 (drop 1 (dropWhile (not . Text.isPrefixOf "hand back these lines") said))
                    _ <-
                        succeeded
                            =<< hook hookBin repo "handback" (reportedBy repo engineer (Text.unlines handback))
                    advised <- succeeded =<< state bin repo ["next"]

                    loggedTypes bin repo `shouldReturnContaining` ["gone"]
                    take 1 advised
                        `shouldSatisfy` mentions "handed over (user): a fresh engineer with its spawn prompt"

        describe "route each agent's state calls to its run" $ do
            it
                "deny a child engineer's state call from its parent's checkout, naming the cd to its own worktree"
                $ \repo -> do
                    (engineer, w1) <- childEngineer bin hookBin repo
                    top <- Text.strip . Text.pack <$> gitOut w1 ["rev-parse", "--show-toplevel"]

                    said <-
                        succeeded =<< hook hookBin repo "route" (ranIn repo engineer "state next")

                    replyField "decision" said `shouldBe` Just "deny"
                    replyField "reason" said
                        `shouldSatisfy` maybe False (("fix: cd " <> top <> " && state next\n") `Text.isSuffixOf`)

            it "let a child engineer's state call run once it cds to its own worktree" $ \repo -> do
                (engineer, w1) <- childEngineer bin hookBin repo

                said <-
                    succeeded
                        =<< hook
                            hookBin
                            repo
                            "route"
                            (ranIn repo engineer ("cd " <> Text.pack w1.work <> " && state next"))

                said `shouldBe` []

            it "let an agent bound to no run call state anywhere" $ \repo -> do
                _ <- drive bin repo []

                said <-
                    succeeded
                        =<< hook hookBin repo "route" (ranIn repo (worker "e9" "engineer") "state next")

                said `shouldBe` []

        describe "hold a lead's writes until its run starts" $ do
            it "deny a typed /engineer's edit before its state init, naming the init" $ \repo -> do
                _ <- succeeded =<< hook hookBin repo "begin" (typed repo "engineer")

                said <- succeeded =<< hook hookBin repo "route" (edited repo Null)

                replyField "decision" said `shouldBe` Just "deny"
                replyField "reason" said
                    `shouldSatisfy` maybe
                        False
                        ( "fix: state init --notes \"/tmp/engineer-<owner>-<repo>-<slug>/\"\n"
                            `Text.isSuffixOf`
                        )

            it
                "deny a typed /engineer's edit in a worktree whose live run binds no session, naming the init that resumes it"
                $ \repo -> do
                    run <- startedRun bin repo
                    _ <- succeeded =<< hook hookBin repo "begin" (typed repo "engineer")

                    said <- succeeded =<< hook hookBin repo "route" (edited repo Null)

                    replyField "reason" said
                        `shouldSatisfy` maybe
                            False
                            ( ( "fix: state init --resume "
                                    <> run
                                    <> "  # takes run "
                                    <> run
                                    <> " over and binds this session; run state init alone: it binds you only when its call succeeds, and a piped or filtered init binds none\nfix: state init --notes \"/tmp/engineer-<owner>-<repo>-<slug>/\"  # a new run\n"
                              )
                                `Text.isSuffixOf`
                            )

            it
                "let a typed /engineer edit once the init the deny names resumed the live run and bound it"
                $ \repo -> do
                    run <- startedRun bin repo
                    _ <- succeeded =<< hook hookBin repo "begin" (typed repo "engineer")
                    let argv = ["--notes", repo.notes]
                        command = "cd " <> repo.work <> " && state init " <> unwords argv
                    printed <- succeeded =<< state bin repo ("init" : argv)
                    _ <- succeeded =<< hook hookBin repo "bind" (ranShell repo Null command printed)

                    said <- succeeded =<< hook hookBin repo "route" (edited repo Null)

                    (take 1 printed, said) `shouldBe` (["resumed " <> run], [])

            it
                "deny a typed /10x-engineer's commit before its state init, naming the 10x's init"
                $ \repo -> do
                    _ <- succeeded =<< hook hookBin repo "begin" (typed repo "10x-engineer")

                    said <-
                        succeeded =<< hook hookBin repo "route" (ranIn repo Null "git commit -m x")

                    replyField "decision" said `shouldBe` Just "deny"
                    replyField "reason" said
                        `shouldSatisfy` maybe False ("fix: state init --notes \"$PWD\" --flow 10x" `Text.isInfixOf`)

            it
                "deny the edit of a root session started as review-lead before its state init, naming the init of each flow it leads"
                $ \repo -> do
                    said <-
                        succeeded
                            =<< hook hookBin repo "route" (startedAs "review-lead" (edited repo Null))

                    replyField "decision" said `shouldBe` Just "deny"
                    replyField "reason" said
                        `shouldSatisfy` maybe
                            False
                            ( "fix: state init --notes \"/tmp/review-<owner>-<repo>-<slug>/\" --flow review --pr \"<pr-url>\"\n\
                              \fix: state init --notes \"/tmp/review-<owner>-<repo>-<slug>/\" --flow pr-review --pr \"<pr-url>\"\n"
                                `Text.isSuffixOf`
                            )

            it "let a root review-lead edit once its state init bound it" $ \repo -> do
                _ <-
                    initBound
                        bin
                        hookBin
                        repo
                        Null
                        repo
                        ["--notes", repo.notes, "--flow", "review", "--base", "main"]

                said <-
                    succeeded
                        =<< hook hookBin repo "route" (startedAs "review-lead" (edited repo Null))

                said `shouldBe` []

            it
                "let a root session started as a role that leads no flow edit, as OpenCode's build"
                $ \repo -> do
                    said <-
                        succeeded =<< hook hookBin repo "route" (startedAs "build" (edited repo Null))

                    said `shouldBe` []

            it "log the goal typed with /engineer as its run's goal, which the packet shows" $ \repo -> do
                _ <-
                    succeeded
                        =<< hook hookBin repo "begin" (typedWith repo "engineer" (String "fix  the build"))
                _ <- initBound bin hookBin repo Null repo ["--notes", repo.notes]

                resumed <- succeeded =<< state bin repo ["resume"]

                filter (Text.isPrefixOf "goal: ") resumed `shouldBe` ["goal: fix  the build"]

            it "log a spawned engineer's brief as its run's goal, which the packet shows" $ \repo -> do
                parent <- tenXAtFanOut bin repo
                _ <-
                    succeeded =<< hook hookBin repo "spawn" (spawnedAs repo Null "engineer" "e1")
                _ <-
                    succeeded =<< hook hookBin repo "bind" (spawnResult repo Null "engineer" "e1")
                w1 <- worktreeAt repo (repo.work </> ".claude" </> "worktrees" </> "w1") "w1"
                _ <-
                    initBound
                        bin
                        hookBin
                        repo
                        (worker "e1" "engineer")
                        w1
                        ["--notes", repo.root </> "n1", "--parent", Text.unpack parent, "--task", "t1"]

                resumed <- succeeded =<< state bin w1 ["resume"]

                filter (Text.isPrefixOf "goal: ") resumed `shouldBe` ["goal: state brief"]

            it "refuse a handover with no goal, then take it once the goal is logged" $ \repo -> do
                _ <- startedRun bin repo
                before' <- logLines bin repo

                refused <- state bin repo contextHandover
                after <- logLines bin repo
                _ <-
                    succeeded =<< state bin repo ["record", "instructed", "goal", "fix the build"]
                taken <- succeeded =<< state bin repo contextHandover

                ( refused.code
                    , filter (Text.isPrefixOf "fix: ") refused.err
                    , after
                    , drop 1 taken
                    )
                    `shouldBe` ( 2
                               , ["fix: state record instructed goal '<the user's request, word for word>'"]
                               , before'
                               , ["next: state next"]
                               )

            it
                "refuse an unreviewed context handover, showing the index, then take it by its fix line as written"
                $ \repo -> do
                    _ <- drive bin repo []
                    _ <-
                        succeeded =<< state bin repo ["record", "instructed", "goal", "fix the build"]
                    before' <- logLines bin repo

                    refused <-
                        state
                            bin
                            repo
                            [ "handover"
                            , "--reason"
                            , "context"
                            , "--summary"
                            , "it's half done"
                            , "--next"
                            , "go on"
                            ]
                    after <- logLines bin repo
                    taken <- case [fix | line <- refused.err, Just fix <- [Text.stripPrefix "fix: " line]] of
                        [fix] -> succeeded =<< shellLine bin repo fix
                        fixes -> fail ("not one fix line: " <> show fixes)

                    ( refused.code
                        , any (Text.isPrefixOf "core [") refused.err
                        , after
                        , any (Text.isPrefixOf "handover ") taken
                        )
                        `shouldBe` (2, True, before', True)

            it "let a typed /engineer edit and commit once its state init bound it" $ \repo -> do
                _ <- succeeded =<< hook hookBin repo "begin" (typed repo "engineer")
                _ <- initBound bin hookBin repo Null repo ["--notes", repo.notes]

                said <-
                    traverse
                        (succeeded <=< hook hookBin repo "route")
                        [edited repo Null, ranIn repo Null "git add . && git commit -m x"]

                said `shouldBe` [[], []]

            it "deny an unbound spawned engineer's push, pointing at its prompt's init line" $ \repo -> do
                said <-
                    succeeded
                        =<< hook
                            hookBin
                            repo
                            "route"
                            (ranIn repo (worker "e9" "engineer") "git push -u origin HEAD")

                replyField "decision" said `shouldBe` Just "deny"
                replyField "reason" said
                    `shouldSatisfy` maybe
                        False
                        ("fix: run the `state init` line in your prompt, as written\n" `Text.isSuffixOf`)

            it
                "deny a subagent's state init that would start a user's run, naming --parent, then --child with no parent run"
                $ \repo -> do
                    said <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "route"
                                ( ranIn
                                    repo
                                    (worker "e9" "engineer")
                                    ("state init --notes " <> Text.pack repo.notes)
                                )

                    replyField "decision" said `shouldBe` Just "deny"
                    replyField "reason" said
                        `shouldSatisfy` maybe
                            False
                            ( "fix: rerun it with --parent <run> from your brief, plus --task <id> under a fan-out; with no parent run, with --child\n"
                                `Text.isSuffixOf`
                            )

            it
                "let a subagent init with --child or --parent, and a top-level session with neither"
                $ \repo -> do
                    let notes = "state init --notes " <> Text.pack repo.notes
                    said <-
                        traverse
                            (succeeded <=< hook hookBin repo "route")
                            [ ranIn repo (worker "e9" "engineer") (notes <> " --child")
                            , ranIn repo (worker "e9" "engineer") (notes <> " --parent r1 --task t1")
                            , ranIn repo Null notes
                            ]

                    said `shouldBe` [[], [], []]

            it "never gate a plain session or an implementer" $ \repo -> do
                said <-
                    traverse
                        (succeeded <=< hook hookBin repo "route")
                        [ edited repo Null
                        , ranIn repo Null "git commit -m x"
                        , edited repo (worker "i1" "implementer")
                        ]

                said `shouldBe` [[], [], []]

        describe "tell how work begins" $ do
            let twoSlices =
                    Record ["fuel.set", "balanced"]
                        : toSliceStep
                            <> [ Slicing ["add", "s1", "Build", "one"]
                               , Slicing ["add", "s2", "Build", "two"]
                               , Record ["slice.done"]
                               ]
                sliceBrief repo slice = succeeded =<< state bin repo ["brief", "implementer", "--slice", slice]
                spawnSlice repo agent brief =
                    succeeded
                        =<< hook
                            hookBin
                            repo
                            "spawn"
                            (spawnedWith repo "implementer" agent (Text.unlines brief))
                begin repo agent =
                    replyField "context"
                        <$> ( succeeded
                                =<< hook hookBin repo "begin" (agentStarted repo (worker agent "implementer"))
                            )
                beginPrompted repo agent brief =
                    replyField "context"
                        <$> ( succeeded
                                =<< hook
                                    hookBin
                                    repo
                                    "begin"
                                    (agentStarted repo (workerPrompted agent "implementer" (Text.unlines brief)))
                            )
            it "tell a spawned engineer its run starts at its prompt's init line" $ \repo -> do
                said <-
                    succeeded
                        =<< hook hookBin repo "begin" (agentStarted repo (worker "e1" "engineer"))

                replyField "context" said
                    `shouldSatisfy` maybe False ("the `state init` line" `Text.isInfixOf`)

            it
                "give two implementers spawned one at a time each its own slice, kept when one resumes"
                $ \repo -> do
                    _ <- drive bin repo twoSlices
                    [one, two] <- traverse (sliceBrief repo) ["s1", "s2"]

                    _ <- spawnSlice repo "i1" one
                    first <- begin repo "i1"
                    _ <- spawnSlice repo "i2" two
                    resumed <- begin repo "i1"
                    second <- begin repo "i2"

                    [first, resumed, second] `shouldBe` map (Just . Text.unlines) [one, one, two]

            it
                "give each of two implementers started while both slices are open its own slice, by its prompt"
                $ \repo -> do
                    _ <- drive bin repo twoSlices
                    [one, two] <- traverse (sliceBrief repo) ["s1", "s2"]
                    _ <- spawnSlice repo "i1" one
                    _ <- spawnSlice repo "i2" two

                    second <- beginPrompted repo "i2" two
                    first <- beginPrompted repo "i1" one

                    [first, second] `shouldBe` map (Just . Text.unlines) [one, two]

            it
                "deny a foreground implementer's hand-back with no token to the implementer, its start bound by its prompt"
                $ \repo -> do
                    _ <- drive bin repo twoSlices
                    [one, two] <- traverse (sliceBrief repo) ["s1", "s2"]
                    _ <- spawnSlice repo "i1" one
                    _ <- spawnSlice repo "i2" two
                    _ <- beginPrompted repo "i1" one

                    said <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "handback"
                                ( reportedBy
                                    repo
                                    (workerPrompted "i1" "implementer" (Text.unlines one))
                                    "Done, all green.\n"
                                )

                    replyField "decision" said `shouldBe` Just "deny"
                    replyField "reason" said
                        `shouldSatisfy` maybe False ("Hand back again" `Text.isInfixOf`)

            it "tell a typed /engineer it begins with state" $ \repo -> do
                said <- succeeded =<< hook hookBin repo "begin" (typed repo "engineer")

                replyField "context" said
                    `shouldSatisfy` maybe False ("`state init ...`" `Text.isInfixOf`)

-- | The lead's stop of its run, which ends it.
runStopped :: [String]
runStopped = ["stop", "failed", "no", "access"]

-- | The line telling the worktree at this path stays, and why.
stays :: FilePath -> Text -> Bool
stays dir = (("worktree " <> Text.pack dir <> " stays: ") `Text.isPrefixOf`)
