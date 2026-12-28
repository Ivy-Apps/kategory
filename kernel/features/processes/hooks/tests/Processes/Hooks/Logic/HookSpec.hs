module Processes.Hooks.Logic.HookSpec (spec) where

import App.Next (Readiness (..))
import Data.Aeson (
    Object,
    Value (..),
    eitherDecode,
    eitherDecodeFileStrict,
    encode,
    object,
    toJSON,
    (.=),
 )
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isSpace)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (DiffTime, UTCTime (..), fromGregorian)
import Engine.Graph.Flow (AgentRole (..))
import Engine.Graph.Graph (Node (..), OpenGraph (..), Place (..))
import Engine.Graph.Step (StateName (..), stepName)
import Engine.Run.Stored.Child (Stop (..), StopCause (Gave), StopReason (..))
import Engine.Run.Stored.Event (
    EngineEvent (Restarted, SpanEnded, SpanStarted, Stopped, Voided),
    Session (..),
 )
import Engine.Run.Stored.Span (
    Checkout (..),
    Harness (..),
    Model (..),
    ModelId (..),
    Provider (..),
    Response (..),
    SpanEnding (..),
    SpanOrigin (..),
    SpanStart (..),
    Usage (..),
    unreported,
 )
import Engine.Testlib.ChildGen (childOf)
import Facts.Gaps.Data.Stored.Gap (GapArea (..))
import Facts.Review.Data.Stored.Step.Review (Outcome (..))
import Facts.Usage.Data.Stored.Usage (Reported (..))
import Facts.Usage.Data.Stored.Usage qualified as Usage
import Facts.Workgraph.Api (WorkgraphEvent (Spawned))
import Facts.Workgraph.Data.Stored.Step.Build (Outcome (..), Sing (Refactor))
import Hedgehog (evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Chief.Data.Stored.Event (Recipient (..))
import Processes.Handbacks.Data.Stored.Refusal (
    Refusal (NoToken),
    RefusalCase (..),
 )
import Processes.Handbacks.Logic.Handback (
    LoggedLine,
    lineEvent,
    loggedLines,
    tokenWords,
 )
import Processes.Handover.Data.Stored.SelfResume (
    SelfResume (DrainFinished),
    Tokens (..),
 )
import Processes.Hooks.Data.Stored.Denial (
    Denial (..),
    DeniedCall (..),
    Denier (..),
    GuardName (..),
    RuleName (..),
    ToolCallId (..),
    ToolName (..),
    Verdict (..),
 )
import Processes.Hooks.Data.Stored.Observation (
    ErrorKind (..),
    Observation (CallDenied, HandbackRefused),
    SessionEndReason (..),
    WatchdogWait,
 )
import Processes.Hooks.Logic.Binding (SpanLink (..), slotOf)
import Processes.Hooks.Logic.Hook
import Run.Event (
    Envelope (..),
    Event (Observed, OfEngine, OfWorkgraph, Took),
    Source (..),
    stepTook,
 )
import Run.State (RunState (..))
import Run.Table (Steps, agentRoles)
import Run.Testlib.LogLines (fuelSet, inSession, line, logOf, started)
import Run.Testlib.ObservationGen (aWait)
import Run.Testlib.Outcomes (pickOf)
import Run.Testlib.RunGen (
    architectGraph,
    g,
    loadSteps,
    loadStepsWith,
    reviewGraph,
    runAt,
    spawnedIn,
    tenXAt,
 )
import Run.Testlib.SessionGen (sessionBegun)
import Shared.Stored.Artifact (absPath)
import Shared.Stored.FlowName (LedFlow (TenX))
import Shared.Stored.Fuel (Fuel (Balanced))
import Shared.Stored.Id (
    AgentId (..),
    Digest (..),
    Key (..),
    SessionId (..),
    SpanId (..),
 )
import Shared.Stored.QId (QId (..))
import Shared.Stored.StepArtifact (Branch (..), DraftPr (..), Url (..))
import Shared.Stored.Text (flattened, parseVerbatim, verbatimText)
import Shared.Stored.Trigger (Trigger (..))
import Shared.Testlib.Spelled (oneLine, run, runId)
import Shared.Testlib.TaskFixtures (commit, plainTask)
import System.Environment (getEnv)
import Test.Hspec (
    Spec,
    describe,
    expectationFailure,
    it,
    runIO,
    shouldBe,
    shouldNotBe,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the hooks" $ do
    steps <- runIO loadSteps
    vocabulary <-
        runIO
            ( either fail pure
                =<< eitherDecodeFileStrict @Vocabulary
                =<< getEnv "HOOK_VOCABULARY"
            )

    describe "reading an event" $ do
        it "reads a subagent's hand-back, its agent and its input" $
            parseHookEvent
                (beforeTool "handback" fixer (object ["message" .= ("READY" :: Text)]))
                `shouldBe` Right
                    ( BeforeTool
                        (called (Just fixerAgent))
                        HandbackTool
                        Nothing
                        (message "READY")
                        Nothing
                        unreported
                        ByAgentCall
                        EarlierAllowed
                    )

        it "reads a spawn's model, its input.model with the provider of it" $
            parseHookEvent
                ( withField "provider_name" "deepseek"
                    . beforeTool "delegate" Null
                    . Object
                    $ KeyMap.insert "model" "deepseek-v4" spawnInput
                )
                `shouldBe` Right
                    ( BeforeTool
                        (called Nothing)
                        Delegate
                        Nothing
                        (KeyMap.insert "model" "deepseek-v4" spawnInput)
                        (Just (Model "deepseek-v4" (Just (Provider "deepseek"))))
                        unreported
                        ByAgentCall
                        EarlierAllowed
                    )

        it "reads a beforeTool's provider left out or null as none" $
            map
                (fmap providerOf . parseHookEvent)
                [ without "provider_name" leadSpawns
                , withNull "provider_name" leadSpawns
                ]
                `shouldBe` replicate 2 (Right Nothing)

        it "refuses a beforeTool's provider that names no input.model" $
            parseHookEvent (withField "provider_name" "deepseek" leadSpawns)
                `shouldSatisfy` isLeft

        it "reads who made a call: the spawner by the wire's origin, else the agent" $
            map
                (fmap originOf . parseHookEvent)
                [ withField "origin" "spawner" leadSpawns
                , withField "origin" "agent" leadSpawns
                , without "origin" leadSpawns
                , withNull "origin" leadSpawns
                ]
                `shouldBe` map (Right . Just) [BySpawnerTool, ByAgentCall, ByAgentCall, ByAgentCall]

        it "never reads the spawner's origin off the call's own input" $
            ( fmap originOf
                . parseHookEvent
                . without "origin"
                . beforeTool "delegate" Null
                . Object
                $ KeyMap.insert "origin" "spawner" spawnInput
            )
                `shouldBe` Right (Just ByAgentCall)

        it "refuses an origin it does not know" $
            parseHookEvent (withField "origin" "plugin" leadSpawns)
                `shouldSatisfy` isLeft

        it
            "reads a call an earlier hook denied, one an older adapter sends as allowed so far"
            $ map
                (fmap earlierOf . parseHookEvent)
                [ withBool "denied" True leadSpawns
                , withBool "denied" False leadSpawns
                , without "denied" leadSpawns
                , withNull "denied" leadSpawns
                ]
                `shouldBe` map
                    (Right . Just)
                    [EarlierDenied, EarlierAllowed, EarlierAllowed, EarlierAllowed]

        it "refuses a denied that is no boolean" $
            parseHookEvent (withField "denied" "yes" leadSpawns)
                `shouldSatisfy` isLeft

        it "reads the lead, whose agent is null" $
            parseHookEvent (sessionStart "startup")
                `shouldBe` Right
                    (SessionStart (called Nothing) (claudeOpened Startup))

        it "reads the role the lead was started as, its lead_role" $
            (.caller) . callOf
                <$> parseHookEvent (withField "lead_role" "review-lead" (sessionStart "startup"))
                `shouldBe` Right (Root (Just (AgentRole "review-lead")))

        it
            "refuses a subagent's event naming a lead_role, and one with no lead_role key"
            $ map
                parseHookEvent
                [ withField "lead_role" "review-lead" (beforeTool "handback" fixer (object []))
                , without "lead_role" (sessionStart "startup")
                ]
                `shouldSatisfy` all isLeft

        it "reads an empty session as none" $
            parseHookEvent (withField "session" "" (sessionStart "startup"))
                `shouldBe` Right
                    ( SessionStart
                        ( Call
                            Nothing
                            "/w"
                            (Root Nothing)
                            (Harness "claude-code")
                            (absPath transcriptFile)
                            (absPath "/w")
                        )
                        (claudeOpened Startup)
                    )

        it "reads a session start that names no transcript, launch dir or model" $
            parseHookEvent
                ( withNull "request_model"
                    . withNull "provider_name"
                    . withNull "transcript_path"
                    . withNull "launch_dir"
                    . withField "harness" "opencode"
                    $ sessionStart "resume"
                )
                `shouldBe` Right
                    ( SessionStart
                        ( Call
                            (Just (SessionId "s"))
                            "/w"
                            (Root Nothing)
                            (Harness "opencode")
                            Nothing
                            Nothing
                        )
                        (Opened Resumed Nothing)
                    )

        it "reads a session start's provider left out as none" $
            parseHookEvent (without "provider_name" (sessionStart "startup"))
                `shouldBe` Right
                    ( SessionStart
                        (called Nothing)
                        (Opened Startup (Just (Model "claude-opus-5-5" Nothing)))
                    )

        it "refuses a session start's provider that names no model" $
            parseHookEvent (withNull "request_model" (sessionStart "startup"))
                `shouldSatisfy` isLeft

        it "refuses a session start that leaves its model key out" $
            parseHookEvent (without "request_model" (sessionStart "startup"))
                `shouldSatisfy` isLeft

        it "refuses a session start whose transcript path is not absolute" $
            parseHookEvent
                (withField "transcript_path" "p/s.jsonl" (sessionStart "startup"))
                `shouldSatisfy` isLeft

        it "reads the directory the session was launched in, not the caller's" $
            ( (.launchDir) . callOf
                <$> parseHookEvent (withField "cwd" "/w/sub" (sessionStart "startup"))
            )
                `shouldBe` Right (absPath "/w")

        it "refuses a session start whose launch dir is not absolute" $
            parseHookEvent (withField "launch_dir" "w" (sessionStart "startup"))
                `shouldSatisfy` isLeft

        it "refuses a session start that names no launch dir key" $
            parseHookEvent (without "launch_dir" (sessionStart "startup"))
                `shouldSatisfy` isLeft

        it "refuses a session start that names no harness" $
            parseHookEvent (without "harness" (sessionStart "startup"))
                `shouldSatisfy` isLeft

        it "refuses a session start whose harness is empty" $
            parseHookEvent (withField "harness" "" (sessionStart "startup"))
                `shouldSatisfy` isLeft

        it "keeps the session as its run logs it, its source by the hook's own word" $
            sessionOf (called Nothing) (claudeOpened Resumed)
                `shouldBe` Session
                    { harness = Harness "claude-code"
                    , transcript = absPath transcriptFile
                    , launchDir = absPath "/w"
                    , trigger = ByHarness Resumed
                    , model = Just claudeModel
                    }

        it
            "names the subagent whose state init binds a run's session, as a child run's lead"
            $ ( (.trigger)
                    <$> initSession
                        ( called
                            (Just (Agent (Just (AgentId "a1")) (Just (AgentRole "engineer")) Nothing))
                        )
                        Nothing
                        []
              )
                `shouldBe` Just (ByInit (Just (AgentId "a1")))

        it
            "binds a session after a subagent's bind only when the subagent is another session's"
            $ do
                let resumedAfter session =
                        (.trigger)
                            <$> initSession
                                (called Nothing)
                                Nothing
                                [ inSession (SessionId "s") (line 1 (sessionBegun (ByInit Nothing)))
                                , inSession session (line 2 (sessionBegun (ByInit (Just (AgentId "a1")))))
                                ]

                map resumedAfter [SessionId "s", SessionId "s0"]
                    `shouldBe` [Nothing, Just (ByInit Nothing)]

        it "reads a subagent's start, by its agent" $
            parseHookEvent (agentStart "engineer")
                `shouldBe` Right
                    ( AgentStart
                        ( called
                            (Just (Agent (Just (AgentId "a1")) (Just (AgentRole "engineer")) Nothing))
                        )
                    )

        it "reads a subagent's prompt, none when left out or null" $
            map
                (fmap (fmap (.prompt) . (.agent) . callOf) . parseHookEvent . agentStartWith)
                [ []
                , [("prompt", Null)]
                , [("prompt", String "Fuel: Low\nFix the parser.")]
                ]
                `shouldBe` [ Right (Just Nothing)
                           , Right (Just Nothing)
                           , Right (Just (Just "Fuel: Low\nFix the parser."))
                           ]

        it
            "reads a typed prompt's expansion, by the skill it names, with the words typed after it"
            $ map
                parseHookEvent
                [ promptExpansion "10x-engineer" (String "fix  the build\nnow")
                , promptExpansion "engineer" Null
                ]
                `shouldBe` [ Right
                                (PromptExpansion (called Nothing) "10x-engineer" (Just "fix  the build\nnow"))
                           , Right (PromptExpansion (called Nothing) "engineer" Nothing)
                           ]

        it "reads an agent's stop, with the agents still running" $
            map parseHookEvent [agentStop fixer ["a1", "b2"], agentStop Null []]
                `shouldBe` [ Right
                                ( AgentStop
                                    (called (Just fixerAgent))
                                    [AgentId "a1", AgentId "b2"]
                                    unreported
                                    Nothing
                                    []
                                    noRequests
                                )
                           , Right (AgentStop (called Nothing) [] unreported Nothing [] noRequests)
                           ]

        it "reads an agent's stop with the closing message it left" $
            parseHookEvent (agentStopSaying fixer "Done: the build passes")
                `shouldBe` Right
                    ( AgentStop
                        (called (Just fixerAgent))
                        []
                        unreported
                        (Just "Done: the build passes")
                        []
                        noRequests
                    )

        it
            "ignores the summed usage an older adapter still sends: v_usage sums the requests"
            $ parseHookEvent
                ( edited
                    (KeyMap.insert "usage" (object ["input_tokens" .= (1200 :: Int)]))
                    (agentStop Null [])
                )
                `shouldBe` parseHookEvent (agentStop Null [])

        it
            "reads the model that answered an agent's stop or hand-back, none when left out or null, an empty one refused"
            $ map
                (either (const Nothing) answeredBy . parseHookEvent)
                [ withModel (String "claude-opus-4-5") (agentStop Null [])
                , withModel (String "claude-opus-4-5") (beforeTool "handback" Null (object []))
                , agentStop Null []
                , withModel Null (agentStop Null [])
                , withModel (String "") (agentStop Null [])
                ]
                `shouldBe` [ Just (Just (ModelId "claude-opus-4-5"))
                           , Just (Just (ModelId "claude-opus-4-5"))
                           , Just Nothing
                           , Just Nothing
                           , Nothing
                           ]

        it "refuses an agent's stop that names no final message, not even null" $
            parseHookEvent (without "final_message" (agentStop Null []))
                `shouldSatisfy` isLeft

        it
            "reads an agent's stop with the watchdog's waits in its last turn, oldest first"
            $ parseHookEvent
                (agentStopWaiting [Object rateLimitedWire, Object overloadedWire])
                `shouldBe` Right
                    ( AgentStop
                        (called Nothing)
                        []
                        unreported
                        Nothing
                        [rateLimited, overloaded]
                        noRequests
                    )

        it
            "refuses an agent's stop with no waits, or a wait no attempt made or ending before it starts"
            $ map
                parseHookEvent
                [ without "waits" (agentStop Null [])
                , agentStopWaiting [Object (KeyMap.insert "attempts" (Number 0) rateLimitedWire)]
                , agentStopWaiting
                    [Object (KeyMap.insert "end_time" "2026-12-04T00:18:11.716Z" rateLimitedWire)]
                , agentStopWaiting
                    [Object (KeyMap.insert "start_time" "2026-12-04T00:18:11Z" rateLimitedWire)]
                ]
                `shouldSatisfy` all isLeft

        it
            "reads the requests an agent's stop reports, a hook's and a plugin's, in their own counts"
            $ requestsIn (agentStopRequesting (toJSON [hookRequestWire, pluginRequestWire]))
                `shouldBe` Just (Requests [hookRequest, pluginRequest] 0)

        it "reads no requests from a stop that names them null" $
            requestsIn (agentStopRequesting Null) `shouldBe` Just noRequests

        it "drops and counts each request it cannot read, keeping the rest" $
            requestsIn
                ( agentStopRequesting
                    ( toJSON
                        [ KeyMap.delete "request_id" hookRequestWire
                        , KeyMap.insert "source" "otel" hookRequestWire
                        , KeyMap.insert "effort" "high" pluginRequestWire
                        , KeyMap.insert "output_tokens" (Number (-1)) hookRequestWire
                        , KeyMap.delete "cache_write_input_tokens" hookRequestWire
                        , hookRequestWire
                        ]
                    )
                )
                `shouldBe` Just (Requests [hookRequest] 5)

        it "refuses an agent's stop whose requests are no list" $
            parseHookEvent (agentStopRequesting (String "req_011CVabc"))
                `shouldSatisfy` isLeft

        it "reads an agent's failed request, of its kind, with the harness's text" $
            map
                parseHookEvent
                [ agentError fixer "invalid_request" "no such model"
                , agentError Null "rate_limited" ""
                ]
                `shouldBe` [ Right
                                ( AgentError
                                    (called (Just fixerAgent))
                                    InvalidRequest
                                    "no such model"
                                )
                           , Right (AgentError (called Nothing) RateLimited "")
                           ]

        it "refuses an agent error of a kind the vocabulary has not, or with no detail" $
            map
                parseHookEvent
                [ agentError fixer "rate_limit" ""
                , withNull "detail" (agentError fixer "unknown" "")
                ]
                `shouldSatisfy` all isLeft

        it "reads a session's end and why" $
            parseHookEvent (sessionEnded "cleared")
                `shouldBe` Right (SessionEnded (called Nothing) EndedByClear Nothing)

        it "reads a session's end with its main agent's context peak" $
            parseHookEvent
                ( edited
                    (KeyMap.insert "context_peak_tokens" (Number 180000))
                    (sessionEnded "exited")
                )
                `shouldBe` Right (SessionEnded (called Nothing) EndedByExit (Just 180000))

        it "refuses a session end that leaves its context peak out" $
            parseHookEvent (without "context_peak_tokens" (sessionEnded "exited"))
                `shouldSatisfy` isLeft

        it "refuses a session end of a reason the vocabulary has not" $
            map (parseHookEvent . sessionEnded) ["logout", "closed_by_chief"]
                `shouldSatisfy` all isLeft

        it
            "reads a guard's denial of a shell call: its command, the guard's name and own reason"
            $ parseHookEvent (toolDenied fixer deniedPush byWaitGuard)
                `shouldBe` Right
                    ( ToolDenied
                        (called (Just fixerAgent))
                        (Just (ToolCallId "toolu_1"))
                        (ShellCall "git push origin main")
                        (Guard (GuardName "wait-guard"))
                        "its own text"
                    )

        it "reads a denied call of any other tool by the harness's own name of it" $
            parseHookEvent (withNull "call" (toolDenied Null deniedFetch byWaitGuard))
                `shouldBe` Right
                    ( ToolDenied
                        (called Nothing)
                        Nothing
                        (OtherCall (ToolName "WebFetch"))
                        (Guard (GuardName "wait-guard"))
                        "its own text"
                    )

        it "reads each verdict of a reviewer, a denial with its rule or none" $
            map
                (parseHookEvent . toolDenied Null deniedPush)
                [ byReviewer ["verdict" .= String "denied", "rule" .= String "Push To Main"]
                , byReviewer ["verdict" .= String "denied", "rule" .= Null]
                , byReviewer ["verdict" .= String "no_verdict"]
                , byReviewer ["verdict" .= String "unavailable"]
                ]
                `shouldBe` map
                    ( \verdict ->
                        Right
                            ( ToolDenied
                                (called Nothing)
                                (Just (ToolCallId "toolu_1"))
                                (ShellCall "git push origin main")
                                (Reviewer verdict)
                                "its own text"
                            )
                    )
                    [ Denied (Just (RuleName "Push To Main"))
                    , Denied Nothing
                    , NoVerdict
                    , Unavailable
                    ]

        it "refuses an unknown denier, verdict or denied call, or one short of a field" $
            map
                parseHookEvent
                [ toolDenied Null deniedPush (object ["type" .= String "person"])
                , toolDenied Null deniedPush (object ["type" .= String "guard"])
                , toolDenied Null deniedPush (byReviewer ["verdict" .= String "allowed"])
                , toolDenied Null deniedPush (byReviewer ["verdict" .= String "denied"])
                , toolDenied Null (object ["type" .= String "read"]) byWaitGuard
                , toolDenied Null (object ["type" .= String "shell"]) byWaitGuard
                , toolDenied Null (object ["type" .= String "other"]) byWaitGuard
                , without "call" (toolDenied Null deniedPush byWaitGuard)
                , without "reason" (toolDenied Null deniedPush byWaitGuard)
                ]
                `shouldSatisfy` all isLeft

        it "refuses an agent's stop that lists no agents running" $
            parseHookEvent (wire Null [("event", "agentStop")])
                `shouldSatisfy` isLeft

        it "refuses a prompt expansion that names no skill" $
            parseHookEvent (wire Null [("event", "promptExpansion")])
                `shouldSatisfy` isLeft

        it "refuses an unknown event, tool or source" $
            map
                parseHookEvent
                [ withField "event" "teardown" (sessionStart "startup")
                , beforeTool "teleport" Null (object [])
                , sessionStart "reboot"
                ]
                `shouldSatisfy` all isLeft

        it "reads an afterTool's input and output" $
            parseHookEvent (encodeObject (afterToolFields "delegate"))
                `shouldBe` Right
                    ( AfterTool
                        (called (Just reviewLead))
                        Delegate
                        Nothing
                        KeyMap.empty
                        (String "ok")
                        Nothing
                    )

        it "refuses an afterTool with no output, as the contract requires one" $
            parseHookEvent (encodeObject (KeyMap.delete "output" (afterToolFields "shell")))
                `shouldSatisfy` isLeft

        it "names the events, tools and sources of vocabulary.json, in its order" $ do
            map
                (fmap eventOf . parseHookEvent . event)
                (vocabulary Map.! "events")
                `shouldBe` map
                    Right
                    [ "sessionStart"
                    , "beforeTool"
                    , "afterTool"
                    , "agentStart"
                    , "promptExpansion"
                    , "agentStop"
                    , "agentError"
                    , "sessionEnded"
                    , "toolDenied"
                    ]
            map
                (\name -> toolOf <$> parseHookEvent (beforeTool name Null (object [])))
                (vocabulary Map.! "tools")
                `shouldBe` map (Right . Just) [minBound .. maxBound]
            map
                (fmap sourceOf . parseHookEvent . sessionStart)
                (vocabulary Map.! "sources")
                `shouldBe` map (Right . Just) [minBound .. maxBound]
            map
                (\name -> errorOf <$> parseHookEvent (agentError fixer name ""))
                (vocabulary Map.! "errors")
                `shouldBe` map (Right . Just) [minBound .. maxBound]
            map
                (fmap reasonOf . parseHookEvent . sessionEnded)
                (vocabulary Map.! "endReasons")
                `shouldBe` map (Right . Just) [minBound .. EndedOtherwise]

    describe "what a hook asks of the run" $ do
        it "resumes for the lead, and for an agent no flow knows" $
            map
                ( \agent ->
                    wants
                        steps
                        ResumeHook
                        (SessionStart (called agent) (claudeOpened Startup))
                )
                [Nothing, Just (Agent Nothing (Just (AgentRole "engineer")) Nothing)]
                `shouldBe` [ Right (Just (Asks (ResumeRun (claudeOpened Startup))))
                           , Right (Just (Asks (ResumeRun (claudeOpened Startup))))
                           ]

        it
            "starts a subagent's spawn's span, and nothing at one its call does not name in full"
            $ [ wants
                    steps
                    SpawnHook
                    (spawns (Just reviewLead) toolCall input ByAgentCall EarlierAllowed)
              | (toolCall, input) <-
                    [ (Just spawnCall, spawnInput)
                    , (Nothing, spawnInput)
                    , (Just spawnCall, KeyMap.delete "prompt" spawnInput)
                    ]
              ]
                `shouldBe` [ Right (Just (Asks (StartsSpan explored)))
                           , Right Nothing
                           , Right Nothing
                           ]

        it "starts no span for a subagent's spawn an earlier hook denied" $
            wants
                steps
                SpawnHook
                (spawns (Just reviewLead) (Just spawnCall) spawnInput ByAgentCall EarlierDenied)
                `shouldBe` Right Nothing

        it "reads the role the lead spawns, and the span its call starts" $
            [ wants
                steps
                SpawnHook
                ( BeforeTool
                    (called Nothing)
                    Delegate
                    toolCall
                    input
                    model
                    unreported
                    ByAgentCall
                    EarlierAllowed
                )
            | (toolCall, input, model) <-
                [ (Nothing, implementerInput, Nothing)
                ,
                    ( Just spawnCall
                    , KeyMap.insert "model" "opus" spawnInput
                    , Just (Model "opus" (Just (Provider "anthropic")))
                    )
                ]
            ]
                `shouldBe` map
                    (Right . Just . Asks)
                    [ SpawnRole (Just (AgentRole "implementer")) Nothing ByAgentCall EarlierAllowed
                    , SpawnRole
                        (Just (AgentRole "Explore"))
                        ( Just
                            ( Spawn
                                spawnCall
                                (AgentRole "Explore")
                                "find the hooks"
                                (Just (Model "opus" (Just (Provider "anthropic"))))
                            )
                        )
                        ByAgentCall
                        EarlierAllowed
                    ]

        it "tells the run who made the lead's spawn call" $
            wants
                steps
                SpawnHook
                (spawns Nothing Nothing implementerInput BySpawnerTool EarlierAllowed)
                `shouldBe` ( Right . Just . Asks $
                                SpawnRole (Just (AgentRole "implementer")) Nothing BySpawnerTool EarlierAllowed
                           )

        it
            "tells the run an earlier hook denied the lead's spawn, as it may still refuse it"
            $ wants
                steps
                SpawnHook
                (spawns Nothing Nothing implementerInput ByAgentCall EarlierDenied)
                `shouldBe` ( Right . Just . Asks $
                                SpawnRole (Just (AgentRole "implementer")) Nothing ByAgentCall EarlierDenied
                           )

        it "records a step runner's hand-back in its run, any other's in its span alone" $
            [ wants steps HandbackHook (handsBack (Just agent) (message "READY"))
            | agent <-
                [ reviewLead
                , Agent (Just (AgentId "a2")) (Just (AgentRole "checker")) Nothing
                , agentOf "engineer"
                ]
            ]
                `shouldBe` map
                    (Right . Just . Asks)
                    [ HandedBack "READY" reviewLead (AgentRole "review-lead") tokens
                    , SpanHandback "READY" tokens
                    , SpanHandback "READY" tokens
                    ]

        it
            "ends the stopping agent with the agents still running, the lead by its own key"
            $ [ wants
                    steps
                    StopHook
                    ( AgentStop
                        (called (Just reviewLead))
                        [AgentId "a2"]
                        tokens
                        (Just "done")
                        []
                        madeOne
                    )
              , wants
                    steps
                    StopHook
                    (AgentStop (called Nothing) [] unreported Nothing [rateLimited] noRequests)
              ]
                `shouldBe` map
                    (Right . Just . Ends)
                    [ Stops (AgentKey (AgentId "a2")) [AgentId "a2"] tokens (Just "done") [] madeOne
                    , Stops Main [] unreported Nothing [rateLimited] noRequests
                    ]

        it "ends the agent a stop call names, and nothing at another tool" $
            [ wants
                steps
                StopHook
                ( AfterTool
                    (called Nothing)
                    tool
                    Nothing
                    (KeyMap.fromList [("task_id", String "c1")])
                    (object [])
                    Nothing
                )
            | tool <- [StopAgent, Shell]
            ]
                `shouldBe` [Right (Just (Ends (StopsAgent (AgentId "c1")))), Right Nothing]

        it "takes the lead's message to a session that took it, and no other call" $ do
            let input = KeyMap.fromList [("to", String "uds:/s2"), ("message", String "go on")]
                taken = object ["msg_id" .= ("m1" :: Text)]
                sent by tool toolCall given output =
                    wants steps SentHook (AfterTool (called by) tool toolCall given output Nothing)
                call = Just (ToolCallId "c1")
            sent Nothing ContinueAgent call input taken
                `shouldBe` Right
                    (Sends . Send (ToolCallId "c1") (Recipient "uds:/s2") <$> parseVerbatim "go on")
            [ sent (Just reviewLead) ContinueAgent call input taken
                , sent Nothing Shell call input taken
                , sent Nothing ContinueAgent Nothing input taken
                , sent Nothing ContinueAgent call (KeyMap.delete "message" input) taken
                , sent Nothing ContinueAgent call input (object ["success" .= False])
                , sent Nothing ContinueAgent call input (String "sent")
                ]
                `shouldBe` replicate 6 (Right Nothing)

        it "ends a failed agent by its key, the lead by its own, with its error" $
            [ wants
                steps
                StopHook
                (AgentError (called (Just reviewLead)) ServerError "overloaded")
            , wants steps StopHook (AgentError (called Nothing) AuthFailed "")
            ]
                `shouldBe` [ Right (Just (Ends (Fails (AgentKey (AgentId "a2")) ServerError "overloaded")))
                           , Right (Just (Ends (Fails Main AuthFailed "")))
                           ]

        it "ends the session, and runs no other hook at an error or a session's end" $
            ( wants steps StopHook (SessionEnded (called Nothing) EndedByExit (Just 7))
            , wants steps ResumeHook (SessionEnded (called Nothing) EndedByExit Nothing)
            , wants steps BindHook (AgentError (called Nothing) UnknownError "")
            )
                `shouldBe` ( Right (Just (Ends (EndsSession EndedByExit (Just 7))))
                           , Left "state-hook resume does not run at sessionEnded"
                           , Left "state-hook bind does not run at agentError"
                           )

        it "records a blocked call as its caller's, whole" $
            wants
                steps
                DeniedHook
                ( ToolDenied
                    (called (Just reviewLead))
                    (Just spawnCall)
                    (ShellCall "sleep 60")
                    (Reviewer NoVerdict)
                    "no"
                )
                `shouldBe` Right
                    ( Just . Records $
                        Denial
                            (AgentKey (AgentId "a2"))
                            (Just spawnCall)
                            (ShellCall "sleep 60")
                            (Reviewer NoVerdict)
                            "no"
                    )

        it "refuses a hook at an event it is not declared on" $
            wants
                steps
                SpawnHook
                (SessionStart (called Nothing) (claudeOpened Startup))
                `shouldBe` Left "state-hook spawn does not run at sessionStart"

        it "refuses every hook at each event it is not declared on, naming both" $
            [ refusal
            | hook <- [minBound .. maxBound]
            , given <- oneOfEach
            , Left refusal <- [wants steps hook given]
            ]
                `shouldBe` [ "state-hook " <> hook <> " does not run at " <> name
                           | (hook, names) <- undeclaredAt
                           , name <- names
                           ]

        it "records no hand-back of the lead's, nor one with no message" $
            [ wants steps HandbackHook (handsBack agent input)
            | (agent, input) <-
                [(Nothing, message "READY"), (Just reviewLead, KeyMap.empty)]
            ]
                `shouldBe` replicate 2 (Right Nothing)

        describe "of a context after a tool" $ do
            let grew agent tool input =
                    wants
                        steps
                        ContextHook
                        . AfterTool (called agent) tool (Just spawnCall) (KeyMap.fromList input) Null
                noted = Right . Just . Asks . flip (ContextGrew (Just spawnCall)) (Tokens 7)
            it "notes the lead's, with the command, the file or the tool its call ran" $
                [ grew Nothing Shell [("command", "state next")] (Just (Tokens 7))
                , grew Nothing Read [("file_path", "a.md")] (Just (Tokens 7))
                , grew Nothing Web [] (Just (Tokens 7))
                ]
                    `shouldBe` [ noted (CalledShell "state next")
                               , noted (maybe (CalledTool Read) CalledRead (absPath "/w/a.md"))
                               , noted (CalledTool Web)
                               ]

            it "notes no subagent's, nor one of no known size" $
                [ grew (Just reviewLead) Web [] (Just (Tokens 7))
                , grew Nothing Web [] Nothing
                ]
                    `shouldBe` replicate 2 (Right Nothing)

    describe "what a call routes" $ do
        let shell agent tool command =
                wants
                    steps
                    RouteHook
                    (callsTool agent tool (KeyMap.fromList [("command", String command)]))
        it "routes any agent's shell command" $
            map (\agent -> shell agent Shell "state next") [Nothing, Just reviewLead]
                `shouldBe` replicate 2 (Right (Just (Routes (RunsShell "state next"))))

        it "routes an edit, a write and a spawn, for the gate to weigh" $
            map (\tool -> shell Nothing tool "") [Edit, Write, Delegate]
                `shouldBe` map
                    (Right . Just . Routes)
                    [Edits Nothing, Writes Nothing, Spawns Nothing Nothing]

        it
            "routes an edit or write with its file, joined to the caller's directory when relative"
            $ [ wants
                    steps
                    RouteHook
                    (callsTool Nothing tool (KeyMap.fromList [("file_path", String file)]))
              | (tool, file) <- [(Edit, "a/notes.md"), (Write, "/n/notes.md")]
              ]
                `shouldBe` map
                    (Right . Just . Routes)
                    [Edits (Just "/w/a/notes.md"), Writes (Just "/n/notes.md")]

        it "routes no read, research or other call" $
            map (\tool -> shell Nothing tool "state next") [Read, Web, Skill, Other]
                `shouldBe` replicate 4 (Right Nothing)

        it "routes no hand-back, stop or message to an agent" $
            map
                (\tool -> shell Nothing tool "state next")
                [HandbackTool, StopAgent, ContinueAgent]
                `shouldBe` replicate 3 (Right Nothing)

    describe "how work begins" $ do
        let startOf role =
                wants
                    steps
                    BeginHook
                    ( AgentStart
                        (called (Just (Agent (Just (AgentId "a1")) (AgentRole <$> role) Nothing)))
                    )
            skillCall tool skill =
                wants
                    steps
                    BeginHook
                    (callsTool Nothing tool (KeyMap.fromList [("skill", String skill)]))
        it "begins a spawned lead's run, and a step runner's brief" $
            map (startOf . Just) ["engineer", "10x", "implementer", "review-lead"]
                `shouldBe` map
                    (Right . Just . Begins)
                    [ SpawnedLead
                    , SpawnedLead
                    , SpawnedWorker (AgentRole "implementer")
                    , SpawnedWorker (AgentRole "review-lead")
                    ]

        it "says nothing to an agent the flows do not spawn, or one with no role" $
            map startOf [Just "checker", Just "Explore", Nothing]
                `shouldBe` replicate 3 (Right Nothing)

        it "begins the engineer's and the 10x's skills, typed or called" $
            [ wants
                steps
                BeginHook
                (PromptExpansion (called Nothing) "engineer" Nothing)
            , skillCall Skill "10x-engineer"
            ]
                `shouldBe` [ Right (Just (Begins (TypedSkill EngineerSkill Nothing)))
                           , Right (Just (Begins (CalledSkill TenXSkill)))
                           ]

        it
            "begins a typed skill with what its words ask: a goal, a take-over, or nothing"
            $ map
                (wants steps BeginHook . PromptExpansion (called Nothing) "engineer")
                [Just "fix the build", Just "resume 0a1b2c3d", Just "  ", Nothing]
                `shouldBe` map
                    (Right . Just . Begins . TypedSkill EngineerSkill)
                    [ Goal <$> parseVerbatim "fix the build"
                    , Just Resume
                    , Nothing
                    , Nothing
                    ]

        it "says nothing at another skill, or another tool naming a lead skill" $
            [ wants
                steps
                BeginHook
                (PromptExpansion (called Nothing) "qa" (Just "check the page"))
            , skillCall Skill "refactor"
            , skillCall Shell "engineer"
            ]
                `shouldBe` replicate 3 (Right Nothing)

    describe "the words typed after a lead skill" $ do
        it
            "ask to take a run over at any leading resume, with a run id or not, never a goal"
            $ map
                typedOf
                [ "resume 0a1b2c3d"
                , "  resume   0a1b2c3d\n"
                , "resume"
                , " resume\n"
                , "resume the old work"
                , "resume 0a1b2c3d now"
                ]
                `shouldBe` replicate 6 (Just Resume)

        it "take a run over under its flow's skill when a resume prompt is typed" $ do
            resumePrompt TenX (runId "0a1b2c3d") `shouldBe` "/10x-engineer resume 0a1b2c3d"
            for_ [minBound ..] $ \flow -> do
                let (skill, args) = Text.breakOn " " (resumePrompt flow (runId "0a1b2c3d"))
                (leadSkill =<< Text.stripPrefix "/" skill, typedOf args)
                    `shouldBe` (Just (flowSkill flow), Just Resume)

        it "are a goal when resume does not lead them" $
            map typedOf ["fix the resume page", "resumed work"]
                `shouldBe` map (fmap Goal . parseVerbatim) ["fix the resume page", "resumed work"]

        it "are a goal word for word, a take-over, or nothing when blank" $
            hedgehog $ do
                typed <-
                    forAll
                        ( Gen.choice
                            [ Gen.text (Range.linear 0 40) Gen.unicode
                            , Gen.element ["", " \n\t", "resume 0a1b2c3d", "resume", "fix  it\nnow "]
                            ]
                        )
                case typedOf typed of
                    Just (Goal goal) -> verbatimText goal === typed
                    Just Resume -> take 1 (Text.words typed) === ["resume"]
                    Nothing -> Text.all isSpace typed === True

    describe "what a tool's result binds" $ do
        let ran command stdout =
                wants
                    steps
                    BindHook
                    ( AfterTool
                        (called Nothing)
                        Shell
                        Nothing
                        (KeyMap.fromList [("command", String command)])
                        (object ["stdout" .= (stdout :: Text), "stderr" .= ("" :: Text)])
                        Nothing
                    )
            spawnedOf role =
                wants
                    steps
                    BindHook
                    ( AfterTool
                        (called Nothing)
                        Delegate
                        (Just spawnCall)
                        (KeyMap.fromList [("subagent_type", String role)])
                        (object ["status" .= ("completed" :: Text), "agentId" .= ("c1" :: Text)])
                        Nothing
                    )
        it "binds the caller to the run its state init printed" $
            ran "cd /wt && state init --notes /n" "started 0a1b2c3d\nrun 0a1b2c3d\n"
                `shouldBe` Right (Just (Binds (BindSelf (runId "0a1b2c3d"))))

        it
            "binds nothing off a command that ran no init, or an init that printed no run"
            $ [ran "cat log" "run 0a1b2c3d\n", ran "state init --notes /n" ""]
                `shouldBe` [Right Nothing, Right Nothing]

        it "links every subagent spawned, binding only a flow's worker" $
            map spawnedOf ["implementer", "engineer", "Explore"]
                `shouldBe` map
                    (Right . Just . Binds . BindSpawned (AgentId "c1") (Just spawnCall))
                    [Just (AgentRole "implementer"), Nothing, Nothing]

    describe "where a want goes" $ do
        let worker = AgentKey (AgentId "a2")
            slot = slotOf "/bindings" (SessionId "s") worker
            binding = runId "0a1b2c3d"
            spanHandback = SpanHandback "READY" unreported
        it "stashes an unbound worker's hand-back in its slot" $
            case slot of
                Just at -> delivery handedBack worker slot Nothing Nothing `shouldBe` Stash at
                Nothing -> expectationFailure "no slot for the worker"

        it "sends a bound worker's hand-back, and the session's own agent's, to the run" $
            [ delivery handedBack worker slot (Just binding) Nothing
            , delivery handedBack Main slot Nothing Nothing
            ]
                `shouldBe` [ToRun, ToRun]

        it
            "stashes another subagent's hand-back until its span is linked, not its binding"
            $ case slot of
                Just at ->
                    [ delivery spanHandback worker slot (Just binding) Nothing
                    , delivery spanHandback worker slot Nothing (Just spanLink)
                    ]
                        `shouldBe` [Stash at, ToRun]
                Nothing -> expectationFailure "no slot for the worker"

        it
            "sends an unbound worker's hand-back with no store to the run, which has none for it"
            $ delivery handedBack worker Nothing Nothing Nothing `shouldBe` ToRun

        it "never stashes a want that is no hand-back" $
            [ delivery want worker slot Nothing Nothing
            | want <-
                [ ResumeRun (claudeOpened Startup)
                , SpawnRole Nothing Nothing ByAgentCall EarlierAllowed
                , StartsSpan explored
                ]
            ]
                `shouldBe` [ToRun, ToRun, ToRun]

    describe "which run a want answers to" $ do
        let child = runId "1a2b3c4d"
            spawn = SpawnRole Nothing Nothing ByAgentCall EarlierAllowed
        it "sends a lead's hand-back to its span's run, not the run it leads" $
            wantRun handedBack (Just child) (Just child) (Just spanLink)
                `shouldBe` Just spanLink.run

        it "holds a lead's hand-back with no span linked yet in no run" $
            wantRun handedBack (Just child) (Just child) Nothing `shouldBe` Nothing

        it "sends a worker's hand-back, and a lead's other wants, to the bound run" $
            [ wantRun handedBack Nothing (Just child) (Just spanLink)
            , wantRun handedBack (Just (runId "2a3b4c5d")) (Just child) (Just spanLink)
            , wantRun spawn (Just child) (Just child) (Just spanLink)
            ]
                `shouldBe` [Just child, Just child, Just child]

    describe "silence" $ do
        let drafted =
                stepTook
                    ( DraftDone
                        (DraftPr (Url "https://github.com/o/r/pull/1") (Branch "main") (Branch "feat"))
                    )
        it "speaks on a run at a step" $
            silent (Just (Branch "feat")) Nothing (logOf (started :| [])) (runAt [])
                `shouldBe` False

        it "is silent on a stopped run" $
            let stop = OfEngine (Stopped (Stop (Gave Blocked) "no access"))
             in silent (Just (Branch "feat")) Nothing (logOf (started :| [stop])) (runAt [stop])
                    `shouldBe` True

        it "is silent when HEAD is off the branch the draft PR bound the run to" $
            [ silent branch Nothing (logOf (started :| [drafted])) (runAt [])
            | branch <- [Just (Branch "feat"), Just (Branch "other"), Nothing]
            ]
                `shouldBe` [False, True, True]

        it "speaks off the branch of a voided draft PR" $
            silent
                (Just (Branch "other"))
                Nothing
                (logOf (started :| [drafted, OfEngine (Voided 1 "wrong branch")]))
                (runAt [])
                `shouldBe` False

        it "is silent once GitHub reports the drafted PR merged or closed" $
            [ silent
                (Just (Branch "feat"))
                (Just readiness)
                (logOf (started :| [drafted]))
                (runAt [])
            | readiness <- [IsDraft, IsReady, IsMerged, IsClosed]
            ]
                `shouldBe` [False, False, True, True]

        it "speaks before the run drafts, whatever an old PR on the branch says" $
            [ silent
                (Just (Branch "feat"))
                (Just readiness)
                (logOf (started :| []))
                (runAt [])
            | readiness <- [IsMerged, IsClosed]
            ]
                `shouldBe` [False, False]

    describe "a spawn off the advice" $ do
        let refactor = At (Place [] mempty (stepName Refactor))
            role = AgentRole
        it "warns on a flow role that is not the one advised" $
            offAdvice steps refactor (role "refactorer") (role "fixer")
                `shouldBe` Just "state: the advice is SPAWN refactorer, not fixer"

        it
            "takes the advised role, one spawned beside it, a later implementer slice and a role outside the flows"
            $ map
                (offAdvice steps refactor (role "refactorer") . role)
                ["refactorer", "reviewer", "checker", "implementer", "Explore"]
                `shouldBe` replicate 5 Nothing

        it
            "takes a lane's reviewer role for the lane advised, and warns on another family"
            $ map
                (offAdvice steps refactor (role "tests-reviewer") . role)
                ["tests-reviewer", "blockers-reviewer", "fixer"]
                `shouldBe` [Nothing, Nothing, Just "state: the advice is SPAWN tests-reviewer, not fixer"]

        it "takes a member of the advised role's family, its head included" $ do
            members <- loadStepsWith (Map.singleton "quick-fixer" "fixer")
            map
                (offAdvice members refactor (role "quick-fixer") . role)
                ["fixer", "quick-fixer", "refactorer"]
                `shouldBe` [ Nothing
                           , Nothing
                           , Just "state: the advice is SPAWN quick-fixer, not refactorer"
                           ]

    describe "a family's member" $ do
        it
            "opens, follows, warns on and closes its family's fan, and begins as a step runner, as its head does, for any member listed"
            . hedgehog
            $ do
                members <-
                    forAll
                        ( Map.fromList
                            <$> Gen.list
                                (Range.linear 1 4)
                                ( (,) . ("m-" <>)
                                    <$> Gen.text (Range.linear 1 6) Gen.lower
                                    <*> Gen.element ["researcher", "reviewer"]
                                )
                        )
                steps' <- evalIO (loadStepsWith members)
                for_ (Map.toList members) $ \(name, family) -> do
                    fanOf steps' (AgentRole name) === fanOf steps' (AgentRole family)
                    trackedRole steps' (agentOf name)
                        === (AgentRole name <$ trackedRole steps' (agentOf family))
                    wants steps' BeginHook (AgentStart (called (Just (agentOf name))))
                        === Right (Just (Begins (SpawnedWorker (AgentRole name))))

    describe "hook record ids" $ do
        let ids =
                take 2 . hookSources run fixerAgent (AgentRole "fixer")
        it "differ between hand-backs" $
            ids "READY" `shouldNotBe` ids "READY abc"

        it "differ between one call's records" $
            nub (ids "READY") `shouldBe` ids "READY"

        describe "never change, for a stored one would no longer match" $
            for_ hookIds $ \(record, sources, digests) ->
                it record $ sources `shouldBe` map (Hook . Digest) digests

        it "keys an archived session's end on the session and the time to its fraction" $
            archivedInput
                (SessionId "s1")
                (UTCTime (fromGregorian 2026 1 2) 11045.5)
                `shouldBe` "chief archive s1 2026-01-02 03:04:05.5 UTC"

    describe "the lines a hand-back logs" $ do
        let texts =
                [ "Gap: harness tool papercut slow grep"
                , "Decided: slow grep"
                , "Decided IMPORTANT: slow grep"
                , "Decided: kept SQLite"
                ]
            -- Each hand-back at a step of its own: a gap's area is no part of its key.
            said step role = loggedLines (GapArea step) role . Text.unlines . ("READY" :)
            genLines = Gen.subsequence texts
            genAgent = Gen.maybe (AgentId <$> Gen.element ["a1", "a2"])
            -- The envelopes the log gains, as an id it holds already appends nothing.
            loggedOn :: NonEmpty Envelope -> Maybe AgentId -> [LoggedLine] -> [Envelope]
            loggedOn held agent new =
                [ envelope
                | (seq', line') <- zip [1 ..] (unheldLines run agent held new)
                , let envelope = sourcedBy (lineSource run agent line') (line seq' (lineEvent line'))
                , envelope.source `notElem` fmap (.source) held
                ]
            logsAfter (firstRole, firstAgent, first') (secondRole, secondAgent, second') =
                let empty = line 0 started :| []
                    once = loggedOn empty firstAgent (said (flattened "fuel") firstRole first')
                 in map
                        (.event)
                        ( loggedOn
                            (line 0 started :| once)
                            secondAgent
                            (said (flattened "ship") secondRole second')
                        )
            eventsOf role = map lineEvent . said (flattened "ship") role
            fixerRole = AgentRole "fixer"
        it
            "are new alone in a role's second hand-back, unless both name different agents"
            . hedgehog
            $ do
                (one, other) <- forAll ((,) <$> genAgent <*> genAgent)
                (before', after') <- forAll ((,) <$> genLines <*> genLines)
                let apart = isJust one && isJust other && one /= other
                logsAfter (fixerRole, one, before') (fixerRole, other, after')
                    === eventsOf
                        fixerRole
                        (if apart then after' else filter (`notElem` before') after')

        it "are each role's own, whatever agent hands them back" . hedgehog $ do
            (one, other) <- forAll ((,) <$> genAgent <*> genAgent)
            (before', after') <- forAll ((,) <$> genLines <*> genLines)
            let ciFixer = AgentRole "ci-fixer"
            logsAfter (fixerRole, one, before') (ciFixer, other, after')
                === eventsOf ciFixer after'

    describe "a hand-back logged already" $ do
        let sources = hookSources run fixerAgent (AgentRole "fixer") "READY"
            -- The fixer's done, as the hook records it under its record's id.
            hooked n = sourcedBy (sources !! n) (line 1 (stepTook (FixDone commit)))
            logWith = loggedAlready . (line 0 started :|)
        it "is the one whose first record the log holds" $
            logWith [hooked 0] sources `shouldBe` True

        it "is not one whose records the log lacks, or holds only past the first" $
            map (`logWith` sources) [[], [hooked 1]] `shouldBe` [False, False]

    describe "a refused hand-back's verdict" $ do
        let refusedBy key =
                Observed (HandbackRefused key (AgentRole "implementer") Nothing NoToken "done")
            keys = [Main, AgentKey (AgentId "a1"), AgentKey (AgentId "a2")]
        it "denies iff line 1 has no token and the log holds no refusal of this agent" $
            hedgehog $ do
                key <- forAll (Gen.element keys)
                earlier <- forAll (Gen.list (Range.linear 0 4) (Gen.element keys))
                refusal <- forAll Gen.enumBounded
                (handbackVerdict key (map refusedBy earlier) refusal /= LetThrough)
                    === (refusal == NoTokenCase && key `notElem` earlier)

        it "tells the worker to hand back again with a token" $
            case handbackVerdict Main [] NoTokenCase of
                DenyOnce why ->
                    filter (not . (`Text.isInfixOf` why)) ("Hand back again" : tokenWords)
                        `shouldBe` []
                LetThrough -> expectationFailure "a first hand-back with no token is let through"

    describe "a session start" $ do
        let childAtWork = tenXAt (plainTask "t1" [] :| []) [OfWorkgraph (Spawned (childOf "c1" "t1"))]
        it "records a restart when a fresh or resumed session lost an agent at work" $
            map (\source -> restartOf steps source childAtWork) [Startup, Resumed]
                `shouldBe` [Just (OfEngine Restarted), Just (OfEngine Restarted)]

        it "records nothing after a compaction or a clear, which keep the agents" $
            map (\source -> restartOf steps source childAtWork) [Compact, Clear]
                `shouldBe` [Nothing, Nothing]

        it
            "records a restart when the lead lost a span of a step runner, and none for another role's"
            $ do
                let spanOf role =
                        SpanStart
                            role
                            role
                            (Harness "claude-code")
                            "b"
                            Nothing
                            Nothing
                            Nothing
                            NoRepo
                            Fresh
                map
                    ( restartOf steps Startup
                        . runAt
                        . pure
                        . OfEngine
                        . SpanStarted
                        . spanOf
                        . AgentRole
                    )
                    ["fixer", "Explore"]
                    `shouldBe` [Just (OfEngine Restarted), Nothing]

        it "records nothing on a run with no agent at work" $
            map (\source -> restartOf steps source (runAt [])) [Startup, Resumed]
                `shouldBe` [Nothing, Nothing]

    describe "the reply" $ do
        it "names the run a hook's text is about, and says nothing for nothing" $
            map
                (aboutRun (runId "0a1b2c3d"))
                ["state: recorded 9 implement.done -> refactor\n", ""]
                `shouldBe` ["run 0a1b2c3d: state: recorded 9 implement.done -> refactor\n", ""]

        it "names a run when one is known, and none before" $
            [ aboutKnown run' "state hook resume: gone\n"
            | run' <- [Just (runId "0a1b2c3d"), Nothing]
            ]
                `shouldBe` ["run 0a1b2c3d: state hook resume: gone\n", "state hook resume: gone\n"]

        it "prints nothing with nothing to say" $
            encodeReply (replyOf (Asks (ResumeRun (claudeOpened Startup))) "")
                `shouldBe` Nothing

        it "tells what a hand-back recorded as context, never rewriting the call" $
            decoded
                (replyOf (Asks handedBack) "state: recorded 9 review.rows -> pick\n")
                `shouldBe` Right
                    ( object
                        [ "decision" .= ("allow" :: Text)
                        , "context" .= ("state: recorded 9 review.rows -> pick\n" :: Text)
                        ]
                    )

        it "never denies: a spawn's error is context" $
            decoded
                ( toldOf
                    (Asks (SpawnRole Nothing Nothing ByAgentCall EarlierAllowed))
                    "state hook spawn: disk full"
                )
                `shouldBe` Right
                    ( object
                        [ "decision" .= ("allow" :: Text)
                        , "context" .= ("state hook spawn: disk full" :: Text)
                        ]
                    )

        it "tells nothing of a message chief sent, not even a failure to log it" $
            [ encodeReply
                (said (Sends (Send (ToolCallId "c1") (Recipient "uds:/s2") text)) "disk full")
            | said <- [replyOf, toldOf]
            , Just text <- [parseVerbatim "go on"]
            ]
                `shouldBe` [Nothing, Nothing]

        it "denies a routed call, with why" $
            decoded (Deny "state next: the run at /a is not this agent's")
                `shouldBe` Right
                    ( object
                        [ "decision" .= ("deny" :: Text)
                        , "reason" .= ("state next: the run at /a is not this agent's" :: Text)
                        ]
                    )

        it
            "gives a spawned agent's and a typed skill's begin context alone, a called skill's beside the call"
            $ map
                (\begin -> decoded (replyOf (Begins begin) "state: begins"))
                [SpawnedLead, TypedSkill EngineerSkill Nothing, CalledSkill EngineerSkill]
                `shouldBe` [ Right (object ["context" .= ("state: begins" :: Text)])
                           , Right (object ["context" .= ("state: begins" :: Text)])
                           , Right
                                (object ["decision" .= ("allow" :: Text), "context" .= ("state: begins" :: Text)])
                           ]

        it "gives sessionStart and afterTool context alone" $
            map
                (\job -> decoded (replyOf job "state: noted"))
                [ Asks (ResumeRun (claudeOpened Startup))
                , Binds (BindSpawned (AgentId "a1") Nothing (Just (AgentRole "researcher")))
                ]
                `shouldBe` replicate 2 (Right (object ["context" .= ("state: noted" :: Text)]))
  where
    decoded reply =
        maybe (Left "nothing printed") eitherDecode (encodeReply reply) ::
            Either String Value

fixer, reviewLeadJson :: Value
fixer = object ["id" .= ("a1" :: Text), "role" .= ("fixer" :: Text)]
reviewLeadJson = object ["id" .= ("a2" :: Text), "role" .= ("review-lead" :: Text)]

reviewLead :: Agent
reviewLead = Agent (Just (AgentId "a2")) (Just (AgentRole "review-lead")) Nothing

-- | The agent 'fixer' reads as.
fixerAgent :: Agent
fixerAgent = Agent (Just (AgentId "a1")) (Just (AgentRole "fixer")) Nothing

-- | A subagent of this role.
agentOf :: Text -> Agent
agentOf name = Agent (Just (AgentId "a3")) (Just (AgentRole name)) Nothing

{- | How a fan takes a role: what its spawn records at each place of the
flows that fork it, the warning off each advice, whether the run follows its
hand-back and reads it, and where a research loop stands once its span
opened at the gather and once it ended.
-}
fanOf :: Steps -> AgentRole -> ([[Event]], [Maybe Text], [Bool], Bool, [Node])
fanOf steps role =
    ( [ spawnedAt steps graph' (At place) role
      | graph' <- graphs
      , place <- placesOf graph'
      ]
    , [ offAdvice steps (At place) advised role
      | advised <- agentRoles steps
      , place <- placesOf g
      ]
    , [followedAt steps g state role | state <- [opened, closed]]
    , tracked steps role
    , map (.at) [opened, closed]
    )
  where
    graphs = [g, reviewGraph, architectGraph]
    placesOf graph' =
        Set.toList $
            Set.map fst (Map.keysSet graph'.edges) <> Map.keysSet graph'.groupStates
    -- Seq 0 starts the run, 1 sets its Fuel, 2 and 3 pick research and spawn: 4 starts the span.
    spawn =
        spanStartOf
            steps
            (Harness "claude-code")
            Nothing
            (StateName "gather")
            NoRepo
            (Spawn spawnCall role "research" Nothing)
    openedAt =
        [fuelSet Balanced]
            <> spawnedIn "gather"
            <> [OfEngine (SpanStarted spawn), Took mempty (pickOf "gather" "enough")]
    opened = runAt openedAt
    closed =
        runAt
            ( openedAt
                <> [OfEngine (SpanEnded (SpanId 4) (NoHandback Nothing) unreported Nothing)]
            )

-- | A call of session @s@ at @/w@ by this agent, the lead (started as no role) none, in Claude Code.
called :: Maybe Agent -> Call
called agent =
    Call
        { session = Just (SessionId "s")
        , cwd = "/w"
        , caller = maybe (Root Nothing) SpawnedAgent agent
        , harness = Harness "claude-code"
        , transcript = absPath transcriptFile
        , launchDir = absPath "/w"
        }

-- | This agent about to call this tool: with no id, model or usage, by itself, denied by no hook.
callsTool :: Maybe Agent -> Tool -> Object -> HookEvent
callsTool agent tool input =
    BeforeTool
        (called agent)
        tool
        Nothing
        input
        Nothing
        unreported
        ByAgentCall
        EarlierAllowed

-- | This agent about to spawn, naming no model.
spawns ::
    Maybe Agent -> Maybe ToolCallId -> Object -> Origin -> Earlier -> HookEvent
spawns agent toolCall input = BeforeTool (called agent) Delegate toolCall input Nothing unreported

-- | This agent about to hand back, after these 'tokens'.
handsBack :: Maybe Agent -> Object -> HookEvent
handsBack agent input =
    BeforeTool
        (called agent)
        HandbackTool
        Nothing
        input
        Nothing
        tokens
        ByAgentCall
        EarlierAllowed

-- | The review lead's hand-back, its usage unreported.
handedBack :: Want
handedBack = HandedBack "READY" reviewLead (AgentRole "review-lead") unreported

-- | The span a hand-back closes, in the run that spawned its agent.
spanLink :: SpanLink
spanLink = SpanLink (runId "0a1b2c3d") (SpanId 3)

-- | One event of each kind, the lead's, in 'HookEvent''s order.
oneOfEach :: [HookEvent]
oneOfEach =
    [ SessionStart lead (claudeOpened Startup)
    , callsTool Nothing Other KeyMap.empty
    , AfterTool lead Other Nothing KeyMap.empty Null Nothing
    , AgentStart lead
    , PromptExpansion lead "qa" Nothing
    , AgentStop lead [] unreported Nothing [] noRequests
    , AgentError lead UnknownError ""
    , SessionEnded lead EndedByExit Nothing
    , ToolDenied lead Nothing (ShellCall "") (Reviewer NoVerdict) ""
    ]
  where
    lead = called Nothing

-- | Each hook, by name, and the events it refuses, both in their types' order.
undeclaredAt :: [(Text, [Text])]
undeclaredAt =
    [ ("resume", ["beforeTool", "afterTool"] <> agentEvents)
    , ("spawn", ["sessionStart", "afterTool"] <> agentEvents)
    , ("handback", ["sessionStart", "afterTool"] <> agentEvents)
    , ("bind", ["sessionStart", "beforeTool"] <> agentEvents)
    , ("route", ["sessionStart", "afterTool"] <> agentEvents)
    ,
        ( "begin"
        ,
            [ "sessionStart"
            , "afterTool"
            , "agentStop"
            , "agentError"
            , "sessionEnded"
            , "toolDenied"
            ]
        )
    ,
        ( "stop"
        , ["sessionStart", "beforeTool", "agentStart", "promptExpansion", "toolDenied"]
        )
    , ("sent", ["sessionStart", "beforeTool"] <> agentEvents)
    , ("context", ["sessionStart", "beforeTool"] <> agentEvents)
    ,
        ( "denied"
        , ["sessionStart", "beforeTool", "afterTool"]
            <> filter (/= "toolDenied") agentEvents
        )
    ]
  where
    agentEvents =
        [ "agentStart"
        , "promptExpansion"
        , "agentStop"
        , "agentError"
        , "sessionEnded"
        , "toolDenied"
        ]

spawnCall :: ToolCallId
spawnCall = ToolCallId "toolu_1"

-- | A spawn's input naming its role and brief.
spawnInput :: Object
spawnInput = KeyMap.fromList [("subagent_type", "Explore"), ("prompt", "find the hooks")]

-- | A spawn's input naming its role alone: too little for a span.
implementerInput :: Object
implementerInput = KeyMap.fromList [("subagent_type", "implementer")]

-- | The lead's spawn with 'spawnInput', on the wire.
leadSpawns :: LBS.ByteString
leadSpawns = beforeTool "delegate" Null (Object spawnInput)

-- | The span 'spawnInput' starts by 'spawnCall'.
explored :: Spawn
explored = Spawn spawnCall (AgentRole "Explore") "find the hooks" Nothing

-- | What an agent's requests got back: tokens, the cache writes not, and the model.
tokens :: Response
tokens =
    Response
        (Usage (Just 1200) (Just 300) (Just 1000) Nothing (Just 700))
        (Just (ModelId "claude-opus-4-5"))

message :: Text -> Object
message text = KeyMap.fromList [("message", String text)]

-- | The lead's Claude Code session starting for this reason.
sessionStart :: Text -> LBS.ByteString
sessionStart source =
    wire
        Null
        [ ("event", "sessionStart")
        , ("source", String source)
        , ("request_model", "claude-opus-5-5")
        , ("provider_name", "anthropic")
        ]

-- | What 'sessionStart' tells, for this reason.
claudeOpened :: StartSource -> Opened
claudeOpened source = Opened source (Just claudeModel)

claudeModel :: Model
claudeModel = Model "claude-opus-5-5" (Just (Provider "anthropic"))

transcriptFile :: FilePath
transcriptFile = "/home/u/.claude/projects/p/s.jsonl"

beforeTool :: Text -> Value -> Value -> LBS.ByteString
beforeTool tool agent input =
    wire
        agent
        [ ("event", "beforeTool")
        , ("tool", String tool)
        , ("call", Null)
        , ("input", input)
        , ("history", Array mempty)
        ]

afterToolFields :: Text -> Object
afterToolFields tool =
    common reviewLeadJson
        <> KeyMap.fromList
            [ ("event", "afterTool")
            , ("tool", String tool)
            , ("call", Null)
            , ("input", object [])
            , ("output", String "ok")
            , ("context", Null)
            ]

-- | A whole event of this name, as a backend sends it.
event :: Text -> LBS.ByteString
event = \case
    "sessionStart" -> sessionStart "startup"
    "beforeTool" -> beforeTool "shell" Null (object [])
    "agentStart" -> agentStart "implementer"
    "promptExpansion" -> promptExpansion "engineer" Null
    "agentStop" -> agentStop fixer ["a1"]
    "agentError" -> agentError fixer "unknown" ""
    "sessionEnded" -> sessionEnded "other"
    "toolDenied" -> toolDenied Null deniedPush byWaitGuard
    _ -> encodeObject (afterToolFields "shell")

-- | This agent's request failing for good, of this kind, with this text.
agentError :: Value -> Text -> Text -> LBS.ByteString
agentError agent kind detail =
    wire
        agent
        [ ("event", "agentError")
        , ("error_type", String kind)
        , ("detail", String detail)
        ]

-- | The session ending for this reason.
sessionEnded :: Text -> LBS.ByteString
sessionEnded reason =
    wire
        Null
        [ ("event", "sessionEnded")
        , ("reason", String reason)
        , ("context_peak_tokens", Null)
        ]

-- | This agent's call blocked, by this denier.
toolDenied :: Value -> Value -> Value -> LBS.ByteString
toolDenied agent denied denier =
    wire
        agent
        [ ("event", "toolDenied")
        , ("call", "toolu_1")
        , ("denied", denied)
        , ("denier", denier)
        , ("reason", "its own text")
        ]

deniedPush :: Value
deniedPush = object ["type" .= String "shell", "command" .= String "git push origin main"]

deniedFetch :: Value
deniedFetch = object ["type" .= String "other", "tool_name" .= String "WebFetch"]

byWaitGuard :: Value
byWaitGuard = object ["type" .= String "guard", "hook" .= String "wait-guard"]

byReviewer :: [Pair] -> Value
byReviewer verdict = object (("type" .= String "reviewer") : verdict)

-- | This agent stopping, these agents running.
agentStop :: Value -> [Text] -> LBS.ByteString
agentStop agent running = agentStopWith agent running Null

-- | An agent's stop, none running, with the closing message it left.
agentStopSaying :: Value -> Text -> LBS.ByteString
agentStopSaying agent said = agentStopWith agent [] (String said)

agentStopWith :: Value -> [Text] -> Value -> LBS.ByteString
agentStopWith agent running said =
    wire
        agent
        [ ("event", "agentStop")
        , ("running", toJSON running)
        , ("final_message", said)
        , ("waits", Array mempty)
        ]

-- | The lead's stop, none running, reporting these requests.
agentStopRequesting :: Value -> LBS.ByteString
agentStopRequesting requests = edited (KeyMap.insert "requests" requests) (agentStop Null [])

-- | The requests a stop event reports, if it reads as a stop.
requestsIn :: LBS.ByteString -> Maybe Requests
requestsIn input = case parseHookEvent input of
    Right (AgentStop _ _ _ _ _ requests) -> Just requests
    _ -> Nothing

noRequests :: Requests
noRequests = Requests [] 0

madeOne :: Requests
madeOne = Requests [hookRequest] 0

{- | A Claude Code request as a hook reports it: 10 input tokens past the
cache, 50 read from it, 40 written (30 for 5 minutes, 10 for an hour); 20
output, 5 of them thinking.
-}
hookRequestWire :: Object
hookRequestWire =
    KeyMap.fromList
        [ ("request_id", "req_011CVabc")
        , ("time", "2026-12-16T01:00:00.000Z")
        , ("model", "claude-opus-4-5")
        , ("source", "hook")
        , ("effort", "high")
        , ("input_tokens", Number 10)
        , ("cache_read_input_tokens", Number 50)
        , ("cache_write_input_tokens", Number 40)
        , ("cache_write_5m_input_tokens", Number 30)
        , ("cache_write_1h_input_tokens", Number 10)
        , ("output_tokens", Number 20)
        , ("reasoning_output_tokens", Number 5)
        ]

hookRequest :: Reported
hookRequest =
    Reported
        { requestId = "req_011CVabc"
        , time = UTCTime (fromGregorian 2026 12 16) 3600
        , model = "claude-opus-4-5"
        , source = Usage.Hook (Just "high") (Just 5)
        , input = 10
        , cacheRead = 50
        , cacheWrite = 40
        , cacheWrite5m = Just 30
        , cacheWrite1h = Just 10
        , output = 20
        }

-- | An OpenCode request as a plugin reports it: no effort, no cache-write split, 7 reasoning tokens.
pluginRequestWire :: Object
pluginRequestWire =
    KeyMap.fromList
        [ ("request_id", "msg_01")
        , ("time", "2026-12-16T01:00:00.000Z")
        , ("model", "gpt-5")
        , ("source", "plugin")
        , ("input_tokens", Number 10)
        , ("cache_read_input_tokens", Number 0)
        , ("cache_write_input_tokens", Number 0)
        , ("output_tokens", Number 20)
        , ("reasoning_output_tokens", Number 7)
        ]

pluginRequest :: Reported
pluginRequest =
    Reported
        { requestId = "msg_01"
        , time = UTCTime (fromGregorian 2026 12 16) 3600
        , model = "gpt-5"
        , source = Usage.Plugin (Just 7)
        , input = 10
        , cacheRead = 0
        , cacheWrite = 0
        , cacheWrite5m = Nothing
        , cacheWrite1h = Nothing
        , output = 20
        }

-- | The lead's stop, none running, after these watchdog waits.
agentStopWaiting :: [Value] -> LBS.ByteString
agentStopWaiting waits = edited (KeyMap.insert "waits" (toJSON waits)) (agentStop Null [])

{- | A wait as @agent_hook.py@ sends it, and as it reads: 425 attempts
rate-limited, the last answered 429, over 3.5 hours.
-}
rateLimitedWire :: Object
rateLimitedWire =
    KeyMap.fromList
        [ ("start_time", "2026-12-04T00:18:11.717Z")
        , ("end_time", "2026-12-04T03:50:04.135Z")
        , ("attempts", Number 425)
        , ("http_response_status_code", Number 429)
        ]

rateLimited :: WatchdogWait
rateLimited = aWait (on 1091.717) (on 13804.135) 425 429

-- | Two attempts overloaded, a 529, the turn ending in the wait.
overloadedWire :: Object
overloadedWire =
    KeyMap.fromList
        [ ("start_time", "2026-12-04T03:52:00.000Z")
        , ("end_time", "2026-12-04T03:52:30.500Z")
        , ("attempts", Number 2)
        , ("http_response_status_code", Number 529)
        ]

overloaded :: WatchdogWait
overloaded = aWait (on 13920) (on 13950.5) 2 529

-- | A time on 2026-12-04, by its seconds since midnight UTC.
on :: DiffTime -> UTCTime
on = UTCTime (fromGregorian 2026 12 4)

-- | A subagent of this role starting.
agentStart :: Text -> LBS.ByteString
agentStart role =
    wire (object ["id" .= ("a1" :: Text), "role" .= role]) [("event", "agentStart")]

-- | An engineer starting, its agent object carrying these extra keys.
agentStartWith :: [(Key.Key, Value)] -> LBS.ByteString
agentStartWith extra =
    wire
        (Object (KeyMap.fromList ([("id", "a1"), ("role", "engineer")] <> extra)))
        [("event", "agentStart")]

-- | The lead's typed @/<skill>@ expanding, with these words typed after it.
promptExpansion :: Text -> Value -> LBS.ByteString
promptExpansion skill args =
    wire
        Null
        [("event", "promptExpansion"), ("skill", String skill), ("args", args)]

-- | An event of this agent's with these fields beside the 'common' ones.
wire :: Value -> [(Key.Key, Value)] -> LBS.ByteString
wire agent fields = encodeObject (common agent <> KeyMap.fromList fields)

common :: Value -> Object
common agent =
    KeyMap.fromList
        [ ("session", "s")
        , ("cwd", "/w")
        , ("agent", agent)
        , ("lead_role", Null)
        , ("harness", "claude-code")
        , ("transcript_path", String (Text.pack transcriptFile))
        , ("launch_dir", "/w")
        ]

withField :: Text -> Text -> LBS.ByteString -> LBS.ByteString
withField key value = edited (KeyMap.insert (Key.fromText key) (String value))

-- | The event naming this model as the one that answered.
withModel :: Value -> LBS.ByteString -> LBS.ByteString
withModel model = edited (KeyMap.insert "response_model" model)

-- | The model a hand-back or stop names as the one that answered; none for any other event.
answeredBy :: HookEvent -> Maybe (Maybe ModelId)
answeredBy = \case
    BeforeTool _ _ _ _ _ response _ _ -> Just response.responseModel
    AgentStop _ _ response _ _ _ -> Just response.responseModel
    SessionStart {} -> Nothing
    AfterTool {} -> Nothing
    AgentStart {} -> Nothing
    PromptExpansion {} -> Nothing
    AgentError {} -> Nothing
    SessionEnded {} -> Nothing
    ToolDenied {} -> Nothing

withBool :: Text -> Bool -> LBS.ByteString -> LBS.ByteString
withBool key value = edited (KeyMap.insert (Key.fromText key) (Bool value))

withNull :: Text -> LBS.ByteString -> LBS.ByteString
withNull key = edited (KeyMap.insert (Key.fromText key) Null)

without :: Text -> LBS.ByteString -> LBS.ByteString
without key = edited (KeyMap.delete (Key.fromText key))

edited :: (Object -> Object) -> LBS.ByteString -> LBS.ByteString
edited change = either error (encodeObject . change) . eitherDecode

encodeObject :: Object -> LBS.ByteString
encodeObject = encode . Object

eventOf :: HookEvent -> Text
eventOf = \case
    SessionStart _ _ -> "sessionStart"
    BeforeTool {} -> "beforeTool"
    AfterTool {} -> "afterTool"
    AgentStart _ -> "agentStart"
    PromptExpansion {} -> "promptExpansion"
    AgentStop {} -> "agentStop"
    AgentError {} -> "agentError"
    SessionEnded {} -> "sessionEnded"
    ToolDenied {} -> "toolDenied"

providerOf :: HookEvent -> Maybe Provider
providerOf = \case
    BeforeTool _ _ _ _ model _ _ _ -> (.provider) =<< model
    SessionStart _ _ -> Nothing
    AfterTool {} -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    AgentError {} -> Nothing
    SessionEnded {} -> Nothing
    ToolDenied {} -> Nothing

originOf :: HookEvent -> Maybe Origin
originOf = \case
    BeforeTool _ _ _ _ _ _ origin _ -> Just origin
    SessionStart _ _ -> Nothing
    AfterTool {} -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    AgentError {} -> Nothing
    SessionEnded {} -> Nothing
    ToolDenied {} -> Nothing

earlierOf :: HookEvent -> Maybe Earlier
earlierOf = \case
    BeforeTool _ _ _ _ _ _ _ earlier -> Just earlier
    SessionStart _ _ -> Nothing
    AfterTool {} -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    AgentError {} -> Nothing
    SessionEnded {} -> Nothing
    ToolDenied {} -> Nothing

toolOf :: HookEvent -> Maybe Tool
toolOf = \case
    BeforeTool _ tool _ _ _ _ _ _ -> Just tool
    AfterTool _ tool _ _ _ _ -> Just tool
    SessionStart _ _ -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    AgentError {} -> Nothing
    SessionEnded {} -> Nothing
    ToolDenied {} -> Nothing

sourceOf :: HookEvent -> Maybe StartSource
sourceOf = \case
    SessionStart _ opened -> Just opened.source
    BeforeTool {} -> Nothing
    AfterTool {} -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    AgentError {} -> Nothing
    SessionEnded {} -> Nothing
    ToolDenied {} -> Nothing

errorOf :: HookEvent -> Maybe ErrorKind
errorOf = \case
    AgentError _ kind _ -> Just kind
    SessionStart _ _ -> Nothing
    BeforeTool {} -> Nothing
    AfterTool {} -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    SessionEnded {} -> Nothing
    ToolDenied {} -> Nothing

reasonOf :: HookEvent -> Maybe SessionEndReason
reasonOf = \case
    SessionEnded _ reason _ -> Just reason
    SessionStart _ _ -> Nothing
    BeforeTool {} -> Nothing
    AfterTool {} -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    AgentError {} -> Nothing
    ToolDenied {} -> Nothing

-- | @vocabulary.json@: each list of names.
type Vocabulary = Map Text [Text]

{- | Each hook record's ids for fixed inputs, taken from main at 92817757, but
the blocked call's, which came later. The logs hold ids made this way, so a red
row is a bug in the code, never a digest to update.
-}
hookIds :: [(String, [Source], [Text])]
hookIds =
    [
        ( "hand-back"
        , take
            2
            ( hookSources
                lead
                (Agent (Just worker) (Just fixerRole) Nothing)
                fixerRole
                "READY"
            )
        , ["cc586486ce70b46f", "cc586386ce70b2bc"]
        )
    ,
        ( "hand-back of no named agent"
        , take
            1
            (hookSources lead (Agent Nothing (Just fixerRole) Nothing) fixerRole "READY")
        , ["c245d3e39b80ebdd"]
        )
    ,
        ( "hand-back refused"
        , [handbackRefusedSource lead (Just worker) fixerRole "done"]
        , ["0db0488c847945d9"]
        )
    ,
        ( "hand-back refused of no named agent"
        , [handbackRefusedSource lead Nothing fixerRole "done"]
        , ["7358504b29649693"]
        )
    , ("span started", [spanStartedSource lead call], ["f2fb7f7ccd54d1cc"])
    , ("span ended", [spanEndedSource lead spanned], ["ab924edaa9439cc1"])
    , ("span replaced", [spanReplacedSource lead spanned], ["0be829876e9092eb"])
    ,
        ( "span continued"
        , [spanContinuedSource lead worker spanned]
        , ["a110519741b0042c"]
        )
    ,
        ( "self-resume step"
        , [selfResumeSource lead (Just call) DrainFinished]
        , ["e116319326e314f3"]
        )
    ,
        ( "observation of a call"
        ,
            [ observedSource
                lead
                (Just call)
                (HandbackRefused Main fixerRole Nothing NoToken "done")
            ]
        , ["5d5150896922ef8c"]
        )
    ,
        ( "blocked call, by each of its blockers"
        , [ observedSource
                lead
                (Just call)
                (CallDenied (Denial Main (Just call) (ShellCall "sleep 60") denier "no"))
          | denier <- [Guard (GuardName "wait-guard"), Reviewer (Denied Nothing)]
          ]
        , ["533b84184efd6b99", "98d7f4061a7898cb"]
        )
    , ("chief's message sent", [chiefSentSource lead call], ["f189d01659506059"])
    , ("slice sent", [sliceSentSource lead call], ["5862fe5cc7e4fc01"])
    , ("slice stopped", [sliceStoppedSource lead spanned], ["81bd13a2bac792a2"])
    ,
        ( "observations of a hook's input"
        , take 2 (observedInputSources "{}")
        , ["b7c8825f9eb36b9f", "bddf51f760778c12"]
        )
    , ("agent ended", [agentEndedSource lead worker], ["db8ffa997585e2ae"])
    , ("agent returned", [agentReturnedSource lead worker], ["aef9f92eb2c08d1d"])
    ,
        ( "span bound"
        , [spanBoundSource (SpanLink lead spanned) worker]
        , ["dd2b2747980a6bd7"]
        )
    , ("agent gone", [goneSource child 9], ["b809d05a199cd81d"])
    ,
        ( "hand-back up"
        , take 2 (handedUpSources child "7")
        , ["5c0e8dbced9b99d4", "5c0e8ebced9b9b87"]
        )
    , ("answer down", [answeredDownSource link qid], ["b1a9d6b0856aaf5f"])
    ,
        ( "park down"
        , [parkedDownSource link qid (oneLine "later")]
        , ["f4cbab249e579702"]
        )
    , ("child spawned", [childSpawnedSource link], ["e9c6ef2a1d105b66"])
    , ("child reopened", [childReopenedSource link (Just 12)], ["405b9c083db1036b"])
    ,
        ( "child reopened with no stop"
        , [childReopenedSource link Nothing]
        , ["06d57950440f5af6"]
        )
    ]
  where
    lead = runId "r7f2"
    worker = AgentId "a1"
    fixerRole = AgentRole "fixer"
    call = ToolCallId "call_1"
    spanned = SpanId 4
    child = runId "c1"
    link = ParentChild {parent = lead, child}
    qid = QId child 3

-- | The envelope, logged by this source.
sourcedBy :: Source -> Envelope -> Envelope
sourcedBy source (Envelope _ seq' ts ofRun at session done) = Envelope source seq' ts ofRun at session done
