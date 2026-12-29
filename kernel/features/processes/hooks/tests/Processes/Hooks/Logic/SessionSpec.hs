module Processes.Hooks.Logic.SessionSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Stored.Child (Stop (..), StopCause (Gave), StopReason (..))
import Engine.Run.Stored.Event (
    EngineEvent (Restarted, SpanStarted, Stopped, Voided),
    Session (..),
 )
import Engine.Run.Stored.Span (
    Checkout (..),
    Harness (..),
    SpanOrigin (..),
    SpanStart (..),
 )
import Engine.Testlib.ChildGen (childOf)
import Facts.Delivery.Api (Readiness (..))
import Facts.Workgraph.Api (Outcome (DraftDone), WorkgraphEvent (Spawned))
import Hedgehog (forAll, (===))
import Processes.Handover.Api (Handout (TakenOver))
import Processes.Hooks.Data.Derived.Call
import Processes.Hooks.Logic.Session
import Processes.Hooks.Testlib.Fixtures (
    called,
    claudeModel,
    claudeOpened,
    transcriptFile,
 )
import Run.Event (
    Event (HandedOut, HandedOver, OfEngine, OfWorkgraph),
    stepTook,
 )
import Run.Testlib.LogLines (inSession, line, logOf, started)
import Run.Testlib.RunGen (loadSteps, runAt, tenXAt)
import Run.Testlib.SessionGen (genHandover, sessionBegun)
import Shared.Stored.Artifact (absPath)
import Shared.Stored.Id (AgentId (..), SessionId (..))
import Shared.Stored.StepArtifact (Branch (..), DraftPr (..), Url (..))
import Shared.Stored.Trigger (StartSource (..), Trigger (..))
import Shared.Testlib.TaskFixtures (plainTask)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the hooks" $ do
    steps <- runIO loadSteps

    describe "reading an event" $ do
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

        it
            "binds a session again once its run was handed over since its bind, by another agent alone"
            . hedgehog
            $ do
                handover <- HandedOver <$> forAll genHandover
                let engineer agent = Agent (Just (AgentId agent)) (Just (AgentRole "engineer")) Nothing
                    bound = sessionBegun (ByInit (Just (AgentId "a1")))
                    boundAfter events caller =
                        (.trigger)
                            <$> initSession
                                (called (engineer <$> caller))
                                Nothing
                                (zipWith (\n -> inSession (SessionId "s") . line n) [1 ..] events)

                [ map (boundAfter events) [Nothing, Just "a1", Just "a2"]
                  | events <- [[bound], [handover, bound], [bound, handover]]
                  ]
                    === [ [Nothing, Nothing, Nothing]
                        , [Nothing, Nothing, Nothing]
                        , [Just (ByInit Nothing), Nothing, Just (ByInit (Just (AgentId "a2")))]
                        ]

        it
            "holds a session until it takes the handed-over run, by a bind or with none"
            . hedgehog
            $ do
                handover <- (Nothing,) . HandedOver <$> forAll genHandover
                let by session event = (Just session, event)
                    takings = [sessionBegun (ByInit Nothing), HandedOut TakenOver]

                [ [ map (`heldAfter` [by "s1" led, handover]) [Just "s1", Just "s2", Nothing]
                  , map (`heldAfter` [by "s1" led, handover, by "s2" took]) [Just "s2", Just "s3"]
                  , [Just "s2" `heldAfter` [by "s1" led]]
                  ]
                  | led <- takings
                  , took <- takings
                  ]
                    === replicate 4 [[False, True, False], [False, False], [False]]

        it "holds nobody where no known session led before the handover" . hedgehog $ do
            handover <- (Nothing,) . HandedOver <$> forAll genHandover
            map
                (Just "s2" `heldAfter`)
                [[handover], [(Nothing, HandedOut TakenOver), handover]]
                === [False, False]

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

        it
            "records a restart at a bind that lost an agent at work: the run's first or a new session's, not the same session's"
            $ do
                let boundBy session = [inSession session (line 1 (sessionBegun (ByInit Nothing)))]
                    restartAfter logged = restartAtBind steps (Just (SessionId "s")) logged childAtWork
                map restartAfter [[], boundBy (SessionId "s0"), boundBy (SessionId "s")]
                    `shouldBe` [Just (OfEngine Restarted), Just (OfEngine Restarted), Nothing]

        it
            "records a restart unless the caller took the run over last, with a bind or none"
            $ do
                let boundThenTaken binder taker =
                        [ inSession (SessionId binder) (line 1 (sessionBegun (ByInit Nothing)))
                        , maybe id (inSession . SessionId) taker (line 2 (HandedOut TakenOver))
                        ]
                    restartAfter logged = restartAtBind steps (Just (SessionId "s")) logged childAtWork
                map
                    restartAfter
                    [ boundThenTaken "s0" (Just "s")
                    , boundThenTaken "s" (Just "s0")
                    , boundThenTaken "s" Nothing
                    ]
                    `shouldBe` [Nothing, Just (OfEngine Restarted), Just (OfEngine Restarted)]

-- | Whether this caller must take the run over, after these sessions logged these events.
heldAfter :: Maybe Text -> [(Maybe Text, Event)] -> Bool
heldAfter caller events =
    awaitsTakeOver
        (SessionId <$> caller)
        [ maybe id (inSession . SessionId) session (line n event)
        | (n, (session, event)) <- zip [1 ..] events
        ]
